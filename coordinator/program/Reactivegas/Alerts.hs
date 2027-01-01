{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Alerts
Description : Telling members that something waits for them
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A member who wants it is told in their browser, also with the page closed,
that something waits for them in a group. What waits is locked, so the server
cannot know it: who acts says whom, and nothing of why.

> GET /alerts                      the key the browsers know this server by
> POST /alerts                     {"endpoint", "key", "auth"}: tell me here
> POST /alerts/wake                {"who": [...]}: something waits for these

All but the first want a session, and are about the group of who signed in.
Only a member wakes others, and only members of the same group. A browser is
told as long as the keys it signed in with are in use: a lost device hears
nothing once the key is replaced. Who wants to be told no more says so to their
browser, and its service answers that it is not there.
-}
module Reactivegas.Alerts (
    withAlerts,
    wakes,
) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM (atomically, isFullTBQueue, newTBQueueIO, readTBQueue, writeTBQueue)
import Control.Exception (SomeException, bracket, fromException, try)
import Control.Monad (forM_, forever, replicateM, unless, when, (>=>))
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON (..), eitherDecode, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LB
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.SQLite.Simple
import KelGroups.Access (Access, Reader (..), sessionReader)
import KelGroups.Group (Hosted (..), members, roster)
import KelGroups.Kel (currentKeys)
import KelGroups.Kel.Store (MemberKels, personNow)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (refusal)
import Reactivegas.Notice
import Reactivegas.Sentences (Own (..))
import System.IO (hPutStrLn, stderr)

-- | Where a member asked to be told.
data Here = Here {hereEndpoint :: Text, hereKey :: Text, hereAuth :: Text}

instance FromJSON Here where
    parseJSON = withObject "where to be told" $ \o -> Here <$> o .: "endpoint" <*> o .: "key" <*> o .: "auth"

newtype Wake = Wake [Text]

instance FromJSON Wake where
    parseJSON = withObject "whom something waits for" $ \o -> Wake <$> o .: "who"

{- | Keep where members want to be told beside these histories, by this clock,
in milliseconds. A service that has something to say of this server finds it at
the first of its names.
-}
withAlerts :: FilePath -> IO Integer -> [Text] -> Access -> MemberKels s -> (Middleware -> IO a) -> IO a
withAlerts histories clock names access kels use =
    bracket (open (histories <> ".alerts")) close $ \c -> do
        execute_ c "PRAGMA busy_timeout = 30000"
        execute_ c "CREATE TABLE IF NOT EXISTS alerts (endpoint TEXT NOT NULL, identity TEXT NOT NULL, key TEXT NOT NULL, auth TEXT NOT NULL, keys TEXT NOT NULL, time INTEGER NOT NULL, PRIMARY KEY (endpoint, identity))"
        execute_ c "CREATE TABLE IF NOT EXISTS secret (one INTEGER PRIMARY KEY CHECK (one = 1), bytes BLOB NOT NULL)"
        secret <- ownSecret c
        lock <- newMVar ()
        manager <- HTTP.newManager tlsManagerSettings{HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 10000000}
        queue <- newTBQueueIO 500
        told <- newIORef Map.empty
        woke <- newIORef Map.empty
        let alone :: forall x. IO x -> IO x
            alone = withMVar lock . const
            drop' endpoint = alone (execute c "DELETE FROM alerts WHERE endpoint = ?" (Only endpoint))
            sends = forever $ do
                (browser, said) <- atomically (readTBQueue queue)
                now <- clock
                let by = T.unpack (fromMaybe "" (service (endpoint browser)))
                    missed why = hPutStrLn stderr ("A member could not be told through " <> by <> ": " <> why)
                try (send manager secret owner now browser said) >>= \case
                    Left e -> missed (briefly e)
                    Right code
                        -- the browser is no longer there
                        | code `elem` [404, 410] -> drop' (endpoint browser)
                        | code >= 300 -> missed ("it answered " <> show code)
                        | otherwise -> pure ()
            -- not the address, which is of one browser alone
            briefly :: SomeException -> String
            briefly e = case fromException e of
                Just (HTTP.HttpExceptionRequest _ why) -> takeWhile (/= ' ') (show why)
                _ -> "no answer"
            post what = atomically $ isFullTBQueue queue >>= \full -> unless full (writeTBQueue queue what)
            -- once in a while for each, by this memory of the last times
            seldom memory every most who now = atomicModifyIORef' memory $ \times ->
                let recent = Map.filter (not . null) (Map.map (filter (> now - every)) times)
                    his = Map.findWithDefault [] who recent
                 in if length his >= most then (recent, False) else (Map.insert who (now : his) recent, True)
        bracket (replicateM 4 (forkIO sends)) (mapM_ killThread) $ \_ ->
            use $ \app req respond -> case (requestMethod req, pathInfo req) of
                ("GET", ["alerts"]) -> respond (answered ["key" .= publicText secret])
                ("POST", "alerts" : what) | what `elem` [[], ["wake"]] -> do
                    body <- strictRequestBody req
                    signedIn req >>= \case
                        Nothing -> respond (refusal status401 NotYours "Sign in first.")
                        Just (reader, hosted) -> case what of
                            [] -> with body respond $ \Here{hereEndpoint, hereKey, hereAuth} ->
                                case browserFrom hereEndpoint hereKey hereAuth of
                                    Nothing -> pure (refusal status400 NotAnAddress "This is not where a browser is told something.")
                                    Just _ -> do
                                        now <- clock
                                        alone . withTransaction c $ do
                                            execute
                                                c
                                                "INSERT OR REPLACE INTO alerts (endpoint, identity, key, auth, keys, time) VALUES (?, ?, ?, ?, ?, ?)"
                                                (hereEndpoint, readerPrefix reader, hereKey, hereAuth, asText (readerKeys reader), now)
                                            execute
                                                c
                                                "DELETE FROM alerts WHERE identity = ? AND endpoint NOT IN (SELECT endpoint FROM alerts WHERE identity = ? ORDER BY time DESC, rowid DESC LIMIT ?)"
                                                (readerPrefix reader, readerPrefix reader, devices)
                                        pure (answered ["told" .= True])
                            _ -> with body respond $ \(Wake who) -> do
                                now <- clock
                                let (group, them) = wakes hosted (readerPrefix reader) who
                                may <- if null them then pure False else seldom woke 3600000 60 (readerPrefix reader) now
                                when may . forM_ them $ \one -> do
                                    found <- alone (query c "SELECT endpoint, key, auth, keys FROM alerts WHERE identity = ?" (Only one))
                                    let browsers =
                                            [ b
                                            | (endpoint, key, auth, keys) <- found
                                            , Just keys == (asText . currentKeys <$> Map.lookup one (hostedKels hosted))
                                            , Just b <- [browserFrom endpoint key auth]
                                            ]
                                    unless (null browsers) $ do
                                        fresh <- seldom told 10000 1 one now
                                        when fresh $ forM_ browsers $ \b -> post (b, LB.toStrict (encode (object ["group" .= group])))
                                -- who asked is not told who is told
                                pure (answered ["asked" .= True])
                _ -> app req respond
  where
    owner = "https://" <> maybe "localhost" (T.takeWhile (/= ':')) (listToMaybe names)
    -- who it is, and the group they are in
    signedIn req = case lookup hAuthorization (requestHeaders req) >>= BS.stripPrefix "Bearer " of
        Nothing -> pure Nothing
        Just token -> do
            sessionReader access (TE.decodeUtf8Lenient token) >>= \case
                Nothing -> pure Nothing
                Just reader -> do
                    hosted <- personNow kels (readerPrefix reader)
                    let keys = currentKeys <$> Map.lookup (readerPrefix reader) (hostedKels hosted)
                    pure (if keys == Just (readerKeys reader) then Just (reader, hosted) else Nothing)
    with body respond act = either (\e -> respond (refusal status400 NotAChange (T.pack e))) (act >=> respond) (eitherDecode body)
    asText = T.pack . show

{- | Whom this person can have told, of these, and in which group: the others of
the group they are a member of.
-}
wakes :: Hosted -> Text -> [Text] -> (Maybe Text, [Text])
wakes Hosted{hostedChains} who whom = case [(g, there) | (g, chain) <- Map.toList hostedChains, let there = members (roster chain), who `elem` there] of
    (group, there) : _ -> (Just group, nub [one | one <- whom, one /= who, one `elem` there])
    [] -> (Nothing, [])

-- | On how many devices one member is told.
devices :: Int
devices = 10

{- | Send one, and say what the service answered. A newer one takes the place of
one that did not arrive yet; after a day it is not worth telling.
-}
send :: HTTP.Manager -> ServerSecret -> Text -> Integer -> Browser -> BS.ByteString -> IO Int
send manager secret owner now browser said = do
    once <- onceFrom <$> getRandomBytes 32 <*> getRandomBytes 16
    case (once >>= \o -> lockedFor browser o said, service (endpoint browser)) of
        (Just body, Just audience) -> do
            signed <- signedFor secret audience (now `div` 1000 + 43200) owner
            request <- HTTP.parseRequest (T.unpack (endpoint browser))
            HTTP.withResponse
                request
                    { HTTP.method = "POST"
                    , HTTP.redirectCount = 0
                    , HTTP.requestBody = HTTP.RequestBodyBS body
                    , HTTP.requestHeaders =
                        [ (hAuthorization, TE.encodeUtf8 signed)
                        , (hContentType, "application/octet-stream")
                        , (hContentEncoding, "aes128gcm")
                        , ("TTL", "86400")
                        , ("Urgency", "high")
                        ]
                    }
                manager
                (pure . statusCode . HTTP.responseStatus)
        _ -> pure 0

ownSecret :: Connection -> IO ServerSecret
ownSecret c =
    query_ c "SELECT bytes FROM secret" >>= \case
        Only bytes : _ | Just s <- serverSecret bytes -> pure s
        _ -> do
            made <- serverSecret <$> getRandomBytes 32
            case made of
                Nothing -> ownSecret c
                Just s -> do
                    execute c "INSERT OR REPLACE INTO secret (one, bytes) VALUES (1, ?)" (Only (secretBytes s))
                    pure s

answered :: [Pair] -> Response
answered = responseLBS status200 [(hContentType, "application/json")] . encode . object
