{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Client
Description : Talking to a group's server without trusting it
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The server says where to look and nothing more. Everything shown or
signed here is rebuilt from the members' signed histories with the same
rules the server runs.
-}
module Reactivegas.Client
    ( Server
    , connect
    , Problem (..)
    , fetchHistory
    , fetchGroup
    , announce
    , submit
    , Submitted (..)
    ) where

import Control.Exception (try)
import Data.Aeson (FromJSON (..), Value, eitherDecode, withObject, (.:))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.ByteString.Lazy (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Group (Group)
import KelGroups.Kel (MemberKel, kelPrefix, replayKel)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.Replay (replayGroup)
import Keri.Kel (SignedEvent)
import Network.HTTP.Client
    ( HttpException
    , Manager
    , Request (..)
    , RequestBody (..)
    , Response (..)
    , httpLbs
    , newManager
    , parseRequest
    )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import Reactivegas.Money (Money)
import Reactivegas.Rules (moneyRules)

data Server = Server
    { manager :: Manager
    , address :: Text
    }

connect :: Text -> IO Server
connect address = do
    manager <- newManager tlsManagerSettings
    pure Server{manager, address = T.dropWhileEnd (== '/') address}

data Problem
    = -- | No answer
      Unreachable Text
    | -- | The server refused, with a stable name and a sentence
      Refused Text Text
    | -- | The server's answer does not hold together
      NotBelievable Text
    deriving stock (Eq, Show)

-- | What a refusal carries.
data Refusal = Refusal Text Text

instance FromJSON Refusal where
    parseJSON = withObject "refusal" $ \o ->
        Refusal <$> o .: "error" <*> o .: "detail"

request :: Server -> Text -> Maybe ByteString -> IO (Either Problem ByteString)
request Server{manager, address} path body = do
    answer <- try $ do
        req <- parseRequest (T.unpack (address <> path))
        flip httpLbs manager $ case body of
            Nothing -> req
            Just b -> req{method = "POST", requestBody = RequestBodyLBS b}
    pure $ case answer of
        Left e -> Left (Unreachable (T.pack (show (e :: HttpException))))
        Right res
            | statusCode (responseStatus res) == 200 -> Right (responseBody res)
            | Right (Refusal name detail) <- eitherDecode (responseBody res) ->
                Left (Refused name detail)
            | otherwise ->
                Left . NotBelievable $
                    "status " <> T.pack (show (statusCode (responseStatus res)))

believe :: Either String a -> Either Problem a
believe = first (NotBelievable . T.pack)

-- | One member's history, checked from its first event.
fetchHistory :: Server -> Text -> IO (Either Problem MemberKel)
fetchHistory server prefix = do
    answer <- request server ("/kel/" <> prefix) Nothing
    pure $ do
        body <- answer
        events <- believe (eitherDecode body >>= traverse decodeSignedEvent)
        kel <- case events of
            [] -> believe (Left "an empty history")
            e : es -> believe (first show (replayKel e es))
        if kelPrefix kel == prefix
            then Right kel
            else believe (Left "the history of somebody else")

data Index = Index Text [Text]

instance FromJSON Index where
    parseJSON = withObject "group" $ \o ->
        Index <$> o .: "head" <*> (o .: "kels" >>= traverse (.: "prefix"))

{- | A group and its money, rebuilt from the histories of everyone who
ever signed in it, with those histories and the last action.
-}
fetchGroup
    :: Server
    -> Text
    -> IO (Either Problem (Map Text MemberKel, Text, (Group, Money)))
fetchGroup server gid = do
    answer <- request server ("/groups/" <> gid) Nothing
    case answer >>= believe . eitherDecode of
        Left e -> pure (Left e)
        Right (Index headDigest prefixes) -> do
            fetched <- traverse (fetchHistory server) prefixes
            pure $ do
                kels <- sequence fetched
                let known = Map.fromList [(kelPrefix k, k) | k <- kels]
                state <-
                    believe . first show $
                        replayGroup moneyRules known gid headDigest
                pure (known, headDigest, state)

-- | Send a new identity or a new key.
announce :: Server -> SignedEvent -> IO (Either Problem ())
announce server event = fmap (const ()) <$> send server "/kel" event

data Submitted = Submitted
    { submittedGroup :: Text
    , submittedHead :: Text
    }

-- | Send a signed action.
submit :: Server -> SignedEvent -> IO (Either Problem Submitted)
submit server event = do
    answer <- send server "/actions" event
    pure $ answer >>= believe . parseEither parse
  where
    parse = withObject "admission" $ \o ->
        Submitted <$> o .: "group" <*> o .: "head"

send :: Server -> Text -> SignedEvent -> IO (Either Problem Value)
send server path event = do
    answer <-
        request server path . Just $
            encodingToLazyByteString (encodeSignedEvent event)
    pure (answer >>= believe . eitherDecode)
