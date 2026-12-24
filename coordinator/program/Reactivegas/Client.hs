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
module Reactivegas.Client (
    Server,
    connect,
    Problem (..),
    fetchHistory,
    fetchGroup,
    announce,
    submit,
    holdsEvent,
    fetchCopy,
    CopyState (..),
    copyState,
    changeCopy,
) where

import Control.Exception (try)
import Data.Aeson (FromJSON (..), Value, eitherDecode, encode, withObject, (.:))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Bifunctor (first)
import Data.ByteString.Lazy (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Group (Group)
import KelGroups.Kel (MemberKel, kelEvents, kelPrefix, replayKel)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.Replay (replayGroup)
import Keri.Event (eventDigest, eventPrefix)
import Keri.Kel (SignedEvent)
import Keri.Kel qualified as Keri
import Network.HTTP.Client (
    HttpException (..),
    HttpExceptionContent (..),
    Manager,
    Request (..),
    RequestBody (..),
    Response (..),
    httpLbs,
    newManager,
    parseRequest,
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
        Left e -> Left (Unreachable (address <> ": " <> whyNot e))
        Right res
            | statusCode (responseStatus res) == 200 -> Right (responseBody res)
            | Right (Refusal name detail) <- eitherDecode (responseBody res) ->
                Left (Refused name detail)
            | otherwise ->
                Left . NotBelievable $
                    "status " <> T.pack (show (statusCode (responseStatus res)))

-- | Why there is no answer, in one sentence.
whyNot :: HttpException -> Text
whyNot = \case
    InvalidUrlException _ reason -> "not an address (" <> T.pack reason <> ")"
    HttpExceptionRequest _ content -> case content of
        ConnectionFailure _ -> "nobody listens there"
        ConnectionTimeout -> "no answer in time"
        ResponseTimeout -> "no answer in time"
        InternalException e -> "no safe connection (" <> firstLine (show e) <> ")"
        other -> firstLine (show other)
  where
    firstLine = T.take 120 . T.takeWhile (/= '\n') . T.pack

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
fetchGroup ::
    Server ->
    Text ->
    IO (Either Problem (Map Text MemberKel, Text, (Group, Money)))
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

-- | Whether a history holds an event, by its digest.
holdsEvent :: Text -> MemberKel -> Bool
holdsEvent digest = any ((== digest) . eventDigest . Keri.event) . kelEvents

{- | Send a new identity or a new key. The server's word is not taken for
it: the history is read again and must hold the event.
-}
announce :: Server -> SignedEvent -> IO (Either Problem ())
announce server event = do
    sent <- post server "/kel" event
    after <- fetchHistory server (eventPrefix (Keri.event event))
    pure $ case (sent, after) of
        (_, Right kel) | holdsEvent (eventDigest (Keri.event event)) kel -> Right ()
        (Left e, _) -> Left e
        (_, Left e) -> Left e
        _ -> Left (NotBelievable "it does not show the key it accepted")

{- | Send a signed action. What the server answers matters only when the
action is not in the histories afterwards.
-}
submit :: Server -> SignedEvent -> IO (Either Problem ())
submit server = post server "/actions"

newtype Copy = Copy Text

instance FromJSON Copy where
    parseJSON = withObject "copy" $ \o -> Copy <$> o .: "copy"

-- | The locked identity left in a place, if any.
fetchCopy :: Server -> Text -> IO (Either Problem (Maybe Text))
fetchCopy server place = do
    answer <- request server ("/copies/" <> place) Nothing
    pure $ case answer of
        Left (Refused "noCopy" _) -> Right Nothing
        _ -> answer >>= believe . eitherDecode >>= \(Copy c) -> Right (Just c)

-- | Whether a member left a copy, and when it was last changed (0 if never).
data CopyState = CopyState {hasCopy :: Bool, changedAt :: Integer}

instance FromJSON CopyState where
    parseJSON = withObject "copy" $ \o -> CopyState <$> o .: "copy" <*> o .: "time"

copyState :: Server -> Text -> IO (Either Problem CopyState)
copyState server who = do
    answer <- request server ("/copies/of/" <> who) Nothing
    pure $ answer >>= believe . eitherDecode

-- | Send a signed change of one's own copy.
changeCopy :: Server -> Value -> IO (Either Problem ())
changeCopy server change = fmap (const ()) <$> request server "/copies" (Just (encode change))

post :: Server -> Text -> SignedEvent -> IO (Either Problem ())
post server path event =
    fmap (const ())
        <$> request server path (Just (encodingToLazyByteString (encodeSignedEvent event)))
