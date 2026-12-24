{- |
Module      : Stranger
Description : What somebody who is no member can make a server keep
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Requests made by hand to a running server, to fill what it keeps: identities,
locked copies, lists of groups, challenges and sessions. Each answer is the
status and, when it is refused, the refusal's name.
-}
module Stranger (
    There,
    there,
    Answer,
    Somebody (..),
    somebody,
    asking,
    withKeys,
    leaveCopy,
    leaveList,
    challenge,
    open,
    signIn,
    readOwn,
    replaceKey,
    sendWhole,
) where

import Data.Aeson (Value (..), decode, eitherDecode, encode, object, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LB
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import KelGroups.Kel (MemberKel, kelPrefix, replayKel, rotate)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.ReadProof (readProof)
import Keri.Kel (SignedEvent)
import Network.HTTP.Client qualified as Http
import Network.HTTP.Types (statusCode)
import Reactivegas.Identity
import Reactivegas.Locked (Change (..), signChange, signListChange)
import Reactivegas.Request (Request (..), requestToJoin, writeRequest)

-- | A server, as it is reached.
data There = There Http.Manager String

there :: String -> IO There
there address = (`There` address) <$> Http.newManager Http.defaultManagerSettings

-- | The status, and the name of the refusal if it is one.
type Answer = (Int, Text)

-- | An identity somebody made, with its secret and what the server holds of it.
data Somebody = Somebody
    { secret :: Secret
    , keys :: [Seed]
    , history :: MemberKel
    }

send :: There -> String -> Maybe Text -> Http.RequestBody -> IO (Answer, LB.ByteString)
send (There manager address) path session body = do
    req <- Http.parseRequest (address <> path)
    res <-
        Http.httpLbs
            req
                { Http.method = "POST"
                , Http.requestBody = body
                , Http.requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 s) | Just s <- [session]]
                }
            manager
    pure (answerOf res, Http.responseBody res)

answerOf :: Http.Response LB.ByteString -> Answer
answerOf res = (statusCode (Http.responseStatus res), field "error" (Http.responseBody res))

field :: KeyMap.Key -> LB.ByteString -> Text
field name body = case decode body of
    Just (Object o) | Just (String s) <- KeyMap.lookup name o -> s
    _ -> ""

post :: There -> String -> Maybe Text -> Value -> IO (Answer, LB.ByteString)
post at path session = send at path session . Http.RequestBodyLBS . encode

wire :: SignedEvent -> Value
wire = either error id . eitherDecode . encodingToLazyByteString . encodeSignedEvent

{- | Make an identity for this, on a secret nobody else has, and send its
first event.
-}
somebody :: There -> Purpose -> IO (Either Answer Somebody)
somebody at purpose = do
    mine <- newSecret
    tag <- secretText <$> newSecret
    first <- maybe (fail "no first event") pure (identityFor purpose Nothing [mine] tag)
    hosted at mine tag first

hosted :: There -> Secret -> Text -> SignedEvent -> IO (Either Answer Somebody)
hosted at mine tag first = do
    (answer, _) <- post at "/kel" Nothing (wire first)
    case (answer, replayKel first []) of
        ((200, _), Right kel) -> pure (Right (Somebody mine (keysFor [mine] tag) kel))
        ((200, _), Left e) -> fail (show e)
        _ -> pure (Left answer)

-- | The same, with the request an admin adds them with.
asking :: There -> Text -> IO (Either Answer (Somebody, String))
asking at group = do
    mine <- newSecret
    tag <- secretText <$> newSecret
    asked <- maybe (fail "no request") pure (requestToJoin group [mine] tag Nothing)
    fmap (,T.unpack (writeRequest asked)) <$> hosted at mine tag (requestEvent asked)

-- | An identity whose secret and tag are known, as the server holds it now.
withKeys :: There -> Secret -> Text -> Text -> IO Somebody
withKeys at mine tag prefix = do
    let mineKeys = keysFor [mine] tag
    session <- signIn at prefix mineKeys >>= maybe (fail "not signed in") pure
    (answer, body) <- readOwn at prefix session
    events <- either fail (traverse (either fail pure . decodeSignedEvent)) (eitherDecode body)
    case events of
        first : rest -> Somebody mine mineKeys <$> either (fail . show) pure (replayKel first rest)
        [] -> fail ("no history: " <> show answer)

-- | Leave a locked copy under this identity.
leaveCopy :: There -> Somebody -> IO Answer
leaveCopy at who = do
    time <- milliseconds
    let identity = kelPrefix (history who)
    change <-
        maybe (fail "not signed") pure $
            signChange (keys who) (history who) (Change identity time 0 (identity <> " place") (Just "locked"))
    fst <$> post at "/copies" Nothing change

-- | Leave a new list of groups, with a session or without.
leaveList :: There -> Maybe Text -> IO Answer
leaveList at session = do
    mine <- newSecret
    time <- milliseconds
    fst <$> post at "/lists" session (signListChange mine time 0 "locked")

milliseconds :: IO Integer
milliseconds = floor . (* 1000) <$> getPOSIXTime

challenge :: There -> IO Text
challenge at = field "challenge" . snd <$> post at "/challenges" Nothing (object [])

-- | Answer a challenge with one key: the session, if it opens.
open :: There -> Text -> Seed -> Text -> IO (Maybe Text)
open at@(There _ address) reader seed asked = do
    let name = T.pack (drop (length ("http://" :: String)) address)
    (answer, body) <-
        post at "/sessions" Nothing $
            object
                [ "reader" .= reader
                , "challenge" .= asked
                , "signature" .= signWith seed (readProof name reader asked)
                ]
    pure $ case answer of
        (200, _) -> Just (field "session" body)
        _ -> Nothing

signIn :: There -> Text -> [Seed] -> IO (Maybe Text)
signIn at reader = \case
    [] -> pure Nothing
    seed : others ->
        challenge at >>= open at reader seed >>= maybe (signIn at reader others) (pure . Just)

-- | Read one's own history.
readOwn :: There -> Text -> Text -> IO (Answer, LB.ByteString)
readOwn (There manager address) prefix session = do
    req <- Http.parseRequest (address <> "/kel/" <> T.unpack prefix)
    res <- Http.httpLbs req{Http.requestHeaders = [("Authorization", "Bearer " <> TE.encodeUtf8 session)]} manager
    pure (answerOf res, Http.responseBody res)

-- | Replace the key of an identity.
replaceKey :: There -> Somebody -> IO (Answer, Somebody)
replaceKey at who = do
    next <- newSeed
    event <- maybe (fail "no rotation") pure (rotation (keys who) next (history who))
    (answer, _) <- post at "/kel" Nothing (wire event)
    case (answer, rotate (history who) event) of
        ((200, _), Right kel) -> pure (answer, who{keys = next : keys who, history = kel})
        _ -> pure (answer, who)

-- | Send a body of this many bytes.
sendWhole :: There -> String -> Int -> IO Answer
sendWhole at path n =
    fst <$> send at path Nothing (Http.RequestBodyLBS (LB.replicate (fromIntegral n) 120))
