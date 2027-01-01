{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Client
Description : Talking to a group's server without trusting it
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The server says where to look and nothing more. Everything shown or
signed here is rebuilt from the members' signed histories with the same
rules the server runs.

A group answers only its members, so every reading is done with a session:
a challenge of the server signed with the key of one identity, for the
name the server is reached under.
-}
module Reactivegas.Client (
    Server,
    connect,
    clockWith,
    Problem (..),
    Session (behind),
    signIn,
    ownHistory,
    ownHistoryAfter,
    historyIn,
    Fetched (..),
    fetchGroup,
    fetchServerKey,
    announce,
    offer,
    submit,
    holdsEvent,
    fetchCopy,
    CopyState (..),
    copyState,
    changeCopy,
    fetchLink,
    fetchList,
    changeList,
    downloadGroup,
    startHere,
) where

import Control.Applicative ((<|>))
import Control.Exception (try)
import Control.Monad (unless)
import Data.Aeson (FromJSON (..), Value, decode, eitherDecode, encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Types (parseMaybe)
import Data.Bifunctor (first)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy qualified as LB
import Data.Char (isHexDigit)
import Data.Either (lefts)
import Data.Foldable (find, for_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, defaultTimeLocale, parseTimeM)
import Data.Time.Clock.POSIX (getPOSIXTime, utcTimeToPOSIXSeconds)
import KelGroups.Address (Address, addressText)
import KelGroups.Checkpoint (standings)
import KelGroups.Group (Group (place), clockSkew)
import KelGroups.Kel (KelRefusal (NewerKind), MemberKel, Standing (standingSn, standingTip), kelEvents, kelPrefix, replayKel, replayOn, standing)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.Pieces (KeyTold, decodeKeyTold)
import KelGroups.ReadProof (readProof)
import KelGroups.Reading (Reader)
import KelGroups.Said (Said)
import KelGroups.ServerKey (ServerKey, serverKey)
import Keri.Event (eventDigest)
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
import Network.HTTP.Types (Header, statusCode)
import Reactivegas.Identity (Seed, signWith)
import Reactivegas.Kept (Kept (keptPoint), keptFrom, keptHave)
import Reactivegas.Reading (Earlier (earlierLast), Seen (earlier, latest), actionsOf, buyingProgram, readerOfPiece, seeGroupFrom, unreadable)
import Reactivegas.Reading qualified as Reading
import Reactivegas.Reads (readsHeader, readsLess)
import Reactivegas.Sentences (sentenceFor)
import Reactivegas.ServerWord (Signed (..))
import Reactivegas.Whole (placeOf)

data Server = Server
    { manager :: Manager
    , base :: Text
    , aheadBy :: IORef NominalDiffTime
    -- ^ How much later the clock here is than its own, by its last answer
    }

connect :: Text -> IO Server
connect address = do
    manager <- newManager tlsManagerSettings
    aheadBy <- newIORef 0
    pure Server{manager, base = T.dropWhileEnd (== '/') address, aheadBy}

{- | The time to read and sign at. A server takes nothing signed later than its
own clock: one here that is ahead, by no more than what it grants to one that is
behind, goes by the server's. Further ahead, the person is told.
-}
clockWith :: Server -> IO Integer
clockWith Server{aheadBy} = do
    here <- getPOSIXTime
    ahead <- readIORef aheadBy
    pure (floor (if ahead > 0 && ahead <= fromInteger clockSkew then here - ahead else here))

-- | What the server says the time is, beside each answer.
hears :: Server -> [Header] -> IO ()
hears Server{aheadBy} headers =
    for_ (lookup "Date" headers >>= parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" . BC.unpack) $ \there -> do
        here <- getPOSIXTime
        writeIORef aheadBy (here - utcTimeToPOSIXSeconds there)

data Problem
    = -- | No answer
      Unreachable Text
    | -- | The server refused, with a stable name and a sentence
      Refused Text Text
    | -- | The server's answer does not hold together
      NotBelievable Text
    | -- | The server failed
      ServerFailed
    | -- | The group is as it should be, and this member cannot read it
      CannotRead Text
    | -- | Not taken now: too busy, or asked too often
      Overloaded
    | -- | Larger than what takes it
      Oversized
    deriving stock (Eq, Show)

-- | What a refusal carries.
data Refusal = Refusal Text Text

instance FromJSON Refusal where
    parseJSON = withObject "refusal" $ \o ->
        Refusal <$> o .: "error" <*> o .: "detail"

-- | A request, with a session when it reads.
request :: Server -> Maybe Text -> Text -> Maybe ByteString -> IO (Either Problem ByteString)
request at session path body = fmap snd <$> requested at session path body

-- | The same, and what the answer carries beside it.
requested :: Server -> Maybe Text -> Text -> Maybe ByteString -> IO (Either Problem ([Header], ByteString))
requested to@Server{manager, base} session path body = do
    answer <- try $ do
        plain <- parseRequest (T.unpack (base <> path))
        let held =
                plain
                    { requestHeaders =
                        readsHeader : [("Authorization", "Bearer " <> TE.encodeUtf8 s) | Just s <- [session]]
                    }
        flip httpLbs manager $ case body of
            Nothing -> held
            Just b -> held{method = "POST", requestBody = RequestBodyLBS b}
    for_ answer (hears to . responseHeaders)
    pure $ case answer of
        Left e -> Left (Unreachable (base <> ": " <> whyNot e))
        Right res
            -- 202: a group taken from its copy that waits for its admins
            | statusCode (responseStatus res) `elem` [200, 202] -> Right (responseHeaders res, responseBody res)
            | Right (Refusal name detail) <- eitherDecode (responseBody res) ->
                Left (Refused name detail)
            | otherwise -> Left $ case statusCode (responseStatus res) of
                -- A web server in front answers these for itself
                429 -> Overloaded
                503 -> Overloaded
                413 -> Oversized
                502 -> noAnswerBehind
                504 -> noAnswerBehind
                other
                    | other >= 500 -> ServerFailed
                    | otherwise -> NotBelievable ("status " <> T.pack (show other))
  where
    noAnswerBehind = Unreachable (base <> ": the web server there gets no answer from the program behind it")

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

-- | An identity signed in to a server.
data Session = Session
    { server :: Server
    , reader :: Text
    , token :: Text
    , behind :: Bool
    -- ^ The server reads less than this program: what is signed there may not count
    }

newtype Challenge = Challenge Text

instance FromJSON Challenge where
    parseJSON = withObject "challenge" $ \o -> Challenge <$> o .: "challenge"

newtype Opened = Opened Text

instance FromJSON Opened where
    parseJSON = withObject "session" $ \o -> Opened <$> o .: "session"

{- | The name the server is reached under, as the address the user gave has
it: the port only when it is not the usual one. It is what is signed, so it
is never one the server says.
-}
hostName :: Text -> IO Text
hostName address = do
    r <- parseRequest (T.unpack address)
    let usual = if secure r then 443 else 80
        named = T.toLower (TE.decodeUtf8Lenient (host r))
    pure $ if port r == usual then named else named <> ":" <> T.pack (show (port r))

{- | Sign in as an identity, with whichever of these keys the server takes.
Its history cannot be read before, so they are tried in turn.
-}
signIn :: Server -> Text -> [Seed] -> IO (Either Problem Session)
signIn at who = go "none of the keys kept here is in use"
  where
    go why [] = pure (Left (Refused "notProven" why))
    go why (seed : others) =
        request at Nothing "/challenges" (Just "{}") >>= \answer ->
            case answer >>= believe . eitherDecode of
                Left e -> pure (Left e)
                Right (Challenge challenge)
                    | T.length challenge > 128 || not (T.all isHexDigit challenge) ->
                        pure (Left (NotBelievable "it asks to sign something that is no challenge"))
                    | otherwise -> do
                        name <- hostName (base at)
                        let proof =
                                object
                                    [ "reader" .= who
                                    , "challenge" .= challenge
                                    , "signature" .= signWith seed (readProof name who challenge)
                                    ]
                        opened <- requested at Nothing "/sessions" (Just (encode proof))
                        case opened >>= \(said, body) -> (said,) <$> believe (eitherDecode body) of
                            Right (said, Opened s) -> pure (Right (Session at who s (readsLess said)))
                            -- The server says, when it can, that it has no
                            -- history of the identity, or that this key was
                            -- replaced
                            Left (Refused "notProven" said) ->
                                go (if said `elem` ["notHere", "olderKey"] then said else why) others
                            Left e -> pure (Left e)

newerSaid :: Text
newerSaid = sentenceFor "newerKind" ""

ofNewerProgram :: Problem -> Bool
ofNewerProgram = \case
    CannotRead said -> said == newerSaid
    _ -> False

-- | A history checked from its first event, of this identity.
historyAt :: Session -> Text -> Text -> IO (Either Problem MemberKel)
historyAt Session{server, token} path prefix = do
    answer <- request server (Just token) path Nothing
    pure $ answer >>= believe . eitherDecode >>= historyOf prefix

-- | A history that goes on with these events.
historyOn :: MemberKel -> [Value] -> Either Problem MemberKel
historyOn kel given = do
    events <- believe (traverse decodeSignedEvent given)
    case replayOn kel events of
        Left NewerKind -> Left (CannotRead newerSaid)
        replayed -> believe (first show replayed)

historyOf :: Text -> [Value] -> Either Problem MemberKel
historyOf prefix given = do
    events <- believe (traverse decodeSignedEvent given)
    kel <- case events of
        [] -> believe (Left "an empty history")
        e : es -> case replayKel e es of
            -- What a newer program wrote is not said to be wrong
            Left NewerKind -> Left (CannotRead newerSaid)
            replayed -> believe (first show replayed)
    if kelPrefix kel == prefix
        then Right kel
        else believe (Left "the history of somebody else")

-- | The history of the identity signed in.
ownHistory :: Session -> IO (Either Problem MemberKel)
ownHistory session@Session{reader} = historyAt session ("/kel/" <> reader) reader

{- | The same after what is known of it already, or whole where the server's does
not go on from that.
-}
ownHistoryAfter :: Session -> MemberKel -> IO (Either Problem MemberKel)
ownHistoryAfter session@Session{server, token, reader} kel = case standing kel of
    Nothing -> ownHistory session
    Just now -> do
        answer <- request server (Just token) ("/kel/" <> reader <> "?after=" <> T.pack (show (standingSn now))) Nothing
        case answer >>= believe . eitherDecode >>= historyOn kel of
            Right after -> pure (Right after)
            Left _ -> ownHistory session

{- | The history of somebody of a group, or of somebody who asks to join it
and whom an admin is letting in.
-}
historyIn :: Session -> Text -> Text -> IO (Either Problem MemberKel)
historyIn session gid who = historyAt session ("/groups/" <> gid <> "/kel/" <> who) who

data Index = Index Text [(Text, Text)] (Maybe Text) (Maybe Text) (Maybe Said) (Map Text [Value]) (Maybe (Text, [KeyTold]))

instance FromJSON Index where
    parseJSON = withObject "group" $ \o ->
        Index
            <$> o .: "head"
            <*> (o .: "kels" >>= traverse (\k -> (,) <$> k .: "prefix" <*> k .: "tip"))
            <*> o .:? "movedTo"
            <*> o .:? "waits"
            <*> (fmap (\(Signed s) -> s) <$> o .:? "said")
            <*> o .: "news"
            -- where the next piece ends, when this is not the last
            <*> (o .:? "cut" >>= traverse (\end -> (end,) <$> (o .: "keys" >>= traverse decodeKeyTold)))

newtype Key = Key ServerKey

instance FromJSON Key where
    parseJSON = withObject "server" $ \o ->
        o .: "key" >>= either (fail . T.unpack) (pure . Key) . serverKey

-- | The key a server says it signs with.
fetchServerKey :: Server -> IO (Either Problem ServerKey)
fetchServerKey at = do
    answer <- request at Nothing "/server" Nothing
    pure $ answer >>= believe . eitherDecode >>= \(Key k) -> Right k

-- | A group as a server gives it to one of its members.
data Fetched = Fetched
    { fetchedKels :: Map Text MemberKel
    {- ^ The histories of everyone who is or was in it, or what came after what
    the reader kept
    -}
    , fetchedHead :: Text
    -- ^ The last action
    , fetchedMoved :: Maybe Address
    {- ^ The address its admins voted, if the server says that it is no longer
    there
    -}
    , fetchedWaits :: Maybe Address
    -- ^ The address it waits for its admins at
    , fetchedSaid :: Maybe Said
    -- ^ What the server signs of it
    , fetchedSeen :: Seen
    -- ^ The group and its money, rebuilt from the histories
    , fetchedMore :: Bool
    {- ^ Whether this is a piece of the history, and more comes after it: then
    it is what the group had come to there, and nothing else is said
    -}
    , fetchedSize :: Int
    -- ^ How long the answer was
    , fetchedStays :: Bool
    -- ^ Whether the server says that the group is here, and waits for nobody
    }

{- | What a server has of a group after what the reader kept, or all of it where
nothing is kept. Nothing where the two make no one history: the server was put
back to an older file and may have gone on otherwise, or lacks something. The
group is then to be read from the server alone.

Of more actions than so many, the first ones ("KelGroups.Pieces"). A server that
does not give a history in pieces gives all of it.
-}
fetchGroup ::
    Session ->
    Reader ->
    Maybe Int ->
    Maybe Kept ->
    Set Text ->
    Integer ->
    Text ->
    IO (Either Problem (Maybe Fetched))
fetchGroup Session{server, token} me most kept checks now gid = do
    answer <-
        asking (["most" .= n | Just n <- [most]] <> ["keys" .= True | isJust most]) >>= \case
            Left (Refused "notDecodable" _) | isJust most -> asking []
            answer -> pure answer
    pure $ do
        text <- answer
        index@(Index _ _ _ _ _ _ cut) <- believe (eitherDecode text)
        fmap (\found -> found{fetchedSize = fromIntegral (LB.length text)}) <$> case (kept, readFrom index) of
            (Nothing, found) -> Just <$> found
            (Just _, Right found) | isJust cut -> Right (Just found)
            (Just _, Right found) | goesOn index found -> Right (Just found)
            (Just _, _) -> Right Nothing
  where
    asking more = request server (Just token) ("/groups/" <> gid <> "/news") (Just (encode (object (("have" .= maybe Map.empty keptHave kept) : more))))
    readFrom (Index _ _ moved waits _ news (Just (end, told))) = do
        kels <- kelsOf news (Map.keys news)
        seen <- first notRead (seeGroupFrom buyingProgram (keptFrom <$> kept) (readerOfPiece gid told me) now kels checks gid end)
        pure (Fetched kels end Nothing Nothing Nothing seen True 0 (isNothing moved && isNothing waits))
    readFrom (Index headDigest ends moved waits said news Nothing) = do
        known <- kelsOf news (map fst ends)
        seen <- first notRead (seeGroupFrom buyingProgram (keptFrom <$> kept) me now known checks gid headDigest)
        let voted = place (latest seen)
        unless (isNothing moved || moved == fmap addressText voted) $
            believe (Left "it says that the group has moved where its admins did not vote")
        there <- traverse (either (believe . Left . T.unpack) Right . placeOf) waits
        pure (Fetched known headDigest (voted <* moved) there said seen False 0 (isNothing moved && isNothing waits))
    -- what is kept of everybody, with what is new of these
    kelsOf news who = do
        before <- maybe (Right Map.empty) (believe . first show . standings . keptPoint) kept
        let since p = Map.findWithDefault [] p news
            read' = [maybe (historyOf p) historyOn (Map.lookup p before) (since p) | p <- who]
        -- a false history is told before one that a newer program
        -- wrote, whatever their order, as kelgroups tells a file
        kels <- maybe (sequence read') Left (find (not . ofNewerProgram) (lefts read'))
        pure (Map.fromList [(kelPrefix k, k) | k <- kels] <> before)
    -- A change of key is no action of the group: every history has to end where
    -- the server says, and not only the group
    goesOn (Index headDigest ends _ _ _ _ _) found =
        lastOf (map fst (actionsOf (fetchedSeen found))) (earlierLast (earlier (fetchedSeen found))) == Just headDigest
            && all (\(p, end) -> fmap standingTip (standing =<< Map.lookup p (fetchedKels found)) == Just end) ends
    lastOf new old = listToMaybe (reverse new) <|> old
    notRead e = case e of
        Reading.NotBelievable _ -> NotBelievable (unreadable e)
        _ -> CannotRead (unreadable e)

-- | Whether a history holds an event, by its digest.
holdsEvent :: Text -> MemberKel -> Bool
holdsEvent digest = any ((== digest) . eventDigest . Keri.event) . kelEvents

{- | Send a new identity or a new key. The server's word is not taken for
it: the identity signs in and its history must hold the event. The keys are
those it could have in use.
-}
announce :: Server -> Text -> [Seed] -> SignedEvent -> IO (Either Problem ())
announce at who keys event = do
    sent <- post at "/kel" event
    after <- signIn at who keys >>= either (pure . Left) ownHistory
    pure $ case (sent, after) of
        (_, Right kel) | holdsEvent (eventDigest (Keri.event event)) kel -> Right ()
        -- There already, and these keys do not sign for it: they were replaced
        (Left (Refused "alreadyHosted" _), Left old@(Refused "notProven" _)) -> Left old
        (Left e, _) -> Left e
        (_, Left e) -> Left e
        _ -> Left (NotBelievable "it does not show the key it accepted")

{- | Send the first event of who asked to be added: the server may have
given their place to another since. What it answers does not matter: the
addition says whether it knows them.
-}
offer :: Server -> SignedEvent -> IO ()
offer at event = () <$ post at "/kel" event

{- | Send a signed action. What the server answers matters only when the
action is not in the histories afterwards: then what it signed of it does.
-}
submit :: Server -> SignedEvent -> IO (Either Problem (Maybe Said))
submit at event = fmap receipt <$> answered at "/actions" event
  where
    receipt body = decode body >>= parseMaybe (withObject "recorded" (.: "said")) >>= \(Signed said) -> Just said

newtype Copy = Copy Text

instance FromJSON Copy where
    parseJSON = withObject "copy" $ \o -> Copy <$> o .: "copy"

-- | What is kept under a short link, locked, if it is there.
fetchLink :: Server -> Text -> IO (Either Problem Text)
fetchLink at under = do
    answer <- request at Nothing ("/links/" <> under) Nothing
    pure $ answer >>= believe . eitherDecode >>= \(Link c) -> Right c

newtype Link = Link Text

instance FromJSON Link where
    parseJSON = withObject "link" $ \o -> Link <$> o .: "content"

-- | The locked identity left in a place, if any.
fetchCopy :: Server -> Text -> IO (Either Problem (Maybe Text))
fetchCopy at place = do
    answer <- request at Nothing ("/copies/" <> place) Nothing
    pure $ case answer of
        Left (Refused "noCopy" _) -> Right Nothing
        _ -> answer >>= believe . eitherDecode >>= \(Copy c) -> Right (Just c)

-- | Whether an identity holds a copy, and when it was last changed (0 if never).
data CopyState = CopyState {hasCopy :: Bool, changedAt :: Integer}

instance FromJSON CopyState where
    parseJSON = withObject "copy" $ \o -> CopyState <$> o .: "copy" <*> o .: "time"

copyState :: Server -> Text -> IO (Either Problem CopyState)
copyState at who = do
    answer <- request at Nothing ("/copies/of/" <> who) Nothing
    pure $ answer >>= believe . eitherDecode

-- | Send a signed change of one's own copy.
changeCopy :: Server -> Value -> IO (Either Problem ())
changeCopy at change = fmap (const ()) <$> request at Nothing "/copies" (Just (encode change))

data List = List Text Integer

instance FromJSON List where
    parseJSON = withObject "list" $ \o -> List <$> o .: "list" <*> o .: "time"

-- | The locked list of groups left in a place, with when it was changed.
fetchList :: Server -> Text -> IO (Either Problem (Maybe (Text, Integer)))
fetchList at place = do
    answer <- request at Nothing ("/lists/" <> place) Nothing
    pure $ case answer of
        Left (Refused "noList" _) -> Right Nothing
        _ -> answer >>= believe . eitherDecode >>= \(List l t) -> Right (Just (l, t))

{- | Send a signed change of the list. With a session, the server knows that
somebody who takes part writes it.
-}
changeList :: Server -> Maybe Session -> Value -> IO (Either Problem ())
changeList at session change =
    fmap (const ()) <$> request at (token <$> session) "/lists" (Just (encode change))

-- | The whole group in one value, as the server gives it to a member.
downloadGroup :: Session -> Text -> IO (Either Problem ByteString)
downloadGroup Session{server, token} gid =
    request server (Just token) ("/groups/" <> gid <> "/copy") Nothing

-- | What a server says of a group it has taken: where it waits, if it does.
newtype Taken = Taken (Maybe Text)

instance FromJSON Taken where
    parseJSON = withObject "taken" $ \o -> Taken <$> o .:? "waits"

{- | Ask a server to go on with a group from its copy. A copy that the
admins did not move there is taken too: the group then waits at the address
returned for its admins to say that it goes on there.
-}
startHere :: Server -> Text -> ByteString -> IO (Either Problem (Maybe Text))
startHere at gid body = do
    answer <- request at Nothing ("/groups?group=" <> gid) (Just body)
    pure $ answer >>= believe . eitherDecode >>= \(Taken waits) -> Right waits

post :: Server -> Text -> SignedEvent -> IO (Either Problem ())
post at path event = fmap (const ()) <$> answered at path event

answered :: Server -> Text -> SignedEvent -> IO (Either Problem ByteString)
answered at path event = request at Nothing path (Just (encodingToLazyByteString (encodeSignedEvent event)))
