{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}

{- |
Module      : Reactivegas.Founders
Description : Who can create a group on a server
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

On a public server a new group is asked for by email. The people present
themselves to whoever runs the server, who then allows the identifier of the
first admin, on the server itself. That person, and nobody else, can create
one group. A group that wants to move here from another server is allowed in the
same way, by its own identifier.

The allowed identifiers are in a file beside the signed histories: they are
nobody's signed action, and losing them loses no group.
-}
module Reactivegas.Founders (
    Founders,
    Founder (..),
    withFounders,
    founders,
    allow,
    disallow,
    anIdentifier,
    openDoor,
    isOpen,
    Recovery (..),
    recovering,
    putAway,
    letGo,
    onlyFounders,
    ownerSays,
) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar, withMVar)
import Control.Exception (bracket, bracket_, finally)
import Control.Monad (join, when)
import Crypto.Hash (Digest, SHA256, hashlazy)
import Crypto.Random (getRandomBytes)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Types (Pair, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LB
import Data.Char (isAlphaNum, isAscii)
import Data.Functor ((<&>))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.SQLite.Simple
import KelGroups.Address (Address, address, addressText)
import KelGroups.Copy (Copy (..), How (Recover), StartRefusal (Diverges, LacksRecorded, StillServed), decodeCopy, encodeCopy)
import KelGroups.Group (Action (..), Hosted (..), Payload (Genesis), decodeAction, movedAway)
import KelGroups.Kel.Codec (decodeSignedEvent)
import KelGroups.Kel.Store (MemberKels, StoreRefusal (CopyRefused), hostedNow, lookupGroup, startFrom, startOver)
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (fitsACopy, largestCopy, passOver, refusal, refused, replay, skew, upTo)
import Reactivegas.Locked (stretch)
import Reactivegas.Move (whyNot)
import Reactivegas.Owner (Act (..), Said (..), said)
import Reactivegas.Sentences (Own (..))

newtype Founders = Founders Connection

-- | Somebody allowed to create a group, and the group once they did.
data Founder = Founder {identity :: Text, created :: Maybe Text}
    deriving stock (Eq, Show)

-- | The founders of the server that keeps its histories in this file.
withFounders :: FilePath -> (Founders -> IO a) -> IO a
withFounders histories use =
    bracket (open (histories <> ".founders")) close $ \c -> do
        -- The server and the commands use the file at once
        execute_ c "PRAGMA busy_timeout = 30000"
        execute_ c "CREATE TABLE IF NOT EXISTS founders (identity TEXT PRIMARY KEY, created TEXT)"
        execute_ c "CREATE TABLE IF NOT EXISTS recoveries (copy TEXT PRIMARY KEY)"
        -- What a server starts over from and where, and what it had before
        execute_ c "CREATE TABLE IF NOT EXISTS fresh_starts (copy TEXT PRIMARY KEY, address TEXT NOT NULL)"
        execute_ c "CREATE TABLE IF NOT EXISTS put_away (id INTEGER PRIMARY KEY, held TEXT NOT NULL, copy BLOB NOT NULL)"
        -- One at most: the key that speaks for the owner
        execute_ c "CREATE TABLE IF NOT EXISTS owner (one INTEGER PRIMARY KEY CHECK (one = 1), key TEXT NOT NULL)"
        -- The PINs that were used, and what the owner said in the last minutes
        execute_ c "CREATE TABLE IF NOT EXISTS pins (salt BLOB NOT NULL, pin BLOB NOT NULL)"
        execute_ c "CREATE TABLE IF NOT EXISTS said (what TEXT PRIMARY KEY, time INTEGER NOT NULL)"
        use (Founders c)

founders :: Founders -> IO [Founder]
founders (Founders c) =
    map (uncurry Founder) <$> query_ c "SELECT identity, created FROM founders ORDER BY rowid"

-- | Allow one group more. Whether anything changed.
allow :: Founders -> Text -> IO Bool
allow (Founders c) i = do
    execute c "INSERT OR IGNORE INTO founders (identity) VALUES (?)" (Only i)
    (> 0) <$> changes c

-- | Take back a permission that was not used. Whether anything changed.
disallow :: Founders -> Text -> IO Bool
disallow (Founders c) i = do
    execute c "DELETE FROM founders WHERE identity = ? AND created IS NULL" (Only i)
    (> 0) <$> changes c

-- | The key that speaks for the owner of the server, if one was named.
owner :: Founders -> IO (Maybe Text)
owner (Founders c) = fmap fromOnly . listToMaybe <$> query_ c "SELECT key FROM owner"

{- | Whether another key can take the owner's place: with the PIN the server was
started with, once. A PIN that was used opens nothing when the server starts
again; another one does.
-}
newtype Door = Door (MVar Latch)

data Latch
    = -- | No PIN was given, or it was used
      Shut
    | -- | Too many wrong ones were tried
      Worn
    | -- | The PIN, and how many wrong ones are still answered
      Open Text Int

openDoor :: Founders -> Maybe Text -> IO Door
openDoor fs pin = do
    spent <- maybe (pure True) (wasUsed fs) pin
    Door <$> newMVar (if spent then Shut else maybe Shut (`Open` wrongPins) pin)

isOpen :: Door -> IO Bool
isOpen (Door door) =
    readMVar door <&> \case
        Open _ _ -> True
        _ -> False

wasUsed :: Founders -> Text -> IO Bool
wasUsed (Founders c) pin =
    any (\(salt, kept) -> stretch 32 pin salt == Just (kept :: ByteString)) <$> query_ c "SELECT salt, pin FROM pins"

-- | How many wrong PINs a server answers before it takes none.
wrongPins :: Int
wrongPins = 20

{- | With the right PIN, from now on this key speaks for the owner, and no
other. Whoever took over and did not hear the answer can say it again.
-}
takeOver :: Founders -> Latch -> Text -> Text -> IO (Latch, Either Response ())
takeOver fs@(Founders c) latch key given = case latch of
    Open pin left
        -- as digests: how long it takes says nothing of the PIN
        | digest pin == digest given -> do
            salt <- getRandomBytes 16
            withTransaction c $ do
                execute c "INSERT INTO pins (salt, pin) VALUES (?, ?)" (salt :: ByteString, fromMaybe "" (stretch 32 pin salt))
                execute c "INSERT INTO owner (one, key) VALUES (1, ?) ON CONFLICT (one) DO UPDATE SET key = excluded.key" (Only key)
            pure (Shut, Right ())
        | otherwise ->
            pure (if left <= 1 then Worn else Open pin (left - 1), Left (refusal status403 WrongPin "This is not the PIN the server was started with."))
    _ -> do
        named <- owner fs
        again <- if named == Just key then wasUsed fs given else pure False
        pure (latch, if again then Right () else Left (refusal status403 NoPinTaken "This server takes no PIN now."))
  where
    digest = digestOf . LB.fromStrict . TE.encodeUtf8

{- | @GET /owner@ says which key speaks for the owner, whether a PIN is taken or
too many wrong ones were tried, and whether groups are given on request here.
@POST /owner@ does what the owner's key signed for this server, now, and answers
with everybody who was allowed. Nothing signed is done twice.
-}
ownerSays :: IO Integer -> [Text] -> Maybe Text -> Door -> Founders -> Middleware
ownerSays clock names contact (Door door) fs@(Founders c) app req respond = case (requestMethod req, pathInfo req) of
    ("GET", ["owner"]) -> do
        key <- owner fs
        latch <- readMVar door
        let (open, worn) = case latch of
                Open _ _ -> (True, False)
                Worn -> (False, True)
                Shut -> (False, False)
        respond (answered ["key" .= key, "open" .= open, "worn" .= worn, "onRequest" .= isJust contact])
    ("POST", ["owner"]) -> do
        body <- strictRequestBody req
        case eitherDecode body >>= parseEither said of
            Left e -> respond (refusal status400 NotAChange (T.pack e))
            -- One at a time
            Right (key, s) -> modifyMVar door (\latch -> does latch key s) >>= respond
    _ -> app req respond
  where
    does latch key s@Said{saidTo, saidAt, act} = do
        now <- clock
        named <- owner fs
        if
            | saidTo `notElem` names -> pure (latch, notTheOwner)
            | abs (saidAt - now) > skew ->
                pure (latch, refusal status409 WrongTime "The clock here and the clock of the server differ by more than five minutes.")
            | TakeOver pin <- act -> do
                (next, took) <- takeOver fs latch key pin
                (next,) <$> either pure (const (allNow True)) took
            | named /= Just key -> pure (latch, notTheOwner)
            | wrong act ->
                pure (latch, refusal status400 NotAnIdentifier "An identifier has 44 letters and numbers.")
            | otherwise -> do
                -- what is older than this is refused by its time
                execute c "DELETE FROM said WHERE time < ?" (Only (now - 2 * skew))
                execute c "INSERT OR IGNORE INTO said (what, time) VALUES (?, ?)" (digestOf (encode (key, show s)), saidAt)
                first <- (> 0) <$> changes c
                (latch,)
                    <$> if first
                        then perform act >>= allNow
                        else pure (refusal status409 OlderChange "This was said already.")
    notTheOwner = refusal status403 NotTheOwner "This is not signed with the key that speaks for the owner of this server."
    allNow done = do
        everybody <- founders fs
        pure (answered ["changed" .= (done :: Bool), "founders" .= map shown everybody])
    perform = \case
        Allow i -> allow fs i
        Disallow i -> disallow fs i
        TakeOver _ -> pure False
        List -> pure False
    wrong = \case
        Allow i -> not (anIdentifier i)
        _ -> False
    shown Founder{identity, created} = object ["identifier" .= identity, "group" .= created]

-- | Whether this can be the identifier of a person or of a group.
anIdentifier :: Text -> Bool
anIdentifier i = T.length i == 44 && T.all (\x -> isAscii x && isAlphaNum x || x `elem` ("-_" :: String)) i

answered :: [Pair] -> Response
answered = responseLBS status200 [(hContentType, "application/json")] . encode . object

-- | What whoever runs the server asks of it with a copy.
data Recovery
    = {- | To start it wherever its history ends, or to have again what the
      server lost of a group that it serves
      -}
      GiveBack
    | {- | To put away what it has of the group, and to wait at this address for
      the admins to say that the group goes on from the copy
      -}
      StartOver Address

{- | During the action, the server does this with this copy of a group. Only who
runs the server can write this here.
-}
recovering :: Founders -> Recovery -> LB.ByteString -> IO a -> IO a
recovering (Founders c) how body = case how of
    GiveBack ->
        bracket_
            (execute c "INSERT OR IGNORE INTO recoveries (copy) VALUES (?)" (Only (digestOf body)))
            (execute c "DELETE FROM recoveries WHERE copy = ?" (Only (digestOf body)))
    StartOver there ->
        bracket_
            (execute c "INSERT OR REPLACE INTO fresh_starts (copy, address) VALUES (?, ?)" (digestOf body, addressText there))
            (execute c "DELETE FROM fresh_starts WHERE copy = ?" (Only (digestOf body)))

{- | What the server had of a group before it started over, oldest first, until
it is let go.
-}
putAway :: Founders -> Text -> IO [(Int, LB.ByteString)]
putAway (Founders c) g = query c "SELECT id, copy FROM put_away WHERE held = ? ORDER BY id" (Only g)

letGo :: Founders -> Int -> IO ()
letGo (Founders c) = execute c "DELETE FROM put_away WHERE id = ?" . Only

digestOf :: LB.ByteString -> Text
digestOf body = T.pack (show (hashlazy body :: Digest SHA256))

find :: Founders -> Text -> IO (Maybe Founder)
find (Founders c) i = do
    rows <- query c "SELECT identity, created FROM founders WHERE identity = ?" (Only i)
    pure $ case rows of
        [] -> Nothing
        (who, g) : _ -> Just (Founder who g)

{- | Let nobody create a group who was not allowed. @GET /new-groups@ says how
groups are made here: by anyone, or by asking at this email address.
@GET /new-groups/<identifier>@ says whether that person can create one.

@POST /groups?group=<identifier>@ takes in a group from its copy. What the
admins voted is judged by kelgroups; here, only whether it is let in. A large
body is read only from a group that was named and allowed, and none is kept for
a group that is served here, unless whoever runs the server is giving it one:
who knows its identifier could fill the memory.
-}
onlyFounders :: Maybe Text -> Founders -> MemberKels s -> IO Middleware
onlyFounders contact fs@(Founders c) kels = do
    -- What was interrupted when the program stopped
    founders fs >>= mapM_ (settle . identity)
    execute_ c "DELETE FROM recoveries"
    execute_ c "DELETE FROM fresh_starts"
    lock <- newMVar ()
    pure $ \app req respond -> case (requestMethod req, pathInfo req) of
        ("GET", ["new-groups"]) -> respond (answer ["contact" .= contact])
        ("GET", ["new-groups", i]) -> do
            can <- maybe (pure True) (const (maybe (pure False) unused =<< find fs i)) contact
            respond (answer ["allowed" .= can])
        ("POST", ["actions"]) | Just _ <- contact -> do
            body <- strictRequestBody req
            again <- replay [body] req
            case eitherDecode body >>= decodeSignedEvent of
                Right e
                    | Right Action{signer, gid, payload = Genesis{}} <- decodeAction e ->
                        -- One at a time: a permission is for one group
                        withMVar lock $ \() -> do
                            can <- mayCreate signer gid
                            if can
                                then app again respond `finally` settle signer
                                else respond notAllowed
                _ -> app again respond
        ("POST", ["groups"]) -> do
            let named = join (lookup "group" (queryToQueryText (queryString req)))
            given <- recoveries
            here <- if given then pure False else maybe (pure False) served named
            may <- maybe (pure False) mayStart named
            if
                | here -> passOver largestCopy req >> respond (refused status409 "stillServed" (whyNot (CopyRefused StillServed)))
                | may || isNothing contact -> upTo largestCopy (takeIn lock named app) req respond
                | otherwise -> respond notTakenIn
        _ -> app req respond
  where
    takeIn lock named app req respond = do
        body <- strictRequestBody req
        again <- replay [body] req
        if not (fitsACopy body)
            then respond (refusal status413 TooLarge "This has more parts than a copy of a group can have.")
            else withMVar lock $ \() -> do
                [Only asked] <- query c "SELECT count(*) FROM recoveries WHERE copy = ?" (Only (digestOf body))
                over <- query c "SELECT address FROM fresh_starts WHERE copy = ?" (Only (digestOf body))
                case eitherDecode body >>= decodeCopy of
                    Right copy
                        | [Only there] <- over
                        , Right here <- address there ->
                            startOver kels here (keepAway (copyGroup copy)) copy >>= \case
                                Right _ -> respond (answer ["group" .= copyGroup copy])
                                Left why -> respond (refusal status422 NotStarted (whyNot why))
                        | asked > (0 :: Int) ->
                            startFrom kels Nothing Recover copy >>= \case
                                Right _ -> respond (answer ["group" .= copyGroup copy])
                                Left why -> do
                                    serves <- served (copyGroup copy)
                                    respond (refusal status422 NotStarted (whyNot why <> (if serves && chosen why then toStartOver else "")))
                        | isJust contact -> do
                            -- Written down first, as for a creation
                            can <- if Just (copyGroup copy) == named then mayCreate (copyGroup copy) (copyGroup copy) else pure False
                            if can
                                then app again respond `finally` settle (copyGroup copy)
                                else respond notTakenIn
                    _ -> app again respond
    keepAway g old = execute c "INSERT INTO put_away (held, copy) VALUES (?, ?)" (g, encodingToLazyByteString (encodeCopy old))
    -- Of two histories only the admins choose one
    chosen = \case
        CopyRefused LacksRecorded -> True
        CopyRefused (Diverges _) -> True
        _ -> False
    toStartOver = " Nothing was changed. If the admins choose to go on from this copy, start the group over from it: add --over FILE, and what the server has now is written to that file."
    recoveries = do
        [Only n] <- query_ c "SELECT (SELECT count(*) FROM recoveries) + (SELECT count(*) FROM fresh_starts)"
        pure (n > (0 :: Int))
    -- Neither waiting for its admins nor gone: kelgroups refuses its copy
    served g = do
        now <- hostedNow kels
        pure (Map.member g (hostedChains now) && Map.notMember g (hostedWaits now) && isNothing (movedAway now g))
    mayStart g = do
        given <- recoveries
        here <- lookupGroup kels g
        allowed <- maybe (pure False) unused =<< find fs g
        pure (given || isJust here || allowed)
    notTakenIn =
        refusal
            status403
            NotAllowed
            ("On this server a group moves in after asking by email" <> at <> ". Send its identifier, and try again when you are told that it can.")
    answer = answered
    notAllowed =
        refusal
            status403
            NotAllowed
            ("On this server a new group is asked for by email" <> at <> ". Create it when you are told that you can.")
    -- The page says it in the language of the reader, and has the address itself
    at = foldMap (", at " <>) contact
    unused Founder{created} = maybe (pure True) (fmap null . lookupGroup kels) created
    -- A creation that the rules refused, or that was interrupted, used nothing
    settle who = do
        nothing <- maybe (pure False) unused =<< find fs who
        when nothing $ execute c "UPDATE founders SET created = NULL WHERE identity = ?" (Only who)
    {- The group is written down before it is created, so that a program that
    stops in between never lets a second one through. The same creation sent
    again passes: it is answered as the first time. -}
    mayCreate signer gid =
        lookupGroup kels gid >>= \case
            Just _ -> pure True
            Nothing ->
                find fs signer >>= maybe (pure False) unused >>= \case
                    False -> pure False
                    True -> do
                        execute c "UPDATE founders SET created = ? WHERE identity = ?" (gid, signer)
                        pure True
