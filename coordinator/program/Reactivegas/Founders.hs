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
    owner,
    openDoor,
    isOpen,
    recovering,
    onlyFounders,
    ownerSays,
) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar, withMVar)
import Control.Exception (bracket, bracket_, finally)
import Control.Monad (join, when)
import Crypto.Hash (Digest, SHA256, hashlazy)
import Crypto.Random (getRandomBytes)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Aeson.Types (Pair, parseEither)
import Data.ByteString.Lazy qualified as LB
import Data.Char (isAlphaNum, isAscii)

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.SQLite.Simple
import KelGroups.Copy (Copy (..), How (Recover), decodeCopy)
import KelGroups.Group (Action (..), Payload (Genesis), decodeAction)
import KelGroups.Kel.Codec (decodeSignedEvent)
import KelGroups.Kel.Store (MemberKels, lookupGroup, startFrom)
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (largestCopy, refusal, replay, skew, upTo)
import Reactivegas.Move (whyNot)
import Reactivegas.Locked (stretch)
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
        -- One at most: the key that speaks for the owner, and when it last did
        execute_ c "CREATE TABLE IF NOT EXISTS owner (one INTEGER PRIMARY KEY CHECK (one = 1), key TEXT NOT NULL, last INTEGER NOT NULL, salt BLOB NOT NULL, pin BLOB NOT NULL)"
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

{- | Whether a key speaks for the owner, and whether another can take its
place: with the PIN the server was started with, once. A PIN that was used
opens nothing when the server starts again; another one does.
-}
newtype Door = Door (MVar (Maybe (Text, Int)))

-- | The PIN and how many wrong ones are still answered, or a closed door.
openDoor :: Founders -> Maybe Text -> IO Door
openDoor (Founders c) pin = do
    used <- listToMaybe <$> query_ c "SELECT salt, pin FROM owner"
    let spent = maybe False (\p -> maybe False (\(salt, kept) -> stretch 32 p salt == Just (kept :: ByteString)) used) pin
    Door <$> newMVar (if spent then Nothing else (,wrongPins) <$> pin)

isOpen :: Door -> IO Bool
isOpen (Door door) = isJust <$> readMVar door

-- | How many wrong PINs a server answers before it takes none.
wrongPins :: Int
wrongPins = 20

{- | With the right PIN, from now on this key speaks for the owner, and no
other. What an earlier key signed is not taken again, should it come back.
-}
takeOver :: Founders -> Door -> Text -> Integer -> Text -> IO (Either Response ())
takeOver (Founders c) (Door door) key time given = modifyMVar door $ \case
    Nothing -> pure (Nothing, Left (refusal status403 NoPinTaken "This server takes no PIN now."))
    Just (pin, left)
        -- as digests: how long it takes says nothing of the PIN
        | digest pin == digest given -> do
            salt <- getRandomBytes 16
            let kept = fromMaybe "" (stretch 32 pin salt)
            execute c "INSERT INTO owner (one, key, last, salt, pin) VALUES (1, ?, ?, ?, ?) ON CONFLICT (one) DO UPDATE SET key = excluded.key, last = max(last, excluded.last), salt = excluded.salt, pin = excluded.pin" (key, time, salt :: ByteString, kept)
            pure (Nothing, Right ())
        | otherwise ->
            pure (if left <= (1 :: Int) then Nothing else Just (pin, left - 1), Left (refusal status403 WrongPin "This is not the PIN the server was started with."))

  where
    digest = digestOf . LB.fromStrict . TE.encodeUtf8

{- | @GET /owner@ says whether a key speaks for the owner, and whether a PIN is
taken. @POST /owner@ does what that key signed for this server, now, and
answers with everybody who was allowed. Each thing signed is later than the one
before, so nothing is done twice.
-}
ownerSays :: IO Integer -> [Text] -> Door -> Founders -> Middleware
ownerSays clock names door fs@(Founders c) app req respond = case (requestMethod req, pathInfo req) of
    ("GET", ["owner"]) -> do
        named <- owner fs
        open <- isOpen door
        respond (answered ["named" .= isJust named, "open" .= open])
    ("POST", ["owner"]) -> do
        body <- strictRequestBody req
        case eitherDecode body >>= parseEither said of
            Left e -> respond (refusal status400 NotAChange (T.pack e))
            Right (key, Said{saidTo, saidAt, act}) -> do
                now <- clock
                named <- owner fs
                if
                    | T.toLower saidTo `notElem` names -> respond notTheOwner
                    | abs (saidAt - now) > skew ->
                        respond (refusal status409 WrongTime "The clock here and the clock of the server differ by more than five minutes.")
                    | TakeOver pin <- act ->
                        takeOver fs door key saidAt pin >>= either respond (const (respondWith True))
                    | named /= Just key -> respond notTheOwner
                    | wrong act ->
                        respond (refusal status400 NotAnIdentifier "An identifier has 44 letters and numbers.")
                    | otherwise -> do
                        execute c "UPDATE owner SET last = ? WHERE key = ? AND last < ?" (saidAt, key, saidAt)
                        first <- (> 0) <$> changes c
                        if first
                            then perform act >>= respondWith
                            else respond (refusal status409 OlderChange "This was said already, or something was said after it. Try again.")
    _ -> app req respond
  where
    notTheOwner = refusal status403 NotTheOwner "This is not signed with the key that speaks for the owner of this server."
    respondWith done = do
        everybody <- founders fs
        respond (answered ["changed" .= (done :: Bool), "founders" .= map shown everybody])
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

{- | During the action, the server starts this copy of a group wherever its
history ends. Only who runs the server can write this here.
-}
recovering :: Founders -> LB.ByteString -> IO a -> IO a
recovering (Founders c) body =
    bracket_
        (execute c "INSERT OR IGNORE INTO recoveries (copy) VALUES (?)" (Only (digestOf body)))
        (execute c "DELETE FROM recoveries WHERE copy = ?" (Only (digestOf body)))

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
body is read only from a group that was named and allowed.
-}
onlyFounders :: Maybe Text -> Founders -> MemberKels s -> IO Middleware
onlyFounders contact fs@(Founders c) kels = do
    -- What was interrupted when the program stopped
    founders fs >>= mapM_ (settle . identity)
    execute_ c "DELETE FROM recoveries"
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
            may <- maybe (pure False) mayStart named
            if may || isNothing contact
                then upTo largestCopy (takeIn lock named app) req respond
                else respond notTakenIn
        _ -> app req respond
  where
    takeIn lock named app req respond = do
        body <- strictRequestBody req
        again <- replay [body] req
        withMVar lock $ \() -> do
            [Only asked] <- query c "SELECT count(*) FROM recoveries WHERE copy = ?" (Only (digestOf body))
            case eitherDecode body >>= decodeCopy of
                Right copy
                    | asked > (0 :: Int) ->
                        startFrom kels Nothing Recover copy >>= \case
                            Right _ -> respond (answer ["group" .= copyGroup copy])
                            Left why -> respond (refusal status422 NotStarted (whyNot why))
                    | isJust contact -> do
                        -- Written down first, as for a creation
                        can <- if Just (copyGroup copy) == named then mayCreate (copyGroup copy) (copyGroup copy) else pure False
                        if can
                            then app again respond `finally` settle (copyGroup copy)
                            else respond notTakenIn
                _ -> app again respond
    mayStart g = do
        [Only recoveries] <- query_ c "SELECT count(*) FROM recoveries"
        here <- lookupGroup kels g
        allowed <- maybe (pure False) unused =<< find fs g
        pure (recoveries > (0 :: Int) || isJust here || allowed)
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
