{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Copies
Description : Locked identities kept for their owners
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Members who want it leave here a copy of their identity, locked on their side
with a password, and open it from another browser. The server cannot open it.

> GET /copies/<place>
> GET /copies/of/<identity>     whether there is one, and when it changed
> POST /copies          a signed change, see "Reactivegas.Locked"

The place comes from the name and the password: who does not know them does
not find the copy, and can try only so often ("Reactivegas.Tries"). A member with a history here has one copy at most, and only
their present key replaces or deletes it. A change says which one it was made
from, and is refused if there was another since. The copies are in a file
beside the signed histories: losing them loses no group.

Anybody can create an identity, so the copies of those who never signed
anything in a group here are limited to 'strangers'.
-}
module Reactivegas.Copies (
    withCopies,
) where

import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (bracket)
import Control.Monad (unless)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Aeson.Types (Pair, parseEither)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.SQLite.Simple
import KelGroups.Access (Access, Reader (..), sessionReader)
import KelGroups.Kel.Store (MemberKels)
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (identityNow, neverActed, refusal, skew)
import Reactivegas.Links (links)
import Reactivegas.Locked (Change (..), ListChange (..), signedChange, signedListChange)
import Reactivegas.Sentences (Own (..))
import Reactivegas.Tries (Tries, addressOf, noTries, spent, wrong)

{- | Keep copies and lists of groups beside these histories, by this clock, in
milliseconds. Who writes a list is told by the session, if there is one.
-}
withCopies :: FilePath -> IO Integer -> Access -> MemberKels s -> (Middleware -> IO a) -> IO a
withCopies histories clock access kels use =
    bracket (open (histories <> ".copies")) close $ \c -> do
        execute_ c "PRAGMA busy_timeout = 30000"
        execute_ c "CREATE TABLE IF NOT EXISTS copies (identity TEXT PRIMARY KEY, time INTEGER NOT NULL, place TEXT UNIQUE, copy TEXT, stranger INTEGER NOT NULL)"
        execute_ c "CREATE TABLE IF NOT EXISTS lists (place TEXT PRIMARY KEY, time INTEGER NOT NULL, list TEXT NOT NULL, stranger INTEGER NOT NULL, writer TEXT)"
        execute_ c "CREATE TABLE IF NOT EXISTS links (place TEXT PRIMARY KEY, time INTEGER NOT NULL, content TEXT NOT NULL)"
        lock <- newMVar ()
        tries <- noTries
        left <- noTries
        let alone :: forall x. IO x -> IO x
            alone = withMVar lock . const
        use (copies c alone clock tries kels . lists c alone clock access kels . links c alone clock left)

copies :: Connection -> (forall a. IO a -> IO a) -> IO Integer -> Tries -> MemberKels s -> Middleware
copies c alone clock tries kels app req respond = case (requestMethod req, pathInfo req) of
    ("GET", ["copies", place]) -> do
        now <- clock
        -- one at a time, so that many at once are counted each
        found <- alone . limited now $ do
            query c "SELECT copy FROM copies WHERE place = ?" (Only place) >>= \case
                Only copy : _ -> pure (answer ["copy" .= (copy :: Text)])
                [] -> refusal status404 NoCopy "There is no copy for this name and password." <$ wrong tries now from
        respond found
    ("GET", ["copies", "of", who]) -> do
        found <- alone $ query c "SELECT time, copy IS NOT NULL FROM copies WHERE identity = ?" (Only who)
        respond . answer $ case found of
            (time, there) : _ -> ["copy" .= (there :: Bool), "time" .= (time :: Integer)]
            [] -> ["copy" .= False, "time" .= (0 :: Integer)]
    ("POST", ["copies"]) -> do
        body <- strictRequestBody req
        case eitherDecode body >>= parseEither signedChange of
            Left e -> respond (refusal status400 NotAChange (T.pack e))
            Right (change, signedBy) -> do
                kel <- identityNow kels (changeIdentity change)
                now <- clock
                if not (maybe False signedBy kel)
                    then respond (refusal status403 NotYours "This is not signed with the present key of that identity.")
                    else
                        if abs (changeTime change - now) > skew
                            then respond wrongTime
                            else keep now (maybe True neverActed kel) change >>= respond
    _ -> app req respond
  where
    answer = answered
    from = addressOf req
    limited now act =
        spent tries now from >>= \case
            True -> pure (refusal status429 TooManyTries "Too many wrong names or passwords came from here in an hour.")
            False -> act

    {- What was deleted leaves its time, so that an older change sent again
    does not bring it back. Who moves a copy from one name and password to
    another is told whether they are taken: that is a try too. -}
    keep now stranger change@Change{changeIdentity, changePlace, changeCopy} = alone . withImmediateTransaction c $ do
        places <- query c "SELECT place FROM copies WHERE identity = ?" (Only changeIdentity)
        if isJust changeCopy && not (null places) && places /= [Only (Just changePlace)]
            then limited now (wrong tries now from *> put stranger change)
            else put stranger change

    put stranger Change{changeIdentity, changeTime, changeAfter, changePlace, changeCopy} = do
        taken <- query c "SELECT identity FROM copies WHERE place = ? AND identity <> ?" (changePlace, changeIdentity)
        before <- maybe 0 fromOnly . listToMaybe <$> query c "SELECT time FROM copies WHERE identity = ?" (Only changeIdentity)
        others <- if stranger && isJust changeCopy then othersThan changeIdentity else pure 0
        case taken :: [Only Text] of
            _ : _ -> pure (refusal status409 NameTaken "Choose another name or another password.")
            []
                | before /= changeAfter || changeTime <= before ->
                    pure (refusal status409 OlderChange "The copy was changed from another device meanwhile. Try again.")
            []
                | others >= strangers ->
                    pure (refusal status409 TooManyCopies "This server keeps no more copies for people who have not signed anything in a group yet. Sign something in yours first, or keep your identity in a file.")
            [] -> do
                execute
                    c
                    "INSERT OR REPLACE INTO copies (identity, time, place, copy, stranger) VALUES (?, ?, ?, ?, ?)"
                    (changeIdentity, changeTime, changePlace <$ changeCopy, changeCopy, stranger)
                pure (answer ["kept" .= isJust changeCopy])

    {- How many other strangers hold a copy. Who has signed something since
    they left theirs is counted no more; that is looked for only when the
    room seems full. -}
    othersThan who = do
        counted <- count who
        if counted < strangers
            then pure counted
            else do
                kept <- query c "SELECT identity FROM copies WHERE stranger AND copy IS NOT NULL" ()
                for_ kept $ \(Only i) -> do
                    kel <- identityNow kels i
                    unless (maybe True neverActed kel) $
                        execute c "UPDATE copies SET stranger = 0 WHERE identity = ?" (Only (i :: Text))
                count who
    count who = maybe 0 fromOnly . listToMaybe <$> query c "SELECT count(*) FROM copies WHERE stranger AND copy IS NOT NULL AND identity <> ?" (Only (who :: Text))

-- | How many copies a server keeps for people who take part in no group.
strangers :: Int
strangers = 1000

answered :: [Pair] -> Response
answered = responseLBS status200 [(hContentType, "application/json")] . encode . object

wrongTime :: Response
wrongTime = refusal status409 WrongTime "The clock here and the clock of the server differ by more than five minutes."

{- | A person's list of groups, under a place made from their secret and
changed only by the key of that place, so that nobody can tell from it
that two identities are one person's. Who signed in when a list was first
written is kept with it: one identity starts only so many.
-}
lists :: Connection -> (forall a. IO a -> IO a) -> IO Integer -> Access -> MemberKels s -> Middleware
lists c alone clock access kels app req respond = case (requestMethod req, pathInfo req) of
    ("GET", ["lists", place]) -> do
        found <- alone $ query c "SELECT list, time FROM lists WHERE place = ?" (Only place)
        respond $ case found of
            (list, time) : _ -> answered ["list" .= (list :: Text), "time" .= (time :: Integer)]
            [] -> refusal status404 NoList "There is no list here."
    ("POST", ["lists"]) -> do
        body <- strictRequestBody req
        case eitherDecode body >>= parseEither signedListChange of
            Left e -> respond (refusal status400 NotAChange (T.pack e))
            Right change -> do
                now <- clock
                if abs (listTime change - now) > skew
                    then respond wrongTime
                    else do
                        writer <- signedInAs
                        kel <- maybe (pure Nothing) (identityNow kels) writer
                        keep writer (maybe True neverActed kel) change >>= respond
    _ -> app req respond
  where
    signedInAs = case lookup hAuthorization (requestHeaders req) >>= BS.stripPrefix "Bearer " of
        Nothing -> pure Nothing
        Just token ->
            fmap (\Reader{readerPrefix} -> readerPrefix)
                <$> sessionReader access (TE.decodeUtf8Lenient token)
    keep writer stranger ListChange{listAt, listTime, listAfter, listContent} = alone . withImmediateTransaction c $ do
        before <- listToMaybe <$> query c "SELECT time FROM lists WHERE place = ?" (Only listAt)
        others <- maybe 0 fromOnly . listToMaybe <$> query_ c "SELECT count(*) FROM lists WHERE stranger"
        own <- maybe (pure 0) ofWriter writer
        let time = maybe 0 fromOnly before
        if
            | time /= listAfter || listTime <= time ->
                pure (refusal status409 OlderChange "The list was changed from another device meanwhile. Try again.")
            | stranger && isNothing before && others >= (strangers :: Int) ->
                pure (refusal status409 TooManyLists "This server keeps no more lists for people who have not signed anything in a group yet.")
            | isNothing before && own >= ownLists ->
                pure (refusal status409 TooManyOwnLists "This server keeps no more lists written by this identity.")
            | otherwise -> do
                execute
                    c
                    "INSERT INTO lists (place, time, list, stranger, writer) VALUES (?, ?, ?, ?, ?) ON CONFLICT (place) DO UPDATE SET time = excluded.time, list = excluded.list, stranger = excluded.stranger"
                    (listAt, listTime, listContent, stranger, writer)
                pure (answered ["kept" .= True])
    ofWriter who = maybe 0 fromOnly . listToMaybe <$> query c "SELECT count(*) FROM lists WHERE writer = ?" (Only (who :: Text))

-- | How many lists one identity can start on a server.
ownLists :: Int
ownLists = 50
