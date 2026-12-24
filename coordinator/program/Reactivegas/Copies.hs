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
not find the copy. A member with a history here has one copy at most, and only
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
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Aeson.Types (parseEither)
import Data.Either (rights)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Database.SQLite.Simple
import KelGroups.Group (decodeAction)
import KelGroups.Kel (MemberKel, kelEvents)
import KelGroups.Kel.Store (MemberKels, lookupMemberKel)
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (refusal)
import Reactivegas.Locked (Change (..), signedChange)
import Reactivegas.Sentences (Own (..))

-- | Keep copies beside these histories, by this clock, in milliseconds.
withCopies :: FilePath -> IO Integer -> MemberKels s -> (Middleware -> IO a) -> IO a
withCopies histories clock kels use =
    bracket (open (histories <> ".copies")) close $ \c -> do
        execute_ c "PRAGMA busy_timeout = 5000"
        execute_ c "CREATE TABLE IF NOT EXISTS copies (identity TEXT PRIMARY KEY, time INTEGER NOT NULL, place TEXT UNIQUE, copy TEXT, stranger INTEGER NOT NULL)"
        lock <- newMVar ()
        use (copies c (withMVar lock . const) clock kels)

copies :: Connection -> (forall a. IO a -> IO a) -> IO Integer -> MemberKels s -> Middleware
copies c alone clock kels app req respond = case (requestMethod req, pathInfo req) of
    ("GET", ["copies", place]) -> do
        found <- alone $ query c "SELECT copy FROM copies WHERE place = ?" (Only place)
        respond $ case found of
            Only copy : _ -> answer ["copy" .= (copy :: Text)]
            [] -> refusal status404 NoCopy "There is no copy for this name and password."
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
                kel <- lookupMemberKel kels (changeIdentity change)
                now <- clock
                if not (maybe False signedBy kel)
                    then respond (refusal status403 NotYours "This is not signed with the present key of that identity.")
                    else
                        if abs (changeTime change - now) > skew
                            then respond (refusal status409 WrongTime "The clock here and the clock of the server differ by more than five minutes.")
                            else keep (maybe True neverActed kel) change >>= respond
    _ -> app req respond
  where
    answer = responseLBS status200 [(hContentType, "application/json")] . encode . object
    skew = 300000

    {- What was deleted leaves its time, so that an older change sent again
    does not bring it back. -}
    keep stranger Change{changeIdentity, changeTime, changeAfter, changePlace, changeCopy} = alone . withImmediateTransaction c $ do
        taken <- query c "SELECT identity FROM copies WHERE place = ? AND identity <> ?" (changePlace, changeIdentity)
        before <- maybe 0 fromOnly . listToMaybe <$> query c "SELECT time FROM copies WHERE identity = ?" (Only changeIdentity)
        others <- maybe 0 fromOnly . listToMaybe <$> query c "SELECT count(*) FROM copies WHERE stranger AND copy IS NOT NULL AND identity <> ?" (Only changeIdentity)
        case taken :: [Only Text] of
            _ : _ -> pure (refusal status409 NameTaken "Choose another name or another password.")
            []
                | before /= changeAfter || changeTime <= before ->
                    pure (refusal status409 OlderChange "The copy was changed from another device meanwhile. Try again.")
            []
                | stranger && isJust changeCopy && others >= strangers ->
                    pure (refusal status409 TooManyCopies "This server keeps no more copies for people who have not signed anything in a group yet. Sign something in yours first, or keep your identity in a file.")
            [] -> do
                execute
                    c
                    "INSERT OR REPLACE INTO copies (identity, time, place, copy, stranger) VALUES (?, ?, ?, ?, ?)"
                    (changeIdentity, changeTime, changePlace <$ changeCopy, changeCopy, stranger)
                pure (answer ["kept" .= isJust changeCopy])

-- | How many copies a server keeps for people who take part in no group.
strangers :: Int
strangers = 1000

-- | Whether a member signed nothing in a group.
neverActed :: MemberKel -> Bool
neverActed = null . rights . map decodeAction . kelEvents
