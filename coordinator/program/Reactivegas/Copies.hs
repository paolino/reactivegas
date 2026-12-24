{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Copies
Description : Locked identities kept for their owners
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Members who want it leave here a copy of their identity, locked on their side
with a password, and open it from another browser. The server cannot open it.

> GET /copies/<place>
> GET /copies/of/<identity>     whether there is one
> POST /copies          a signed change, see "Reactivegas.Locked"

The place comes from the name and the password: who does not know them does
not find the copy. A member with a history here has one copy at most, and only
their present key replaces or deletes it. The copies are in a file beside the
signed histories: losing them loses no group.
-}
module Reactivegas.Copies (
    withCopies,
) where

import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (bracket)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Aeson.Types (parseEither)
import Data.Text (Text)
import Data.Text qualified as T
import Database.SQLite.Simple
import KelGroups.Kel.Store (MemberKels, lookupMemberKel)
import Network.HTTP.Types
import Network.Wai
import Reactivegas.Limits (refusal)
import Reactivegas.Locked (Change (..), signedChange)

-- | Keep copies beside these histories, by this clock, in milliseconds.
withCopies :: FilePath -> IO Integer -> MemberKels s -> (Middleware -> IO a) -> IO a
withCopies histories clock kels use =
    bracket (open (histories <> ".copies")) close $ \c -> do
        execute_ c "PRAGMA busy_timeout = 5000"
        execute_ c "CREATE TABLE IF NOT EXISTS copies (identity TEXT PRIMARY KEY, time INTEGER NOT NULL, place TEXT UNIQUE, copy TEXT)"
        lock <- newMVar ()
        use (copies c (withMVar lock . const) clock kels)

copies :: Connection -> (forall a. IO a -> IO a) -> IO Integer -> MemberKels s -> Middleware
copies c alone clock kels app req respond = case (requestMethod req, pathInfo req) of
    ("GET", ["copies", place]) -> do
        found <- alone $ query c "SELECT copy FROM copies WHERE place = ?" (Only place)
        respond $ case found of
            Only copy : _ -> answer ["copy" .= (copy :: Text)]
            [] -> refusal status404 "noCopy" "There is no copy for this name and password."
    ("GET", ["copies", "of", who]) -> do
        found <- alone $ query c "SELECT 1 FROM copies WHERE identity = ? AND copy IS NOT NULL" (Only who)
        respond (answer ["copy" .= not (null (found :: [Only Int]))])
    ("POST", ["copies"]) -> do
        body <- strictRequestBody req
        case eitherDecode body >>= parseEither signedChange of
            Left e -> respond (refusal status400 "notAChange" (T.pack e))
            Right (change, signedBy) -> do
                kel <- lookupMemberKel kels (changeIdentity change)
                now <- clock
                if not (maybe False signedBy kel)
                    then respond (refusal status403 "notYours" "This is not signed with the present key of that identity.")
                    else
                        if abs (changeTime change - now) > skew
                            then respond (refusal status409 "wrongTime" "The clock here and the clock of the server differ by more than five minutes.")
                            else keep change >>= respond
    _ -> app req respond
  where
    answer = responseLBS status200 [(hContentType, "application/json")] . encode . object
    skew = 300000

    {- What was deleted leaves its time, so that an older change sent again
    does not bring it back. -}
    keep Change{changeIdentity, changeTime, changePlace, changeCopy} = alone . withImmediateTransaction c $ do
        taken <- query c "SELECT identity FROM copies WHERE place = ? AND identity <> ?" (changePlace, changeIdentity)
        newer <- query c "SELECT time FROM copies WHERE identity = ? AND time >= ?" (changeIdentity, changeTime)
        case (taken :: [Only Text], newer :: [Only Integer]) of
            ([], []) -> do
                execute
                    c
                    "INSERT OR REPLACE INTO copies (identity, time, place, copy) VALUES (?, ?, ?, ?)"
                    (changeIdentity, changeTime, changePlace <$ changeCopy, changeCopy)
                pure (answer ["kept" .= maybe False (const True) changeCopy])
            (_ : _, _) -> pure (refusal status409 "nameTaken" "Choose another name or another password.")
            (_, _ : _) -> pure (refusal status409 "olderChange" "A later change was already made. Try again.")
