{- |
Module      : Reactivegas.Memory
Description : What this computer has seen of each group
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The actions of each group as they were last read, by digest and time, so
that a server which has lost some can be noticed. Only what was read from a
server is kept, never what was only sent to one. With them are the last thing
the server signed of the group, see "Reactivegas.ServerWord", and the names of
the checks of changes of key that came out right, so that the next reading
makes no copy of those. It is for its owner alone, one file for each group:
whoever could write it could make a wrong change be taken as right.
-}
module Reactivegas.Memory (
    remembered,
    signedBefore,
    keepSeen,
    keepShown,
    shownBefore,
    goOnWith,
    dropMissing,
    forgotten,
    Known (..),
    knownOf,
    keepKnown,
    keepFrom,
    broughtHad,
    checksKept,
    keepChecks,
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Data.Aeson (decodeFileStrict, encodeFile, object, withObject, (.!=), (.:?), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Said (Said)
import Reactivegas.Reading (Actions, namesOfChecks)
import Reactivegas.ServerWord (Signed (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileCreationMask)

{- | What is seen, what was on show when something was said missing, what
the server had signed of what is seen, who the person knows of it, and the
names of the checks.
-}
data Kept = Kept Actions (Maybe Actions) (Maybe Said) Known (Set Text)
    deriving stock (Eq)

{- | Who the admins of a group were when it was last read with nothing to
ask about, the last arrival by its admins' signatures that the person said
yes to, by its digest, and the server the group was on for them.
-}
data Known = Known
    { knownAdmins :: Maybe [Text]
    , agreedTo :: Maybe Text
    , knownAt :: Maybe Text
    }
    deriving stock (Eq)

file :: FilePath -> Text -> FilePath
file folder group = folder </> "seen" </> T.unpack group <> ".json"

readKept :: FilePath -> Text -> IO Kept
readKept folder group = do
    there <- doesFileExist (file folder group)
    if not there
        then pure none
        else do
            written <- decodeFileStrict (file folder group)
            pure . maybe none id $ written >>= parseMaybe parse
  where
    none = Kept [] Nothing Nothing (Known Nothing Nothing Nothing) Set.empty
    -- What is known of the group is read one thing at a time: what cannot be
    -- read of it takes nothing else with it
    alone o key = o .:? key <|> pure Nothing
    parse = withObject "seen" $ \o ->
        Kept
            <$> o .:? "seen" .!= []
            <*> o .:? "shown"
            <*> (fmap (\(Signed s) -> s) <$> o .:? "said")
            <*> (Known <$> alone o "admins" <*> alone o "agreed" <*> alone o "server")
            -- read by itself: damaged, it takes nothing else with it
            <*> (namesOfChecks <$> o .:? "checked")

writeKept :: FilePath -> Text -> Kept -> IO ()
writeKept folder group kept@(Kept seen shown said (Known admins agreed from) checks) = do
    before <- readKept folder group
    unless (before == kept) $ do
        old <- setFileCreationMask 0o077
        createDirectoryIfMissing True (folder </> "seen")
        encodeFile (file folder group <> ".new") (object ["seen" .= seen, "shown" .= shown, "said" .= fmap Signed said, "admins" .= admins, "agreed" .= agreed, "server" .= from, "checked" .= checks])
        _ <- setFileCreationMask old
        renameFile (file folder group <> ".new") (file folder group)

-- | Nothing for a group never read here.
remembered :: FilePath -> Text -> IO Actions
remembered folder group = do
    Kept seen _ _ _ _ <- readKept folder group
    pure seen

-- | The last thing the server signed that was true of the group.
signedBefore :: FilePath -> Text -> IO (Maybe Said)
signedBefore folder group = do
    Kept _ _ said _ _ <- readKept folder group
    pure said

{- | What was read adds to what is remembered, and never takes from it:
another command may have read more meanwhile. Nothing being missing now,
what was on show when something was is past.
-}
keepSeen :: FilePath -> Text -> Actions -> Maybe Said -> IO ()
keepSeen folder group actions said = do
    Kept seen _ before known checks <- readKept folder group
    let held = Set.fromList (map fst seen)
        latest = if length actions < length seen then before else said <|> before
    writeKept folder group $ Kept (seen <> filter ((`Set.notMember` held) . fst) actions) Nothing latest known checks

-- | What the person is looking at when told that actions are missing.
keepShown :: FilePath -> Text -> Actions -> IO ()
keepShown folder group actions = do
    Kept seen _ said known checks <- readKept folder group
    writeKept folder group (Kept seen (Just actions) said known checks)

shownBefore :: FilePath -> Text -> IO (Maybe Actions)
shownBefore folder group = do
    Kept _ shown _ _ _ <- readKept folder group
    pure shown

-- | The person goes on with what they were shown.
goOnWith :: FilePath -> Text -> Actions -> IO ()
goOnWith folder group actions = do
    Kept _ _ _ known checks <- readKept folder group
    writeKept folder group (Kept actions Nothing Nothing known checks)

-- | What was accepted as missing is forgotten, and nothing is added.
dropMissing :: FilePath -> Text -> Actions -> IO ()
dropMissing folder group now = do
    seen <- remembered folder group
    let there = Set.fromList (map fst now)
    goOnWith folder group (filter ((`Set.member` there) . fst) seen)

-- | The server the person knew the group on, where none is recorded yet.
keepFrom :: FilePath -> Text -> Text -> IO ()
keepFrom folder group server = do
    known <- knownOf folder group
    when (isNothing (knownAt known)) $ keepKnown folder group known{knownAt = Just server}

{- | What an identity file says the person had seen: where, the last action
and the admins. It takes the place of nothing seen later here.
-}
broughtHad :: FilePath -> Text -> Text -> (Text, Integer) -> [Text] -> IO ()
broughtHad folder group server lastSeen@(digest, at) admins = do
    Kept seen shown said known checks <- readKept folder group
    unless (any (\(d, t) -> d == digest || t > at) seen) $
        writeKept folder group (Kept (seen <> [lastSeen]) shown said known{knownAdmins = Just admins, knownAt = Just server} checks)

knownOf :: FilePath -> Text -> IO Known
knownOf folder group = do
    Kept _ _ _ known _ <- readKept folder group
    pure known

keepKnown :: FilePath -> Text -> Known -> IO ()
keepKnown folder group known = do
    Kept seen shown said _ checks <- readKept folder group
    writeKept folder group (Kept seen shown said known checks)

-- | The names of the checks of the last reading of the group that went through.
checksKept :: FilePath -> Text -> IO (Set Text)
checksKept folder group = do
    Kept _ _ _ _ checks <- readKept folder group
    pure checks

keepChecks :: FilePath -> Text -> Set Text -> IO ()
keepChecks folder group checks = do
    Kept seen shown said known _ <- readKept folder group
    writeKept folder group (Kept seen shown said known checks)

forgotten :: FilePath -> Text -> IO ()
forgotten folder group = do
    there <- doesFileExist (file folder group)
    when there $ removeFile (file folder group)
