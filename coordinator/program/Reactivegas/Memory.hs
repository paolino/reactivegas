{- |
Module      : Reactivegas.Memory
Description : What this computer has seen of each group
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The actions of each group as they were last read, by digest and time, so
that a server which has lost some can be noticed. Only what was read from a
server is kept, never what was only sent to one. With them is the last thing
the server signed of the group, see "Reactivegas.ServerWord". It is for its
owner alone, one file for each group.
-}
module Reactivegas.Memory (
    remembered,
    signedBefore,
    keepSeen,
    keepShown,
    shownBefore,
    goOnWith,
    forgotten,
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Data.Aeson (decodeFileStrict, encodeFile, object, withObject, (.!=), (.:?), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Said (Said)
import Reactivegas.Reading (Actions)
import Reactivegas.ServerWord (Signed (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileCreationMask)

{- | What is seen, what was on show when something was said missing, and what
the server had signed of what is seen.
-}
data Kept = Kept Actions (Maybe Actions) (Maybe Said)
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
    none = Kept [] Nothing Nothing
    parse = withObject "seen" $ \o ->
        Kept <$> o .:? "seen" .!= [] <*> o .:? "shown" <*> (fmap (\(Signed s) -> s) <$> o .:? "said")

writeKept :: FilePath -> Text -> Kept -> IO ()
writeKept folder group kept@(Kept seen shown said) = do
    before <- readKept folder group
    unless (before == kept) $ do
        old <- setFileCreationMask 0o077
        createDirectoryIfMissing True (folder </> "seen")
        encodeFile (file folder group <> ".new") (object ["seen" .= seen, "shown" .= shown, "said" .= fmap Signed said])
        _ <- setFileCreationMask old
        renameFile (file folder group <> ".new") (file folder group)

-- | Nothing for a group never read here.
remembered :: FilePath -> Text -> IO Actions
remembered folder group = do
    Kept seen _ _ <- readKept folder group
    pure seen

-- | The last thing the server signed that was true of the group.
signedBefore :: FilePath -> Text -> IO (Maybe Said)
signedBefore folder group = do
    Kept _ _ said <- readKept folder group
    pure said

{- | What was read adds to what is remembered, and never takes from it:
another command may have read more meanwhile. Nothing being missing now,
what was on show when something was is past.
-}
keepSeen :: FilePath -> Text -> Actions -> Maybe Said -> IO ()
keepSeen folder group actions said = do
    Kept seen _ before <- readKept folder group
    let held = Set.fromList (map fst seen)
        latest = if length actions < length seen then before else said <|> before
    writeKept folder group $ Kept (seen <> filter ((`Set.notMember` held) . fst) actions) Nothing latest

-- | What the person is looking at when told that actions are missing.
keepShown :: FilePath -> Text -> Actions -> IO ()
keepShown folder group actions = do
    Kept seen _ said <- readKept folder group
    writeKept folder group (Kept seen (Just actions) said)

shownBefore :: FilePath -> Text -> IO (Maybe Actions)
shownBefore folder group = do
    Kept _ shown _ <- readKept folder group
    pure shown

-- | The person goes on with what they were shown.
goOnWith :: FilePath -> Text -> Actions -> IO ()
goOnWith folder group actions = writeKept folder group (Kept actions Nothing Nothing)

forgotten :: FilePath -> Text -> IO ()
forgotten folder group = do
    there <- doesFileExist (file folder group)
    when there $ removeFile (file folder group)
