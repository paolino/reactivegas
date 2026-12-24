{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Home
Description : What the command line keeps on this computer
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

One file in the user's data folder, readable by them alone. It is
replaced whole, by renaming a finished copy over it, and every change is
made to what the file holds at that moment: two commands at once cannot
undo each other.
-}
module Reactivegas.Home (
    Home (..),
    homeFolder,
    readHome,
    createHome,
    changeHome,
) where

import Control.Exception (bracket_)
import Control.Monad (unless)
import Data.Aeson (eitherDecodeFileStrict, encodeFile, object, (.:), (.:?), (.=))
import Data.Aeson.Types (Value, parseEither, withObject)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock, hUnlock)
import Reactivegas.Identity (Seed, readSeed, seedText)
import Reactivegas.Locked (Opener)
import System.Directory (
    XdgDirectory (XdgData),
    createDirectoryIfMissing,
    doesFileExist,
    getXdgDirectory,
    renameFile,
 )
import System.FilePath ((</>))
import System.IO (IOMode (AppendMode), withFile)
import System.Posix.Files (setFileCreationMask, setFileMode)

data Home = Home
    { server :: Text
    , identity :: Text
    , seeds :: [Seed]
    -- ^ Oldest first; see "Reactivegas.Identity"
    , group :: Maybe Text
    -- ^ The group in use
    , names :: Map Text Text
    -- ^ Identifier to the name this user gave it
    , copy :: Maybe Opener
    -- ^ Opens the locked copy on the server, if there is one
    }

homeFolder :: Maybe FilePath -> IO FilePath
homeFolder = maybe (getXdgDirectory XdgData "reactivegas") pure

file :: FilePath -> FilePath
file folder = folder </> "identity.json"

-- | Nothing if there is no identity yet; an error if it cannot be read.
readHome :: FilePath -> IO (Maybe (Either String Home))
readHome folder = do
    present <- doesFileExist (file folder)
    if present
        then Just . (>>= parse) <$> eitherDecodeFileStrict (file folder)
        else pure Nothing
  where
    parse :: Value -> Either String Home
    parse = parseEither $ withObject "identity" $ \o -> do
        server <- o .: "server"
        identity <- o .: "identity"
        texts <- o .: "secrets"
        seeds <- maybe (fail "a damaged secret") pure (traverse readSeed texts)
        group <- o .:? "group"
        names <- o .: "names"
        copy <- o .:? "copy"
        pure Home{server, identity, seeds, group, names, copy}

-- | Keep a new identity, unless one appeared meanwhile.
createHome :: FilePath -> Home -> IO Bool
createHome folder home = alone folder $ do
    there <- doesFileExist (file folder)
    unless there $ writeHome folder home
    pure (not there)

-- | Change what the file holds now; the changed home is returned.
changeHome :: FilePath -> (Home -> Home) -> IO (Either String Home)
changeHome folder change =
    alone folder $
        readHome folder >>= \case
            Nothing -> pure (Left "it is gone")
            Just (Left e) -> pure (Left e)
            Just (Right home) -> do
                let changed = change home
                writeHome folder changed
                pure (Right changed)

-- | Nobody else changes the file during the action.
alone :: FilePath -> IO a -> IO a
alone folder act = do
    createDirectoryIfMissing True folder
    withFile (folder </> "lock") AppendMode $ \handle ->
        bracket_ (hLock handle ExclusiveLock) (hUnlock handle) act

writeHome :: FilePath -> Home -> IO ()
writeHome folder Home{server, identity, seeds, group, names, copy} = do
    old <- setFileCreationMask 0o077
    encodeFile temporary $
        object
            [ "server" .= server
            , "identity" .= identity
            , "secrets" .= map seedText seeds
            , "group" .= group
            , "names" .= names
            , "copy" .= copy
            ]
    setFileMode temporary 0o600
    _ <- setFileCreationMask old
    renameFile temporary (file folder)
  where
    temporary = file folder <> ".new"
