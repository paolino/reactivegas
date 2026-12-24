{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Home
Description : What the command line keeps on this computer
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

One file in the user's data folder, readable by them alone. It is
replaced whole, by renaming a finished copy over it.
-}
module Reactivegas.Home
    ( Home (..)
    , homeFolder
    , readHome
    , writeHome
    ) where

import Data.Aeson (eitherDecodeFileStrict, encodeFile, object, (.:), (.:?), (.=))
import Data.Aeson.Types (Value, parseEither, withObject)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Reactivegas.Identity (Seed, readSeed, seedText)
import System.Directory
    ( XdgDirectory (XdgData)
    , createDirectoryIfMissing
    , doesFileExist
    , getXdgDirectory
    , renameFile
    )
import System.FilePath ((</>))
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
        pure Home{server, identity, seeds, group, names}

writeHome :: FilePath -> Home -> IO ()
writeHome folder Home{server, identity, seeds, group, names} = do
    createDirectoryIfMissing True folder
    old <- setFileCreationMask 0o077
    encodeFile temporary $
        object
            [ "server" .= server
            , "identity" .= identity
            , "secrets" .= map seedText seeds
            , "group" .= group
            , "names" .= names
            ]
    setFileMode temporary 0o600
    _ <- setFileCreationMask old
    renameFile temporary (file folder)
  where
    temporary = file folder <> ".new"
