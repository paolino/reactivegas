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
    Mine (..),
    homeFolder,
    readHome,
    createHome,
    changeHome,
) where

import Control.Exception (bracket_)
import Control.Monad (unless, when)
import Data.Aeson (eitherDecodeFileStrict, encodeFile, object, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, Result (..), Value, parse, withObject)
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock, hUnlock)
import Reactivegas.Identity (Secret, readSecret, secretText)
import Reactivegas.Locked (GroupIdentity (..))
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
    { address :: Text
    -- ^ The server given last
    , secrets :: [Secret]
    -- ^ Oldest first; see "Reactivegas.Identity"
    , mine :: [Mine]
    -- ^ One identity for each group
    , inUse :: Maybe Text
    -- ^ The group in use
    , names :: Map Text Text
    -- ^ Identifier of a member or of a group to the name this user gave it
    , homeIn :: FilePath
    -- ^ The folder all this is read from
    }

-- | One of the person's identities, and what only this computer knows of it.
data Mine = Mine
    { held :: GroupIdentity
    , request :: Maybe Text
    -- ^ The request to join, to be shown again
    , founding :: Bool
    -- ^ Made to create a group that does not exist yet
    , unsent :: Bool
    -- ^ Not known to have reached the server yet
    }

homeFolder :: Maybe FilePath -> IO FilePath
homeFolder = maybe (getXdgDirectory XdgData "reactivegas") pure

file :: FilePath -> FilePath
file folder = folder </> "identity.json"

-- | Nothing if there is nothing yet; an error if it cannot be read.
readHome :: FilePath -> IO (Maybe (Either String Home))
readHome folder = do
    present <- doesFileExist (file folder)
    if present
        then Just . (>>= asHome) <$> eitherDecodeFileStrict (file folder)
        else pure Nothing
  where
    -- The sentence alone: parseEither would put the place in the JSON before it
    asHome :: Value -> Either String Home
    asHome v = case parse reader v of
        Success home -> Right home
        Error why -> Left why
    reader :: Value -> Parser Home
    reader = withObject "identity" $ \o -> do
        version <- o .:? "version" .!= (1 :: Int)
        when (version /= 2) $
            fail "it is from an older version, whose identities no server takes now; use another --home"
        address <- o .: "server"
        texts <- o .: "secrets"
        secrets <- maybe (fail "a damaged secret") pure (traverse readSecret texts)
        mine <- o .: "identities" >>= traverse one
        inUse <- o .:? "group"
        names <- o .: "names"
        pure Home{address, secrets, mine, inUse, names, homeIn = folder}
    one :: Value -> Parser Mine
    one = withObject "identity in a group" $ \o ->
        Mine
            <$> (GroupIdentity <$> o .: "server" <*> o .: "group" <*> o .: "identity" <*> o .: "tag" <*> o .:? "replaces")
            <*> o .:? "request"
            <*> o .:? "founding" .!= False
            <*> o .:? "unsent" .!= False

-- | Keep something new, unless something appeared meanwhile.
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
writeHome folder Home{address, secrets, mine, inUse, names} = do
    old <- setFileCreationMask 0o077
    encodeFile temporary $
        object
            [ "version" .= (2 :: Int)
            , "server" .= address
            , "secrets" .= map secretText secrets
            , "identities" .= map one mine
            , "group" .= inUse
            , "names" .= names
            ]
    setFileMode temporary 0o600
    _ <- setFileCreationMask old
    renameFile temporary (file folder)
  where
    temporary = file folder <> ".new"
    one Mine{held = GroupIdentity{server, group, identity, tag, replaces}, request, founding, unsent} =
        object
            [ "server" .= server
            , "group" .= group
            , "identity" .= identity
            , "tag" .= tag
            , "replaces" .= replaces
            , "request" .= request
            , "founding" .= founding
            , "unsent" .= unsent
            ]
