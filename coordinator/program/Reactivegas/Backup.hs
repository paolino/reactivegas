{- |
Module      : Reactivegas.Backup
Description : A copy of everything a server keeps, while it runs
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A server keeps three databases, and a plain file copy of one that is being
written does not open. Each is copied by SQLite itself, which reads it as
it was at one moment and keeps who writes waiting meanwhile. A backup is
its owner's alone: whoever reads a copy of the identities can try
passwords on them.
-}
module Reactivegas.Backup (
    backup,
) where

import Control.Exception (SomeException, bracket, onException, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Database.SQLite.Simple (Only (..), execute, execute_, query_, withConnection)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeFile, renameFile)
import System.Exit (die)
import System.FilePath (takeFileName, (</>))
import System.Posix.Files (ownerModes, ownerReadMode, ownerWriteMode, setFileCreationMask, setFileMode, unionFileModes)

-- | What is kept beside the server file, and what each file is.
kept :: [(String, String)]
kept =
    [ ("", "the groups and everything signed")
    , (".copies", "the locked copies of identities")
    , (".founders", "who may create a group")
    ]

{- | Copy the server file and what is beside it into a folder. An earlier
copy is never written over. A file has its own name only once every file is
copied and opens.
-}
backup :: FilePath -> FilePath -> IO ()
backup db folder = forTheOwner $ do
    there <- doesFileExist db
    unless there $ die ("There is no server file " <> db <> ".")
    made <- not <$> doesDirectoryExist folder
    createDirectoryIfMissing True folder
    -- A folder that was there already is left as its owner has it
    when made $ setFileMode folder ownerModes
    let name suffix = takeFileName db <> suffix
    forM_ kept $ \(suffix, _) -> do
        taken <- doesFileExist (folder </> name suffix)
        when taken . die $
            folder <> " already holds " <> name suffix <> ": give another folder, so that the earlier backup is kept."
    present <- filterM (doesFileExist . (db <>) . fst) kept
    let part suffix = folder </> name suffix <> ".part"
        clear suffix = do
            left <- doesFileExist (part suffix)
            when left $ removeFile (part suffix)
    copied <-
        try . flip onException (mapM_ (clear . fst) present) $
            forM present $ \(suffix, what) -> do
                clear suffix
                copy (db <> suffix) (part suffix)
                setFileMode (part suffix) (unionFileModes ownerReadMode ownerWriteMode)
                pure (suffix, what)
    case copied of
        Left (e :: SomeException) -> die ("The backup was not made: " <> show e)
        Right done -> do
            forM_ done $ \(suffix, _) -> renameFile (part suffix) (folder </> name suffix)
            T.putStrLn ("Copied to " <> T.pack folder <> ":")
            let width = maximum (map (length . name . fst) done)
            forM_ done $ \(suffix, what) ->
                putStrLn ("  " <> name suffix <> replicate (width - length (name suffix) + 2) ' ' <> what)
            T.putStrLn "Each copy was opened and checked. What is signed from now on is not in them."

-- | Nothing made meanwhile can be read by another user of the computer.
forTheOwner :: IO a -> IO a
forTheOwner act = bracket (setFileCreationMask 0o077) setFileCreationMask (const act)

-- | One database, as it is now, and checked.
copy :: FilePath -> FilePath -> IO ()
copy from to = do
    withConnection from $ \c -> do
        execute_ c "PRAGMA busy_timeout = 30000"
        execute c "VACUUM INTO ?" (Only to)
    withConnection to $ \c -> do
        found <- query_ c "PRAGMA quick_check"
        unless (found == [Only ("ok" :: String)]) $
            ioError (userError (from <> ": the copy does not open as it should"))
