{- |
Module      : Main
Description : The reactivegas program
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Main (main) where

import Control.Exception (SomeException, displayException, fromException, try)
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Version (Version, makeVersion, versionBranch)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setLocaleEncoding, utf8)
import OptEnvConf (runSettingsParser)
import Paths_reactivegas_coordinator qualified as Package
import Reactivegas.Help (commandAsked, epilogue, identityLine, packedVersion, suggestion)
import Reactivegas.Options (Options)
import Reactivegas.Run (run)
import System.Environment (getArgs, withArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.IO (hPutStrLn, hSetEncoding, stderr, stdin, stdout)

main :: IO ()
main = do
    textInUtf8
    options <- parsed =<< getArgs
    try (run options) >>= \case
        Right () -> pure ()
        Left e
            | Just code <- fromException e -> exitWith (code :: ExitCode)
            | otherwise -> do
                hPutStrLn stderr (displayException (e :: SomeException))
                exitFailure

{- | All text is UTF-8, whatever the terminal says of itself: names have
accents and sums have the euro sign, and a system with no locale would
stop the program at the first one. A file's name may hold any bytes, which
are kept as they are.
-}
textInUtf8 :: IO ()
textInUtf8 = do
    setLocaleEncoding utf8
    setFileSystemEncoding =<< mkTextEncoding "UTF-8//ROUNDTRIP"
    mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]

{- | The release's version. A program built by hand has only the package's,
with one more zero after it.
-}
version :: Version
version = fromMaybe (makeVersion (take 3 (versionBranch Package.version))) packedVersion

parsed :: [String] -> IO Options
parsed args
    | "--version" `elem` args = putStrLn (identityLine version) *> exitSuccess
    | null args = helpFor [] ["--help"]
    | any (`elem` args) ["--help", "-h"] = helpFor (commandAsked args) args
    | otherwise =
        try parser >>= \case
            Right options -> pure options
            Left (ExitFailure _) -> do
                for_ (suggestion args) $ \s -> hPutStrLn stderr ("Did you mean: " <> s)
                hPutStrLn stderr "See reactivegas --help, or --help after a command."
                exitWith (ExitFailure 2)
            Left ExitSuccess -> exitSuccess
  where
    parser =
        runSettingsParser
            version
            "Buy together: shared money, purchases and votes, signed by the members."
    helpFor path with = do
        putStrLn (identityLine version)
        putStrLn ""
        done <- try (withArgs with parser)
        case done of
            Left ExitSuccess -> do
                mapM_ putStrLn (epilogue path)
                exitSuccess
            _ -> exitWith (ExitFailure 2)
