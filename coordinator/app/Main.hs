{- |
Module      : Main
Description : The reactivegas program
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Main (main) where

import Control.Exception (SomeException, displayException, fromException, try)
import Data.Foldable (for_)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Version (Version, makeVersion, versionBranch)
import OptEnvConf (runSettingsParser)
import Paths_reactivegas_coordinator qualified as Package
import Reactivegas.Help (epilogue, identityLine, packedVersion, suggestion)
import Reactivegas.Options (Options)
import Reactivegas.Run (run)
import System.Environment (getArgs, withArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
    options <- parsed =<< getArgs
    try (run options) >>= \case
        Right () -> pure ()
        Left e
            | Just code <- fromException e -> exitWith (code :: ExitCode)
            | otherwise -> do
                hPutStrLn stderr (displayException (e :: SomeException))
                exitFailure

{- | The release's version. A program built by hand has only the package's,
with one more zero after it.
-}
version :: Version
version = fromMaybe (makeVersion (take 3 (versionBranch Package.version))) packedVersion

parsed :: [String] -> IO Options
parsed args
    | "--version" `elem` args = putStrLn (identityLine version) *> exitSuccess
    | null args = helpFor [] ["--help"]
    | any (`elem` args) ["--help", "-h"] = helpFor (takeWhile (not . isPrefixOf "-") args) args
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
