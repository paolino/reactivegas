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
import OptEnvConf (runSettingsParser)
import Paths_reactivegas_coordinator (version)
import Reactivegas.Help (epilogue, identityLine, suggestion)
import Reactivegas.Options (Options)
import Reactivegas.Run (run)
import System.Environment (getArgs, withArgs)
import System.Exit (ExitCode (..), exitFailure, exitWith)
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

parsed :: [String] -> IO Options
parsed args
    | "--version" `elem` args = putStrLn (identityLine version) *> exitWith ExitSuccess
    | null args = helpFor [] ["--help"]
    | any (`elem` args) ["--help", "-h"] = helpFor (takeWhile (not . isPrefixOf "-") args) args
    | otherwise =
        try parser >>= \case
            Right options -> pure options
            Left (ExitFailure _) -> do
                for_ (suggestion args) $ \s -> hPutStrLn stderr ("Did you mean: " <> s)
                hPutStrLn stderr "See reactivegas --help, or --help after a command."
                exitWith (ExitFailure 2)
            Left ExitSuccess -> exitWith ExitSuccess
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
                exitWith ExitSuccess
            _ -> exitWith (ExitFailure 2)
