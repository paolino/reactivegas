{- |
Module      : Main
Description : The reactivegas program
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Main (main) where

import Control.Exception (SomeException, displayException, fromException, try)
import OptEnvConf (runSettingsParser)
import Paths_reactivegas_coordinator (version)
import Reactivegas.Run (run)
import System.Exit (ExitCode, exitWith, exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
    options <-
        runSettingsParser
            version
            "Buy together: shared money, purchases and votes, signed by the members."
    try (run options) >>= \case
        Right () -> pure ()
        Left e
            | Just code <- fromException e -> exitWith (code :: ExitCode)
            | otherwise -> do
                hPutStrLn stderr (displayException (e :: SomeException))
                exitFailure
