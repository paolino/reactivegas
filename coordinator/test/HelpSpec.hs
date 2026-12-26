{- |
Module      : HelpSpec
Description : The help people read, checked against committed copies
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The help of the program and of every command is compared with the files in
@test/help@, so that a change of it is a change somebody reviewed. With
@UPDATE_HELP=1@ the files are rewritten.
-}
module Main (main) where

import Control.Monad (forM_, when)
import Data.List (isInfixOf, isPrefixOf)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Hspec

main :: IO ()
main = do
    update <- (== Just "1") <$> lookupEnv "UPDATE_HELP"
    paths <- everyCommand []
    texts <- mapM (\p -> (,) p <$> helpOf p) paths
    when update $ do
        createDirectoryIfMissing True "test/help"
        forM_ texts $ \(p, t) -> writeFile (file p) (withoutIdentity t)
    committed <- listDirectory "test/help"
    hspec $ do
        describe "the help of every command" $ do
            it "has a committed copy, and no copy is left over" $
                length committed `shouldBe` length paths
            forM_ texts $ \(p, t) ->
                it (unwords ("reactivegas" : p)) $ do
                    known <- doesFileExist (file p)
                    known `shouldBe` True
                    old <- readFile (file p)
                    withoutIdentity t `shouldBe` old
                    concat (take 1 (lines t)) `shouldSatisfy` ("reactivegas 2" `isPrefixOf`)
            it "fits a screen for the whole program" $
                (length . lines <$> helpOf []) `satisfies` (<= 50)
            it "has an example for every command that does something" $
                [ p
                | (p, t) <- texts
                , not ("COMMAND" `isInfixOf` unlines (take 4 (lines t)))
                , not ("Examples:" `isInfixOf` t)
                ]
                    `shouldBe` []
            it "shows for a command only its own examples" $
                forM_ (drop 1 texts) $ \(p, t) -> do
                    examplesOf t `shouldNotBe` []
                    filter (not . (unwords ("  reactivegas" : p) `isPrefixOf`)) (examplesOf t)
                        `shouldBe` []
            it "shows the same ones when more is written on the line"
                $ forM_
                    ( [(["--home", "/nonexistent"] <> p, p) | p <- paths]
                        <> [ (["--home=/nonexistent", "group"], ["group"])
                           , (["purchase", "pledge", "oil", "20"], ["purchase", "pledge"])
                           , (["group", "add", "somebody", "--yes"], ["group", "add"])
                           ]
                    )
                $ \(written, command) -> do
                    there <- examplesOf <$> helpOf written
                    alone <- examplesOf <$> helpOf command
                    (written, there) `shouldBe` (written, alone)
        describe "the identity of the build" $
            it "is what --version prints" $ do
                (code, out, _) <- run ["--version"]
                code `shouldBe` ExitSuccess
                out `shouldSatisfy` ("reactivegas 2" `isPrefixOf`)
                out `shouldSatisfy` ("(commit " `isInfixOf`)
        describe "a command that is not understood" $ do
            it "ends with status 2 and names the nearest one" $ do
                (code, _, err) <- run ["purchase", "plegde", "oil", "3"]
                code `shouldBe` ExitFailure 2
                err `shouldSatisfy` ("Did you mean: reactivegas purchase pledge" `isInfixOf`)
            it "ends with status 2 when an argument is missing" $ do
                (code, _, err) <- run ["purchase", "open"]
                code `shouldBe` ExitFailure 2
                err `shouldSatisfy` ("PURCHASE" `isInfixOf`)
        describe "without an identity" $
            it "says how to get one, with status 1" $ do
                (code, _, err) <- run ["--home", "/nonexistent", "group", "show"]
                code `shouldBe` ExitFailure 1
                err `shouldSatisfy` ("reactivegas join" `isInfixOf`)
  where
    satisfies action ok = action >>= (`shouldSatisfy` ok)
    examplesOf = takeWhile (/= "") . drop 1 . dropWhile (/= "Examples:") . lines

run :: [String] -> IO (ExitCode, String, String)
run args = readProcessWithExitCode "reactivegas" args ""

helpOf :: [String] -> IO String
helpOf path = do
    (code, out, err) <- run (path <> ["--help"])
    when (code /= ExitSuccess) $ fail (unwords path <> ": " <> err)
    pure out

-- | The commands below one, found in its own help.
everyCommand :: [String] -> IO [[String]]
everyCommand path = do
    text <- helpOf path
    let listed =
            [ word
            | line <- takeWhile (/= "") (drop 1 (dropWhile (/= "Available commands:") (lines text)))
            , word : _ <- [words line]
            ]
    below <- mapM (\c -> everyCommand (path <> [c])) listed
    pure (path : concat below)

withoutIdentity :: String -> String
withoutIdentity = unlines . map release . drop 2 . lines
  where
    -- The version changes with every release, the help does not
    release line
        | "Output version information:" `isInfixOf` line = "  Output version information"
        | otherwise = line

file :: [String] -> FilePath
file p = "test/help/" <> (if null p then "reactivegas" else concatMap dash (unwords p)) <> ".txt"
  where
    dash ' ' = "-"
    dash c = [c]
