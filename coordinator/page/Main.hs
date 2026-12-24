{- |
Module      : Main
Description : The rules as the web page runs them
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

One question on standard input, one answer on standard output.
-}
module Main (main) where

import Data.ByteString.Lazy qualified as LBS
import Reactivegas.Page (answer)

main :: IO ()
main = LBS.interact answer
