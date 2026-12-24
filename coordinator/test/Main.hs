module Main (main) where

import MoneySpec qualified
import Test.Hspec (hspec)

main :: IO ()
main = hspec MoneySpec.spec
