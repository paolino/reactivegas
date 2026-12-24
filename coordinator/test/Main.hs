module Main (main) where

import LeanSpec qualified
import MoneySpec qualified
import ReadingSpec qualified
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
    MoneySpec.spec
    ReadingSpec.spec
    LeanSpec.spec
