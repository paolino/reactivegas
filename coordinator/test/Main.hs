module Main (main) where

import LeanSpec qualified
import MoneySpec qualified
import SentenceSpec qualified
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
    MoneySpec.spec
    LeanSpec.spec
    SentenceSpec.spec
