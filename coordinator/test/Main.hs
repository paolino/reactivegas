module Main (main) where

import LeanSpec qualified
import MoneySpec qualified
import MovementsSpec qualified
import ReadingSpec qualified
import SentenceSpec qualified
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
    MoneySpec.spec
    MovementsSpec.spec
    ReadingSpec.spec
    LeanSpec.spec
    SentenceSpec.spec
