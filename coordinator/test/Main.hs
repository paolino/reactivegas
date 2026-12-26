module Main (main) where

import CalledSpec qualified
import LeanSpec qualified
import MoneySpec qualified
import MovementsSpec qualified
import ReaderSpec qualified
import ReadingSpec qualified
import SentenceSpec qualified
import SupplySpec qualified
import Test.Hspec (hspec)
import WaitingSpec qualified

main :: IO ()
main = hspec $ do
    CalledSpec.spec
    MoneySpec.spec
    MovementsSpec.spec
    ReaderSpec.spec
    ReadingSpec.spec
    LeanSpec.spec
    SentenceSpec.spec
    SupplySpec.spec
    WaitingSpec.spec
