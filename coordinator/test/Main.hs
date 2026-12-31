module Main (main) where

import CalledSpec qualified
import LeanSpec qualified
import LimitsSpec qualified
import MoneySpec qualified
import MovementsSpec qualified
import NoticeSpec qualified
import ProducersSpec qualified
import ReaderSpec qualified
import ReadingSpec qualified
import SavedSpec qualified
import SentenceSpec qualified
import SupplySpec qualified
import Test.Hspec (hspec)
import WaitingSpec qualified

main :: IO ()
main = hspec $ do
    CalledSpec.spec
    MoneySpec.spec
    MovementsSpec.spec
    NoticeSpec.spec
    ReaderSpec.spec
    ReadingSpec.spec
    SavedSpec.spec
    LeanSpec.spec
    LimitsSpec.spec
    SentenceSpec.spec
    ProducersSpec.spec
    SupplySpec.spec
    WaitingSpec.spec
