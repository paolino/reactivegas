{- |
Module      : Reactivegas.Rules
Description : The rules as an application of kelgroups
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Reactivegas.Rules (
    moneyRules,
    buyingRules,
) where

import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (AppRefusal (..), AppRules (..))

import Reactivegas.Buying (Buying, Refusal (..), nothingYet)
import Reactivegas.Buying qualified as Buying
import Reactivegas.Json (decodeEvent, refusalName)
import Reactivegas.Money (
    Event (CorrectPledge, Withdraw),
    Money,
    applyChange,
    applyEvent,
    noMoney,
 )
import Reactivegas.Money qualified as Money
import Reactivegas.Sentences (Own (NotAnEvent), ownName, sentenceFor)
import Reactivegas.SupplyJson (decodeBuyingEvent, supplyRefusalName)

{- | The rules of a group, by the version that judges its events: everything
follows each change to the members, and an event the rules refuse counts for
nothing.
-}
buyingRules :: Buying.Judge -> AppRules Buying
buyingRules judge =
    AppRules
        { appStart = nothingYet
        , appChange = Buying.applyChange
        , appJudge = \time threshold view signer payload b ->
            case decodeBuyingEvent payload of
                Left err -> Left (AppRefusal (ownName NotAnEvent) (T.pack err))
                Right event -> case judge time threshold view signer event b of
                    Left r -> Left (refusal (named signer event r))
                    Right b' -> Right b'
        }
  where
    refusal name = AppRefusal name (sentenceFor name name)
    named signer event = \case
        MoneyRefused r | Buying.OfMoney e <- event -> refusedAs signer e r
        MoneyRefused r -> refusalName r
        SupplyRefused r -> supplyRefusalName r
        NoProducerNamed -> "noProducerNamed"
        OrderInstead -> "orderInstead"
        SameOrder -> "sameOrder"
        OrdersClosed -> "ordersClosed"
        DayPassed -> "dayPassed"
        DayNotLater -> "dayNotLater"
        OnlyTheirOwn -> "onlyTheirOwn"
        SamePledge -> "samePledge"
        FiguresMissing -> "figuresMissing"
        MoreThanPledged -> "moreThanPledged"
        NoFiguresYet -> "noFiguresYet"
        NoMoreTaken -> "noMoreTaken"
        NoSharingYet -> "noSharingYet"
        SharedSince -> "sharedSince"
        AnsweredSince -> "answeredSince"

-- | The money rules alone, which are compared with the histories of the model.
moneyRules :: AppRules Money
moneyRules =
    AppRules
        { appStart = noMoney
        , appChange = applyChange
        , appJudge = \_ threshold view signer payload s ->
            case decodeEvent payload of
                Left err -> Left (AppRefusal (ownName NotAnEvent) (T.pack err))
                Right event -> case applyEvent threshold view signer event s of
                    Left r -> Left (refusal (refusedAs signer event r))
                    Right s' -> Right s'
        }
  where
    refusal name = AppRefusal name (sentenceFor name name)

{- | The name a refusal is sent with. What can be done about an account that is
short depends on whose it is: an admin who signs for somebody else's records
more of their cash, and nobody records their own.
-}
refusedAs :: Text -> Event -> Money.Refusal -> Text
refusedAs signer event = \case
    Money.BalanceTooLow | any (/= signer) account -> "memberBalanceTooLow"
    r -> refusalName r
  where
    account = case event of
        Withdraw u _ -> Just u
        CorrectPledge u _ _ -> Just u
        _ -> Nothing
