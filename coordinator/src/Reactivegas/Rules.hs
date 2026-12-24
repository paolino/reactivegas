{- |
Module      : Reactivegas.Rules
Description : The money rules as an application of kelgroups
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Reactivegas.Rules (
    moneyRules,
) where

import Data.Text qualified as T
import KelGroups.App (AppRefusal (..), AppRules (..))
import Reactivegas.Json (decodeEvent, refusalName)
import Reactivegas.Money (Money, applyChange, applyEvent, noMoney)
import Reactivegas.Sentences (Own (NotAnEvent), ownName, sentenceFor)

{- | The rules a group server runs: money follows every change to the
members, and an event the rules refuse is not recorded.
-}
moneyRules :: AppRules Money
moneyRules =
    AppRules
        { appStart = noMoney
        , appChange = applyChange
        , appJudge = \threshold view signer payload s ->
            case decodeEvent payload of
                Left err -> Left (AppRefusal (ownName NotAnEvent) (T.pack err))
                Right event -> case applyEvent threshold view signer event s of
                    Left r -> Left (AppRefusal (refusalName r) (sentenceFor (refusalName r) (refusalName r)))
                    Right s' -> Right s'
        }
