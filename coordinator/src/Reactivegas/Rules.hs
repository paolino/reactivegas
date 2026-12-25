{- |
Module      : Reactivegas.Rules
Description : The money rules as an application of kelgroups
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Reactivegas.Rules (
    moneyRules,
) where

import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (AppRefusal (..), AppRules (..))
import Reactivegas.Json (decodeEvent, refusalName)
import Reactivegas.Money (
    Event (CorrectPledge, Withdraw),
    Money,
    Refusal (BalanceTooLow),
    applyChange,
    applyEvent,
    noMoney,
 )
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
                    Left r -> Left (refusal (refusedAs signer event r))
                    Right s' -> Right s'
        }
  where
    refusal name = AppRefusal name (sentenceFor name name)

{- | The name a refusal is sent with. What can be done about an account that is
short depends on whose it is: an admin who signs for somebody else's records
more of their cash, and nobody records their own.
-}
refusedAs :: Text -> Event -> Refusal -> Text
refusedAs signer event = \case
    BalanceTooLow | any (/= signer) account -> "memberBalanceTooLow"
    r -> refusalName r
  where
    account = case event of
        Withdraw u _ -> Just u
        CorrectPledge u _ _ -> Just u
        _ -> Nothing
