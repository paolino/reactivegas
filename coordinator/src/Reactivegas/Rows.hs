{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

{- |
Module      : Reactivegas.Rows
Description : What only grows, one row at a time
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

What moved the money, the purchases that are over and the actions that count for
nothing are only ever added to, and nothing that is signed looks back at them.
A device puts each away once, see "Reactivegas.Kept", in the lists where it is
looked for, and reads it when somebody looks. This is how the program on a
computer writes a row, and how it reads it again.
-}
module Reactivegas.Rows (
    Row (..),
    rowsOf,
    listsOf,
    ofAccount,
    ofCash,
    overs,
    oversOf,
    uncounted,

    -- * As they are stored
    encodeRow,
    decodeRow,
) where

import Data.Aeson (Value)
import Data.Aeson.Types (Parser, parseMaybe)
import Data.List (nub)
import Data.Text (Text)
import KelGroups.App (AppRefusal (..))
import KelGroups.Reading (Why (..))
import Reactivegas.Money (Pledge (..))
import Reactivegas.Movements (CancelledBy (..), Cause (..), History (movements, over), Line (..), Lost (..), Movement (..), Outcome (..), Over (..))
import Reactivegas.Reading (NotCounted (..))
import Reactivegas.Saved

data Row
    = Moved Movement
    | Ended Over
    | Uncounted NotCounted

{- | The rows of a reading, each list oldest first. A history that goes on has
the newest first.
-}
rowsOf :: History -> [NotCounted] -> [Row]
rowsOf h notCounted =
    map Moved (reverse (movements h)) <> map Ended (reverse (over h)) <> map Uncounted notCounted

{- | The lists a row goes in: what moved money in that of each account it
moved, and a purchase that is over also in that of its name.
-}
listsOf :: Row -> [Text]
listsOf = \case
    Moved m -> nub (map (ofAccount . account) (entries m) <> map (ofCash . account) (boxes m))
    Ended o -> [overs, oversOf (overPurchase o)]
    Uncounted _ -> [uncounted]

ofAccount :: Text -> Text
ofAccount = ("of " <>)

-- | The list of what moved the cash this admin holds.
ofCash :: Text -> Text
ofCash = ("cash " <>)

overs :: Text
overs = "over"

oversOf :: Text -> Text
oversOf = ("over " <>)

uncounted :: Text
uncounted = "notCounted"

-- ----------------------------------------------------------
-- As they are stored
-- ----------------------------------------------------------

encodeRow :: Row -> Value
encodeRow = write row

-- | A word that says all by itself.
nothing :: Value
nothing = write plain ()

none :: a -> Value -> Parser a
none x = fmap (\() -> x) . load plain

-- | What 'encodeRow' wrote. Nothing for anything else.
decodeRow :: Value -> Maybe Row
decodeRow = parseMaybe (load row)

row :: Way Row
row =
    cases
        ( \case
            Moved m -> ("moved", write movement m)
            Ended o -> ("over", write ended o)
            Uncounted n -> ("notCounted", write notCounted' n)
        )
        [ ("moved", fmap Moved . load movement)
        , ("over", fmap Ended . load ended)
        , ("notCounted", fmap Uncounted . load notCounted')
        ]

movement :: Way Movement
movement =
    record $
        Movement
            <$> always "at" movedAt number
            <*> always "by" movedBy (perhaps text)
            <*> always "cause" cause theCause
            <*> always "entries" entries (listOf line')
            <*> always "cash" boxes (listOf line')
            <*> always "strangers" strangers (listOf text)
  where
    line' =
        record $
            Line
                <$> always "account" account text
                <*> always "amount" amount number
                <*> always "after" balanceAfter number

ended :: Way Over
ended =
    record $
        Over
            <$> always "purchase" overPurchase text
            <*> always "buyer" boughtBy text
            <*> always "shares" shares (listOf pledge)
            <*> always "pledged" hadPledged (listOf pledge)
            <*> always "at" overAt number
            <*> always "by" overBy (perhaps text)
            <*> always "outcome" outcome theOutcome
            <*> always "toFund" toFund (listOf text)
            <*> always "was" wasOf (perhaps buy)
            <*> always "fixed" wasFixed (listOf text)
            <*> always "nth" overNth plain

notCounted' :: Way NotCounted
notCounted' =
    record $
        NotCounted
            <$> always "by" by text
            <*> always "at" at number
            <*> always "why" why theWhy

pledge :: Way Pledge
pledge =
    record $
        Pledge
            <$> always "member" pledgeMember text
            <*> always "amount" pledgeAmount number

theCause :: Way Cause
theCause =
    cases
        ( \case
            Deposited -> ("deposited", nothing)
            Withdrawn -> ("withdrawn", nothing)
            Donated -> ("donated", nothing)
            DonatedCash -> ("donatedCash", nothing)
            Shared -> ("shared", nothing)
            Pledged c -> ("pledged", write text c)
            PledgeChanged c -> ("pledgeChanged", write text c)
            PledgeRefused c -> ("pledgeRefused", write text c)
            Handed who -> ("handed", write text who)
            RestBack c -> ("restBack", write text c)
            PurchaseCancelled c how -> ("cancelled", write (pairOf text cancelledBy) (c, how))
            CashTaken who how -> ("cashTaken", write (pairOf text lost) (who, how))
            AccountToFund who how -> ("accountToFund", write (pairOf text lost) (who, how))
        )
        [ ("deposited", none Deposited)
        , ("withdrawn", none Withdrawn)
        , ("donated", none Donated)
        , ("donatedCash", none DonatedCash)
        , ("shared", none Shared)
        , ("pledged", fmap Pledged . load text)
        , ("pledgeChanged", fmap PledgeChanged . load text)
        , ("pledgeRefused", fmap PledgeRefused . load text)
        , ("handed", fmap Handed . load text)
        , ("restBack", fmap RestBack . load text)
        , ("cancelled", fmap (uncurry PurchaseCancelled) . load (pairOf text cancelledBy))
        , ("cashTaken", fmap (uncurry CashTaken) . load (pairOf text lost))
        , ("accountToFund", fmap (uncurry AccountToFund) . load (pairOf text lost))
        ]

theOutcome :: Way Outcome
theOutcome =
    cases
        ( \case
            Paid -> ("paid", nothing)
            Cancelled how -> ("cancelled", write cancelledBy how)
        )
        [ ("paid", none Paid)
        , ("cancelled", fmap Cancelled . load cancelledBy)
        ]

cancelledBy :: Way CancelledBy
cancelledBy =
    cases
        ( \case
            ByBuyer -> ("buyer", nothing)
            ByVote -> ("vote", nothing)
            BuyerGone how -> ("gone", write lost how)
        )
        [ ("buyer", none ByBuyer)
        , ("vote", none ByVote)
        , ("gone", fmap BuyerGone . load lost)
        ]

lost :: Way Lost
lost =
    cases
        ( \case
            LeftGroup -> ("left", nothing)
            RemovedFromGroup -> ("removed", nothing)
            NotAdminAnyMore -> ("notAdmin", nothing)
        )
        [("left", none LeftGroup), ("removed", none RemovedFromGroup), ("notAdmin", none NotAdminAnyMore)]

theWhy :: Way Why
theWhy =
    cases
        ( \case
            NotReadable -> ("notReadable", nothing)
            SawOther -> ("sawOther", nothing)
            RulesRefused (AppRefusal name detail) -> ("rules", write (pairOf text text) (name, detail))
        )
        [ ("notReadable", none NotReadable)
        , ("sawOther", none SawOther)
        , ("rules", fmap (RulesRefused . uncurry AppRefusal) . load (pairOf text text))
        ]
