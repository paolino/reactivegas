{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Movements
Description : What moved the money, and the purchases that are over
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Nothing here is recorded anywhere: it is worked out from the history a
member reads, while it is replayed. The page and the command line both use
it, so they cannot tell two stories.
-}
module Reactivegas.Movements (
    History (..),
    Movement (..),
    Line (..),
    Cause (..),
    Over (..),
    Outcome (..),
    CancelledBy (..),
    Lost (..),
    history,
    historyFrom,
) where

import Data.List (find, foldl')
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import KelGroups.App (Change (..), Happening (change))
import Reactivegas.Money (
    Event (..),
    Money (accounts, purchases),
    Pledge (..),
    Purchase (..),
    PurchaseId,
    balance,
    consequences,
    noMoney,
 )
import Reactivegas.Money qualified as Money
import Reactivegas.Reading (Seen)
import Reactivegas.Supply (Buy, buyOf)
import Reactivegas.Supply qualified as Supply
import Reactivegas.Walk

-- | How somebody stopped being what they were.
data Lost = LeftGroup | RemovedFromGroup | NotAdminAnyMore
    deriving stock (Eq, Show)

-- | Why a purchase was cancelled.
data CancelledBy
    = ByBuyer
    | ByVote
    | -- | Whoever had opened it is gone, or no admin any more
      BuyerGone Lost
    deriving stock (Eq, Show)

-- | What happened to the money.
data Cause
    = Deposited
    | Withdrawn
    | Donated
    | -- | A share of the common fund to every member
      Shared
    | Pledged PurchaseId
    | PledgeChanged PurchaseId
    | PledgeRefused PurchaseId
    | PurchaseCancelled PurchaseId CancelledBy
    | -- | The cash box of an admin who is gone comes out of the common fund
      CashTaken Text Lost
    | -- | The account of a member who is gone goes to the common fund
      AccountToFund Text Lost
    deriving stock (Eq, Show)

-- | One account, or the common fund, in a movement.
data Line = Line
    { account :: Text
    , amount :: Integer
    , balanceAfter :: Integer
    }
    deriving stock (Eq, Show)

-- | One thing that moved money.
data Movement = Movement
    { movedAt :: Integer
    , movedBy :: Maybe Text
    -- ^ Who signed; nobody when a decision that was waiting took effect
    , cause :: Cause
    , entries :: [Line]
    }
    deriving stock (Eq, Show)

data Outcome = Paid | Cancelled CancelledBy
    deriving stock (Eq, Show)

-- | A purchase that is not open any more.
data Over = Over
    { overPurchase :: PurchaseId
    , boughtBy :: Text
    , shares :: [Pledge]
    -- ^ What each one paid, or got back when it was cancelled
    , overAt :: Integer
    , overBy :: Maybe Text
    , outcome :: Outcome
    , wasOf :: Maybe Buy
    -- ^ The producer, the offer and the orders, as they were
    }
    deriving stock (Eq, Show)

-- | Both oldest first.
data History = History
    { movements :: [Movement]
    , over :: [Over]
    , reordered :: [(PurchaseId, Text)]
    {- ^ Who changed their order after their pledge was accepted, and the buyer
    has not touched the pledge since
    -}
    , replayed :: Money
    -- ^ The money the replay ends with: the same as the group as seen
    }
    deriving stock (Eq, Show)

-- | The history of the money of a group as a member reads it.
history :: Seen -> History
history = historyFrom . walk

-- | The same, from steps already walked.
historyFrom :: [Step] -> History
historyFrom steps =
    let final = foldl' record (History [] [] [] noMoney) steps
        open = map purchaseId (purchases (replayed final))
     in final
            { movements = reverse (movements final)
            , over = reverse (over final)
            , reordered = reverse (filter ((`elem` open) . fst) (reordered final))
            }
  where
    -- what ends now takes with it what was known of it
    record sofar step@Step{known} =
        let next = follow sofar step
            (new, old) = splitAt (length (over next) - length (over sofar)) (over next)
         in next{over = [o{wasOf = buyOf (overPurchase o) known} | o <- new] <> old}
    follow sofar Step{at, by, before, after, what} =
        case what of
            Told happening ->
                (changed RemovedFromGroup at by happening before sofar){replayed = after}
            Quit happening ->
                (changed LeftGroup at by happening before sofar){replayed = after}
            Did who event ->
                settled event (signedEvent who at event before after sofar){replayed = after}
            Arranged who (Supply.PlaceOrder c _)
                | any (holds c who) (purchases before) ->
                    sofar{reordered = (c, who) : filter (/= (c, who)) (reordered sofar)}
            Arranged _ _ -> sofar
            Signed _ -> sofar

    holds c who p = purchaseId p == c && any ((== who) . pledgeMember) (accepted p)
    settled event h = case event of
        AcceptPledge u c -> h{reordered = filter (/= (c, u)) (reordered h)}
        CorrectPledge u c _ -> h{reordered = filter (/= (c, u)) (reordered h)}
        _ -> h

{- | What one change to the members did to the money. The first argument says
how a member who is gone went.
-}
changed ::
    Lost -> Integer -> Maybe Text -> Happening -> Money -> History -> History
changed went at who happening before sofar =
    fst $ foldl' one (sofar, before) $ consequences happening before
  where
    one (h, money) (consequence, apply) =
        let money' = apply money
            lost = case change happening of
                Removed _ -> went
                _ -> NotAdminAnyMore
            moved c = moves at who c money money' h
         in case consequence of
                Money.PurchaseDropped purchase ->
                    let why = BuyerGone lost
                     in ( ended at who (Cancelled why) purchase $
                            moved (PurchaseCancelled (purchaseId purchase) why)
                        , money'
                        )
                Money.CashWrittenOff k -> (moved (CashTaken k lost), money')
                Money.AccountClosed k -> (moved (AccountToFund k lost), money')

-- | What one event a member signed, and that counted, did to it.
signedEvent ::
    Text -> Integer -> Event -> Money -> Money -> History -> History
signedEvent who at event before after sofar =
    let moved c = moves at (Just who) c before after sofar
        gone c how =
            maybe id (ended at (Just who) how) $
                find ((== c) . purchaseId) (purchases before)
        cancelled c why =
            gone c (Cancelled why) (moved (PurchaseCancelled c why))
     in case event of
            Deposit _ _ -> moved Deposited
            Withdraw _ _ -> moved Withdrawn
            Donate _ -> moved Donated
            ShareOut _ -> moved Shared
            MakePledge _ c _ -> moved (Pledged c)
            CorrectPledge _ c _ -> moved (PledgeChanged c)
            RefusePledge _ c -> moved (PledgeRefused c)
            FailPurchase c -> cancelled c ByBuyer
            DenyPermission c -> cancelled c ByVote
            ClosePurchase c -> gone c Paid sofar
            _ -> sofar

-- | Record what differs in the accounts, newest first, if anything does.
moves :: Integer -> Maybe Text -> Cause -> Money -> Money -> History -> History
moves at who why before after sofar
    | null lines' = sofar
    | otherwise =
        sofar{movements = Movement at who why lines' : movements sofar}
  where
    lines' =
        [ Line k (now - was) now
        | k <- Map.keys (Map.union (accounts before) (accounts after))
        , let was = balance k (accounts before)
        , let now = balance k (accounts after)
        , now /= was
        ]

ended :: Integer -> Maybe Text -> Outcome -> Purchase -> History -> History
ended at who how Purchase{purchaseId, referente, accepted, pending} sofar =
    sofar
        { over =
            Over purchaseId referente (reverse accepted <> reverse pending) at who how Nothing
                : over sofar
        }
