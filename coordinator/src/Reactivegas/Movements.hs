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
) where

import Data.List (find, foldl', nub, sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import KelGroups.App (Change (..), Happening (..))
import KelGroups.Group (
    Action (signer),
    Group (lastTime, proposals),
    Move (..),
    Proposal (..),
    Stepped (..),
    advance,
    clockSkew,
    emptyGroup,
    moveOf,
    step,
 )
import KelGroups.Reading (Reading (..), Shown (..))
import Reactivegas.Json (decodeEvent)
import Reactivegas.Money (
    Event (..),
    Money (accounts, purchases),
    Pledge,
    Purchase (..),
    PurchaseId,
    applyChange,
    applyEvent,
    balance,
    consequences,
    noMoney,
 )
import Reactivegas.Money qualified as Money
import Reactivegas.Reading (Seen (..))

-- | How somebody stopped being what they were.
data Lost = LeftGroup | NotAdminAnyMore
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
      AccountToFund Text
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
    }
    deriving stock (Eq, Show)

-- | Both oldest first.
data History = History
    { movements :: [Movement]
    , over :: [Over]
    , replayed :: Money
    -- ^ The money the replay ends with: the same as the group as seen
    }
    deriving stock (Eq, Show)

{- | The history of the money of a group as a member reads it: the same walk
as the reading's, over the same actions, watching the accounts.
-}
history :: Seen -> History
history Seen{reading, time} =
    let (group, walked) =
            foldl' action (emptyGroup, History [] [] noMoney) (readShown reading)
        (later, timed) = waiting time (group, walked)
        (_, happened) = advance time later
        final = foldl' (changed time Nothing) timed happened
     in final
            { movements = reverse (movements final)
            , over = reverse (over final)
            }
  where
    action (group, sofar) (signed, given, shown) =
        let m = moveOf signed
            at = moveTime m
            who = Just (signer signed)
            (now, waited) = waiting at (group, sofar)
            stepped = step clockSkew now m
            before = foldl' (changed at who) waited (passed stepped)
            judged = case (shown, given) of
                (Counted, Just d)
                    | Right event <- decodeEvent d ->
                        signedEvent stepped (signer signed) at event before
                _ -> before
         in ( stepGroup stepped
            , foldl' (changed at who) judged (caused stepped)
            )

{- | Let the decisions that waited take effect, each at its own instant, up
to this time.
-}
waiting :: Integer -> (Group, History) -> (Group, History)
waiting t (group, sofar) = foldl' one (group, sofar) instants
  where
    instants =
        nub (sort [d | Proposal{due = Just d} <- proposals group, d <= t])
    one (g, h) d =
        let instant = max d (lastTime g)
            (g', happened) = advance instant g
         in (g'{lastTime = instant}, foldl' (changed instant Nothing) h happened)

-- | One change to the members.
changed :: Integer -> Maybe Text -> History -> Happening -> History
changed at who sofar happening =
    after{replayed = applyChange happening (replayed sofar)}
  where
    (after, _) =
        foldl' one (sofar, replayed sofar) $
            consequences happening (replayed sofar)
    one (h, money) (consequence, apply) =
        let money' = apply money
            lost = case change happening of
                Removed _ -> LeftGroup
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
                Money.AccountClosed k -> (moved (AccountToFund k), money')

-- | One event a member signed, and that counted.
signedEvent :: Stepped -> Text -> Integer -> Event -> History -> History
signedEvent stepped who at event sofar =
    case applyEvent (stepThreshold stepped) (stepView stepped) who event before of
        Left _ -> sofar
        Right after ->
            let moved c = moves at (Just who) c before after sofar
                gone c how =
                    maybe id (ended at (Just who) how) $
                        find ((== c) . purchaseId) (purchases before)
                cancelled c why =
                    gone c (Cancelled why) (moved (PurchaseCancelled c why))
             in ( case event of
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
                )
                    { replayed = after
                    }
  where
    before = replayed sofar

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
            Over purchaseId referente (reverse accepted <> reverse pending) at who how
                : over sofar
        }
