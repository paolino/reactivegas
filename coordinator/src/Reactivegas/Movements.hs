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
import KelGroups.App (Change (..), Happening (Happening, change))
import KelGroups.Group (Roster (members), groupRoster)
import KelGroups.GroupView (isMember)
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
import Reactivegas.Supply (Buy (buyOrders), buyOf)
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
    , strangers :: [Text]
    {- ^ Whose pledges came back to the common fund because they are members no
    more
    -}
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
    , toFund :: [Text]
    -- ^ Who got nothing back, being a member no more: it went to the common fund
    , wasOf :: Maybe Buy
    -- ^ The producer, the offer and the orders, as they were
    , wasFixed :: [Text]
    -- ^ Whose amount the buyer had set themselves
    }
    deriving stock (Eq, Show)

-- | Both oldest first.
data History = History
    { movements :: [Movement]
    , over :: [Over]
    , fixed :: [(PurchaseId, Text)]
    {- ^ Whose accepted pledge is an amount the buyer set themselves, with the
    order as it still is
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
     in final
            { movements = reverse (movements final)
            , over = reverse (over final)
            , fixed = reverse (fixed final)
            }
  where
    -- what ends now takes with it what was known of it
    record sofar step@Step{known} =
        let next = follow sofar step
            (new, old) = splitAt (length (over next) - length (over sofar)) (over next)
         in next
                { over =
                    [ o{wasOf = buyOf (overPurchase o) known, wasFixed = [who | (c, who) <- fixed sofar, c == overPurchase o]}
                    | o <- new
                    ]
                        <> old
                , -- a purchase opened later by the same name starts anew
                  fixed = filter (\(c, _) -> any ((== c) . purchaseId) (purchases (replayed next))) (fixed next)
                }
    follow sofar Step{at, by, group, before = earlier, after, known, what} =
        case what of
            Told happening ->
                (changed RemovedFromGroup at by happening earlier sofar){replayed = after}
            Quit happening ->
                (changed LeftGroup at by happening earlier sofar){replayed = after}
            Did who event ->
                settled earlier event (signedEvent (members (groupRoster group)) who at event earlier after sofar){replayed = after}
            Arranged who (Supply.PlaceOrder c ls)
                | Just ls /= (lookup who . buyOrders =<< buyOf c known) -> loose c who sofar
            Arranged _ _ -> sofar
            Signed _ -> sofar

    holds c who p = purchaseId p == c && any ((== who) . pledgeMember) (accepted p)
    loose c who h = h{fixed = filter (/= (c, who)) (fixed h)}
    settled before event h = case event of
        AcceptPledge u c -> loose c u h
        -- only the buyer changes an accepted one
        CorrectPledge u c _ | any (holds c u) (purchases before) -> (loose c u h){fixed = (c, u) : fixed (loose c u h)}
        _ -> h

{- | What one change to the members did to the money. The first argument says
how a member who is gone went.
-}
changed ::
    Lost -> Integer -> Maybe Text -> Happening -> Money -> History -> History
changed went at who happening@(Happening _ view _ _) earlier sofar =
    fst $ foldl' one (sofar, earlier) $ consequences happening earlier
  where
    one (h, money) (consequence, apply) =
        let money' = apply money
            lost = case change happening of
                Removed _ -> went
                _ -> NotAdminAnyMore
            movedFor orphans c = moves at who c orphans money money' h
            moved = movedFor []
         in case consequence of
                Money.PurchaseDropped purchase ->
                    let why = BuyerGone lost
                        orphans = [u | u <- pledgers purchase, not (isMember u view)]
                     in ( ended at who (Cancelled why) orphans purchase $
                            movedFor orphans (PurchaseCancelled (purchaseId purchase) why)
                        , money'
                        )
                Money.CashWrittenOff k -> (moved (CashTaken k lost), money')
                Money.AccountClosed k -> (moved (AccountToFund k lost), money')

-- | What one event a member signed, and that counted, did to it.
signedEvent ::
    [Text] -> Text -> Integer -> Event -> Money -> Money -> History -> History
signedEvent present who at event earlier after sofar =
    let movedFor orphans c = moves at (Just who) c orphans earlier after sofar
        moved = movedFor []
        found c = find ((== c) . purchaseId) (purchases earlier)
        gone c how orphans =
            maybe id (ended at (Just who) how orphans) (found c)
        cancelled c why =
            let orphans = stranger (maybe [] pledgers (found c))
             in gone c (Cancelled why) orphans (movedFor orphans (PurchaseCancelled c why))
        stranger = filter (`notElem` present)
     in case event of
            Deposit _ _ -> moved Deposited
            Withdraw _ _ -> moved Withdrawn
            Donate _ -> moved Donated
            ShareOut _ -> moved Shared
            MakePledge _ c _ -> moved (Pledged c)
            CorrectPledge u c _ -> movedFor (stranger [u]) (PledgeChanged c)
            RefusePledge u c -> movedFor (stranger [u]) (PledgeRefused c)
            FailPurchase c -> cancelled c ByBuyer
            DenyPermission c -> cancelled c ByVote
            ClosePurchase c -> gone c Paid [] sofar
            _ -> sofar

-- | Who has money in a purchase.
pledgers :: Purchase -> [Text]
pledgers Purchase{accepted, pending} = map pledgeMember (accepted <> pending)

-- | Record what differs in the accounts, newest first, if anything does.
moves :: Integer -> Maybe Text -> Cause -> [Text] -> Money -> Money -> History -> History
moves at who why orphans earlier after sofar
    | null lines' = sofar
    | otherwise =
        sofar{movements = Movement at who why lines' orphans : movements sofar}
  where
    lines' =
        [ Line k (now - was) now
        | k <- Map.keys (Map.union (accounts earlier) (accounts after))
        , let was = balance k (accounts earlier)
        , let now = balance k (accounts after)
        , now /= was
        ]

ended :: Integer -> Maybe Text -> Outcome -> [Text] -> Purchase -> History -> History
ended at who how orphans Purchase{purchaseId, referente, accepted, pending} sofar =
    sofar
        { over =
            Over purchaseId referente (reverse accepted <> reverse pending) at who how orphans Nothing []
                : over sofar
        }
