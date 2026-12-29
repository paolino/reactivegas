{- |
Module      : Reactivegas.Buying
Description : The whole application: the money, and what is bought
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Haskell form of the Lean module @Reactivegas.Buying@. The money rules and the
rules of "Reactivegas.Supply" side by side. They meet in one place: a purchase
is opened from a producer the members have on their list, what is known of it
goes when the purchase ends, and in a purchase by an offer an order and its
pledge are one thing: ordering pledges what the order comes to. From the last day
of a purchase nobody orders or pledges any more; its buyer can move that day later.
-}
module Reactivegas.Buying (
    Buying (..),
    nothingYet,
    Event (..),
    Refusal (..),
    applyChange,
    Judge,
    judgeOf,
    newestRules,
    applyEvent,
    applyWithRest,
) where

import Control.Monad (guard, unless, when)
import Data.Bifunctor (first)
import Data.List (find, sort)
import Data.Maybe (isJust)
import Data.Text (Text)
import KelGroups.App (Change (Removed), Happening (..))
import KelGroups.GroupView (GroupView, isMember)
import KelGroups.Vote.Types (Threshold)
import Numeric.Natural (Natural)
import Reactivegas.Money (Money, Pledge (..), Purchase (accepted, pending), PurchaseId, noMoney, purchaseId, purchases)
import Reactivegas.Money qualified as Money
import Reactivegas.Supply (Buy (buyBuyer, buyCloses), Name, Supply, noSupply)
import Reactivegas.Supply qualified as Supply

data Buying = Buying
    { money :: Money
    , supply :: Supply
    }
    deriving stock (Eq, Show)

nothingYet :: Buying
nothingYet = Buying noMoney noSupply

data Event
    = -- | Any event of the money rules but the opening of a purchase
      OfMoney Money.Event
    | OfSupply Supply.Event
    | {- | Open a purchase from a producer, by an offer or not, in answer to a
      request or not, with its last day to order and the day the goods arrive.
      Without a last day it is as earlier programs wrote it: read in groups that
      have it, never written, and not in the model
      -}
      OpenFrom PurchaseId Name (Maybe Name) (Maybe Name) (Maybe Integer) (Maybe Text)
    | -- | The buyer moves the last day later, or says one where there was none
      CloseOn PurchaseId Integer
    | {- | The buyer closes a purchase and says what the part of each came to.
      Only the rules where a pledge is the most a member pays know it
      -}
      Settle PurchaseId [(Text, Integer)]
    | {- | The same as earlier programs wrote it: the buyer accepts their own
      pledge too, and by an offer orders pledge, or are signed apart from the
      pledges as it was at first. Read in groups that have it, never written,
      and not in the model
      -}
      OpenBefore PurchaseId Name (Maybe Name) (Maybe Name) Bool
    deriving stock (Eq, Ord, Show)

data Refusal
    = MoneyRefused Money.Refusal
    | SupplyRefused Supply.Refusal
    | -- | A purchase was opened without saying from whom
      NoProducerNamed
    | -- | Money is pledged to this purchase by ordering
      OrderInstead
    | -- | The order is already that
      SameOrder
    | -- | The last day to order has passed
      OrdersClosed
    | -- | The day said as the last one has passed already
      DayPassed
    | -- | The last day only moves later
      DayNotLater
    | -- | What is pledged is changed only by whoever pledged it
      OnlyTheirOwn
    | -- | The pledge is already that
      SamePledge
    | -- | It takes a figure for each accepted pledge, and for nobody else
      FiguresMissing
    | -- | A part came to more than was pledged for it
      MoreThanPledged
    | -- | These rules close a purchase without figures
      NoFiguresYet
    | -- | Earlier programs wrote this, and these rules do not take it
      NoMoreTaken
    deriving stock (Eq, Ord, Show)

{- | The third version, where a pledge is the most a member pays (Lean
@foldMost@): only the member changes a pledge, which then waits for the buyer
again, and closing a purchase says what the part of each came to. The rest goes
back to them.
-}
applyWithRest :: Judge
applyWithRest time threshold view signer event b = case event of
    OfMoney (Money.CorrectPledge u c v) -> do
        unless (signer == u) (Left OnlyTheirOwn)
        when (maybe False (<= time) (buyCloses =<< Supply.buyOf c (supply b))) (Left OrdersClosed)
        when (isJust (boundOffer c b)) (Left OrderInstead)
        col <- purchase c
        let had = sum [pledgeAmount p | p <- accepted col <> pending col, pledgeMember p == u]
        when (v < 0) (Left (MoneyRefused Money.AmountNegative))
        when (v == had) (Left SamePledge)
        m <- first MoneyRefused (Money.hold view u c v (money b))
        pure b{money = m}
    OfMoney (Money.ClosePurchase _) -> Left FiguresMissing
    -- what earlier programs wrote and the model never had: an opening that lets
    -- orders and pledges part, one without a last day, a gift out of cash
    OpenBefore{} -> Left NoMoreTaken
    OpenFrom _ _ _ _ Nothing _ -> Left NoMoreTaken
    OfMoney (Money.DonateCash _) -> Left NoMoreTaken
    Settle c spent -> do
        closed <- applyEvent time threshold view signer (OfMoney (Money.ClosePurchase c)) b
        pledged <- accepted <$> purchase c
        unless (sort (map fst spent) == sort (map pledgeMember pledged)) (Left FiguresMissing)
        when (any ((< 0) . snd) spent) (Left (MoneyRefused Money.AmountNegative))
        left <- traverse (rest spent) pledged
        pure closed{money = Money.comeBack view signer left (money closed)}
    _ -> applyEvent time threshold view signer event b
  where
    purchase c =
        maybe (Left (MoneyRefused Money.NoSuchPurchase)) Right (find ((== c) . purchaseId) (purchases (money b)))
    rest spent (Pledge u v) = case lookup u spent of
        Just s | s <= v -> Right (Pledge u (v - s))
        Just _ -> Left MoreThanPledged
        Nothing -> Left FiguresMissing

-- | The offer of a purchase where ordering pledges.
boundOffer :: PurchaseId -> Buying -> Maybe Supply.Offer
boundOffer c b = do
    buy <- Supply.buyOf c (supply b)
    guard (Supply.buyBound buy)
    (`Supply.offerNamed` supply b) =<< Supply.buyOffer buy

-- | What one member's event does, signed at this time, or why it is refused.
type Judge = Integer -> Threshold -> GroupView -> Text -> Event -> Buying -> Either Refusal Buying

{- | The versions of the rules this program has. A group is on the one its admins
adopted, and what was signed before stays judged by the one of its time. The
first was tried out before any release: nothing is read of a group made with it.
-}
judgeOf :: Natural -> Maybe Judge
judgeOf = \case
    2 -> Just applyEvent
    3 -> Just applyWithRest
    _ -> Nothing

-- | The version that new groups are made with.
newestRules :: Natural
newestRules = 3

-- | The rules of the second version (Lean @fold@).
applyEvent :: Judge
applyEvent time threshold view signer event b = case event of
    OfMoney (Money.OpenPurchase _) -> Left NoProducerNamed
    OfMoney e -> do
        with <- goesWith e
        when (late e) (Left OrdersClosed)
        install (paidBy e) b{supply = with (supply b)} <$> ofMoney e
    OfSupply e@(Supply.PlaceOrder c ls) | Just offer <- boundTo c -> do
        s <- first SupplyRefused (Supply.step view signer e (supply b))
        when (tooLate c) (Left OrdersClosed)
        when (Just ls == orderOf c) (Left SameOrder)
        m <- first MoneyRefused (Money.hold view signer c (Supply.orderCost offer ls) (money b))
        pure (Buying m s)
    OfSupply e -> do
        s <- first SupplyRefused (Supply.step view signer e (supply b))
        -- in purchases of earlier programs, where an order is signed apart
        case e of
            Supply.PlaceOrder c _ -> when (tooLate c) (Left OrdersClosed)
            _ -> pure ()
        pure b{supply = s}
    OpenFrom c producer offer request closes arrives -> do
        when (maybe False (<= time) closes) (Left DayPassed)
        open id c producer offer request (isJust offer) closes arrives
    OpenBefore c producer offer request bound' ->
        open (Money.openedBefore c) c producer offer request bound' Nothing Nothing
    CloseOn c closes -> do
        first SupplyRefused $ do
            unless (isMember signer view) (Left Supply.SignerNotMember)
            buy <- maybe (Left Supply.NoSuchBuy) Right (Supply.buyOf c (supply b))
            unless (buyBuyer buy == signer) (Left Supply.SignerNotBuyer)
        when (closes <= time) (Left DayPassed)
        when (maybe False (>= closes) (lastDay c)) (Left DayNotLater)
        pure b{supply = Supply.onBuy c (\q -> q{buyCloses = Just closes}) (supply b)}
    Settle _ _ -> Left NoFiguresYet
  where
    open as c producer offer request pledging closes arrives = do
        first SupplyRefused (Supply.canOpen producer offer request (supply b))
        m <- as <$> ofMoney (Money.OpenPurchase c)
        pure (Buying m (Supply.opened signer c producer offer request pledging closes arrives (supply b)))
    lastDay c = buyCloses =<< Supply.buyOf c (supply b)
    tooLate = maybe False (<= time) . lastDay
    -- a member's pledge, and a change to one's own, the buyer's too, who could
    -- also refuse it: what others have there is the buyer's to correct
    late = \case
        Money.MakePledge _ c _ -> tooLate c
        Money.CorrectPledge u c _ -> tooLate c && signer == u
        Money.RefusePledge u c -> tooLate c && signer == u
        _ -> False
    boundTo c = boundOffer c b
    orderOf c = lookup signer . Supply.buyOrders =<< Supply.buyOf c (supply b)
    -- there an order goes with its money, and no money comes without an order
    goesWith = \case
        Money.MakePledge _ c _ | bound c -> Left OrderInstead
        Money.CorrectPledge u c v
            | bound c -> if v == 0 && accepts u c then Right (Supply.unordered u c) else Left OrderInstead
        Money.RefusePledge u c | bound c -> Right (Supply.unordered u c)
        _ -> Right id
    bound = isJust . boundTo
    accepts u c =
        or
            [ purchaseId p == c && any ((== u) . pledgeMember) (accepted p)
            | p <- purchases (money b)
            ]
    ofMoney e = first MoneyRefused (Money.applyEvent threshold view signer e (money b))
    paidBy = \case
        Money.ClosePurchase c -> Just c
        _ -> Nothing

-- | Install new money, and let go of what is known of purchases that ended.
install :: Maybe PurchaseId -> Buying -> Money -> Buying
install paid b m = Buying m (Supply.settle (isOpen m) paid (supply b))

isOpen :: Money -> PurchaseId -> Bool
isOpen m c = any ((== c) . purchaseId) (purchases m)

{- | What a change to the members does: to the money as the money rules say,
and to the votes about producers, judged again because who counts may have
changed (Lean @hook@).
-}
applyChange :: Happening -> Buying -> Buying
applyChange happening b =
    Buying m (Supply.sweep (after happening) (Supply.settle (isOpen m) Nothing left))
  where
    m = Money.applyChange happening (money b)
    left = case change happening of
        Removed k -> Supply.without k (supply b)
        _ -> supply b
