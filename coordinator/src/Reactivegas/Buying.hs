{- |
Module      : Reactivegas.Buying
Description : The whole application: the money, and what is bought
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Haskell form of the Lean module @Reactivegas.Buying@. The money rules and the
rules of "Reactivegas.Supply" side by side. They meet in one place: a purchase
is opened from a producer the members have on their list, what is known of it
goes when the purchase ends, and in a purchase by an offer an order and its
pledge are one thing: ordering pledges what the order comes to.
-}
module Reactivegas.Buying (
    Buying (..),
    nothingYet,
    Event (..),
    Refusal (..),
    applyChange,
    applyEvent,
) where

import Control.Monad (guard, when)
import Data.Bifunctor (first)
import Data.Maybe (isJust)
import Data.Text (Text)
import KelGroups.App (Change (Removed), Happening (..))
import KelGroups.GroupView (GroupView)
import KelGroups.Vote.Types (Threshold)
import Reactivegas.Money (Money, Pledge (pledgeMember), Purchase (accepted), PurchaseId, noMoney, purchaseId, purchases)
import Reactivegas.Money qualified as Money
import Reactivegas.Supply (Name, Supply, noSupply)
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
      request or not
      -}
      OpenFrom PurchaseId Name (Maybe Name) (Maybe Name)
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
    deriving stock (Eq, Ord, Show)

-- | What one member's event does, or why it is refused (Lean @fold@).
applyEvent ::
    Threshold -> GroupView -> Text -> Event -> Buying -> Either Refusal Buying
applyEvent threshold view signer event b = case event of
    OfMoney (Money.OpenPurchase _) -> Left NoProducerNamed
    OfMoney e -> do
        with <- goesWith e
        install (paidBy e) b{supply = with (supply b)} <$> ofMoney e
    OfSupply e@(Supply.PlaceOrder c ls) | Just offer <- boundTo c -> do
        s <- first SupplyRefused (Supply.step view signer e (supply b))
        when (Just ls == orderOf c) (Left SameOrder)
        m <- first MoneyRefused (Money.hold view signer c (Supply.orderCost offer ls) (money b))
        pure (Buying m s)
    OfSupply e -> do
        s <- first SupplyRefused (Supply.step view signer e (supply b))
        pure b{supply = s}
    OpenFrom c producer offer request -> open id c producer offer request (isJust offer)
    OpenBefore c producer offer request bound' -> open (Money.openedBefore c) c producer offer request bound'
  where
    open as c producer offer request pledging = do
        first SupplyRefused (Supply.canOpen producer offer request (supply b))
        m <- as <$> ofMoney (Money.OpenPurchase c)
        pure (Buying m (Supply.opened signer c producer offer request pledging (supply b)))
    -- the offer of a purchase where ordering pledges
    boundTo c = do
        buy <- Supply.buyOf c (supply b)
        guard (Supply.buyBound buy)
        (`Supply.offerNamed` supply b) =<< Supply.buyOffer buy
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
