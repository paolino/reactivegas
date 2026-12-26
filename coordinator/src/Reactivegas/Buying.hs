{- |
Module      : Reactivegas.Buying
Description : The whole application: the money, and what is bought
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Haskell form of the Lean module @Reactivegas.Buying@. The money rules and the
rules of "Reactivegas.Supply" side by side. They meet in one place: a purchase
is opened from a producer the members have on their list, and what is known of
it goes when the purchase ends.
-}
module Reactivegas.Buying (
    Buying (..),
    nothingYet,
    Event (..),
    Refusal (..),
    applyChange,
    applyEvent,
) where

import Data.Bifunctor (first)
import Data.Text (Text)
import KelGroups.App (Change (Removed), Happening (..))
import KelGroups.GroupView (GroupView)
import KelGroups.Vote.Types (Threshold)
import Reactivegas.Money (Money, PurchaseId, noMoney, purchaseId, purchases)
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
    deriving stock (Eq, Ord, Show)

data Refusal
    = MoneyRefused Money.Refusal
    | SupplyRefused Supply.Refusal
    | -- | A purchase was opened without saying from whom
      NoProducerNamed
    deriving stock (Eq, Ord, Show)

-- | What one member's event does, or why it is refused (Lean @fold@).
applyEvent ::
    Threshold -> GroupView -> Text -> Event -> Buying -> Either Refusal Buying
applyEvent threshold view signer event b = case event of
    OfMoney (Money.OpenPurchase _) -> Left NoProducerNamed
    OfMoney e -> install (paidBy e) b <$> ofMoney e
    OfSupply e -> do
        s <- first SupplyRefused (Supply.step view signer e (supply b))
        pure b{supply = s}
    OpenFrom c producer offer request -> do
        first SupplyRefused (Supply.canOpen producer offer request (supply b))
        m <- ofMoney (Money.OpenPurchase c)
        pure (Buying m (Supply.opened signer c producer offer request (supply b)))
  where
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
