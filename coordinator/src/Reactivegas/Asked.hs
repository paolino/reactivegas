{- |
Module: Reactivegas.Asked
Description: Whose order the producer is asked for, and which pledges to put right

The producer is asked for an order only once its buyer has accepted a pledge
that covers it: what is missing would be paid by somebody outside the group's
books. Ordering pledges what the order comes to, so there is never anything to
put right, but in the purchases earlier programs opened: there an order and the
money for it are signed apart, and can differ. Every accepted pledge that is not
what its order comes to is told to the buyer, who alone can change it, because
paying spends the pledges and not the orders. More than the order can be left as
it is, once the buyer has set it so for that order: some share the delivery out
over the pledges.
-}
module Reactivegas.Asked (
    Asked (..),
    Uneven (..),
    asked,
    askedOf,
) where

import Data.Text (Text)
import Reactivegas.Money (Pledge (..), Purchase (..), PurchaseId)
import Reactivegas.Supply (Buy (..), Offer, Supply, buyOf, offerNamed, orderCost)

data Asked = Asked
    { covered :: [Text]
    -- ^ Whose order the producer is asked for
    , uneven :: [Uneven]
    -- ^ The accepted pledges to put right
    }
    deriving stock (Eq, Show)

data Uneven = Uneven
    { unevenMember :: Text
    , unevenCost :: Integer
    , unevenPledged :: Integer
    }
    deriving stock (Eq, Show)

{- | Of an open purchase, given the amounts its buyers set themselves; nothing
of one that is not by an offer.
-}
asked :: [(PurchaseId, Text)] -> Supply -> Purchase -> Maybe Asked
asked fixed supply Purchase{purchaseId, accepted} = do
    buy <- buyOf purchaseId supply
    offer <- (`offerNamed` supply) =<< buyOffer buy
    pure $ askedOf [who | (c, who) <- fixed, c == purchaseId] offer buy accepted

-- | The same from the accepted pledges, as they are or as they were.
askedOf :: [Text] -> Offer -> Buy -> [Pledge] -> Asked
askedOf fixed offer Buy{buyOrders} pledges =
    Asked
        { covered = [who | (who, ls) <- buyOrders, covers who (orderCost offer ls)]
        , uneven =
            [ Uneven who comesTo v
            | Pledge who v <- pledges
            , let comesTo = maybe 0 (orderCost offer) (lookup who buyOrders)
            , v /= comesTo
            , (v > 0 && v < comesTo) || who `notElem` fixed
            ]
        }
  where
    covers who comesTo = comesTo == 0 || or [v >= comesTo | Pledge k v <- pledges, k == who]
