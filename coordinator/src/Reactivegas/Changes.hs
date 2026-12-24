{- |
Module      : Reactivegas.Changes
Description : What changed under somebody's feet
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A buyer changes a pledge, or an admin stops counting, and the group as it
is now does not say so. It is read off the steps of the history.
-}
module Reactivegas.Changes (
    Changes (..),
    PledgeChange (..),
    changesOf,
) where

import Data.List (find, foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import KelGroups.Group (Group (groupRoster), Roster (..), silentMembers)
import KelGroups.Vote.Types (Verdict (Positive))
import Reactivegas.Money
import Reactivegas.Walk

-- | A pledge that somebody else changed.
data PledgeChange = PledgeChange
    { purchase :: PurchaseId
    , changedBy :: Text
    , was :: Integer
    , became :: Integer
    }
    deriving stock (Eq, Show)

data Changes = Changes
    { votedTotals :: Map PurchaseId Integer
    -- ^ What was accepted when the admins began voting on a purchase
    , votedWithout :: Map PurchaseId [Text]
    -- ^ The admins who did not count when its vote passed
    , pledgesChanged :: [PledgeChange]
    -- ^ The reader's, changed by another since the reader last signed
    }
    deriving stock (Eq, Show)

-- | What changed for this reader, from the steps of the history.
changesOf :: Text -> [Step] -> Changes
changesOf reader = snd . foldl' note (Map.empty, Changes Map.empty Map.empty [])
  where
    -- beside what is found, the questions asked about purchases
    note (asked, found) Step{group, before, after, what} =
        let (asked', found') = case what of
                Signed who
                    | who == reader -> (asked, found{pledgesChanged = []})
                Did who event -> signed asked found who before event
                _ -> (asked, found)
        in  (asked', noticed group before after found')

    signed asked found who money = \case
        OpenPurchase p -> (asked, forget p found)
        ClosePurchase p -> (asked, forget p found)
        FailPurchase p -> (asked, forget p found)
        DenyPermission p -> (asked, forget p found)
        AskBound q (ClosePermission p) -> (Map.insert q p asked, forget p found)
        CastBallot q _
            | Just p <- Map.lookup q asked ->
                ( asked
                , found
                    { votedTotals =
                        Map.insertWith (\_ first -> first) p (acceptedOn p money) (votedTotals found)
                    }
                )
        CorrectPledge u p v
            | u == reader
            , who /= reader
            , Just old <- pledgeOn p u money ->
                (asked, found{pledgesChanged = pledgesChanged found <> [PledgeChange p who old v]})
        _ -> (asked, found)

    forget p found =
        found
            { votedTotals = Map.delete p (votedTotals found)
            , votedWithout = Map.delete p (votedWithout found)
            }

    -- A vote that has just passed: who was not counted in it
    noticed g before after found =
        found{votedWithout = foldl' mark (votedWithout found) (passedIn after)}
      where
        mark without p
            | p `elem` passedIn before = without
            | otherwise = case filter (`elem` silentMembers g) (admins (groupRoster g)) of
                [] -> without
                silent -> Map.insert p silent without
        passedIn money =
            [ p
            | Authorization{authorizationTarget = ClosePermission p, authorizationVerdict = Positive} <-
                authorizations money
            ]

    collection p = find ((== p) . purchaseId) . purchases
    acceptedOn p = maybe 0 (sum . map pledgeAmount . accepted) . collection p
    pledgeOn p u money = do
        c <- collection p money
        pledgeAmount <$> find ((== u) . pledgeMember) (accepted c <> pending c)
