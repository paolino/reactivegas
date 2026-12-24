{- |
Module      : Reactivegas.Changes
Description : What changed under somebody's feet
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A buyer changes a pledge, or an admin stops counting, and the group as it
is now does not say so. It is worked out from the actions the reader has
just read, played again in their order. Nothing is judged anew: an action
counts here exactly when it counted in the reading.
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
import KelGroups.App (AppRules (..))
import KelGroups.Group (
    Action (signer),
    Config (rulesVersion),
    Group (config, groupRoster),
    Move (moveTime),
    Roster (..),
    Stepped (..),
    advance,
    clockSkew,
    emptyGroup,
    moveOf,
    silentMembers,
    step,
 )
import KelGroups.Reading (Program (..), Reading (..), Shown (..))
import KelGroups.Vote.Types (Verdict (Positive))
import Reactivegas.Json (decodeEvent)
import Reactivegas.Money
import Reactivegas.Reading (Seen (..), moneyProgram)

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

data Played = Played
    { group :: Group
    , state :: Money
    , asked :: Map Text PurchaseId
    -- ^ The questions on purchases
    , found :: Changes
    }

changesOf :: Text -> Seen -> Changes
changesOf reader Seen{reading, time} =
    found (now (foldl' play start (readShown reading)))
  where
    start = Played emptyGroup noMoney Map.empty (Changes Map.empty Map.empty [])

    play played (action, given, shown) =
        case version moneyProgram (stepRules stepped) of
            Nothing -> played
            Just rules ->
                let before = told rules (passed stepped) (state played)
                    -- who counts once that time has passed, before the
                    -- signer comes back
                    instant = fst (advance (moveTime (moveOf action)) (group played))
                    closed = noticed instant (state played) before (found played)
                    event = case (shown, decodeEvent <$> given) of
                        (Counted, Just (Right e)) -> Just e
                        _ -> Nothing
                    judged =
                        either (const before) id $
                            maybe
                                (Right before)
                                (\d -> appJudge rules (stepThreshold stepped) (stepView stepped) who d before)
                                (event *> given)
                    after = told rules (caused stepped) judged
                    (asked', found') =
                        maybe (asked played, closed) (signed before (asked played) closed) event
                 in Played
                        { group = stepGroup stepped
                        , state = after
                        , asked = asked'
                        , found =
                            seenByReader $
                                noticed (stepGroup stepped) before after found'
                        }
      where
        stepped = step clockSkew (group played) (moveOf action)
        who = signer action
        seenByReader changes
            | who == reader = changes{pledgesChanged = []}
            | otherwise = changes

        signed money questions changes = \case
            OpenPurchase p -> (questions, forget p changes)
            ClosePurchase p -> (questions, forget p changes)
            FailPurchase p -> (questions, forget p changes)
            DenyPermission p -> (questions, forget p changes)
            AskBound q (ClosePermission p) -> (Map.insert q p questions, forget p changes)
            CastBallot q _
                | Just p <- Map.lookup q questions ->
                    ( questions
                    , changes
                        { votedTotals =
                            Map.insertWith (\_ first -> first) p (acceptedOn p money) (votedTotals changes)
                        }
                    )
            CorrectPledge u p v
                | u == reader
                , who /= reader
                , Just old <- pledgeOn p u money ->
                    ( questions
                    , changes{pledgesChanged = pledgesChanged changes <> [PledgeChange p who old v]}
                    )
            _ -> (questions, changes)

    -- What the time that has passed since the last action decides
    now played =
        case version moneyProgram (rulesVersion (config (group played))) of
            Nothing -> played
            Just rules ->
                let (later, happenings) = advance time (group played)
                    after = told rules happenings (state played)
                 in played{group = later, found = noticed later (state played) after (found played)}

    told rules happenings money = foldl' (flip (appChange rules)) money happenings

    forget p changes =
        changes
            { votedTotals = Map.delete p (votedTotals changes)
            , votedWithout = Map.delete p (votedWithout changes)
            }

    -- A vote that has just passed: who was not counted in it
    noticed g before after changes =
        changes{votedWithout = foldl' mark (votedWithout changes) (passedBy after)}
      where
        mark without p
            | p `elem` passedBy before = without
            | otherwise = case filter (`elem` silentMembers g) (admins (groupRoster g)) of
                [] -> without
                silent -> Map.insert p silent without
        passedBy money =
            [ p
            | Authorization{authorizationTarget = ClosePermission p, authorizationVerdict = Positive} <-
                authorizations money
            ]

    collection p = find ((== p) . purchaseId) . purchases
    acceptedOn p = maybe 0 (sum . map pledgeAmount . accepted) . collection p
    pledgeOn p u money = do
        c <- collection p money
        pledgeAmount <$> find ((== u) . pledgeMember) (accepted c <> pending c)
