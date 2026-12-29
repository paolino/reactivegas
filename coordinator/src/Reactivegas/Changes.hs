{- |
Module      : Reactivegas.Changes
Description : What changed under somebody's feet
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A buyer changes a pledge, an admin stops counting, a proposal stops, the
members choose an admin or the rules change, and the group as it is now does
not say so. It is read off the steps of the history.
-}
module Reactivegas.Changes (
    Changes (..),
    PledgeChange (..),
    Gone (..),
    Why (..),
    changesOf,
) where

import Data.List (find, foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import KelGroups.Group (
    Config,
    Group (acceptedKey, config, groupRoster, place, proposals),
    Mutation (..),
    Proposal (..),
    Roster (..),
    emptyGroup,
    presentAdmins,
 )
import KelGroups.GroupView (silentAdmins)
import KelGroups.Vote.State (ClosureRecord (..), Question (..), VoteState (closed, openQuestions))
import KelGroups.Vote.Types (Verdict (Positive))
import Reactivegas.Money
import Reactivegas.Waiting (Moot, moot)
import Reactivegas.Walk

-- | A pledge that somebody else changed or refused.
data PledgeChange = PledgeChange
    { purchase :: PurchaseId
    , changedBy :: Text
    , was :: Integer
    , became :: Integer
    , refused :: Bool
    -- ^ It was waiting, and was not accepted
    }
    deriving stock (Eq, Show)

-- | Why a proposal is open no more, when it did not take effect.
data Why
    = -- | Its proposer is not in the group any more
      ProposerGone Text
    | -- | Its proposer is no admin any more
      ProposerNotAdmin Text
    | -- | A choice of a new admin ends when an admin counts again
      AdminCounts Text
    | -- | Its proposer withdrew it
      WithdrawnBy Text
    | -- | It could change nothing any more
      Pointless Moot
    | NotDone
    deriving stock (Eq, Show)

-- | A proposal that is open no more and did not take effect.
data Gone = Gone
    { goneMutation :: Mutation
    , goneProposer :: Text
    , goneWhy :: Why
    }
    deriving stock (Eq, Show)

data Changes = Changes
    { votedTotals :: Map PurchaseId Integer
    -- ^ What was accepted when the admins began voting on a purchase
    , votedWithout :: Map PurchaseId [Text]
    -- ^ The admins who did not count when the vote that decided passed
    , pledgesChanged :: [PledgeChange]
    -- ^ The reader's, changed by another since the reader last signed
    , stopped :: [Gone]
    -- ^ Proposals that ended without effect since the reader last signed
    , chosen :: [Text]
    -- ^ Who the members chose as an admin since the reader last signed
    , rulesChanged :: Bool
    -- ^ Since the reader last signed
    }
    deriving stock (Eq, Show)

{- | What changed for this reader, from the steps of the history and the
group as it is now.
-}
changesOf :: Text -> Group -> [Step] -> Changes
changesOf reader now steps = since end Nothing Nothing now noted
  where
    none = Changes Map.empty Map.empty [] [] [] False
    -- beside what is found, the questions asked about purchases, and the
    -- group of the step before
    ((_, end), noted) = foldl' note ((Map.empty, emptyGroup), none) steps
    note ((asked, earlier), sofar) Step{by, withdrew, group, counted, before, after, what} =
        let (asked', found') = case what of
                Signed who
                    | who == reader ->
                        ( asked
                        , sofar{pledgesChanged = [], stopped = [], chosen = [], rulesChanged = False}
                        )
                Did who event -> signed asked sofar who before event
                _ -> (asked, sofar)
         in ( (asked', group)
            , since earlier by withdrew group (noticed counted before after (takenBack asked' before after found'))
            )

    -- what is different from one group to the next
    since old by withdrew new sofar
        -- whoever has just come in is told of nothing older
        | reader `notElem` members' old
        , reader `elem` members' new =
            sofar{pledgesChanged = [], stopped = [], chosen = [], rulesChanged = False}
        | otherwise =
            sofar
                { stopped = stopped sofar <> ended old by withdrew new
                , chosen = chosen sofar <> elected old new
                , rulesChanged =
                    rulesChanged sofar
                        || not (null (members' old)) && config old /= config new
                }
    members' = members . groupRoster
    admins' = admins . groupRoster
    open = map proposalId . proposals

    ended old by withdrew new =
        [ Gone mutation proposer reason
        | p@Proposal{proposalId, proposer, mutation} <- proposals old
        , proposalId `notElem` open new
        , Just reason <-
            [if withdrew == Just proposalId then Just (WithdrawnBy proposer) else fate old by new p]
        ]
    elected old new =
        [ x
        | Proposal{proposalId, mutation = Elect x} <- proposals old
        , proposalId `notElem` open new
        , x `notElem` admins' old
        , x `elem` admins' new
        ]
    fate old by new Proposal{proposer, mutation}
        -- it was pointless already, so it changed nothing
        | Just m <- moot old mutation = Just (Pointless m)
        | tookEffect new mutation = Nothing
        | proposer `notElem` members' new = Just (ProposerGone proposer)
        | Elect _ <- mutation
        , counted@(first : _) <- presentAdmins new =
            Just (AdminCounts (maybe first (\b -> if b `elem` counted then b else first) by))
        | Elect _ <- mutation = Just NotDone
        | proposer `notElem` admins' new = Just (ProposerNotAdmin proposer)
        | otherwise = Just NotDone
    tookEffect g = \case
        Remove x -> x `notElem` members' g
        Grant x -> x `elem` admins' g
        Elect x -> x `elem` admins' g
        Revoke x -> x `notElem` admins' g
        Configure c -> config g == (c :: Config)
        MoveTo a k -> place g == Just a && acceptedKey g == k
        Accept k -> acceptedKey g == k

    signed asked found who money = \case
        OpenPurchase p -> (asked, forget p found)
        ClosePurchase p -> (asked, forget p found)
        FailPurchase p -> (asked, forget p found)
        DenyPermission p -> (asked, forget p found)
        AskBound q (ClosePermission p) ->
            (Map.insert q (p, Map.lookup p (votedTotals found)) asked, askedAgain p found)
        CastBallot q _
            | Just (p, _) <- Map.lookup q asked ->
                ( asked
                , found
                    { votedTotals =
                        Map.insertWith (\_ first -> first) p (acceptedOn p money) (votedTotals found)
                    }
                )
        CorrectPledge u p v
            | u == reader
            , who /= reader
            , Just old <- pledgeOn p u money
            , -- a buyer can also leave it as it is, for the order it is for
              old /= v ->
                (asked, found{pledgesChanged = pledgesChanged found <> [PledgeChange p who old v False]})
        RefusePledge u p
            | u == reader
            , who /= reader
            , Just old <- pledgeOn p u money ->
                (asked, found{pledgesChanged = pledgesChanged found <> [PledgeChange p who old 0 True]})
        _ -> (asked, found)

    forget p found =
        found
            { votedTotals = Map.delete p (votedTotals found)
            , votedWithout = Map.delete p (votedWithout found)
            }

    -- a second vote leaves the first answer, and who was left out of it, until
    -- it gives its own
    askedAgain p found = found{votedTotals = Map.delete p (votedTotals found)}

    -- A question that is over without an answer decided nothing: what was voted
    -- before it was asked is told again, and nothing if nothing was
    takenBack asked before after found = foldl' again found over
      where
        over =
            [ (p, told)
            | r <- closed (votes after)
            , not (votesDecided (closureCause r))
            , let q = closureQuestionId r
            , q `notElem` map closureQuestionId (closed (votes before))
            , Just (p, told) <- [Map.lookup q asked]
            , -- still about this opening of the purchase
            lookup q (bindings before) == Just (ClosePermission p)
            , any ((== p) . purchaseId) (purchases after)
            ]
        again sofar (p, told) = sofar{votedTotals = Map.alter (const told) p (votedTotals sofar)}

    -- A question just answered: who was not counted in it, told in place of
    -- whatever an earlier answer about the same purchase said
    noticed view before after found =
        found{votedWithout = foldl' mark (votedWithout found) answered}
      where
        known = map authorizationQuestion (authorizations before)
        answered =
            [ (q, p, verdict)
            | Authorization q (ClosePermission p) verdict <- authorizations after
            , q `notElem` known
            ]
        mark without (q, p, verdict) =
            case filter (`notElem` votersOn q) (silentAdmins view) of
                silent@(_ : _)
                    | verdict == Positive -> Map.insert p silent without
                _ -> Map.delete p without
        -- the ballots of this question alone
        votersOn i =
            concat
                [ questionAssents q <> questionDissents q
                | Just q <- [lookup i (openQuestions (votes before))]
                ]

    collection p = find ((== p) . purchaseId) . purchases
    acceptedOn p = maybe 0 (sum . map pledgeAmount . accepted) . collection p
    pledgeOn p u money = do
        c <- collection p money
        pledgeAmount <$> find ((== u) . pledgeMember) (accepted c <> pending c)
