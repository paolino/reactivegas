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
    noChanges,
    changesOn,
    changesNow,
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
import KelGroups.Vote.Types (ClosureCause (Renounced), Verdict (Positive))
import Reactivegas.Money
import Reactivegas.Supply qualified as Supply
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
    { votedWithout :: Map PurchaseId [Text]
    {- ^ The admins who did not count when the vote that decided passed; a
    second vote leaves them until it decides
    -}
    , takenBack :: Map PurchaseId Text
    {- ^ Who took back the latest vote asked about a purchase, until another is
    asked: whoever was about to vote finds it gone
    -}
    , pledgesChanged :: [PledgeChange]
    {- ^ The reader's, changed by another since the reader last signed. One that was
    refused or taken out whole stays until the reader pledges there again: they
    may have signed something else without having seen it
    -}
    , stopped :: [Gone]
    -- ^ Proposals that ended without effect since the reader last signed
    , chosen :: [Text]
    -- ^ Who was made an admin since the reader last signed
    , rulesChanged :: Bool
    -- ^ Since the reader last signed
    }
    deriving stock (Eq, Show)

{- | What changed for this reader, from the steps of the history and the
group as it is now.
-}
changesOf :: Text -> Group -> [Step] -> Changes
changesOf reader now = changesNow reader now . changesOn reader (emptyGroup, noChanges)

-- | What is found before anything has happened.
noChanges :: Changes
noChanges = Changes Map.empty Map.empty [] [] [] False

-- | With the group as it is now, which time alone may have changed.
changesNow :: Text -> Group -> (Group, Changes) -> Changes
changesNow reader now (earlier, noted) = since reader earlier Nothing Nothing now noted

{- | What changed, a step at a time, with the group after the last one: a reader
who keeps both goes on with what is signed later.
-}
changesOn :: Text -> (Group, Changes) -> [Step] -> (Group, Changes)
changesOn reader = foldl' note
  where
    note (earlier, sofar) Step{by, withdrew, group, counted, before, after, what} =
        let found = case what of
                Signed who
                    | who == reader ->
                        sofar{pledgesChanged = filter ((== 0) . became) (pledgesChanged sofar), stopped = [], chosen = [], rulesChanged = False}
                Arranged who (Supply.PlaceOrder p _) | who == reader -> again p sofar
                Did who event -> signed sofar who before event
                Closed _ p _ -> forget p sofar
                _ -> sofar
         in (group, since reader earlier by withdrew group (noticed counted before after found))

    signed found who money = \case
        OpenPurchase p -> forget p found
        ClosePurchase p -> forget p found
        FailPurchase p -> forget p found
        DenyPermission p -> forget p found
        MakePledge u p _ | u == reader -> again p found
        CorrectPledge u p v
            | u == reader
            , who /= reader
            , Just old <- pledgeOn p u money
            , -- a buyer can also leave it as it is, for the order it is for
              old /= v ->
                found{pledgesChanged = pledgesChanged found <> [PledgeChange p who old v False]}
        RefusePledge u p
            | u == reader
            , who /= reader
            , Just old <- pledgeOn p u money ->
                found{pledgesChanged = pledgesChanged found <> [PledgeChange p who old 0 True]}
        _ -> found

    forget p found = (again p found){votedWithout = Map.delete p (votedWithout found), takenBack = Map.delete p (takenBack found)}

    again p found = found{pledgesChanged = filter ((/= p) . purchase) (pledgesChanged found)}

    -- A question just answered: who was not counted in it, told in place of
    -- whatever an earlier answer about the same purchase said
    noticed view before after found =
        found
            { votedWithout = foldl' mark (votedWithout found) answered
            , takenBack = foldr Map.delete (Map.fromList renounced <> takenBack found) asked
            }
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
        renounced =
            [ (p, questionProposer (closureQuestion r))
            | r <- closed (votes after)
            , closureCause r == Renounced
            , closureQuestionId r `notElem` map closureQuestionId (closed (votes before))
            , Just (ClosePermission p) <- [lookup (closureQuestionId r) (bindings before)]
            ]
        asked =
            [ p
            | (q, ClosePermission p) <- bindings after
            , q `elem` map fst (openQuestions (votes after))
            ]
        -- the ballots of this question alone
        votersOn i =
            concat
                [ questionAssents q <> questionDissents q
                | Just q <- [lookup i (openQuestions (votes before))]
                ]

    pledgeOn p u money = do
        c <- find ((== p) . purchaseId) (purchases money)
        pledgeAmount <$> find ((== u) . pledgeMember) (accepted c <> pending c)

-- | What is different from one group to the next.
since :: Text -> Group -> Maybe Text -> Maybe Text -> Group -> Changes -> Changes
since reader old by withdrew new sofar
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
  where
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
        | Proposal{proposalId, mutation} <- proposals old
        , proposalId `notElem` open new
        , Just x <- [madeAdmin mutation]
        , x `notElem` admins' old
        , x `elem` admins' new
        ]
    madeAdmin = \case
        Elect x -> Just x
        Grant x -> Just x
        _ -> Nothing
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
