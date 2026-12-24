{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Report
Description : A group as a page of text
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause
-}
module Reactivegas.Report (
    report,
    describe,
    ago,
) where

import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Address (addressText)
import KelGroups.Group (
    Config (..),
    Group (..),
    Mutation (..),
    Proposal (..),
    Roster (..),
    ThresholdRule (..),
    silentMembers,
 )
import KelGroups.Vote.State (Question (..), VoteState (..))
import KelGroups.Vote.Types (Verdict (..))
import Reactivegas.Amount (showAmount)
import Reactivegas.Money
import Reactivegas.Reading (NotCounted (..), Seen (..), reason)

-- | The whole group as seen, with the reader's names for its members.
report :: (Text -> Text) -> Seen -> [Text]
report name Seen{latest = g, money = m, time = now, notCounted} =
    concat
        [ section "Members" (map member (members (groupRoster g)))
        , section "Common fund" [money (commonFund m) <> negative]
        , section "Purchases" (map purchase (purchases m))
        , section "Shares of the common fund" shares
        , section "Proposals" (map proposal (proposals g))
        , section "Recorded and not counted" (map wrong notCounted)
        , section "Rules" (rules (config g))
        ]
  where
    section _ [] = []
    section title rows = title : map ("  " <>) rows <> [""]
    money = T.pack . showAmount
    wrong NotCounted{by, at, why} = name by <> ", " <> ago (max 0 (now - at)) <> " ago: " <> reason why
    negative
        | stalled m = "  (negative: no money goes out until a donation)"
        | otherwise = ""
    member x =
        T.unwords . filter (not . T.null) $
            [ T.justifyLeft 14 ' ' (name x)
            , T.justifyRight 10 ' ' (money (balance x (accounts m)))
            , if x `elem` admins (groupRoster g) then "admin" else ""
            , if x `elem` admins (groupRoster g) || balance x (cashBoxes m) /= 0
                then "holds cash " <> money (balance x (cashBoxes m))
                else ""
            , if x `elem` silentMembers g then "(silent)" else ""
            ]
    purchase c =
        T.intercalate "\n    " $
            (purchaseId c <> ", opened by " <> name (referente c) <> ": " <> status c)
                : [name u <> " " <> money v | Pledge u v <- accepted c]
                    <> [ name u <> " " <> money v <> " (waiting to be accepted)"
                       | Pledge u v <- pending c
                       ]
    status c
        | permitted c = "ready to be paid"
        -- a yes stands over an earlier no, and a question asked again over it
        | Positive `elem` answers = verdict Positive
        | Just q <- open (ClosePermission (purchaseId c)) = "voting, " <> tally q
        | Negative `elem` answers = verdict Negative
        | otherwise = "collecting pledges"
      where
        answers =
            [ authorizationVerdict a
            | a <- authorizations m
            , authorizationTarget a == ClosePermission (purchaseId c)
            ]
    shares =
        [ money w <> " to each member: voting, " <> tally q
        | (i, q) <- openQuestions (votes m)
        , Just (EqualShare w) <- [lookup i (bindings m)]
        ]
            <> [ money w <> " to each member: " <> verdict (authorizationVerdict a)
               | a <- authorizations m
               , EqualShare w <- [authorizationTarget a]
               ]
    open t =
        lookup' ((== Just t) . (`lookup` bindings m) . fst) (openQuestions (votes m))
            >>= Just . snd
    lookup' f xs = case filter f xs of
        x : _ -> Just x
        [] -> Nothing
    verdict = \case
        Positive -> "the vote said yes"
        Negative -> "the vote said no"
        Open -> "voting"
    tally q =
        "yes: "
            <> voters (questionAssents q)
            <> ", no: "
            <> voters (questionDissents q)
    voters [] = "nobody"
    voters xs = T.intercalate ", " (map name xs)
    proposal Proposal{proposalId, proposer, mutation, approvals, due} =
        T.take 10 proposalId
            <> "  "
            <> describe name mutation
            <> ", proposed by "
            <> name proposer
            <> ", approved by "
            <> voters approvals
            <> case due of
                Nothing -> ""
                Just t ->
                    ", takes effect in "
                        <> ago (max 0 (t - now))
                        <> " unless someone silent signs"

rules :: Config -> [Text]
rules Config{silence, wait, threshold} =
    [ "a purchase needs " <> part threshold <> " of the active admins"
    , "an admin is silent after " <> ago silence <> " without signing"
    , "a decision that passes only because someone is silent waits " <> ago wait
    ]
  where
    part = \case
        MoreThan a b -> "more than " <> fraction a b
        AtLeast a b -> "at least " <> fraction a b
    fraction a b = T.pack (show a <> "/" <> show b)

-- | A proposed change as a phrase.
describe :: (Text -> Text) -> Mutation -> Text
describe name = \case
    Remove x -> "remove " <> name x
    Grant x -> "make " <> name x <> " an admin"
    Revoke x -> "end the admin role of " <> name x
    Elect x -> "choose " <> name x <> " as the new admin"
    Configure c -> "change the rules (" <> T.intercalate "; " (rules c) <> ")"
    MoveTo there -> "move the group to " <> addressText there

-- | A number of seconds in the largest units that fit.
ago :: Integer -> Text
ago s = case [(n, u) | (k, u) <- units, let n = s `div` k, n > 0] of
    [] -> "less than a minute"
    _ -> T.unwords . take 2 $ go s units
  where
    units = [(86400, "day"), (3600, "hour"), (60, "minute")]
    go _ [] = []
    go r ((k, u) : us)
        | r >= k = plural (r `div` k) u : go (r `mod` k) us
        | otherwise = go r us
    plural n u = T.pack (show n) <> " " <> u <> if n == 1 then "" else "s"
