{- |
Module      : Reactivegas.Waiting
Description : What a vote still lacks, and what a proposal can no longer do
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Read off the group as it is, so that the page and the command line can say
it to whoever is waiting.
-}
module Reactivegas.Waiting (
    Lacking (..),
    Shortfall (..),
    lacking,
    lackingIn,
    Moot (..),
    moot,
    electionTime,
    electionsStall,
    othersDecide,
    approvalsMissing,
) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import KelGroups.Group (
    Config (silence, threshold, wait),
    Group (config),
    Mutation (..),
    Proposal (..),
    clockSkew,
    electorate,
    majority,
    presentAdmins,
    presentMembers,
    thresholdOf,
    viewOf,
 )
import KelGroups.GroupView (GroupView, admins, hasAdmin, isMember, silentAdmins)
import KelGroups.Vote.State (Question (..))
import KelGroups.Vote.Types (Threshold)

-- | What an open vote lacks.
data Lacking = Lacking
    { missing :: Maybe Integer
    -- ^ How many more yes; unknown while no admin counts
    , toVote :: [Text]
    -- ^ The admins who count and have not voted
    , uncounted :: [Text]
    -- ^ The silent admins who have not voted: the number needed leaves them out
    , silentCounted :: [Text]
    -- ^ The silent admins who have voted, and go on counting
    , shortfall :: Maybe Shortfall
    -- ^ Why the admins who count and have not voted are not enough
    }
    deriving stock (Eq, Show)

-- | Why more yes are missing than the admins who have not voted can give.
data Shortfall
    = -- | It cannot pass unless one of these changes their no
      NoHolds [Text]
    | -- | These are silent and have not voted, and can still come back and say yes
      SilentCanReturn [Text]
    deriving stock (Eq, Show)

lacking :: Group -> Question -> Lacking
lacking g = lackingIn (thresholdOf (threshold (config g))) (viewOf g)

{- | The same, of a question under this rule, among these members. Ballots are
counted as the verdict counts them: every one that was cast, and the number
needed is that of the admins who are not silent or have voted.
-}
lackingIn :: Threshold -> GroupView -> Question -> Lacking
lackingIn rule view Question{questionAssents, questionDissents} =
    Lacking
        { missing
        , toVote
        , uncounted
        , silentCounted
        , shortfall =
            if maybe False (> size toVote) missing
                then Just (if best < needed (counted <> uncounted) then NoHolds noes else SilentCanReturn uncounted)
                else Nothing
        }
  where
    present = admins view
    silent = silentAdmins view
    voted = (`elem` (questionAssents <> questionDissents))
    silentCounted = filter voted silent
    uncounted = filter (not . voted) silent
    counted = present <> silentCounted
    toVote = filter (not . voted) present
    yes = size questionAssents
    -- while every admin is silent nothing is decided, whatever was cast
    missing = if null present then Nothing else Just (max 0 (needed counted - yes))
    -- the most that can be had while nobody changes a no: whoever has not
    -- voted says yes, the silent ones too
    best = yes + size toVote + size uncounted
    noes = filter (`elem` (present <> silent)) questionDissents
    needed franchise = fromIntegral (rule (fromIntegral (length franchise)))
    size = fromIntegral . length

{- | The seconds members have to approve an election, counted from the last
thing done by the one proposed, who must still be counting when the wait ends:
the silence less the wait and 'clockSkew'.
-}
electionTime :: Integer -> Integer -> Integer
electionTime silencePeriod waitPeriod = silencePeriod - waitPeriod - clockSkew

{- | With these periods nothing of that time is left: an election never takes
effect unless the one proposed does something while it waits.
-}
electionsStall :: Config -> Bool
electionsStall c = electionTime (silence c) (wait c) <= 0

-- | Why a proposal can change nothing any more.
data Moot
    = NotAMemberAnyMore Text
    | NotAnAdminAnyMore Text
    | AnAdminAlready Text
    deriving stock (Eq, Show)

moot :: Group -> Mutation -> Maybe Moot
moot g = \case
    Remove x -> gone x
    Grant x -> gone x `orElse` already x
    Elect x -> gone x `orElse` already x
    Revoke x
        | isAdmin' x -> Nothing
        | otherwise -> gone x `orElse` Just (NotAnAdminAnyMore x)
    Configure _ -> Nothing
    MoveTo{} -> Nothing
    Accept _ -> Nothing
  where
    view = viewOf g
    isAdmin' x = hasAdmin x view
    gone x = if isMember x view then Nothing else Just (NotAMemberAnyMore x)
    already x = if isAdmin' x then Just (AnAdminAlready x) else Nothing
    orElse a b = a <|> b

{- | Whether this proposal is about its reader and leaves them no say in it:
an admin does not judge their own removal once others can.
-}
othersDecide :: Text -> Group -> Proposal -> Bool
othersDecide reader g p =
    mutation p `elem` [Remove reader, Revoke reader]
        && reader `notElem` electorate g p

{- | How many more approvals a proposal needs of those who are there. With silent
admins it then waits the time the group has set; without, it takes effect. The
proposer's own counts only where nobody else is there.
-}
approvalsMissing :: Group -> Proposal -> Int
approvalsMissing g q = max 0 (majority (length voters) - length (filter counts voters))
  where
    there = case mutation q of
        Elect _ -> presentMembers g
        _ -> presentAdmins g
    voters = filter (`elem` there) (electorate g q)
    counts x = x `elem` approvals q && (x /= proposer q || all (== x) there)
