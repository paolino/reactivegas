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
    thresholdOf,
    viewOf,
 )
import KelGroups.GroupView (GroupView, adminCount, admins, hasAdmin, isMember, silentAdmins)
import KelGroups.Vote.State (Question (..))
import KelGroups.Vote.Types (Threshold)

-- | What an open vote lacks.
data Lacking = Lacking
    { missing :: Maybe Integer
    -- ^ How many more yes; unknown while no admin counts
    , toVote :: [Text]
    -- ^ The admins who count and have not voted
    , uncounted :: [Text]
    -- ^ The admins who are silent: their ballots are not read
    , shortfall :: Maybe Shortfall
    -- ^ Why the admins who count and have not voted are not enough
    }
    deriving stock (Eq, Show)

-- | Why more yes are missing than the admins who have not voted can give.
data Shortfall
    = -- | It cannot pass unless one of these changes their no
      NoHolds [Text]
    | -- | These are silent, and can still come back and say yes
      SilentCanReturn [Text]
    deriving stock (Eq, Show)

lacking :: Group -> Question -> Lacking
lacking g = lackingIn (thresholdOf (threshold (config g))) (viewOf g)

{- | The same, of a question under this rule, among these members. A yes is
counted as the verdict counts it: unless whoever gave it is a silent admin.
-}
lackingIn :: Threshold -> GroupView -> Question -> Lacking
lackingIn rule view Question{questionAssents, questionDissents} =
    Lacking
        { missing
        , toVote
        , uncounted = silent
        , shortfall =
            if maybe False (> size toVote) missing
                then Just (if best < needed (counting <> mayReturn) then NoHolds noes else SilentCanReturn mayReturn)
                else Nothing
        }
  where
    counting = admins view
    silent = silentAdmins view
    toVote = filter (`notElem` (questionAssents <> questionDissents)) counting
    yes = size (filter (`notElem` silent) questionAssents)
    missing = if null counting then Nothing else Just (max 0 (needed counting - yes))
    -- The most that can be had while nobody changes a no: every silent admin
    -- who has not said one comes back and says yes, and so does whoever has not
    -- voted. One who said no may as well stay away: coming back they would only
    -- raise what is needed
    mayReturn = filter (`notElem` questionDissents) silent
    best = yes + size toVote + size mayReturn
    noes = filter (`elem` (counting <> silent)) questionDissents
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
    MoveTo _ -> Nothing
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
