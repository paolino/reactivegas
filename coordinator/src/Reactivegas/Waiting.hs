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
    lacking,
    Moot (..),
    moot,
    othersDecide,
) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import KelGroups.Group (
    Config (threshold),
    Group (config),
    Mutation (..),
    Proposal (..),
    electorate,
    thresholdOf,
    viewOf,
 )
import KelGroups.GroupView (adminCount, admins, hasAdmin, isMember, silentAdmins)
import KelGroups.Vote.State (Question (..))

-- | What an open vote lacks.
data Lacking = Lacking
    { missing :: Maybe Integer
    -- ^ How many more yes; unknown while no admin counts
    , toVote :: [Text]
    -- ^ The admins who count and have not voted
    , uncounted :: [Text]
    -- ^ The admins who are silent: their ballots are not read
    }
    deriving stock (Eq, Show)

lacking :: Group -> Question -> Lacking
lacking g Question{questionAssents, questionDissents} =
    Lacking
        { missing = if null counting then Nothing else Just (max 0 (needed - yes))
        , toVote = filter (`notElem` (questionAssents <> questionDissents)) counting
        , uncounted = silentAdmins view
        }
  where
    view = viewOf g
    counting = admins view
    needed = fromIntegral (thresholdOf (threshold (config g)) (adminCount view))
    yes = fromIntegral (length (filter (`elem` counting) questionAssents))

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
