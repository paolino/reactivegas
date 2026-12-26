-- | The group as the rules describe it, and small questions about it.
module Reactivegas.Model
  ( View
  , NotCounted
  , Proposal
  , Purchase
  , Question
  , Target
  , Change
  , Settings
  , Identity
  , Names
  , showAmount
  , readAmount
  , at
  , called
  , seenBy
  , groupCalled
  , groupKey
  , sameTarget
  , closing
  , share
  , questionsOn
  , decided
  , isAdmin
  , Departure
  , Lost
  , departure
  , Reason
  , Stopped
  , Lacking
  ) where

import Prelude

import Data.Array as Array
import Data.Int (floor, toNumber)
import Data.Int as Int
import Data.Tuple (Tuple)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String as String
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Past as Past

type Target = { t :: String, purchase :: Maybe String, amount :: Maybe Number }

type Settings =
  { silence :: Number
  , wait :: Number
  , threshold :: { t :: String, num :: Int, den :: Int }
  -- | The version of the money rules, when it is not the first
  , rules :: Maybe Int
  }

type Change =
  { t :: String
  , mutation :: Maybe { t :: String, member :: Maybe String, config :: Maybe Settings, to :: Maybe String }
  }

type Proposal =
  { proposal :: String
  , proposer :: String
  , change :: Change
  , approvals :: Array String
  , due :: Maybe Number
  -- | Whether the reader's approval would be taken and counted now
  , mayApprove :: Boolean
  -- | Those who are there whose approval would be
  , awaited :: Array String
  -- | It is about the reader, who has no say in it
  , othersDecide :: Boolean
  -- | Why it can change nothing any more
  , moot :: Maybe Reason
  }

type Reason = { why :: String, who :: Maybe String }

-- | A proposal that ended without effect.
type Stopped =
  { change :: Change
  , proposer :: String
  -- | It could change nothing already, rather than being stopped
  , pointless :: Boolean
  , why :: String
  , who :: Maybe String
  }

-- | What an open vote lacks: how many yes, from whom, and who is not counted.
type Lacking =
  { missing :: Maybe Int
  , toVote :: Array String
  , uncounted :: Array String
  -- | The silent admins who voted, and go on counting
  , silentCounted :: Array String
  -- | Whose no holds it, or who is silent and could still make it pass, when
  -- | those who have not voted are not enough
  , noHolds :: Array String
  , silentCanReturn :: Array String
  }

type Purchase =
  { purchase :: String
  , referente :: String
  , permitted :: Boolean
  , accepted :: Object Number
  , pending :: Object Number
  }

type Question =
  { question :: String
  , proposer :: String
  , yes :: Array String
  , no :: Array String
  , target :: Maybe Target
  }

-- | An action that is recorded and counts for nothing, and the name of why.
type NotCounted = { by :: String, time :: Number, why :: String }

type View =
  { time :: Number
  , members :: Array String
  , admins :: Array String
  , silent :: Array String
  , presentAdmins :: Array String
  , rules :: { config :: Settings }
  , proposals :: Array Proposal
  , notCounted :: Array NotCounted
  -- | What was accepted when the admins began voting on each purchase
  , votedTotals :: Object Number
  -- | The admins who did not count when a purchase's vote passed
  , votedWithout :: Object (Array String)
  -- | The reader's pledges another changed since the reader last signed
  , pledgesChanged :: Array { purchase :: String, by :: String, from :: Number, to :: Number }
  -- | The proposals that ended without effect since the reader last signed
  , stopped :: Array Stopped
  -- | Who the members chose as an admin since the reader last signed
  , chosen :: Array String
  -- | Whether the rules changed since the reader last signed
  , rulesChanged :: Boolean
  -- | By question, what each open vote lacks
  , lacking :: Object Lacking
  -- | By member, what leaving or removal does to their money
  , departures :: Object Departure
  -- who let this person in, until somebody else signs what they saw too
  , comesFrom :: Maybe String
  -- | Where the group is opened now, if it has moved from this server
  , movedTo :: Maybe String
  -- | Every action of the group, by digest and time, oldest first
  , actions :: Array (Tuple String Number)
  -- | What had been seen here and the server no longer has
  , missing :: Maybe Lost
  , movements :: Array Past.Movement
  , over :: Array Past.Over
  , money ::
      { commonFund :: Number
      , stalled :: Boolean
      , accounts :: Object Number
      , cashBoxes :: Object Number
      , purchases :: Array Purchase
      , questions :: Array Question
      , decisions :: Array { question :: String, result :: String, reason :: String }
      , authorizations :: Array { question :: String, target :: Target, result :: String }
      }
  }

-- | Actions seen before that a group no longer holds.
type Lost = { since :: Number, count :: Int }

-- | A member's own secrets, kept in this browser only.
type Identity = { identity :: String, secrets :: Array String }

-- | The names this reader gave to identifiers.
type Names = Object String

at :: String -> Object Number -> Number
at key = fromMaybe 0.0 <<< Object.lookup key

showAmount :: Number -> String
showAmount cents = sign <> show whole <> "." <> pad rest
  where
  sign = if cents < 0.0 then "-" else ""
  size = floor (Number.abs cents)
  whole = size / 100
  rest = size `mod` 100
  pad n = if n < 10 then "0" <> show n else show n

-- | "12", "12.5" or "12,50" as cents; anything else is nothing.
readAmount :: String -> Maybe Number
readAmount text = case String.split (String.Pattern ".") (dotted (String.trim text)) of
  [ whole ] -> cents whole "0"
  [ whole, part ] | String.length part <= 2 -> cents whole part
  _ -> Nothing
  where
  dotted = String.replace (String.Pattern ",") (String.Replacement ".")
  digits s = s /= "" && Array.all (_ `Array.elem` chars "0123456789") (chars s)
  chars = String.split (String.Pattern "")
  cents whole part
    | digits whole && digits part = do
        a <- Int.fromString whole
        b <- Int.fromString (if String.length part == 1 then part <> "0" else part)
        pure (toNumber a * 100.0 + toNumber b)
    | otherwise = Nothing

called :: Names -> String -> String
called names i = fromMaybe (String.take 10 i) (Object.lookup i names)

-- | The names as a group's sentences use them for who reads it. Every identity
-- | kept here is "me": another of the reader's own, met in a group, goes by the
-- | start of its identifier, which says which of the two is meant.
seenBy :: String -> Names -> Names
seenBy reader = Object.filterWithKey \i name -> name /= "me" || i == reader || String.take 6 i == "group "

-- | A group is named after its founder, so what a person calls it is kept
-- | apart from what they call that member.
groupKey :: String -> String
groupKey = ("group " <> _)

groupCalled :: Names -> String -> String
groupCalled names g = fromMaybe (String.take 10 g) (Object.lookup (groupKey g) names)

sameTarget :: Target -> Target -> Boolean
sameTarget a b = a.t == b.t && a.purchase == b.purchase && a.amount == b.amount

closing :: String -> Target
closing p = { t: "purchase", purchase: Just p, amount: Nothing }

share :: Number -> Target
share v = { t: "share", purchase: Nothing, amount: Just v }

questionsOn :: View -> Target -> Array Question
questionsOn v target =
  Array.filter (\q -> map (sameTarget target) q.target == Just true) v.money.questions

-- | "yes" or "no" once the vote on this is over and not yet used. The rules
-- | keep one answer about a thing, that of the question closed last.
decided :: View -> Target -> Maybe String
decided v target = map _.result (Array.find (sameTarget target <<< _.target) v.money.authorizations)

isAdmin :: View -> String -> Boolean
isAdmin v i = Array.elem i v.admins

-- | What leaving or removal does to somebody's money, as the program works
-- | it out with the rules: what goes from their account to the common fund,
-- | the cash taken out of it with them, the purchases cancelled, and their
-- | pledges that stay in others' purchases.
type Departure =
  { account :: Number
  , cash :: Number
  , purchases :: Array String
  , pledged :: Array { purchase :: String, amount :: Number }
  }

departure :: View -> String -> Departure
departure v me = fromMaybe { account: 0.0, cash: 0.0, purchases: [], pledged: [] }
  (Object.lookup me v.departures)
