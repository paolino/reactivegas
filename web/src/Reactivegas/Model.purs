-- | The group as the rules describe it, and small questions about it.
module Reactivegas.Model
  ( View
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
  , groupCalled
  , groupKey
  , sameTarget
  , closing
  , share
  , questionOn
  , decided
  , isAdmin
  , duration
  , describe
  , settingsText
  ) where

import Prelude

import Data.Array as Array
import Data.Int (floor, toNumber)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String as String
import Foreign.Object (Object)
import Foreign.Object as Object

type Target = { t :: String, purchase :: Maybe String, amount :: Maybe Number }

type Settings =
  { silence :: Number
  , wait :: Number
  , threshold :: { t :: String, num :: Int, den :: Int }
  }

type Change =
  { t :: String
  , mutation :: Maybe { t :: String, member :: Maybe String, config :: Maybe Settings }
  }

type Proposal =
  { proposal :: String
  , proposer :: String
  , change :: Change
  , approvals :: Array String
  , due :: Maybe Number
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

type View =
  { time :: Number
  , members :: Array String
  , admins :: Array String
  , silent :: Array String
  , presentAdmins :: Array String
  , rules :: { config :: Settings }
  , proposals :: Array Proposal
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

questionOn :: View -> Target -> Maybe Question
questionOn v target =
  Array.find (\q -> map (sameTarget target) q.target == Just true) v.money.questions

-- | "yes" or "no" once the vote on this is over and not yet used.
decided :: View -> Target -> Maybe String
decided v target =
  _.result <$> Array.find (sameTarget target <<< _.target) v.money.authorizations

isAdmin :: View -> String -> Boolean
isAdmin v i = Array.elem i v.admins

duration :: Number -> String
duration seconds = case Array.take 2 (Array.filter (_ /= "") parts) of
  [] -> "less than a minute"
  some -> String.joinWith " " some
  where
  s = floor seconds
  parts =
    [ part (s / 86400) "day"
    , part ((s `mod` 86400) / 3600) "hour"
    , part ((s `mod` 3600) / 60) "minute"
    ]
  part 0 _ = ""
  part 1 u = "1 " <> u
  part n u = show n <> " " <> u <> "s"

settingsText :: Settings -> Array String
settingsText c =
  [ "A purchase needs " <> threshold <> " of the active admins."
  , "An admin stops counting after " <> duration c.silence <> " without signing."
  , "A decision that passes only because someone is silent waits " <> duration c.wait <> "."
  ]
  where
  fraction = show c.threshold.num <> "/" <> show c.threshold.den
  threshold = case c.threshold.t of
    "moreThan" -> "more than " <> fraction
    _ -> "at least " <> fraction

describe :: Names -> Change -> String
describe names change = case change.mutation of
  Just { t: "remove", member: Just m } -> "Remove " <> called names m
  Just { t: "grant", member: Just m } -> "Make " <> called names m <> " an admin"
  Just { t: "revoke", member: Just m } -> "End the admin role of " <> called names m
  Just { t: "elect", member: Just m } -> "Choose " <> called names m <> " as the new admin"
  Just { t: "configure", config: Just c } -> "Change the rules: " <> String.joinWith " " (settingsText c)
  _ -> "An unknown change"
