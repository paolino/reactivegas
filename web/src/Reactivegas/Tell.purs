-- | Sentences put together from a language's words.
module Reactivegas.Tell
  ( change
  , lacking
  , duration
  , moot
  , stopped
  , settingsText
  , changeFrom
  , changesText
  , spans
  , them
  , vouched
  , whole
  ) where

import Prelude

import Data.Array as Array
import Data.Int (floor)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number ((%))
import Data.String as String
import Data.Tuple (Tuple(..))
import Reactivegas.May (Missing(..))
import Reactivegas.Model (Change, Names, Reason, Settings, Stopped, byOpinion, bySpending, called, mostPaid, newestRules)
import Reactivegas.Words (Words)

-- | A number of seconds in the largest units that fit.
duration :: Words -> Number -> String
duration w seconds = case spans w seconds of
  [] -> w.noTime
  some -> String.joinWith " " some

-- | A period of the rules, with nothing left out: what is read is what is
-- | signed. Seconds are said only where there are some.
whole :: Words -> Number -> String
whole w seconds = case units w seconds <> odd of
  [] -> w.noTime
  some -> String.joinWith " " some
  where
  rest = floor (seconds % 60.0)
  odd = if rest == 0 then [] else [ show rest <> " s" ]

-- | The two largest units of a number of seconds, none under a minute.
spans :: Words -> Number -> Array String
spans w = Array.take 2 <<< units w

units :: Words -> Number -> Array String
units w seconds = Array.mapMaybe said parts
  where
  -- the seconds of a long period are more than an Int holds
  parts =
    [ Tuple (floor (seconds / 86400.0)) w.day
    , Tuple (floor (seconds % 86400.0 / 3600.0)) w.hour
    , Tuple (floor (seconds % 3600.0 / 60.0)) w.minute
    ]
  said (Tuple n unit) = if n == 0 then Nothing else Just (unit n)

-- | Who stands after a word such as "by": the reader is not named, but
-- | spoken to.
-- | What is said of a request whose introduction was checked.
vouched :: Words -> (String -> String) -> String -> String -> String -> String
vouched w name reader identity group =
  if identity == reader then w.adding.checkedYou group
  else w.adding.checked (name identity) group

them :: Words -> (String -> String) -> String -> String -> String
them w name reader i = if i == reader then w.you.them else name i

-- | What these rules change of those in force, and what was there before.
changesText :: Words -> Settings -> Settings -> Array String
changesText w now c = if Array.null changed then settingsText w c else changed
  where
  changed = Array.concat (Array.zipWith one (periods w now) (periods w c)) <> Array.filter (not <<< (_ `Array.elem` settingsText w now)) (money w c)
  one before after = if before.value == after.value then [] else [ after.text <> " " <> w.settings.before before.value ]

settingsText :: Words -> Settings -> Array String
settingsText w c = map _.text (periods w c) <> money w c

-- | Each of the three answers of a group, and the rule it makes.
periods :: Words -> Settings -> Array { value :: String, text :: String }
periods w c =
  [ said w.settings.aPurchaseNeeds (w.settings.threshold (c.threshold.t == "moreThan") fraction)
  , said w.settings.silentAfter (whole w c.silence)
  , said w.settings.silentWaits (whole w c.wait)
  ]
  where
  said text value = { value, text: text value }
  fraction = show c.threshold.num <> "/" <> show c.threshold.den

-- | The rules for the money a group is on, past the first ones.
money :: Words -> Settings -> Array String
money w c =
  (if mostPaid c then [ w.settings.mostPaid ] else [])
    <> (if bySpending c then [ w.settings.bySpending ] else [])
    <> (if byOpinion c then [ w.opinions.rule ] else [])
    <> case c.rules of
      Just v | v > newestRules -> [ w.settings.notHere v ]
      _ -> []

-- | What is said of an open proposal that can change nothing any more, to this
-- | reader.
moot :: Words -> Names -> String -> Reason -> String
moot w names reader reason = case reason.why of
  "notMember" -> if yours then w.proposals.mootGoneYou else w.proposals.mootGone who
  "notAdmin" -> if yours then w.proposals.mootNotAdminYou else w.proposals.mootNotAdmin who
  _ -> if yours then w.proposals.mootAdminYou else w.proposals.mootAdmin who
  where
  who = called names (fromMaybe "" reason.who)
  yours = reason.who == Just reader

-- | What became of a proposal that ended without effect, and why, to this
-- | reader.
stopped :: (Settings -> Array String) -> Words -> Names -> String -> Stopped -> String
stopped ruled w names reader s =
  if s.pointless then w.proposals.nothingChanged what because
  else w.proposals.stopped what (them w (called names) reader s.proposer) because
  where
  what = changeFrom ruled w names reader s.change
  who = called names (fromMaybe "" s.who)
  yours = s.who == Just reader
  because = case s.why of
    "notMember" -> if yours then w.proposals.notMemberYou else w.proposals.notMember who
    "notAdmin" -> if yours then w.proposals.notAdminYou else w.proposals.notAdmin who
    "alreadyAdmin" -> if yours then w.proposals.alreadyAdminYou else w.proposals.alreadyAdmin who
    "adminCounts" -> if yours then w.proposals.adminCountsYou else w.proposals.adminCounts who
    "withdrawn" -> if yours then w.proposals.withdrawnYou else w.proposals.withdrawn who
    _ -> w.proposals.notDone

-- | A proposed change as a phrase, to this reader.
change :: Words -> Names -> String -> Change -> String
change w names reader = changeFrom (settingsText w) w names reader

-- | The same, with what is said of the rules proposed.
changeFrom :: (Settings -> Array String) -> Words -> Names -> String -> Change -> String
changeFrom ruled w names reader proposed = case proposed.mutation of
  Just { t: "remove", member: Just m } -> about m w.proposals.removeYou w.proposals.remove
  Just { t: "grant", member: Just m } -> about m w.proposals.grantYou w.proposals.grant
  Just { t: "revoke", member: Just m } -> about m w.proposals.revokeYou w.proposals.revoke
  Just { t: "elect", member: Just m } -> about m w.proposals.electYou w.proposals.elect
  Just { t: "move", to: Just address, key } -> w.proposals.move address <> maybe "" w.proposals.signsWith key
  Just { t: "accept", key: Just key } -> w.server.acceptKey key
  Just { t: "configure", config: Just c } -> w.proposals.configure (String.joinWith " " (ruled c))
  _ -> w.proposals.unknown
  where
  about m you they = if m == reader then you else they (called names m)

-- | What something one could do lacks now.
lacking :: Words -> Missing -> String
lacking w = case _ of
  PledgesWaiting -> w.missing.pledgesWaiting
  CancelWaiting -> w.missing.cancelWaiting
  FundNegative -> w.missing.fundNegative
  FundShort total -> w.missing.fundShort (w.amount total)
  LastAdmin -> w.missing.lastAdmin
  EmptyAccount -> w.missing.emptyAccount
  EmptyAccountAdmin -> w.missing.emptyAccountAdmin
  EmptyAccountOnlyAdmin -> w.missing.emptyAccountOnlyAdmin
  NobodyElse -> w.missing.nobodyElse
  NothingHeld -> w.missing.nothingHeld
