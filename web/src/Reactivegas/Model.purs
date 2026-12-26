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
  , uneven
  , groupCalled
  , learned
  , cameAs
  , namesakes
  , saysCalled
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
  , Good
  , Terms
  , Offering
  , Offered
  , Line
  , Producer
  , Request
  , Buy
  , About
  , Statement
  , buyOf
  , costOf
  , covered
  , offerOf
  , onTheList
  , ordered
  ) where

import Prelude

import Data.Array as Array
import Data.Int (floor, toNumber)
import Data.Int as Int
import Data.Tuple (Tuple(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number as Number
import Data.String as String
import Data.String.Regex (Regex)
import Data.String.Regex as Regex
import Data.String.Regex.Flags as Flags
import Data.String.Regex.Unsafe (unsafeRegex)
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

-- | Something that can be bought by an offer: cents without tax for @per@ of
-- | the measure, tax in hundredths of a percent.
type Good =
  { code :: String
  , title :: String
  , measure :: String
  , price :: Number
  , per :: Number
  , tax :: Number
  , box :: Maybe Number
  }

type Terms =
  { minBoxes :: Maybe Number
  , minAmount :: Maybe Number
  , transport :: Maybe Number
  , freeFrom :: Maybe Number
  }

-- | What a producer offers, as a member wrote it down.
type Offering =
  { offer :: String
  , producer :: String
  , author :: String
  , note :: String
  , from :: Maybe String
  , until :: Maybe String
  , terms :: Terms
  , goods :: Array Good
  }

-- | An offer being written, which nobody has signed.
type Offered =
  { note :: String
  , from :: Maybe String
  , until :: Maybe String
  , terms :: Terms
  , goods :: Array Good
  }

-- | So many pieces, grams or millilitres of a good.
type Line = { code :: String, quantity :: Number }

type Producer =
  { producer :: String
  , about :: String
  , listed :: Boolean
  , vote :: Maybe { proposer :: String, yes :: Array String, no :: Array String }
  }

type Request =
  { request :: String
  , asker :: String
  , producer :: String
  , text :: String
  , wishes :: Array { member :: String, text :: String, lines :: Array Line }
  , offer :: Maybe String
  , purchase :: Maybe String
  }

-- | What an open purchase is of, and who wants what of it.
type Buy =
  { purchase :: String
  , buyer :: String
  , producer :: String
  , taking :: Boolean
  , orders :: Array { member :: String, lines :: Array Line }
  , costs :: Array { member :: String, cost :: Number }
  , offer :: Maybe String
  , request :: Maybe String
  }

type About = { t :: String, name :: Maybe String }

type Statement = { author :: String, about :: About, text :: String }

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
  -- | Who changed their order after their pledge was accepted, and the buyer
  -- | has not touched the pledge since
  , reordered :: Array { purchase :: String, member :: String }
  , supply ::
      { producers :: Array Producer
      , offers :: Array Offering
      , requests :: Array Request
      , buys :: Array Buy
      , statements :: Array Statement
      , called :: Array { member :: String, name :: String }
      , groupName :: Maybe String
      }
  -- | What each open vote on a producer lacks, by the producer
  , producerVotes :: Object { missing :: Int, toVote :: Array String }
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

-- | The names this reader has, with those the group says: what each member says of
-- | themselves, or what they were called when they came, and what an admin calls the
-- | group. One written by this reader stays; one learned follows the group. Two
-- | people by one name are told apart by the first characters of their identifiers,
-- | as many as it takes, also when the other is one this reader named so. A name
-- | written to look like that gets them too, so nobody passes for another. Whoever has
-- | no name goes by the first ten characters, and by more when somebody shares them.
learned :: String -> View -> Names -> Names
learned group v names = Array.foldl learn names
  (map (\c -> Tuple c.member (label c)) told <> unnamed <> maybe [] (\n -> [ Tuple (groupKey group) n ]) v.supply.groupName)
  where
  everybody = Array.nub (v.members <> map _.member v.supply.called)
  told = Array.mapMaybe (\i -> { member: i, name: _ } <$> tells i) everybody
  tells i
    | mine names i = Nothing
    | otherwise = case saysCalled v i of
        Nothing -> Object.lookup (heardKey i) names
        own -> own
  learn known (Tuple key name)
    | mine known key = known
    | otherwise = said key name known
  mine known key = case Object.lookup key known of
    Nothing -> false
    now -> now /= Object.lookup (saidKey key) known
  label c = if taken c then c.name <> " (" <> String.take (enough c) c.member <> ")" else c.name
  enough c = fromMaybe (String.length c.member) (Array.find (apart c) (Array.range 6 (String.length c.member)))
  apart c n =
    Array.all
      (\o -> o.member == c.member || plain o.name /= plain c.name || String.take n o.member /= String.take n c.member)
      told
      && Array.all
        (\i -> i == c.member || written i /= Just (plain (c.name <> " (" <> String.take n c.member <> ")")))
        everybody
  unnamed = Array.mapMaybe
    ( \i ->
        if mine names i || isJust (tells i) || not (shared i 10) then Nothing
        else Just (Tuple i (String.take (fromMaybe (String.length i) (Array.find (not <<< shared i) (Array.range 11 (String.length i)))) i))
    )
    everybody
  shared i n = Array.any
    (\o -> o /= i && (String.take n o == String.take n i || written o == Just (plain (String.take n i))))
    everybody
  taken c = String.contains (String.Pattern "(") c.name
    || Array.elem (plain c.name) [ "me", "io", "you", "tu" ]
    || Array.any (\o -> o.member /= c.member && plain o.name == plain c.name) told
    || Array.any (\i -> i /= c.member && (plain (String.take 10 i) == plain c.name || written i == Just (plain c.name))) everybody
  written i = if mine names i then plain <$> Object.lookup i names else Nothing

-- | The members who go by this name already, as this reader sees them.
namesakes :: View -> Names -> String -> Array String
namesakes v names name = Array.filter
  (\i -> Array.elem (Just (plain name)) (map (map plain) [ saysCalled v i, Object.lookup (heardKey i) names, Object.lookup i names ]))
  v.members

-- | A name as one sees it: capitals, spaces and what is not drawn at all tell
-- | nobody apart. The command line has the same (`Reactivegas.Called`).
plain :: String -> String
plain = String.toLower <<< Regex.replace unseen ""

unseen :: Regex
unseen = unsafeRegex """[\p{Default_Ignorable_Code_Point}\p{White_Space}\p{Cc}\u2800]""" (Flags.global <> Flags.unicode)

-- | A name heard from others: it gives way to the next they say.
said :: String -> String -> Names -> Names
said key name = Object.insert key name <<< Object.insert (saidKey key) name

-- | What somebody was called when they came, until they say it themselves.
cameAs :: String -> String -> Names -> Names
cameAs i name = said i name <<< Object.insert (heardKey i) name

heardKey :: String -> String
heardKey = ("heard " <> _)

saidKey :: String -> String
saidKey = ("said " <> _)

-- | What this member says they are called.
saysCalled :: View -> String -> Maybe String
saysCalled v i = _.name <$> Array.find (\c -> c.member == i) v.supply.called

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

-- | What this purchase is of.
buyOf :: View -> String -> Maybe Buy
buyOf v p = Array.find (\b -> b.purchase == p) v.supply.buys

offerOf :: View -> String -> Maybe Offering
offerOf v o = Array.find (\x -> x.offer == o) v.supply.offers

-- | The producers a purchase can be from.
onTheList :: View -> Array Producer
onTheList v = Array.filter _.listed v.supply.producers

-- | What this member ordered in this purchase.
-- | The accepted pledges that no longer are what their order comes to, because
-- | the order was changed since. A buyer who raised a pledge on purpose, for
-- | the delivery, is not told so.
uneven :: View -> Purchase -> Array { member :: String, cost :: Number, pledged :: Number }
uneven v p = case buyOf v p.purchase of
  Just b | isJust b.offer -> v.reordered # Array.mapMaybe \r ->
    if r.purchase /= p.purchase then Nothing
    else Object.lookup r.member p.accepted >>= \pledged ->
      let
        cost = costOf b r.member
      in
        if cost == pledged then Nothing else Just { member: r.member, cost, pledged }
  _ -> []

-- | What somebody's order comes to; nothing without one.
costOf :: Buy -> String -> Number
costOf b who = maybe 0.0 _.cost (Array.find (\x -> x.member == who) b.costs)

-- | An order the producer is asked for: its pledge is accepted and covers it.
covered :: Purchase -> Buy -> String -> Boolean
covered p b who = maybe false (_ >= costOf b who) (Object.lookup who p.accepted)

ordered :: Buy -> String -> Array Line
ordered b me = maybe [] _.lines (Array.find (\o -> o.member == me) b.orders)
