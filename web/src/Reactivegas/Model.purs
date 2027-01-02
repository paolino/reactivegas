-- | The group as the rules describe it, and small questions about it.
module Reactivegas.Model
  ( Uneven
  , Part
  , View
  , Waiting
  , NotCounted
  , Proposal
  , Purchase
  , Arrival
  , Asked
  , Question
  , Target
  , Change
  , Settings
  , Identity
  , Names
  , showAmount
  , readAmount
  , at
  , aside
  , called
  , seenBy
  , Settled
  , settled
  , uneven
  , groupCalled
  , learned
  , cameAs
  , namesakes
  , officialName
  , offName
  , showOfficial
  , showsOfficial
  , plain
  , saysCalled
  , groupKey
  , sameTarget
  , closing
  , share
  , sharingOut
  , questionsOn
  , decided
  , invitedTo
  , isAdmin
  , Departure
  , Lost
  , departure
  , membersChoose
  , Reason
  , Stopped
  , Lacking
  , Countersigned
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
  , Contact
  , boughtTime
  , contactsOf
  , overTime
  , commonFund
  , talkKey
  , wishKey
  , talkedOf
  , unread
  , buyOf
  , costOf
  , covered
  , offerOf
  , pledgedByOrder
  , onTheList
  , ordered
  , mostPaid
  , bySpending
  , newestRules
  , Entry
  , Known
  , ProducerRecord
  , byOpinion
  , producerCalled
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json)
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
  , mutation :: Maybe { t :: String, member :: Maybe String, config :: Maybe Settings, to :: Maybe String, key :: Maybe String }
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
  -- | How many more of them it needs
  , needs :: Int
  -- | It is about the reader, who has no say in it
  , othersDecide :: Boolean
  -- | Why it can change nothing any more
  , moot :: Maybe Reason
  -- | It is of rules that leave no time to approve an election
  , noElection :: Boolean
  -- | The seconds they leave, when they leave some and change them
  , electionTime :: Maybe Number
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

-- | What the group has written of a producer: its name, what it is, and lines of
-- | their own.
type Entry = { title :: String, text :: String }

type ProducerRecord = { name :: String, about :: String, entries :: Array Entry }

-- | A producer where members say what they think of it. It is known by what never
-- | changes; its name can.
type Known =
  { producer :: String
  , record :: ProducerRecord
  -- | How many times what is written has changed
  , edition :: Int
  , opinions :: Array { author :: String, wouldBuy :: Boolean, why :: String, edition :: Int }
  , change :: Maybe { proposer :: String, record :: ProducerRecord, yes :: Array String, no :: Array String }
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
  -- | Ordering pledges what it comes to: so in every purchase by an offer
  -- | opened since this was the rule
  , ordersPledge :: Maybe Boolean
  -- | The instant from which nobody orders any more, in seconds; none in a
  -- | purchase opened before they were said, until its buyer says one
  , closes :: Maybe Number
  -- | The day the goods arrive, written 2027-01-31
  , arrives :: Maybe String
  }

-- | A purchase's name can be used again once it is over: the time says which of
-- | them it is, from 1.
type About = { t :: String, name :: Maybe String, time :: Maybe Int }

-- | One way to reach somebody outside the group.
type Contact = { kind :: String, value :: String }

type Statement = { author :: String, about :: About, text :: String }

-- | An action that is recorded and counts for nothing, and the name of why.
type NotCounted = { by :: String, time :: Number, why :: String }

-- | Who let the reader in, and the admins who have signed for the keys since
type Countersigned = { by :: String, signed :: Array String, missing :: Array String, enough :: Boolean }

type Waiting =
  { url :: String
  , address :: String
  -- | When the last action of what waits was signed
  , signedUpTo :: Number
  -- | The admins who have said that the group goes on there, and how many
  -- | more must
  , said :: Array String
  , needed :: Int
  }

-- | The group come somewhere by its admins' own signatures: when, where to, and
-- | the digest of the signature that completed it.
type Arrival = { at :: Number, url :: String, digest :: String }

-- | A question to ask: what a yes to it is kept as, if there is a yes to give,
-- | the arrival it is about, if it is about one, and whether something the person
-- | had seen is not there.
type Asked = { key :: Maybe String, arrival :: Maybe Arrival, lacks :: Boolean }

type View =
  { time :: Number
  , members :: Array String
  , admins :: Array String
  , silent :: Array String
  , presentAdmins :: Array String
  -- | Until when each of those is waited for, if they sign nothing more
  , countsUntil :: Object Number
  , rules :: { config :: Settings }
  , proposals :: Array Proposal
  , notCounted :: Array NotCounted
  -- | The admins who did not count when a purchase's vote passed
  , votedWithout :: Object (Array String)
  -- | Who answered the vote about a purchase, once it is over
  , voted :: Object { yes :: Array String, no :: Array String }
  -- | Who took back the latest vote asked about a purchase
  , takenBack :: Object String
  -- | The reader's pledges another changed or refused since the reader last
  -- | signed
  , pledgesChanged :: Array { purchase :: String, by :: String, from :: Number, to :: Number, refused :: Boolean }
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
  -- | Who let this person in, and which admins have signed for the keys they
  -- | were given; nothing for who founded the group
  , countersigned :: Maybe Countersigned
  -- | Where the group is opened now, if it has moved from this server
  , movedTo :: Maybe String
  -- | Where the group waits for its admins to say that it goes on there
  , waiting :: Maybe Waiting
  -- | What there is to ask before anything here takes the place of what the
  -- | person had
  , question :: Maybe Asked
  -- | Every action of the group, by digest and time, oldest first
  -- | Those since what the group was read on from, and how many there are in all
  , actions :: Array (Tuple String Number)
  , count :: Int
  -- | What had been seen here and the server no longer has
  , missing :: Maybe Lost
  -- | The last event of each one's own history, by its digest
  , ends :: Object String
  -- | What the signature of the server is worth: "agreed", "denied",
  -- | "otherKey", with that key, or "unsigned"; and what is to be kept of it
  , server :: { worth :: String, key :: Maybe String, said :: Maybe Json }
  -- | Whether anything ever moved the reader's account
  , moved :: Boolean
  -- | These too as far as they came after that: the page adds the latest of the
  -- | purchases over and of what does not count
  , movements :: Array Past.Movement
  , over :: Array Past.Over
  -- | The accepted pledges that are not what the order comes to, and that the
  -- | buyer has not set themselves for that order
  , uneven :: Array Uneven
  -- | By purchase, whose order the producer is asked for
  , covered :: Object (Array String)
  , supply ::
      { producers :: Array Producer
      -- | Where members say what they think of the producers: all of them, and
      -- | the number of the next one
      , written :: Maybe (Array Known)
      , nextProducer :: Maybe Int
      , offers :: Array Offering
      , requests :: Array Request
      , buys :: Array Buy
      , statements :: Array Statement
      , called :: Array { member :: String, name :: String }
      , groupName :: Maybe String
      -- | How members say they can be reached
      , contacts :: Array { member :: String, ways :: Array Contact }
      -- | How many times a purchase of this name was opened
      , openings :: Array { purchase :: String, times :: Int }
      }
  -- | Where the common fund goes back by what each member spent: what they
  -- | spent since the last time, what each would get if the admins were asked
  -- | now, and what each gets by a vote, by its question
  , sharing :: Maybe { spent :: Array Part, parts :: Array Part, asked :: Object (Array Part), taken :: Array String }
  -- | How the latest vote on a producer ended, with none open since
  , endings :: Array { producer :: String, listed :: Boolean, carried :: Boolean, yes :: Int, no :: Int }
  -- | What each open vote on a producer lacks, by the producer
  , producerVotes :: Object { opened :: String, missing :: Int, toVote :: Array String }
  -- | What the producers are called, those taken off too if somebody bought from
  -- | them
  , producerNames :: Object String
  -- | What each open vote of the admins on a producer lacks, by the producer
  , recordVotes :: Object { opened :: String, missing :: Int, toVote :: Array String }
  -- | How the latest of those votes on each ended, with none open since
  , recordsDecided :: Array { producer :: String, carried :: Boolean, yes :: Int, no :: Int }
  -- | By the purchase: what the reader wrote in its request and has not ordered
  , wished :: Object { lines :: Array Line, cost :: Number }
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
-- | With what the server had signed of them: when, of how many actions in all,
-- | and the proof of it.
-- | What the person had seen and the server has not: how many actions, since
-- | when, and whose change of key.
type Lost = { since :: Number, count :: Int, keys :: Array String, signed :: Maybe { at :: Number, count :: Int, byAnother :: Boolean, proof :: Json } }

-- | A member's own secrets, kept in this browser only.
type Identity = { identity :: String, secrets :: Array String }

-- | The names this reader gave to identifiers.
type Names = Object String

-- | What a member has pledged to purchases not paid yet: it is no longer on
-- | their account.
aside :: View -> String -> Number
aside v who = Array.foldl (\all p -> all + at who p.pending + at who p.accepted) 0.0 v.money.purchases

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

-- | "12", "12.5" or "12,50" as cents, with the sign of the money before or
-- | after it if one likes; anything else is nothing.
readAmount :: String -> Maybe Number
readAmount text = case String.split (String.Pattern ".") (dotted (unsigned (String.trim text))) of
  [ whole ] -> cents whole "0"
  [ whole, part ] | String.length part <= 2 -> cents whole part
  _ -> Nothing
  where
  dotted = String.replace (String.Pattern ",") (String.Replacement ".")
  euro = String.Pattern "€"
  unsigned s = maybe s String.trim (String.stripPrefix euro s <|> String.stripSuffix euro s)
  digits s = s /= "" && Array.all (_ `Array.elem` chars "0123456789") (chars s)
  chars = String.split (String.Pattern "")
  cents whole part
    | digits whole && digits part = do
        a <- Int.fromString whole
        b <- Int.fromString (if String.length part == 1 then part <> "0" else part)
        pure (toNumber a * 100.0 + toNumber b)
    | otherwise = Nothing

called :: Names -> String -> String
called names i = maybe (String.take 10 i) (beside names i) (Object.lookup i names)

-- | A name of the reader's own, with the official one beside it, unless they
-- | chose not to see it.
beside :: Names -> String -> String -> String
beside names key own = case Object.lookup (officialKey key) names of
  Just official | showsOfficial names -> own <> " (" <> official <> ")"
  _ -> own

-- | Whether the official names are shown beside the reader's own.
showsOfficial :: Names -> Boolean
showsOfficial = not <<< Object.member officialHidden

-- | Show the official names beside the reader's own, or do not.
showOfficial :: Boolean -> Names -> Names
showOfficial yes = if yes then Object.delete officialHidden else Object.insert officialHidden "1"

-- | The official name of somebody, or of a group, that the reader calls otherwise.
officialName :: Names -> String -> Maybe String
officialName names key = Object.lookup (officialKey key) names

-- | Take back the reader's own name: the official one is used again, and the
-- | next that is said.
offName :: String -> Names -> Names
offName key names = Object.delete (officialKey key) case officialName names key of
  Just n -> said key n names
  Nothing -> Object.delete key names

officialHidden :: String
officialHidden = "official names hidden"

officialKey :: String -> String
officialKey = ("official " <> _)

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
groupCalled names g = maybe (String.take 10 g) (beside names (groupKey g)) (Object.lookup (groupKey g) names)

-- | The names this reader has, with those the group says: what each member says of
-- | themselves, or what they were called when they came, and what an admin calls the
-- | group. One written by this reader stays, and the official one is kept to be
-- | shown beside it; one learned follows the group. Whoever
-- | has no name goes by the first ten characters of their identifier.
-- |
-- | What is shown is what is compared: as long as two of a group are shown alike,
-- | both get more of their identifiers after the name, in the end all of it. A name
-- | that says who reads, or is written to look like an identifier, has some from the
-- | start; so has one with a character that can pass for another. The command line
-- | has the same rule (`Reactivegas.Called`).
learned :: String -> View -> Names -> Names
learned group v names = Array.foldl official
  ( Array.foldl learn names
      (Array.mapMaybe labelled (apart (map start others)) <> maybe [] (\n -> [ Tuple (groupKey group) n ]) v.supply.groupName)
  )
  (Array.snoc (map (\i -> Tuple i (officially (start i))) everybody) (Tuple (groupKey group) v.supply.groupName))
  where
  everybody = Array.nub (v.members <> map _.member v.supply.called)
  others = Array.filter (not <<< mine names) everybody
  -- those the reader named are shown so
  fixed = Array.concatMap (\i -> if mine names i then map plain (written i) else []) everybody
  written i = case Object.lookup i names of
    Just own -> [ own ] <> maybe [] (\n -> if differs own n then [ own <> " (" <> n <> ")" ] else []) (officially (start i))
    Nothing -> []
  -- one that can pass for something else has some of the identifier here too
  officially c = (\n -> if c.more == 0 then n else n <> " (" <> String.take 6 c.member <> ")") <$> c.name
  -- the reader's own identity is "me", and has no other name to see
  differs own n = own /= "me" && plain own /= plain n
  official known (Tuple key name) = case name, Object.lookup key known of
    Just n, Just own | mine known key && differs own n -> Object.insert (officialKey key) n known
    _, _ -> Object.delete (officialKey key) known
  start member = { member, name, more: if maybe false looksLikeAnother name then 1 else 0 }
    where
    name = case saysCalled v member of
      Nothing -> Object.lookup (heardKey member) names
      own -> own
    looksLikeAnother n = String.contains (String.Pattern "(") n
      || Regex.test passesForAnother (Regex.replace unseen "" n)
      || Array.elem (plain n) [ "me", "io", "you", "tu", "te" ]
      || Array.any (\i -> i /= member && String.length (plain n) >= 6 && isJust (String.stripPrefix (String.Pattern (plain n)) (plain i))) everybody
  shown c = case c.name of
    Just name
      | c.more == 0 -> name
      | otherwise -> name <> " (" <> some [ 6, 14 ] (c.more - 1) <> ")" <> again
    Nothing -> some [ 10, 14, 20 ] c.more <> again
    where
    some lengths n = maybe c.member (\l -> String.take l c.member) (Array.index lengths n)
    -- the whole identifier, and the reader calls somebody else just so
    again = if c.more > 3 then " " <> show (c.more - 2) else ""
  apart cs =
    if Array.any alike cs then apart (map (\c -> if alike c then c { more = c.more + 1 } else c) cs) else cs
    where
    seen = Object.fromFoldableWith (+) (map (\t -> Tuple t 1) (fixed <> map (plain <<< shown) cs))
    alike c = Object.lookup (plain (shown c)) seen /= Just 1
  -- the first ten characters need not be written, but where more were before
  labelled c =
    if isJust c.name || c.more > 0 || Object.member c.member names then Just (Tuple c.member (shown c)) else Nothing
  learn known (Tuple key name)
    | mine known key = known
    | otherwise = said key name known
  mine known key = case Object.lookup key known of
    Nothing -> false
    now -> now /= Object.lookup (saidKey key) known

-- | The members who go by this name already, as this reader sees them.
namesakes :: View -> Names -> String -> Array String
namesakes v names name = Array.filter
  (\i -> Array.elem (Just (plain name)) (map (map plain) [ saysCalled v i, Object.lookup (heardKey i) names, Object.lookup i names ]))
  v.members

-- | A name as one sees it: capitals, spaces and what is not drawn at all tell
-- | nobody apart. The small sigma that ends a word is the other; a capital i, a
-- | small l and a one look the same, and so do an o and a zero, and the two
-- | apostrophes. The command line has the same (`Reactivegas.Called`).
plain :: String -> String
plain = same "ς" "σ" <<< same "l" "i" <<< same "1" "i" <<< same "|" "i" <<< same "0" "o" <<< same "’" "'" <<< String.toLower <<< Regex.replace unseen ""
  where
  same a b = String.replaceAll (String.Pattern a) (String.Replacement b)

-- | A character that can look like another one: an accent apart from its letter,
-- | a letter of another alphabet, one written in a frame, a dash of another
-- | length. What is not drawn is taken out before, and pictures are let be.
passesForAnother :: Regex
passesForAnother = unsafeRegex """[\u2460-\u24FF\u{1F100}-\u{1F1FF}\u00D7\u00F7\u0131\u0138\u013F\u0140\u0149]|[^\u0000-\u007F\u2019\u00C0-\u017E\p{So}]""" Flags.unicode

unseen :: Regex
unseen = unsafeRegex """[\p{Default_Ignorable_Code_Point}\p{White_Space}\p{Cc}\u2800]""" (Flags.global <> Flags.unicode)

-- | A name heard from others: it gives way to the next they say.
said :: String -> String -> Names -> Names
said key name = Object.insert key name <<< Object.insert (saidKey key) name

-- | What an invitation calls the group: a name heard from others, which gives way
-- | to the one an admin says. One the reader wrote stays.
invitedTo :: String -> Maybe String -> Names -> Names
invitedTo group name names = case name of
  Just n | maybe true (_ == n) (Object.lookup (groupKey group) names) -> said (groupKey group) n names
  _ -> names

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

-- | The whole fund, by what each member spent.
sharingOut :: Target
sharingOut = { t: "sharing", purchase: Nothing, amount: Nothing }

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

-- | While every admin is silent the members choose a new one.
membersChoose :: View -> String -> Boolean
membersChoose v me = me /= "" && Array.null v.presentAdmins && not (isAdmin v me)

-- | What this purchase is of.
buyOf :: View -> String -> Maybe Buy
buyOf v p = Array.find (\b -> b.purchase == p) v.supply.buys

-- | An order and its pledge are one thing in this purchase.
pledgedByOrder :: Buy -> Boolean
pledgedByOrder b = b.ordersPledge == Just true

offerOf :: View -> String -> Maybe Offering
offerOf v o = Array.find (\x -> x.offer == o) v.supply.offers

-- | What a producer is called. Two can have one name: then what tells them apart is
-- | beside it.
producerCalled :: View -> String -> String
producerCalled v i = if Array.length (Array.filter (_ == name) (Object.values v.producerNames)) > 1 then name <> " (" <> i <> ")" else name
  where
  name = fromMaybe i (Object.lookup i v.producerNames)

-- | The producers a purchase can be from.
onTheList :: View -> Array Producer
onTheList v = Array.filter _.listed v.supply.producers

-- | An amount of one member's.
type Part = { member :: String, amount :: Number }

-- | An accepted pledge that is not what its member's order comes to.
type Uneven = { purchase :: String, member :: String, cost :: Number, pledged :: Number }

-- | Those of a purchase, for its buyer to put right. Where a pledge is the most a
-- | member pays there is nothing to put right: only its member changes it.
uneven :: View -> Purchase -> Array Uneven
uneven v p = if mostPaid v.rules.config then [] else Array.filter (\x -> x.purchase == p.purchase) v.uneven

-- | The money rules this page makes new groups with, and proposes to the others:
-- | the program's `newestRules`.
newestRules :: Int
newestRules = 5

-- | Whether members say what they think of a producer, and no vote puts one on a
-- | list.
byOpinion :: Settings -> Boolean
byOpinion c = maybe false (_ >= 5) c.rules

-- | Whether a pledge is the most a member pays, so that closing a purchase says
-- | what each part came to and gives back the rest.
mostPaid :: Settings -> Boolean
mostPaid c = maybe false (_ >= 3) c.rules

-- | Whether the common fund goes back whole, by what each member spent.
bySpending :: Settings -> Boolean
bySpending c = maybe false (_ >= 4) c.rules

-- | What somebody's order comes to; nothing without one.
costOf :: Buy -> String -> Number
costOf b who = maybe 0.0 _.cost (Array.find (\x -> x.member == who) b.costs)

-- | What paying a purchase spends, whose it is, and on what: read before, and
-- | the same when it is signed.
type Settled = { accepted :: Object Number, orders :: Array { member :: String, lines :: Array Line }, uneven :: Array Uneven, covered :: Array String }

settled :: View -> Purchase -> Settled
settled v p =
  { accepted: p.accepted
  , orders: maybe [] _.orders (buyOf v p.purchase)
  , uneven: uneven v p
  , covered: fromMaybe [] (Object.lookup p.purchase v.covered)
  }

-- | Whether the producer is asked for somebody's order.
covered :: View -> Purchase -> String -> Boolean
covered v p who = maybe false (Array.elem who) (Object.lookup p.purchase v.covered)

-- | What this member ordered in this purchase.
ordered :: Buy -> String -> Array Line
ordered b me = maybe [] _.lines (Array.find (\o -> o.member == me) b.orders)

-- | Which of the purchases of this name is the open one: the last.
boughtTime :: View -> String -> Int
boughtTime v name = maybe 1 _.times (Array.find (\o -> o.purchase == name) v.supply.openings)

-- | Which of the purchases of its name one that is over was.
overTime :: Past.Over -> Int
overTime = _.nth

-- | The account of the common fund.
commonFund :: String
commonFund = "comune"

-- | What was written about a purchase, oldest first.
talkedOf :: View -> String -> Int -> Array Statement
talkedOf v name time = Array.filter (\s -> s.about == { t: "purchase", name: Just name, time: Just time }) v.supply.statements

-- | What the browser remembers when a purchase the reader asked for is opened.
wishKey :: String -> Int -> String
wishKey name time = "wish " <> talkKey name time

talkKey :: String -> Int -> String
talkKey name time = show time <> " " <> name

-- | How a member said that they can be reached.
contactsOf :: View -> String -> Array Contact
contactsOf v who = maybe [] _.ways (Array.find (\c -> c.member == who) v.supply.contacts)

-- | What others wrote there since this browser last showed it.
unread :: View -> Object Int -> String -> String -> Int -> Int
unread v seen me name time =
  Array.length (Array.filter (\s -> s.author /= me) (Array.drop (at' (talkKey name time)) (talkedOf v name time)))
  where
  at' k = fromMaybe 0 (Object.lookup k seen)
