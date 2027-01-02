-- | The parts of a group's page, the bar that goes from one to another,
-- | and what in each waits for the person who reads.
module Reactivegas.Page.Parts
  ( absent
  , bar
  , deciding
  , heading
  , homeBar
  , needsMe
  , overTalked
  , reasons
  , toShareOut
  , undecided
  , voting
  , waiting
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Days (toCome)
import Reactivegas.May (Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Producer, Purchase, Question, View, boughtTime, buyOf, closing, isAdmin, overTime, pledgedByOrder, questionsOn, saysCalled, talkedOf, uneven, unread, wishKey)
import Reactivegas.Page.Part (Part(..), parts)
import Reactivegas.Past as Past
import Reactivegas.Words (Words)

heading :: Words -> Part -> String
heading w = case _ of
  Assistant -> w.parts.assistant
  Purchases -> w.parts.purchases
  Producers -> w.parts.producers
  Money -> w.parts.money
  Group -> w.parts.group
  You -> w.parts.you

needsMe :: View -> Object Int -> String -> Purchase -> Boolean
needsMe v seen me p = not (Array.null (reasons v seen me p))

-- | Why a purchase waits for its reader: to vote on it, to answer an order or a
-- | pledge, to put right one whose order changed since, to pay, or to order what
-- | they asked for; and to read what others wrote, for who has a part in it.
reasons :: View -> Object Int -> String -> Purchase -> Array (Words -> String)
reasons v seen me p = Array.concat
  [ if Array.any (unvoted v me) (questionsOn v (closing p.purchase)) then [ _.why.vote ] else []
  , if May.accept v me p == Offered then [ \w -> (if byOrder then w.why.orders else w.why.pledges) (Object.size p.pending) ] else []
  , if May.owner v me p && not (Array.null (uneven v p)) then [ _.why.uneven ] else []
  , if May.pay v me p == Offered && not stillOrdering then [ _.why.pay ] else []
  , if me /= "" && Object.member p.purchase v.wished && not (Object.member (wishKey p.purchase time) seen) then [ _.why.wished ] else []
  , if within && news > 0 then [ \w -> w.talk.waiting news ] else []
  ]
  where
  time = boughtTime v p.purchase
  news = unread v seen me p.purchase time
  within = me /= "" &&
    ( p.referente == me || Object.member me p.accepted || Object.member me p.pending
        || maybe false (Array.any (\o -> o.member == me) <<< _.orders) (buyOf v p.purchase)
        || wrote v me p.purchase time
    )
  byOrder = maybe false pledgedByOrder (buyOf v p.purchase)
  -- until the last day it is no delay of theirs
  stillOrdering = maybe false (\b -> b.taking && maybe false toCome b.closes) (buyOf v p.purchase)

wrote :: View -> String -> String -> Int -> Boolean
wrote v me name time = Array.any (\s -> s.author == me) (talkedOf v name time)

-- | The purchases that are over, where somebody wrote something this reader has
-- | not read, and they had a part in it.
overTalked :: View -> Object Int -> String -> Array Past.Over
overTalked v seen me = if me == "" then [] else Array.filter one v.over
  where
  one o =
    let
      time = overTime o
    in
      unread v seen me o.purchase time > 0
        && (o.buyer == me || Array.any (\s -> s.member == me) o.shares || wrote v me o.purchase time)

-- | A producer the members vote on, and this one has not.
undecided :: String -> Producer -> Boolean
undecided me p = me /= "" && maybe false (\q -> not (Array.elem me (q.yes <> q.no))) p.vote

-- | A question this admin has not answered.
unvoted :: View -> String -> Question -> Boolean
unvoted v me q = isAdmin v me && not (Array.elem me q.yes) && not (Array.elem me q.no)

-- | The admins said yes to sharing out the common fund, and no one has done it.
toShareOut :: View -> String -> Boolean
toShareOut v me = Array.any (\a -> a.target.t == "sharing" && a.result == "yes" && fits (total a.question)) v.money.authorizations
  where
  total q = maybe 0.0 (sum <<< map _.amount) (v.sharing >>= Object.lookup q <<< _.asked)
  fits all = all > 0.0 && May.fromFund v me all == Offered

-- | How many things in a part wait for the reader; nobody is named by "".
waiting :: View -> Object Int -> String -> Part -> Int
waiting v seen me = case _ of
  Assistant -> 0
  Purchases -> count (needsMe v seen me) v.money.purchases + min 1 (Array.length (overTalked v seen me))
  Producers -> count (undecided me) v.supply.producers + count (Array.elem me <<< _.toVote) (Object.values v.recordVotes)
  Money -> count (\q -> (map _.t q.target == pure "share" || map _.t q.target == pure "sharing") && unvoted v me q) v.money.questions
    + (if toShareOut v me then 1 else 0)
  Group -> deciding v me + if absent v me then 1 else 0
  You -> if me == "" || isJust (saysCalled v me) then 0 else 1

-- | Whether anything in a part is being voted on, whoever still has to say.
voting :: View -> Part -> Boolean
voting v = case _ of
  Assistant -> false
  Purchases -> Array.any (asks (_ == "purchase")) v.money.questions
  Producers -> not (Object.isEmpty v.recordVotes) || Array.any (isJust <<< _.vote) v.supply.producers
  Money -> Array.any (asks (_ /= "purchase")) v.money.questions
  Group -> not (Array.null v.proposals)
  You -> false
  where
  asks which q = maybe false (which <<< _.t) q.target

count :: forall a. (a -> Boolean) -> Array a -> Int
count which = Array.length <<< Array.filter which

-- | How many proposals wait for this person's approval. One that can change
-- | nothing any more waits for nobody.
deciding :: View -> String -> Int
deciding v me = if me == "" then 0 else count (\p -> p.mayApprove && isNothing p.moot && not (Array.elem me p.approvals)) v.proposals

-- | Somebody whose say counts again once they sign. An ordinary member has one
-- | only while no admin counts.
absent :: View -> String -> Boolean
absent v me = Array.elem me v.silent && (isAdmin v me || Array.null v.presentAdmins)

-- | The bar at the bottom: where one is, and where something waits.
bar :: forall w i. Words -> Maybe Part -> (Part -> Int) -> (Part -> i) -> HH.HTML w i
bar w here howMany go = barOf w.parts.title (heading w) parts w here howMany go

-- | The same bar outside a group: one's groups, and oneself.
homeBar :: forall w i. Words -> Maybe Part -> (Part -> i) -> HH.HTML w i
homeBar w here go = barOf "Reactivegas" name [ Group, You ] w here (const 0) go
  where
  name part = if part == Group then w.groups.title else heading w part

barOf :: forall w i. String -> (Part -> String) -> Array Part -> Words -> Maybe Part -> (Part -> Int) -> (Part -> i) -> HH.HTML w i
barOf title name some w here howMany go = HH.nav [ said "aria-label" title ] [ HH.div_ (map one some) ]
  where
  one part = HH.button
    ( [ HE.onClick (const (go part)) ]
        <> (if Just part == here then [ said "aria-current" "page" ] else [])
        <> (if howMany part == 0 then [] else [ said "aria-label" (name part <> ", " <> w.parts.waiting (howMany part)) ])
    )
    [ drawing part
    , HH.span_ [ HH.text (name part) ]
    , if howMany part == 0 then HH.text "" else HH.span [ HP.class_ (HH.ClassName "count") ] [ HH.text (show (howMany part)) ]
    ]

  said :: forall r a. String -> String -> HP.IProp r a
  said which = HP.attr (HH.AttrName which)

  drawing part = svg "svg" [ said "viewBox" "0 0 24 24", said "aria-hidden" "true" ]
    (map (\d -> svg "path" [ said "d" d ] []) (lines part))
  svg which = HH.elementNS (HH.Namespace "http://www.w3.org/2000/svg") (HH.ElemName which)

  lines = case _ of
    Assistant -> [ "M6 5h12a2 2 0 012 2v7a2 2 0 01-2 2h-6l-4 4v-4H6a2 2 0 01-2-2V7a2 2 0 012-2z", "M9 10.500h.01M12 10.500h.01M15 10.500h.01" ]
    Purchases -> [ "M4 9h16l-1.5 10h-13z", "M8 9l3-5M16 9l-3-5" ]
    Producers -> [ "M12 20v-9", "M12 11c0-4-3-6-7-6 0 4 3 6 7 6z", "M12 14c0-3 3-5 7-5 0 3-3 5-7 5z" ]
    Money -> [ "M5 6h14a2 2 0 012 2v9a2 2 0 01-2 2H5a2 2 0 01-2-2V8a2 2 0 012-2z", "M3 10h18M16 15h2" ]
    Group -> [ "M12 8a3 3 0 11-6 0 3 3 0 016 0z", "M3 19c0-3 2.5-5 6-5s6 2 6 5", "M16 5.500a3 3 0 010 5.500M18 14.500c2 .7 3 2.300 3 4.500" ]
    You -> [ "M12 14a4 4 0 11-8 0 4 4 0 018 0z", "M11 11l8-8M16 6l3 3" ]
