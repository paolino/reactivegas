-- | The five parts of a group's page, the bar that goes from one to another,
-- | and what in each waits for the person who reads.
module Reactivegas.Page.Parts
  ( absent
  , bar
  , deciding
  , heading
  , needsMe
  , reasons
  , undecided
  , waiting
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (isJust, maybe)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Foreign.Object as Object
import Reactivegas.May (Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Producer, Purchase, Question, View, buyOf, closing, isAdmin, pledgedByOrder, questionsOn, saysCalled, uneven)
import Reactivegas.Page.Part (Part(..))
import Reactivegas.Words (Words)

heading :: Words -> Part -> String
heading w = case _ of
  Purchases -> w.parts.purchases
  Producers -> w.parts.producers
  Money -> w.parts.money
  Group -> w.parts.group
  You -> w.parts.you

needsMe :: View -> String -> Purchase -> Boolean
needsMe v me p = not (Array.null (reasons v me p))

-- | Why a purchase waits for its reader: to vote on it, to answer an order or a
-- | pledge, to put right one whose order changed since, to pay, or to order what
-- | they asked for.
reasons :: View -> String -> Purchase -> Array (Words -> String)
reasons v me p = Array.concat
  [ if Array.any (unvoted v me) (questionsOn v (closing p.purchase)) then [ _.why.vote ] else []
  , if May.accept v me p == Offered then [ \w -> (if byOrder then w.why.orders else w.why.pledges) (Object.size p.pending) ] else []
  , if May.owner v me p && not (Array.null (uneven v p)) then [ _.why.uneven ] else []
  , if May.pay v me p == Offered then [ _.why.pay ] else []
  , if me /= "" && Object.member p.purchase v.wished then [ _.why.wished ] else []
  ]
  where
  byOrder = maybe false pledgedByOrder (buyOf v p.purchase)

-- | A producer the members vote on, and this one has not.
undecided :: String -> Producer -> Boolean
undecided me p = me /= "" && maybe false (\q -> not (Array.elem me (q.yes <> q.no))) p.vote

-- | A question this admin has not answered.
unvoted :: View -> String -> Question -> Boolean
unvoted v me q = isAdmin v me && not (Array.elem me q.yes) && not (Array.elem me q.no)

-- | How many things in a part wait for the reader; nobody is named by "".
waiting :: View -> String -> Part -> Int
waiting v me = case _ of
  Purchases -> count (needsMe v me) v.money.purchases
  Producers -> count (undecided me) v.supply.producers
  Money -> count (\q -> map _.t q.target == pure "share" && unvoted v me q) v.money.questions
  Group -> deciding v me + if absent v me then 1 else 0
  You -> if me == "" || isJust (saysCalled v me) then 0 else 1

count :: forall a. (a -> Boolean) -> Array a -> Int
count which = Array.length <<< Array.filter which

-- | How many proposals wait for this person's approval.
deciding :: View -> String -> Int
deciding v me = if me == "" then 0 else count (\p -> p.mayApprove && not (Array.elem me p.approvals)) v.proposals

-- | Somebody whose say counts again once they sign. An ordinary member has one
-- | only while no admin counts.
absent :: View -> String -> Boolean
absent v me = Array.elem me v.silent && (isAdmin v me || Array.null v.presentAdmins)

-- | The bar at the bottom: where one is, and where something waits.
bar :: forall w i. Words -> Part -> (Part -> Int) -> (Part -> i) -> HH.HTML w i
bar w here howMany go = HH.nav [ said "aria-label" w.parts.title ]
  [ HH.div_ (map one [ Purchases, Producers, Money, Group, You ]) ]
  where
  one part = HH.button
    ( [ HE.onClick (const (go part)) ]
        <> (if part == here then [ said "aria-current" "page" ] else [])
        <> (if howMany part == 0 then [] else [ said "aria-label" (heading w part <> ", " <> w.parts.waiting (howMany part)) ])
    )
    [ drawing part
    , HH.span_ [ HH.text (heading w part) ]
    , if howMany part == 0 then HH.text "" else HH.span [ HP.class_ (HH.ClassName "count") ] [ HH.text (show (howMany part)) ]
    ]

  said :: forall r a. String -> String -> HP.IProp r a
  said name = HP.attr (HH.AttrName name)

  drawing part = svg "svg" [ said "viewBox" "0 0 24 24", said "aria-hidden" "true" ]
    (map (\d -> svg "path" [ said "d" d ] []) (lines part))
  svg name = HH.elementNS (HH.Namespace "http://www.w3.org/2000/svg") (HH.ElemName name)

  lines = case _ of
    Purchases -> [ "M4 9h16l-1.5 10h-13z", "M8 9l3-5M16 9l-3-5" ]
    Producers -> [ "M12 20v-9", "M12 11c0-4-3-6-7-6 0 4 3 6 7 6z", "M12 14c0-3 3-5 7-5 0 3-3 5-7 5z" ]
    Money -> [ "M5 6h14a2 2 0 012 2v9a2 2 0 01-2 2H5a2 2 0 01-2-2V8a2 2 0 012-2z", "M3 10h18M16 15h2" ]
    Group -> [ "M12 8a3 3 0 11-6 0 3 3 0 016 0z", "M3 19c0-3 2.5-5 6-5s6 2 6 5", "M16 5.500a3 3 0 010 5.500M18 14.500c2 .7 3 2.300 3 4.500" ]
    You -> [ "M12 14a4 4 0 11-8 0 4 4 0 018 0z", "M11 11l8-8M16 6l3 3" ]
