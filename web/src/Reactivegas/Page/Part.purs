-- | The parts of a group's page, and the one thing opened in a part. A
-- | part begins with the list of what is in it; opening a line of the list
-- | shows that thing alone.
module Reactivegas.Page.Part (Part(..), Thing, called, key, offerThing, outer, parts, purchaseThing, screen, talkOver) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String

data Part = Assistant | Purchases | Producers | Money | Group | You

derive instance Eq Part

-- | In the order they stand in.
parts :: Array Part
parts = [ Assistant, Purchases, Producers, Money, Group, You ]

-- | The name of a part that is the same in every language.
key :: Part -> String
key = case _ of
  Assistant -> "assistant"
  Purchases -> "purchases"
  Producers -> "producers"
  Money -> "money"
  Group -> "group"
  You -> "you"

-- | What is open in a part, from the outside in: nothing is the list itself, a
-- | purchase is `[ "purchase", its name ]`, and the reader's order in it one more.
type Thing = Array String

-- | A purchase opened from the list, or one of its own screens.
purchaseThing :: String -> String -> Thing
purchaseThing purchase which = [ "purchase", purchase ] <> if which == "" then [] else [ which ]

-- | What was written about a purchase that is over: which one of its name.
talkOver :: String -> Int -> Thing
talkOver purchase time = [ "talk", purchase, show time ]

-- | An offer, opened from its producer.
offerThing :: String -> String -> Thing
offerThing producer offer = [ "producer", producer, offer ]

-- | Where one goes back to from here.
outer :: Thing -> Thing
outer [ "talk", _, _ ] = [ "over" ]
-- those that are over with one name, out of all of them
outer [ "over", _ ] = [ "over" ]
-- the questions about a purchase to open, one after the other
outer [ "open", _ ] = [ "open" ]
outer [ "request", request, "until", _ ] = [ "request", request, "until" ]
-- what one does about a producer, opened from it
outer [ "change", producer ] = [ "producer", producer ]
outer [ "remove", producer ] = [ "producer", producer ]
outer thing = if Array.length thing > 2 then Array.take 2 thing else []

-- | The name of a screen in the browser's history. A name is one line, so the
-- | end of a line parts them.
screen :: Part -> Thing -> String
screen part thing = String.joinWith "\n" (Array.cons (key part) thing)

-- | The screen with this name.
called :: String -> Maybe { part :: Part, thing :: Thing }
called name = case Array.uncons (String.split (String.Pattern "\n") name) of
  Just { head, tail } -> { part: _, thing: tail } <$> Array.find (\p -> key p == head) parts
  Nothing -> Nothing
