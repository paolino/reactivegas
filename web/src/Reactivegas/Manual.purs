-- | The documentation, as pages of the page: which one is open, and which one
-- | is about what is in view.
module Reactivegas.Manual
  ( Leaf
  , about
  , framed
  , leaf
  , leaves
  , next
  , section
  , unframed
  ) where

import Prelude

import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Reactivegas.Page.Part (Part(..), Thing)

-- | One page, as it was made from the repository's documentation.
type Leaf = { name :: String, title :: String, html :: String }

leaves :: String -> Maybe (Array Leaf)
leaves text = hush (decodeJson =<< parseJson text)

-- | The page that `guide/money#section` names, or the first.
leaf :: String -> Array Leaf -> Maybe Leaf
leaf at pages = case Array.find (\p -> p.name == String.takeWhile (_ /= String.codePointFromChar '#') at) pages of
  Nothing -> Array.head pages
  found -> found

section :: String -> String
section at = maybe "" (\i -> String.drop (i + 1) at) (String.indexOf (String.Pattern "#") at)

next :: Leaf -> Array Leaf -> Maybe Leaf
next this pages = Array.index pages =<< map (_ + 1) (Array.findIndex (\p -> p.name == this.name) pages)

-- | The name of a screen in the browser's history, with the page of the help
-- | that stands before it.
framed :: Maybe String -> String -> String
framed help screen = maybe screen (\at -> "help\n" <> at <> "\n" <> screen) help

unframed :: String -> { help :: Maybe String, screen :: String }
unframed name = fromMaybe { help: Nothing, screen: name } do
  rest <- String.stripPrefix (String.Pattern "help\n") name
  end <- String.indexOf (String.Pattern "\n") rest
  pure { help: Just (String.take end rest), screen: String.drop (end + 1) rest }

-- | The page about what is in view in a group, at the section about it: the
-- | sections have the same name in every language.
about :: Part -> Thing -> String
about part thing = case part, thing of
  Purchases, [ "open" ] -> "guide/running-a-purchase#opening"
  Purchases, [ "open", _ ] -> "guide/running-a-purchase#days"
  Purchases, [ "open", _, _ ] -> "guide/running-a-purchase#days"
  Purchases, [ "ask" ] -> "guide/buying#asking"
  Purchases, [ "assistant" ] -> "guide/buying#assistant"
  Purchases, [ "request", _ ] -> "guide/buying#asking"
  Purchases, [ "purchase", _, "order" ] -> "guide/buying#ordering"
  Purchases, [ "purchase", _, "talk" ] -> "guide/buying#questions"
  Purchases, [ "purchase", _, "all" ] -> "guide/running-a-purchase#closing-orders"
  Purchases, [ "purchase", _, "close" ] -> "guide/running-a-purchase#paying"
  Purchases, [ "purchase", _, "until" ] -> "guide/running-a-purchase#days"
  Purchases, [ "purchase", _, "arrives" ] -> "guide/running-a-purchase#days"
  Purchases, [ "purchase", _, "stop" ] -> "guide/running-a-purchase#cancelling"
  Purchases, _ -> "guide/buying"
  Producers, [ "change", _ ] -> "guide/producers#changes"
  Producers, [ "vote", _ ] -> "guide/producers#changes"
  Producers, _ -> "guide/producers"
  Money, [ "fund" ] -> "guide/money#common-fund"
  Money, [ "cash" ] -> "guide/money#cash"
  Money, [ "between" ] -> "guide/money#cash"
  Money, _ -> "guide/money"
  Group, [ "members" ] -> "guide/decisions#admins"
  Group, [ "asker" ] -> "guide/start-a-group#bring-in"
  Group, [ "said" ] -> "guide/the-page#board"
  Group, [ "notCounted" ] -> "guide/when-refused"
  Group, [ "group" ] -> "guide/the-page#names"
  Group, [ "copy" ] -> "guide/server"
  Group, [ "rules" ] -> "guide/decisions#rules"
  Group, _ -> "guide/decisions"
  You, [ "leave" ] -> "guide/leaving"
  You, [] -> "guide/identity"
  You, [ "called" ] -> "guide/the-page#names"
  You, [ "reach" ] -> "guide/the-page#reach"
  You, [ "alerts" ] -> "guide/the-page#alerts"
  You, [ "language" ] -> "guide/the-page"
  You, [ "names" ] -> "guide/the-page#names"
  You, [ "explained" ] -> "guide/the-page"
  You, _ -> "guide/identity"
