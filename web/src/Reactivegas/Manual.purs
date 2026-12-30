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

-- | The page about what is in view in a group.
about :: Part -> Thing -> String
about part thing = case part, thing of
  Purchases, _ -> "guide/buying"
  Producers, _ -> "guide/buying"
  Money, _ -> "guide/money"
  Group, [ "members" ] -> "guide/start-a-group"
  Group, [ "asker" ] -> "guide/decisions"
  Group, [ "notCounted" ] -> "guide/when-refused"
  Group, [ "group" ] -> "guide/server"
  Group, [ "copy" ] -> "guide/server"
  Group, _ -> "guide/decisions"
  You, [ "leave" ] -> "guide/decisions"
  You, [] -> "guide/the-page"
  You, [ "alerts" ] -> "guide/the-page"
  You, [ "language" ] -> "guide/the-page"
  You, [ "explained" ] -> "guide/the-page"
  You, _ -> "guide/identity"
