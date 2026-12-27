-- | What this browser keeps of the person: their secrets, oldest first, and
-- | the identity they have in each group. Nothing is ever removed, and each
-- | thing has an entry of its own, so two tabs cannot undo each other.
module Reactivegas.Home
  ( Entry
  , Home
  , Place
  , Pending
  , addCopied
  , addFiled
  , addSecrets
  , addPlaces
  , entryOf
  , forget
  , founders
  , foundThere
  , here
  , keep
  , olderMade
  , prefer
  , place
  , read
  , settled
  , together
  , unsent
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String (Pattern(..))
import Data.String as String
import Data.Traversable (for_, traverse_)
import Data.Tuple (Tuple(..), fst, snd)
import Effect (Effect)
import Reactivegas.Browser as Browser
import Reactivegas.Talk (parsed)

-- | The identity a person has in one group, as it moves between devices.
type Place = { server :: String, group :: String, identity :: String, tag :: String }

-- | The first event of an identity, kept to send it again, the request an
-- | admin needs, if it asked to join, and whether the server took the event.
type Pending = { event :: String, signed :: String, request :: Maybe String, sent :: Boolean }

type Entry =
  { server :: String
  , group :: String
  , identity :: String
  , tag :: String
  , pending :: Maybe Pending
  }

-- | `filed` and `copied` are the secrets this browser has seen somewhere else:
-- | in a file it saved or opened, and in a copy on the server.
type Home =
  { secrets :: Array String
  , entries :: Array Entry
  , filed :: Array String
  , copied :: Array String
  }

place :: Entry -> Place
place e = { server: e.server, group: e.group, identity: e.identity, tag: e.tag }

-- | The identities kept to found a group with: the one in use first, and those
-- | set aside for it.
founders :: Effect (Array Entry)
founders = do
  one <- Browser.load "founder" <#> \kept -> kept >>= (hush <<< parsed) :: Maybe Entry
  others <- Browser.load "founders" <#> \kept -> kept >>= (hush <<< parsed) :: Maybe (Array Entry)
  pure (Array.fromFoldable one <> fromMaybe [] others)

-- | The entries whose group is there as far as this browser knows. One that a
-- | group was tried with, and not heard of, is still to found it: written in a
-- | list, a file or a copy, it would be taken for one that has.
settled :: Array Entry -> Effect (Array Entry)
settled entries = do
  trying <- map _.identity <$> founders
  made <- Browser.load "founder-made"
  pure (Array.filter (\e -> isNothing e.pending || made == Just e.identity || not (Array.elem e.identity trying)) entries)

-- | The group this identity founds was found there: what is said of it is still
-- | to be said, and it can go in the list meanwhile.
foundThere :: Entry -> Effect Unit
foundThere entry = Browser.save "founder-made" entry.identity

-- | An identity not known to have reached the server.
unsent :: Entry -> Boolean
unsent e = maybe false (not <<< _.sent) e.pending

-- | An identity made by a version from before the second key: its first
-- | event, kept here, has none, and no server takes it now.
olderMade :: Entry -> Boolean
olderMade e = maybe false (not <<< String.contains (Pattern "\"quantum\"") <<< _.event) e.pending

-- | The entries on one server.
here :: String -> Home -> Array Entry
here server home = Array.filter (\e -> e.server == server) home.entries

-- | The identity in a group of a server: of several, the one put first, and
-- | never one the server was not given while there is another.
entryOf :: String -> String -> Home -> Maybe Entry
entryOf server group home = Array.find (not <<< unsent) theirs <|> Array.head theirs
  where
  theirs = Array.filter (\e -> e.group == group) (here server home)

-- | Both lists, each identity once, in the order they had.
together :: Array Place -> Array Place -> Array Place
together one two = Array.nubByEq (\a b -> a.identity == b.identity) (one <> two)

type Ordered = { order :: Int, entry :: Entry }

secretsKept :: Effect (Array (Tuple Int String))
secretsKept = Browser.under "secret:" <#> \all ->
  Array.sortWith fst (map (\e -> Tuple (fromMaybe 0 (Int.fromString e.value)) e.key) all)

entriesKept :: Effect (Array Ordered)
entriesKept = Browser.under "group:" <#> \all ->
  Array.sortWith _.order (Array.mapMaybe (\e -> hush (parsed e.value)) all)

read :: Effect Home
read = do
  numbered <- secretsKept
  entries <- map _.entry <$> entriesKept
  filed <- marked "filed:" numbered
  copied <- marked "copied:" numbered
  pure { secrets: map snd numbered, entries, filed, copied }

-- | Keep these secrets too, after the ones here, in the order given.
addSecrets :: Array String -> Effect Unit
addSecrets new = for_ new \s -> do
  old <- secretsKept
  unless (Array.elem s (map snd old)) do
    let next = 1 + Array.foldl max 0 (map fst old)
    Browser.save ("secret:" <> s) (show next)

-- | These secrets, already kept here, are in a file.
addFiled :: Array String -> Effect Unit
addFiled = mark "filed:"

-- | These secrets, already kept here, are in a copy on the server.
addCopied :: Array String -> Effect Unit
addCopied = mark "copied:"

-- A mark names a secret by its number, so that the secret itself is stored in
-- one place only
mark :: String -> Array String -> Effect Unit
mark prefix secrets = secretsKept >>= traverse_ \(Tuple number secret) ->
  when (Array.elem secret secrets) $ Browser.save (prefix <> show number) "1"

marked :: String -> Array (Tuple Int String) -> Effect (Array String)
marked prefix numbered = Browser.under prefix <#> \marks ->
  map snd $ Array.filter (\(Tuple number _) -> Array.any (\m -> m.key == show number) marks) numbered

-- | Keep an identity, or what is new about one already here.
keep :: Entry -> Effect Unit
keep entry = do
  old <- entriesKept
  let
    order = case Array.find (\o -> o.entry.identity == entry.identity) old of
      Just o -> o.order
      Nothing -> 1 + Array.foldl max 0 (map _.order old)
  Browser.save ("group:" <> entry.identity) (stringify (encodeJson { order, entry }))

-- | Take one identity for its group before the others kept for it.
prefer :: Entry -> Effect Unit
prefer entry = do
  old <- entriesKept
  let same = Array.filter (\o -> o.entry.server == entry.server && o.entry.group == entry.group) old
  case Array.head same, Array.find (\o -> o.entry.identity == entry.identity) same of
    -- it changes place with the first of them
    Just first, Just chosen | first.order /= chosen.order -> do
      put first.order chosen.entry
      put chosen.order first.entry
    _, _ -> pure unit
  where
  put order it = Browser.save ("group:" <> it.identity) (stringify (encodeJson { order, entry: it }))

-- | Drop an identity that will never come to anything.
forget :: Entry -> Effect Unit
forget entry = Browser.remove ("group:" <> entry.identity)

-- | Keep the identities that are not here yet. Of one that a group was tried
-- | with here, and not heard of, they say that the group is there.
addPlaces :: Array Place -> Effect Unit
addPlaces places = do
  home <- read
  for_ places \p -> case Array.find (\e -> e.identity == p.identity) home.entries of
    Nothing -> keep { server: p.server, group: p.group, identity: p.identity, tag: p.tag, pending: Nothing }
    Just e | e.group == e.identity, Just { request: Nothing } <- e.pending -> keep e { pending = Nothing }
    _ -> pure unit
