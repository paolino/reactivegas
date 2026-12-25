-- | The actions of each group as this browser last read them, so that a
-- | server which has lost some can be noticed.
module Reactivegas.Memory
  ( Actions
  , remembered
  , keep
  , goOn
  , forget
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Maybe (Maybe, fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple, fst)
import Effect (Effect)
import Reactivegas.Browser as Browser

type Actions = Array (Tuple String Number)

key :: String -> String
key group = "seen:" <> group

-- | Nothing for a group never read here.
remembered :: String -> Effect Actions
remembered group = do
  text <- Browser.load (key group)
  pure (fromMaybe [] (text >>= parsed))
  where
  parsed :: String -> Maybe Actions
  parsed text = hush (jsonParser text) >>= \json -> hush (decodeJson json)

-- | What was read adds to what is remembered, and never takes from it: another
-- | tab may have read more meanwhile.
keep :: String -> Actions -> Effect Unit
keep group actions = do
  before <- remembered group
  let held = Set.fromFoldable (map fst before)
  let more = Array.filter (\a -> not (Set.member (fst a) held)) actions
  unless (Array.null more) $ write group (before <> more)

-- | The person goes on with what they were shown.
goOn :: String -> Actions -> Effect Unit
goOn = write

forget :: String -> Effect Unit
forget group = Browser.remove (key group)

write :: String -> Actions -> Effect Unit
write group actions = Browser.save (key group) (stringify (encodeJson actions))
