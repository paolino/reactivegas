-- | The actions of each group as this browser last read them, so that a
-- | server which has lost some can be noticed; and the last thing the server
-- | signed that was true of them, so that it can be proved.
module Reactivegas.Memory
  ( Actions
  , remembered
  , givenUp
  , giveUp
  , said
  , keepSaid
  , keep
  , renew
  , forget
  , Had
  , admins
  , ends
  , keepEnds
  , keepAdmins
  , had
  , bringHad
  , dropHad
  , knownFrom
  , broughtFrom
  , dropFrom
  , agreed
  , agree
  ) where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Maybe (Maybe, fromMaybe, isNothing, maybe)
import Data.Set as Set
import Data.Tuple (Tuple, fst)
import Effect (Effect)
import Foreign.Object (Object)
import Reactivegas.Browser as Browser

type Actions = Array (Tuple String Number)

-- | What a person had seen of a group on another address, as their identity
-- | file says it: where, the last action by digest and time, and the admins.
type Had = { server :: String, head :: String, time :: Number, admins :: Array String }

-- | The admins of a group when it was last read with nothing to ask about.
admins :: String -> Effect (Maybe (Array String))
admins group = stored ("admins:" <> group)

keepAdmins :: String -> Array String -> Effect Unit
keepAdmins group = Browser.save ("admins:" <> group) <<< stringify <<< encodeJson

-- | The last event read of each one's own history, then: who replaced a key has
-- | replaced it for good.
ends :: String -> Effect (Maybe (Object String))
ends group = stored ("ends:" <> group)

keepEnds :: String -> Object String -> Effect Unit
keepEnds group = Browser.save ("ends:" <> group) <<< stringify <<< encodeJson

had :: String -> Effect (Maybe Had)
had group = stored ("had:" <> group)

-- | Of two, what was seen later.
bringHad :: String -> Had -> Effect Unit
bringHad group new = had group >>= \old ->
  unless (maybe false (\o -> o.time > new.time) old) $
    Browser.save ("had:" <> group) (stringify (encodeJson new))

dropHad :: String -> Effect Unit
dropHad group = Browser.remove ("had:" <> group)

-- | The server a group was on for the person, where nothing they had seen of it
-- | is known: an identity file says at least that.
knownFrom :: String -> Effect (Maybe String)
knownFrom group = Browser.load ("from:" <> group)

-- | Kept, where nothing else is known of the group, until there is nothing to
-- | ask about it. The first one stays.
broughtFrom :: String -> String -> Effect Unit
broughtFrom group server = do
  seen <- remembered group
  file <- had group
  first <- knownFrom group
  when (Array.null seen && isNothing file && isNothing first) $ Browser.save ("from:" <> group) server

dropFrom :: String -> Effect Unit
dropFrom group = Browser.remove ("from:" <> group)

-- | What the person said yes to, before going on with a group.
agreed :: String -> Effect (Maybe String)
agreed group = Browser.load ("agreed:" <> group)

agree :: String -> String -> Effect Unit
agree group = Browser.save ("agreed:" <> group)

stored :: forall a. DecodeJson a => String -> Effect (Maybe a)
stored name = Browser.load name <#> \text ->
  text >>= (hush <<< jsonParser) >>= (hush <<< decodeJson)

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

-- | The group was put away up to its last action: that alone is remembered beside
-- | it.
renew :: String -> Effect Unit
renew group = remembered group >>= write group <<< Array.takeEnd 1

-- | The actions seen that went with another history, when the admins chose the
-- | one the group goes on with. They are remembered no more, and none of them is
-- | new if it is seen again.
givenUp :: String -> Effect (Array String)
givenUp group = fromMaybe [] <$> stored ("given-up:" <> group)

giveUp :: String -> Array String -> Effect Unit
giveUp group gone = unless (Array.null gone) do
  before <- givenUp group
  Browser.save ("given-up:" <> group) (stringify (encodeJson (Array.nub (before <> gone))))
  seen <- remembered group
  write group (Array.filter (\a -> not (Array.elem (fst a) gone)) seen)

forget :: String -> Effect Unit
forget group = Browser.remove (key group) *> Browser.remove (saidKey group)

saidKey :: String -> String
saidKey group = "said:" <> group

said :: String -> Effect (Maybe Json)
said group = Browser.load (saidKey group) <#> \text -> text >>= hush <<< jsonParser

keepSaid :: String -> Json -> Effect Unit
keepSaid group = Browser.save (saidKey group) <<< stringify

write :: String -> Actions -> Effect Unit
write group actions = Browser.save (key group) (stringify (encodeJson actions))
