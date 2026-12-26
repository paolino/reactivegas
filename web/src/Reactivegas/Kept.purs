-- | The whole group as this browser last read it: every signed action, with what
-- | members wrote still locked. The server may stop answering without a word,
-- | and it is too late then to ask it for a copy.
module Reactivegas.Kept
  ( Copy
  , keep
  , kept
  , drop
  , refuse
  , allow
  , file
  ) where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), isJust)
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Browser as Browser

-- | `read` is when, in seconds; `movedTo` is empty for a group that stays.
type Copy = { read :: Number, head :: String, movedTo :: String, histories :: Object (Array Json) }

foreign import putImpl :: String -> Copy -> (Boolean -> Effect Unit) -> Effect Unit
foreign import getImpl :: Maybe Copy -> (Copy -> Maybe Copy) -> String -> (Maybe Copy -> Effect Unit) -> Effect Unit
foreign import dropImpl :: String -> (Boolean -> Effect Unit) -> Effect Unit

waitFor :: forall a. ((a -> Effect Unit) -> Effect Unit) -> Aff a
waitFor go = makeAff \done -> go (done <<< Right) $> nonCanceler

-- | Whether the copy is there now: not where the member wants none, nor where
-- | the browser stores nothing.
keep :: String -> Copy -> Aff Boolean
keep group copy = do
  unwanted <- isJust <$> liftEffect (Browser.load (refused group))
  if unwanted then pure false else waitFor (putImpl group copy)

kept :: String -> Aff (Maybe Copy)
kept group = waitFor (getImpl Nothing Just group)

drop :: String -> Aff Unit
drop group = void (waitFor (dropImpl group))

-- | The member wants no copy of this group in this browser.
refuse :: String -> Aff Unit
refuse group = liftEffect (Browser.save (refused group) "yes") *> drop group

allow :: String -> Effect Unit
allow group = Browser.remove (refused group)

refused :: String -> String
refused group = "no-copy:" <> group

-- | The file that `group download` writes, and that a server starts a group from.
file :: String -> Object (Array Json) -> String
file group histories =
  stringify (encodeJson { copy: "kelgroups 1", group, kels: Object.values histories })
