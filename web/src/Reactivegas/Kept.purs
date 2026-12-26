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
  , fuller
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), isJust)
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Class (liftEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Browser as Browser

-- | `read` is when, in seconds; `movedTo` is empty for a group that stays;
-- | `checked` names the checks of changes of key that came out right, so the
-- | next reading makes no copy of those. They go with the copy and nowhere
-- | else: who could put a name there could make a wrong change be taken.
type Copy = { read :: Number, head :: String, movedTo :: String, histories :: Object (Array Json), checked :: Array String }

foreign import putImpl :: String -> Copy -> (Boolean -> Effect Unit) -> Effect Unit
foreign import getImpl :: Maybe Copy -> (Copy -> Maybe Copy) -> String -> (Maybe Copy -> Effect Unit) -> Effect Unit
foreign import dropImpl :: String -> (Boolean -> Effect Unit) -> Effect Unit

waitFor :: forall a. ((a -> Effect Unit) -> Effect Unit) -> Aff a
waitFor go = makeAff \done -> go (done <<< Right) $> nonCanceler

-- | Whether a copy is there now: not where the member wants none, nor where the
-- | browser stores nothing. A full disk leaves the one of before.
keep :: String -> Copy -> Aff Boolean
keep group copy = do
  unwanted <- isJust <$> liftEffect (Browser.load (refused group))
  if unwanted then pure false
  else waitFor (putImpl group copy) >>= if _ then pure true else isJust <$> kept group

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

-- | The histories to save: those of the copy, unless what is on show has more.
fuller :: Maybe Copy -> Maybe (Object (Array Json)) -> Maybe (Object (Array Json))
fuller copy shown = case _.histories <$> copy, shown of
  Just a, Just b -> Just (if size a >= size b then a else b)
  a, b -> a <|> b
  where
  size = sum <<< map Array.length

-- | The file that `group download` writes, and that a server starts a group from.
file :: String -> Object (Array Json) -> String
file group histories =
  stringify (encodeJson { copy: "kelgroups 1", group, kels: Object.values histories })
