-- | The assistant a member brings with their own key. The page calls it itself:
-- | the group's server sees neither the key nor what is said.
module Reactivegas.Assistant.Asking
  ( Line
  , Model
  , Own
  , Refusal
  , Spoken
  , answer
  , costs
  , model
  , models
  , spoken
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Int (round)
import Data.Maybe (Maybe(..), maybe)
import Data.String as String
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Foreign.Object (Object)
import Foreign.Object as Object
import Data.Tuple (Tuple(..))

-- | The key at OpenRouter and the model, with its name; and whether it is told
-- | what the reader calls the members.
type Own = { key :: String, model :: Model, names :: Boolean }

-- | A model by its identifier, and what one answer costs, more or less, in
-- | hundredths of a dollar.
type Model = { id :: String, name :: String, cost :: Number }

type Line = { mine :: Boolean, text :: String }

-- | Why it did not answer, in a word of ours, and what the provider said of it.
type Refusal = { why :: String, said :: String }

type To = { address :: String, key :: String }

foreign import modelsImpl :: To -> (Refusal -> Effect Unit) -> (Array Model -> Effect Unit) -> Effect Unit
foreign import modelImpl :: To -> String -> (Refusal -> Effect Unit) -> (Model -> Effect Unit) -> Effect Unit
foreign import answerImpl :: To -> String -> String -> Array Line -> (Refusal -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

at :: String -> To
at key = { address: "https://openrouter.ai/api/v1", key }

waited :: forall a. ((Refusal -> Effect Unit) -> (a -> Effect Unit) -> Effect Unit) -> Aff (Either Refusal a)
waited go = makeAff \done -> go (done <<< Right <<< Left) (done <<< Right <<< Right) $> nonCanceler

-- | The most used now, if the key is good.
models :: String -> Aff (Either Refusal (Array Model))
models = waited <<< modelsImpl <<< at

-- | One the person found, by its name or the address of its page.
model :: String -> String -> Aff (Either Refusal Model)
model key = waited <<< modelImpl (at key)

-- | Cents with one figure after the point, or nothing where they are less.
costs :: Model -> { free :: Boolean, cents :: Maybe String }
costs m = { free: m.cost <= 0.0, cents: if tenths == 0 then Nothing else Just (show (tenths / 10) <> "." <> show (tenths `mod` 10)) }
  where
  tenths = round (m.cost * 10.0)

-- | What it answers to the talk so far, having been told this before.
answer :: Own -> String -> Array Line -> Aff (Either Refusal String)
answer own how talk = waited (answerImpl (at own.key) own.model.id how talk)

-- | An answer as the person reads it, and what it has to sign, if anything: the
-- | members it numbered have their names back.
type Spoken = { says :: String, prepared :: Maybe String }

spoken :: Object String -> String -> Spoken
spoken names text = { says: String.trim (unfenced (named before)), prepared: map (const from) at }
  where
  at = String.indexOf (String.Pattern "{") text
  before = maybe text (\n -> String.take n text) at
  from = maybe "" (\n -> String.drop n text) at
  -- the mark of a block of code before the draft is not part of what it says
  unfenced s = case String.lastIndexOf (String.Pattern "```") s of
    Just n | String.trim (String.drop n s) `Array.elem` [ "```", "```json" ] -> String.take n s
    _ -> s
  -- the longest first: member-12 begins as member-1
  named s = Array.foldl (\t (Tuple number name) -> String.replaceAll (String.Pattern number) (String.Replacement name) t) s
    (Array.sortBy (\(Tuple a _) (Tuple b _) -> compare (String.length b) (String.length a)) (Object.toUnfoldable names))
