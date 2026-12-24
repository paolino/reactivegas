-- | One's identity in other browsers: in a file, or in a copy on the server.
-- | Both are locked with a password, here, by the Haskell rules.
module Reactivegas.Carry
  ( CopyState
  , Kept
  , Opener
  , deleteCopy
  , copyState
  , hasBoth
  , leaveCopy
  , lock
  , openCopy
  , opener
  , thereIs
  , unlock
  ) where

import Prelude

import Data.Array as Array
import Data.Argonaut.Core (Json, jsonEmptyObject, stringify)
import Data.Argonaut.Encode ((:=), (~>), (~>?), (:=?))
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Reactivegas.Browser as Browser
import Reactivegas.Model (Identity, Names)
import Reactivegas.Rules (Trouble, ask, randomHex)
import Reactivegas.Talk (decoded, history, parsed, request, (>>>=))

-- | What moves.
type Kept = { identity :: String, secrets :: Array String, names :: Names }

-- | What a name and a password make. It is never stored: a lost browser would
-- | open the copy with it.
type Opener = { place :: String, key :: String }

-- | Whether a member left a copy on this server, and when it changed last.
type CopyState = { copy :: Boolean, time :: Number }

-- | The text of a file that the password opens.
lock :: String -> Kept -> Aff (Either Trouble String)
lock password kept = do
  random <- liftEffect (traverse (const randomHex) [ unit, unit ])
  map (map stringify) $ ask
    ( "ask" := "lock"
        ~> "password" := Browser.plain password
        ~> "kept" := kept
        ~> "random" := random
        ~> jsonEmptyObject
    )

unlock :: String -> String -> Aff (Either Trouble Opened)
unlock password text = case parsed text of
  Left _ -> pure (Left { error: "notAFile", detail: "This file is not a locked identity." })
  Right (file :: Json) ->
    ask ("ask" := "unlock" ~> "password" := Browser.plain password ~> "file" := file ~> jsonEmptyObject)
      >>>= (pure <<< decoded)
      >>>= fresh

opener :: String -> String -> Aff (Either Trouble Opener)
opener name password =
  ask ("ask" := "opener" ~> "name" := Browser.plain name ~> "password" := Browser.plain password ~> jsonEmptyObject)
    >>>= (pure <<< decoded)

copyState :: String -> Aff (Either Trouble CopyState)
copyState identity =
  map (_ >>= parsed) (request (Browser.get ("/copies/of/" <> identity)))

-- | The locked copy, or a refusal if this name and password have none.
thereIs :: Opener -> Aff (Either Trouble String)
thereIs { place } =
  map (_ >>= parsed) (request (Browser.get ("/copies/" <> place)))
    >>>= \(r :: { copy :: String }) -> pure (Right r.copy)

-- | An identity that was opened, and whether it can replace its key: one
-- | saved while the key was being replaced signs, and cannot.
type Opened = { kept :: Kept, replaces :: Boolean }

openCopy :: Opener -> Aff (Either Trouble Opened)
openCopy by = thereIs by >>>= opened by >>>= fresh

opened :: Opener -> String -> Aff (Either Trouble Kept)
opened by copy =
  ask ("ask" := "open" ~> "opener" := by ~> "copy" := copy ~> jsonEmptyObject) >>>= (pure <<< decoded)

-- | Refuse keys that were replaced since.
fresh :: Kept -> Aff (Either Trouble Opened)
fresh kept =
  history kept.identity >>>= \events ->
    ask
      ( "ask" := "inUse"
          ~> "identity" := kept.identity
          ~> "history" := events
          ~> "secrets" := kept.secrets
          ~> jsonEmptyObject
      )
      >>>= (pure <<< decoded)
      >>>= \(r :: { inUse :: Boolean, next :: Boolean }) -> pure
        if r.inUse then Right { kept, replaces: r.next }
        else Left
          { error: "oldKeys"
          , detail: "This is from before your key was replaced, and no longer works. Open a newer file, or the copy on the server."
          }

-- | Leave a copy, or bring it up to date. What other browsers put there, keys
-- | and names, stays: if one of them changes it meanwhile, start again from
-- | that. The answer is what the copy has now.
leaveCopy :: Opener -> Kept -> Aff (Either Trouble Kept)
leaveCopy by kept = go 5
  where
  go :: Int -> Aff (Either Trouble Kept)
  go tries =
    copyState kept.identity >>>= \before ->
      theirs >>>= \mine -> do
        let
          all = case mine of
            Just k | k.identity == kept.identity -> kept
              { names = Object.union kept.names k.names, secrets = Array.nub (kept.secrets <> k.secrets) }
            _ -> kept
        r <- change { identity: all.identity, secrets: all.secrets } before by (Just all)
        case r of
          Left { error: "olderChange" } | tries > 1 -> go (tries - 1)
          _ -> pure (all <$ r)
  -- Only a place known to be empty has nothing to keep
  theirs = thereIs by >>= case _ of
    Left { error: "noCopy" } -> pure (Right Nothing)
    Left t -> pure (Left t)
    Right copy -> map (map Just) (opened by copy)

-- | Whether the copy opens to these keys.
hasBoth :: Opener -> Array String -> Aff Boolean
hasBoth by keys = do
  there <- thereIs by >>>= opened by
  pure case there of
    Right k -> Array.all (_ `Array.elem` k.secrets) keys
    Left _ -> false

deleteCopy :: Identity -> Aff (Either Trouble Unit)
deleteCopy me = copyState me.identity >>>= \before -> change me before { place: "", key: "" } Nothing

change :: Identity -> CopyState -> Opener -> Maybe Kept -> Aff (Either Trouble Unit)
change me before by kept =
  history me.identity >>>= \events -> do
    now <- liftEffect Browser.nowExactly
    random <- liftEffect randomHex
    ask
      ( "ask" := "seal"
          ~> "opener" := by
          ~> "history" := events
          ~> "secrets" := me.secrets
          -- Later than the change before, also when that clock is ahead
          ~> "time" := max now (before.time + 1.0)
          ~> "after" := before.time
          ~> "random" := [ random ]
          ~> ("kept" :=? kept)
          ~>? jsonEmptyObject
      )
      >>>= \signed -> map (map (const unit)) (request (Browser.post "/copies" (stringify signed)))
