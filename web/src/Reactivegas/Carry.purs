-- | One's identity in other browsers: in a file, or in a copy on the server.
-- | Both are locked with a password, here, by the Haskell rules.
module Reactivegas.Carry
  ( Kept
  , Opener
  , deleteCopy
  , hasCopy
  , leaveCopy
  , lock
  , openCopy
  , opener
  , thereIs
  , unlock
  ) where

import Prelude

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

unlock :: String -> String -> Aff (Either Trouble Kept)
unlock password text = case parsed text of
  Left _ -> pure (Left { error: "notAFile", detail: "This file is not a locked identity." })
  Right (file :: Json) ->
    ask ("ask" := "unlock" ~> "password" := Browser.plain password ~> "file" := file ~> jsonEmptyObject)
      >>>= (pure <<< decoded)
      >>>= fresh

opener :: String -> String -> Aff (Either Trouble Opener)
opener name password =
  ask ("ask" := "opener" ~> "name" := name ~> "password" := Browser.plain password ~> jsonEmptyObject)
    >>>= (pure <<< decoded)

-- | Whether a member left a copy on this server.
hasCopy :: String -> Aff (Either Trouble Boolean)
hasCopy identity =
  map (_ >>= parsed) (request (Browser.get ("/copies/of/" <> identity)))
    >>>= \(r :: { copy :: Boolean }) -> pure (Right r.copy)

-- | The locked copy, or a refusal if this name and password have none.
thereIs :: Opener -> Aff (Either Trouble String)
thereIs { place } =
  map (_ >>= parsed) (request (Browser.get ("/copies/" <> place)))
    >>>= \(r :: { copy :: String }) -> pure (Right r.copy)

openCopy :: Opener -> Aff (Either Trouble Kept)
openCopy by = thereIs by >>>= opened by >>>= fresh

opened :: Opener -> String -> Aff (Either Trouble Kept)
opened by copy =
  ask ("ask" := "open" ~> "opener" := by ~> "copy" := copy ~> jsonEmptyObject) >>>= (pure <<< decoded)

-- | Refuse keys that were replaced since.
fresh :: Kept -> Aff (Either Trouble Kept)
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
      >>>= \(r :: { inUse :: Boolean }) -> pure
        if r.inUse then Right kept
        else Left
          { error: "oldKeys"
          , detail: "This is from before your key was replaced, and no longer works. Open a newer file, or the copy on the server."
          }

-- | Leave a copy, or bring it up to date. The names given in other browsers
-- | are kept.
leaveCopy :: Opener -> Kept -> Aff (Either Trouble Unit)
leaveCopy by kept = do
  there <- thereIs by >>>= opened by
  let
    others = case there of
      Right k -> k.names
      Left _ -> Object.empty
  change { identity: kept.identity, secrets: kept.secrets } by
    (Just (kept { names = Object.union kept.names others }))

deleteCopy :: Identity -> Aff (Either Trouble Unit)
deleteCopy me = change me { place: "", key: "" } Nothing

change :: Identity -> Opener -> Maybe Kept -> Aff (Either Trouble Unit)
change me by kept =
  history me.identity >>>= \events -> do
    time <- liftEffect Browser.nowExactly
    random <- liftEffect randomHex
    ask
      ( "ask" := "seal"
          ~> "opener" := by
          ~> "history" := events
          ~> "secrets" := me.secrets
          ~> "time" := time
          ~> "random" := [ random ]
          ~> ("kept" :=? kept)
          ~>? jsonEmptyObject
      )
      >>>= \signed -> map (map (const unit)) (request (Browser.post "/copies" (stringify signed)))
