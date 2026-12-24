-- | The Haskell rules, asked by JSON. Nothing in this page decides what a
-- | group allows, checks a signature or signs: it all happens in there.
module Reactivegas.Rules
  ( Trouble
  , ask
  , randomHex
  ) where

import Prelude

import Data.Argonaut.Core (Json, stringify)
import Data.Argonaut.Decode (decodeJson, printJsonDecodeError, (.:), (.:?))
import Data.Argonaut.Parser (jsonParser)
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt, makeAff, nonCanceler)
import Effect.Exception (Error, message)

-- | A stable name and a sentence for people.
type Trouble = { error :: String, detail :: String }

foreign import askImpl
  :: String -> (Error -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

-- | 32 random bytes in hexadecimal.
foreign import randomHex :: Effect String

ask :: Json -> Aff (Either Trouble Json)
ask question = do
  r <- attempt $ makeAff \done -> do
    askImpl (stringify question) (done <<< Left) (done <<< Right)
    pure nonCanceler
  pure case r of
    Left e -> Left { error: "rulesFailed", detail: message e }
    Right text -> case parsed text of
      Left e -> Left { error: "rulesFailed", detail: e }
      Right answer -> answer
  where
  parsed text = do
    json <- jsonParser text
    lmap printJsonDecodeError do
      o <- decodeJson json
      ok <- o .:? "ok"
      case ok of
        Just value -> pure (Right value)
        Nothing -> do
          error <- o .: "error"
          detail <- o .: "detail"
          pure (Left { error, detail })
