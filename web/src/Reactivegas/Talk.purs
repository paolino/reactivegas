-- | Asking the server, and understanding what it answers.
module Reactivegas.Talk
  ( andThen
  , (>>>=)
  , decoded
  , parsed
  , request
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, printJsonDecodeError)
import Data.Argonaut.Parser (jsonParser)
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either)
import Effect.Aff (Aff, attempt)
import Effect.Exception (message)
import Reactivegas.Browser as Browser
import Reactivegas.Rules (Trouble)

parsed :: forall a. DecodeJson a => String -> Either Trouble a
parsed text = lmap (\detail -> { error: "answerNotUnderstood", detail }) do
  json <- jsonParser text
  lmap printJsonDecodeError (decodeJson json)

-- | A server's answer, or its refusal.
request :: Aff Browser.Answer -> Aff (Either Trouble String)
request go = do
  r <- attempt go
  pure case r of
    Left e -> Left { error: "noAnswer", detail: "The server does not answer: " <> message e }
    Right { status: 200, body } -> Right body
    Right { status, body } -> Left case parsed body of
      Right (t :: Trouble) -> plainly t
      Left _ -> { error: "status" <> show status, detail: "The server refused this." }

-- | Refusals whose server sentence is not for the person at the page.
plainly :: Trouble -> Trouble
plainly t = case t.error of
  "tooManyWaiting" -> t
    { detail = "This server holds too many identities that are in no group yet. Try again another day, or ask an admin of the group for its link." }
  "movedAway" -> t { detail = "This group has moved to " <> t.detail }
  _ -> t

infixl 1 andThen as >>>=

andThen :: forall a b. Aff (Either Trouble a) -> (a -> Aff (Either Trouble b)) -> Aff (Either Trouble b)
andThen go next = go >>= either (pure <<< Left) next

-- | An answer of the rules.
decoded :: forall a. DecodeJson a => Json -> Either Trouble a
decoded = lmap (\e -> { error: "rulesFailed", detail: printJsonDecodeError e }) <<< decodeJson
