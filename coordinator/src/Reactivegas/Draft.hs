{- |
Module      : Reactivegas.Draft
Description : Actions written down for somebody to sign
Copyright   : (c) 2027 Paolo Veronelli
License     : BSD-3-Clause

Writing an action and signing it are two things: an assistant, or another
program, can do the first, and only the member whose key signs does the second.
A draft is the actions as they are signed, one after the other, and nothing in
it is signed: it has no key, no time and no place in a history. Whoever reads
one shows what it would do, and asks for each step.

One action about purchases, money or listings can also stand alone, without the
steps around it: it is the form an assistant is asked for.
-}
module Reactivegas.Draft (
    Draft (..),
    encodeDraft,
    readDraft,
) where

import Control.Monad (unless)
import Data.Aeson (Value (Object), eitherDecodeStrict, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import KelGroups.Group (Payload (App), decodePayload, encodePayload)
import Reactivegas.SupplyJson (decodeBuyingEvent, encodeBuyingEvent)

data Draft = Draft
    { draftGroup :: Maybe Text
    -- ^ The group it is for, if it says it
    , draftBy :: Maybe Text
    -- ^ The member it is for, if it says it
    , draftSteps :: [Payload]
    }
    deriving stock (Show, Eq)

encodeDraft :: Draft -> Value
encodeDraft Draft{draftGroup, draftBy, draftSteps} =
    object $
        ["steps" .= map encodePayload draftSteps]
            <> ["group" .= g | Just g <- [draftGroup]]
            <> ["by" .= m | Just m <- [draftBy]]

{- | Read a draft in what somebody pasted: an assistant writes words before it
and after it.
-}
readDraft :: Text -> Either String Draft
readDraft written = do
    let inside = T.dropWhileEnd (/= '}') (T.dropWhile (/= '{') written)
    unless (T.any (== '{') inside) $ Left "there is no { and }"
    eitherDecodeStrict (encodeUtf8 inside) >>= \case
        v@(Object o) | KeyMap.member "steps" o -> parseEither steps v
        v -> Draft Nothing Nothing . pure <$> own v
  where
    own v = App . encodeBuyingEvent <$> decodeBuyingEvent v
    steps = withObject "a draft" $ \o -> do
        unless (all (`elem` ["steps", "group", "by"]) (KeyMap.keys o)) $ fail "a field that a draft does not have"
        Draft <$> o .:? "group" <*> o .:? "by" <*> (o .: "steps" >>= traverse step)
    step :: Value -> Parser Payload
    step v =
        either fail pure $
            decodePayload v >>= \case
                App d -> own d
                other -> Right other
