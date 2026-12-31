{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.ServerWord
Description : What the signature of a server is worth to a member
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A server signs how far a group goes ("KelGroups.Said"). A member keeps the
last such answer that agreed with the group. When the same server later shows
a group that has not what it had signed, the answer kept is the proof. A server
with another key, started from an older copy, signed nothing it does not show:
the answer kept then proves only that the actions were there.
-}
module Reactivegas.ServerWord (
    Worth (..),
    worth,
    worthAfter,
    Broken (..),
    broken,
    brokenAfter,
    Signed (..),
    signedValue,
) where

import Control.Monad (guard)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:), (.=))
import Data.Text (Text)
import KelGroups.Said (Answer (..), Said (..), contradicts, holds)
import KelGroups.ServerKey (ServerKey, serverKey, serverKeyText)
import Reactivegas.Reading (Actions, Earlier (..), nothingEarlier)

-- | An answer as servers write it.
newtype Signed = Signed Said
    deriving stock (Eq, Show)

instance FromJSON Signed where
    parseJSON = withObject "said" $ \o -> do
        key <- o .: "key" >>= either (fail . show) pure . serverKey
        Signed <$> (Said key <$> o .: "text" <*> o .: "signature")

instance ToJSON Signed where
    toJSON (Signed Said{saidKey, saidText, saidSignature}) =
        object ["key" .= serverKeyText saidKey, "text" .= saidText, "signature" .= saidSignature]

signedValue :: Said -> Value
signedValue = toJSON . Signed

-- | What an answer is worth beside the group it came with.
data Worth
    = -- | Signed with the key the group accepts, and true of the group: to be kept
      Agreed Said
    | -- | Signed with that key, and not true of the group
      Denied
    | -- | Signed with a key the group has not accepted
      OtherKey ServerKey
    | -- | There is none, or its signature is not good
      Unsigned
    deriving stock (Eq, Show)

-- | By the key the group accepts, its identifier and its actions.
worth :: ServerKey -> Text -> Actions -> Maybe Said -> Worth
worth = worthAfter nothingEarlier

-- | The same, by the actions after those the reader has put away.
worthAfter :: Earlier -> ServerKey -> Text -> Actions -> Maybe Said -> Worth
worthAfter earlier accepted group actions = \case
    Just said@Said{saidKey}
        | Just answer <- holds said ->
            if saidKey /= accepted
                then OtherKey saidKey
                else case answer of
                    -- One that names fewer actions than are shown is no proof
                    -- of the others: they could be gone tomorrow
                    Last{ofGroup, count}
                        | ofGroup == group && count == earlierCount earlier + length actions && not (denies earlier group (map fst actions) answer) -> Agreed said
                    _ -> Denied
    _ -> Unsigned

-- | What a server had signed of a group, that the group it shows denies.
data Broken = Broken
    { signedAt :: Integer
    , signedCount :: Int
    -- ^ How many actions it said the group had
    , byAnother :: Bool
    -- ^ Whether the server that shows the group now is another, with its own key
    , proof :: Value
    -- ^ For whoever has the group: they need not believe anybody
    }
    deriving stock (Eq, Show)

-- | The answer kept from before, the one of now, and the actions shown now.
broken :: Text -> Maybe Said -> Maybe Said -> Actions -> Maybe Broken
broken = brokenAfter nothingEarlier

-- | The same, by the actions after those the reader has put away.
brokenAfter :: Earlier -> Text -> Maybe Said -> Maybe Said -> Actions -> Maybe Broken
brokenAfter earlier group before now actions = do
    said <- before
    answer@Last{count, at} <- holds said
    guard (denies earlier group digests answer)
    let byAnother = maybe False (\it -> saidKey it /= saidKey said) (now >>= \it -> it <$ holds it)
        what
            | byAnother = "a server signed that this group had an action, and another server, with another key, shows the group without it" :: Text
            | otherwise = "a server signed that this group had an action which it no longer shows"
    pure
        Broken
            { signedAt = at
            , signedCount = count
            , byAnother
            , proof =
                object
                    [ "proof" .= what
                    , "group" .= group
                    , "signedBefore" .= signedValue said
                    , "signedNow" .= fmap signedValue now
                    , "actionsShownNow" .= digests
                    ]
            }
  where
    digests = map fst actions

{- | Whether the group has not what the answer says. Of the actions put away only
the last is known by its digest: what a server said of those before it was
looked at when they were here.
-}
denies :: Earlier -> Text -> [Text] -> Answer -> Bool
denies Earlier{earlierCount, earlierLast} group digests answer = case answer of
    Last{count, ofGroup, lastAction}
        | earlierCount == 0 -> contradicts group digests answer
        | count < earlierCount -> False
        | count == earlierCount -> ofGroup == group && earlierLast /= Just lastAction
        | otherwise -> contradicts group digests answer{count = count - earlierCount}
    _ -> False
