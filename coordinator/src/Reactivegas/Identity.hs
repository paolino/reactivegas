{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Identity
Description : A member's own keys and what they sign
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A member is a KERI identity: a history of signed events that the server
hosts and the member alone can extend. The keys never leave this side.

The secrets are kept as every seed ever made, oldest first. Which one
signs is read from the hosted history, not remembered here: a new seed is
saved before the rotation that announces it is sent, so whatever
interrupts a rotation leaves a usable identity.
-}
module Reactivegas.Identity (
    Seed,
    seedFromBytes,
    newSeed,
    seedText,
    readSeed,

    -- * Events
    inception,
    rotation,
    interaction,

    -- * Other texts
    holdsKey,
    holdsNext,
    signText,
    signedText,
) where

import Control.Monad (guard, (>=>))
import Crypto.Error (maybeCryptoError)
import Crypto.PubKey.Ed25519 qualified as Ed
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value)
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import KelGroups.Kel (MemberKel, currentKeys, kelEvents, kelPrefix, tip)
import Keri.Cesr.Decode qualified as Cesr
import Keri.Cesr.DerivationCode (DerivationCode (..))
import Keri.Cesr.Encode qualified as Cesr
import Keri.Cesr.Primitive (Primitive (..))
import Keri.Crypto.Ed25519 (KeyPair (..), publicKeyBytes, publicKeyFromBytes, sign, verify)
import Keri.Event (
    Event (..),
    InceptionData (..),
    RotationData (..),
    eventSequenceNumber,
 )
import Keri.Event.Inception (InceptionConfig (..), mkInception)
import Keri.Event.Interaction (InteractionConfig (..), mkInteraction)
import Keri.Event.Rotation (RotationConfig (..), mkRotation)
import Keri.Event.Serialize (serializeEvent)
import Keri.Kel (SignedEvent (..))
import Keri.KeyState.PreRotation (commitKey)

-- | The secret of one signing key. It has no 'Show': it is never printed.
newtype Seed = Seed KeyPair

instance Eq Seed where
    a == b = seedText a == seedText b

newSeed :: IO Seed
newSeed = do
    bytes <- getRandomBytes 32
    maybe newSeed pure (seedFromBytes bytes)

-- | Any 32 random bytes are a key.
seedFromBytes :: ByteString -> Maybe Seed
seedFromBytes bytes = do
    sk <- maybeCryptoError (Ed.secretKey bytes)
    pure (Seed KeyPair{secretKey = sk, publicKey = Ed.toPublic sk})

-- | The form kept in the member's file.
seedText :: Seed -> Text
seedText (Seed KeyPair{secretKey}) =
    TE.decodeUtf8 (convertToBase Base16 (convert secretKey :: ByteString))

readSeed :: Text -> Maybe Seed
readSeed =
    either (const Nothing) Just . convertFromBase Base16 . TE.encodeUtf8
        >=> seedFromBytes

publicKeyText :: Seed -> Text
publicKeyText (Seed kp) =
    Cesr.encode
        Primitive{code = Ed25519PubKey, raw = publicKeyBytes (publicKey kp)}

commitment :: Seed -> Text
commitment = either error id . commitKey . publicKeyText

signed :: Seed -> Event -> SignedEvent
signed seed event =
    SignedEvent{event, signatures = [(0, signature seed (serializeEvent event))]}

signature :: Seed -> ByteString -> Text
signature (Seed kp) text =
    Cesr.encode Primitive{code = Ed25519Sig, raw = sign kp text}

-- | Sign with the key in use, if it is among these.
signText :: [Seed] -> ByteString -> MemberKel -> Maybe Text
signText seeds text kel = (`signature` text) <$> find (isCurrent kel) seeds

-- | Whether the key a history has in use signed this.
signedText :: MemberKel -> ByteString -> Text -> Bool
signedText kel text given = fromMaybe False $ do
    [key] <- Just (fst (currentKeys kel))
    Primitive{code = Ed25519PubKey, raw = public} <- right (Cesr.decode key)
    Primitive{code = Ed25519Sig, raw = bytes} <- right (Cesr.decode given)
    verified <- right (publicKeyFromBytes public)
    guard (verify verified text bytes)
    pure True
  where
    right = either (const Nothing) Just

-- | The first event of an identity, committing to the key after it.
inception :: Seed -> Seed -> SignedEvent
inception current next =
    signed current $
        mkInception
            InceptionConfig
                { icKeys = [publicKeyText current]
                , icSigningThreshold = 1
                , icNextKeys = [commitment next]
                , icNextThreshold = 1
                , icConfig = []
                , icAnchors = []
                }

{- | Move to the key the history committed to, and commit to the given new
one. The seeds may hold others, of rotations that were never announced.
-}
rotation :: [Seed] -> Seed -> MemberKel -> Maybe SignedEvent
rotation seeds next kel = do
    revealed <- find ((== committed kel) . pure . commitment) seeds
    pure . signed revealed $
        mkRotation
            RotationConfig
                { rcPrefix = kelPrefix kel
                , rcSequenceNumber = nextNumber kel
                , rcPriorDigest = tip kel
                , rcKeys = [publicKeyText revealed]
                , rcSigningThreshold = 1
                , rcNextKeys = [commitment next]
                , rcNextThreshold = 1
                , rcConfig = []
                , rcAnchors = []
                }

-- | Sign one anchor on top of the hosted history with its current key.
interaction :: [Seed] -> Value -> MemberKel -> Maybe SignedEvent
interaction seeds anchor kel = do
    seed <- find (isCurrent kel) seeds
    pure . signed seed $
        mkInteraction
            InteractionConfig
                { ixPrefix = kelPrefix kel
                , ixSequenceNumber = nextNumber kel
                , ixPriorDigest = tip kel
                , ixAnchors = [anchor]
                }

-- | Whether the key in use is among these.
holdsKey :: [Seed] -> MemberKel -> Bool
holdsKey seeds kel = any (isCurrent kel) seeds

{- | Whether the key after it is too. A copy made while a key was being
replaced can lack it: it signs, and cannot replace the key.
-}
holdsNext :: [Seed] -> MemberKel -> Bool
holdsNext seeds kel = any ((== committed kel) . pure . commitment) seeds

isCurrent :: MemberKel -> Seed -> Bool
isCurrent kel seed = fst (currentKeys kel) == [publicKeyText seed]

-- | What the last inception or rotation committed to.
committed :: MemberKel -> [Text]
committed kel =
    foldl (\before e -> fromMaybe before (next (event e))) [] (kelEvents kel)
  where
    next = \case
        Inception InceptionData{nextKeys} -> Just nextKeys
        Rotation RotationData{nextKeys} -> Just nextKeys
        _ -> Nothing

nextNumber :: MemberKel -> Int
nextNumber = (+ 1) . eventSequenceNumber . event . last . kelEvents
