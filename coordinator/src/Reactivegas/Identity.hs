{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Identity
Description : A member's own keys and what they sign
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A member is a KERI identity: a history of signed events that the server
hosts and the member alone can extend. The keys never leave this side.

A person has one secret, and one identity for each group they take part in,
told apart by a random tag: nothing joins two of them but the secret.
Replacing the keys takes a new secret. Every secret ever made is kept,
oldest first. Which key signs is read from the hosted history, not
remembered here: a new secret is saved before the rotations that announce
its keys are sent, so whatever interrupts them leaves a usable identity.
-}
module Reactivegas.Identity (
    Seed,
    seedFromBytes,
    newSeed,
    seedBytes,
    seedText,
    readSeed,

    -- * The person's secret
    Secret,
    newSecret,
    secretFromBytes,
    secretText,
    readSecret,
    keysFor,
    derived,

    -- * One identity
    identityFor,
    keysInTurn,
    replacement,

    -- * From before the second key
    olderAs,
    withoutSecondKey,

    -- * Events
    Purpose (..),
    inception,
    rotation,
    interaction,

    -- * Other texts
    holdsKey,
    holdsNext,
    signText,
    signWith,
    signedText,
    signedByKey,
    keysReplaced,
    publicKeyText,
) where

import Control.Monad (guard, (>=>))
import Crypto.Error (maybeCryptoError)
import Crypto.Hash.Algorithms (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac)
import Crypto.PubKey.Ed25519 qualified as Ed
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base (Base16, Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import KelGroups.Kel (KelRefusal (NoQuantumKey), MemberKel, currentKeys, kelEvents, kelPrefix, replayKel, tip)
import KelGroups.Locked (quantumOf)
import Keri.Cesr.Decode qualified as Cesr
import Keri.Cesr.DerivationCode (DerivationCode (..))
import Keri.Cesr.Encode qualified as Cesr
import Keri.Cesr.Primitive (Primitive (..))
import Keri.Crypto.Ed25519 (KeyPair (..), publicKeyBytes, publicKeyFromBytes, sign, verify)
import Keri.Event (
    Event (..),
    InceptionData (..),
    RotationData (..),
    eventPrefix,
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

-- | The 32 bytes a copy of a group's key is opened with.
seedBytes :: Seed -> ByteString
seedBytes (Seed KeyPair{secretKey}) = convert secretKey

readSeed :: Text -> Maybe Seed
readSeed =
    either (const Nothing) Just . convertFromBase Base16 . TE.encodeUtf8
        >=> seedFromBytes

{- | The one secret of a person. The keys of every identity of theirs, one
for each group, come from it. It has no 'Show': it is never printed.
-}
newtype Secret = Secret ByteString

instance Eq Secret where
    a == b = secretText a == secretText b

newSecret :: IO Secret
newSecret = Secret <$> getRandomBytes 32

-- | Any 32 random bytes are a secret.
secretFromBytes :: ByteString -> Maybe Secret
secretFromBytes bytes = Secret bytes <$ guard (B.length bytes == 32)

-- | The form kept in the person's file.
secretText :: Secret -> Text
secretText (Secret s) = TE.decodeUtf8 (convertToBase Base16 s)

readSecret :: Text -> Maybe Secret
readSecret =
    either (const Nothing) Just . convertFromBase Base16 . TE.encodeUtf8
        >=> secretFromBytes

{- | The keys of one identity, told apart from the others by its tag: two
of each of the person's secrets, oldest first. Two, because a secret taken
up in place of another gives the key in use and the one after it.
-}
keysFor :: [Secret] -> Text -> [Seed]
keysFor secrets tag =
    [ seed
    | secret <- secrets
    , n <- ["0", "1"]
    , Just seed <- [seedFromBytes (derived secret ("reactivegas identity 1\n" <> tag <> "\n" <> n))]
    ]

-- | 32 bytes of their own for each purpose a secret serves.
derived :: Secret -> Text -> ByteString
derived (Secret s) purpose = convert (hmac s (TE.encodeUtf8 purpose) :: HMAC SHA256)

-- | What an identity is made for: to found a group, or to join one.
data Purpose = Found | Join Text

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
signedText kel text given = case fst (currentKeys kel) of
    [key] -> signedByKey key text given
    _ -> False

-- | Whether the key with this public half signed this.
signedByKey :: Text -> ByteString -> Text -> Bool
signedByKey key text given = fromMaybe False $ do
    Primitive{code = Ed25519PubKey, raw = public} <- right (Cesr.decode key)
    Primitive{code = Ed25519Sig, raw = bytes} <- right (Cesr.decode given)
    verified <- right (publicKeyFromBytes public)
    guard (verify verified text bytes)
    pure True
  where
    right = either (const Nothing) Just

{- | The keys an identity had before those in use, the latest first: at most
sixteen, which are the last eight times it was given a new secret. A stranger
can make a history of thousands of keys, and trying them all would keep a
server busy.
-}
keysReplaced :: MemberKel -> [Text]
keysReplaced kel =
    filter (`notElem` now) . take 16 . drop (length now) . concatMap keysOf . reverse $ kelEvents kel
  where
    now = fst (currentKeys kel)
    keysOf e = case event e of
        Inception InceptionData{keys} -> keys
        Rotation RotationData{keys} -> keys
        _ -> []

{- | What is written beside a signing key: the ML-KEM public key made from
the same seed, behind which the member's copy of a group's key is put.
-}
quantumAnchor :: Seed -> Pair
quantumAnchor seed =
    "quantum"
        .= TE.decodeUtf8 (convertToBase Base64URLUnpadded (quantumOf (seedBytes seed)))

{- | The first event of an identity, committing to the key after it. The
introduction is the digest of what shows who this is, if anything does.
-}
inception :: Purpose -> Maybe Text -> Seed -> Seed -> SignedEvent
inception purpose introduction current =
    firstEvent [quantumAnchor current] purpose introduction current

-- | A first event with this written beside what it is for.
firstEvent :: [Pair] -> Purpose -> Maybe Text -> Seed -> Seed -> SignedEvent
firstEvent beside purpose introduction current next =
    signed current $
        mkInception
            InceptionConfig
                { icKeys = [publicKeyText current]
                , icSigningThreshold = 1
                , icNextKeys = [commitment next]
                , icNextThreshold = 1
                , icConfig = []
                , icAnchors = [anchor]
                }
  where
    anchor =
        object $
            case purpose of
                Found -> ["t" .= ("found" :: Text)]
                Join group -> ["t" .= ("join" :: Text), "group" .= group]
                <> ["introduction" .= d | Just d <- [introduction]]
                <> beside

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
                , rcAnchors = [object [quantumAnchor revealed]]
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

-- | Sign a text with one key, whichever the history has in use.
signWith :: Seed -> ByteString -> Text
signWith = signature

-- | The pair of the newest secret: the key in use and the one after it.
newestKeys :: [Secret] -> Text -> Maybe (Seed, Seed)
newestKeys secrets tag = case keysFor (take 1 (reverse secrets)) tag of
    [current, next] -> Just (current, next)
    _ -> Nothing

-- | The first event of the identity with this tag, on the newest secret.
identityFor :: Purpose -> Maybe Text -> [Secret] -> Text -> Maybe SignedEvent
identityFor purpose introduction secrets tag =
    uncurry (inception purpose introduction) <$> newestKeys secrets tag

{- | The identifiers that a version from before the second key gave an
identity with this tag, made for this and with nothing that says who it is:
its first event had no ML-KEM key. This version makes another identifier from
the same secret and tag.
-}
olderAs :: Purpose -> [Secret] -> Text -> [Text]
olderAs purpose secrets tag =
    [ eventPrefix (event (firstEvent [] purpose Nothing current next))
    | n <- [1 .. length secrets]
    , Just (current, next) <- [newestKeys (take n secrets) tag]
    ]

-- | Whether a first event is refused because it has no ML-KEM key.
withoutSecondKey :: SignedEvent -> Bool
withoutSecondKey first = either (== NoQuantumKey) (const False) (replayKel first [])

{- | Every key the identity could have in use, the likeliest first. Before
signing in its history cannot be read, so each is tried in turn.
-}
keysInTurn :: [Secret] -> Text -> [Seed]
keysInTurn secrets tag = concatMap (\s -> keysFor [s] tag) (reverse secrets)

{- | The next rotation that moves an identity to the keys of the newest
secret: two are needed, and whatever was interrupted before, two are
enough. Just Nothing once it is there; Nothing without the key in use or
the one after it.
-}
replacement :: [Secret] -> Text -> MemberKel -> Maybe (Maybe SignedEvent)
replacement secrets tag kel = do
    (current, next) <- newestKeys secrets tag
    let keys = keysFor secrets tag
    guard (holdsKey keys kel)
    if isCurrent kel current && committed kel == [commitment next]
        then pure Nothing
        else
            let after = if committed kel == [commitment current] then next else current
             in Just <$> rotation keys after kel
