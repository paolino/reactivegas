{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Locked
Description : An identity locked with a password
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

An identity moves between browsers and computers as a file, or as a copy on
the server that is opened by a name and a password. Both are locked here,
on the member's side: whoever keeps them cannot read them.

A password can be guessed by whoever has the locked text, as fast as their
computers go, and nobody notices. Each guess is made slow and large (Argon2id,
64 megabytes); only a good password makes them hopeless.
-}
module Reactivegas.Locked (
    Kept (..),

    -- * A file
    lock,
    unlock,

    -- * A copy on the server
    Opener (..),
    opener,
    seal,
    open,

    -- * Who can change the copy
    Change (..),
    signChange,
    signedChange,
) where

import Control.Monad (guard)
import Crypto.Cipher.ChaChaPoly1305 qualified as C
import Crypto.Error (maybeCryptoError)
import Crypto.Hash (SHA256 (SHA256), hashWith)
import Crypto.KDF.Argon2 qualified as Argon2
import Data.Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteArray (constEq, convert)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import KelGroups.Kel (MemberKel)
import Reactivegas.Identity (Seed, readSeed, seedText, signText, signedText)

-- | What moves: the identifier, its secrets, and the names given to members.
data Kept = Kept
    { identity :: Text
    , secrets :: [Seed]
    , names :: Map Text Text
    }
    deriving stock (Eq)

instance ToJSON Kept where
    toJSON Kept{identity, secrets, names} =
        object
            [ "identity" .= identity
            , "secrets" .= map seedText secrets
            , "names" .= names
            ]

instance FromJSON Kept where
    parseJSON = withObject "identity" $ \o ->
        Kept
            <$> o .: "identity"
            <*> (o .: "secrets" >>= maybe (fail "not a key") pure . traverse readSeed)
            <*> o .: "names"

-- ----------------------------------------------------------
-- A file
-- ----------------------------------------------------------

{- | Lock an identity with a password. The 16 and 24 bytes are random, and
new every time.
-}
lock :: ByteString -> ByteString -> Text -> Kept -> Maybe Value
lock salt nonce password kept = do
    key <- stretch 32 password salt
    sealed <- encrypt key nonce (fileLabel salt) kept
    pure $
        object
            [ "reactivegas" .= ("locked identity" :: Text)
            , "version" .= (1 :: Int)
            , "salt" .= hex salt
            , "sealed" .= sealed
            ]

-- | Nothing if the password is wrong or the file is damaged: nobody can tell.
unlock :: Text -> Value -> Maybe Kept
unlock password file = do
    (salt, sealed) <- parseMaybe parser file
    guard (B.length salt == 16)
    key <- stretch 32 password salt
    decrypt key (fileLabel salt) sealed
  where
    parser = withObject "locked identity" $ \o -> do
        kind <- o .: "reactivegas"
        version <- o .: "version"
        guard (kind == ("locked identity" :: Text) && version == (1 :: Int))
        (,) <$> (o .: "salt" >>= unhex) <*> o .: "sealed"

fileLabel :: ByteString -> ByteString
fileLabel = ("reactivegas locked identity 1\n" <>)

-- ----------------------------------------------------------
-- A copy on the server
-- ----------------------------------------------------------

{- | What a name and a password make: the place of the copy, which the server
is told, and the key of the copy, which it is not. The place says neither the
name nor the password.
-}
data Opener = Opener {place :: Text, key :: ByteString}
    deriving stock (Eq)

instance ToJSON Opener where
    toJSON Opener{place, key} = object ["place" .= place, "key" .= hex key]

instance FromJSON Opener where
    parseJSON = withObject "opener" $ \o ->
        Opener <$> o .: "place" <*> (o .: "key" >>= unhex)

{- | Capitals and spaces around the name do not matter: a phone adds them.
In the password everything matters.
-}
opener :: Text -> Text -> Maybe Opener
opener name password = do
    both <- stretch 64 password (B.take 16 (sha256 ("reactivegas copy 1\n" <> TE.encodeUtf8 plain)))
    let (public, key) = B.splitAt 32 both
    pure Opener{place = hex public, key}
  where
    plain = T.toCaseFold (T.strip name)

-- | The copy, locked. The 24 bytes are random, and new every time.
seal :: ByteString -> Opener -> Kept -> Maybe Text
seal nonce Opener{place, key} = encrypt key nonce (copyLabel place)

open :: Opener -> Text -> Maybe Kept
open Opener{place, key} = decrypt key (copyLabel place)

copyLabel :: Text -> ByteString
copyLabel = ("reactivegas copy 1\n" <>) . TE.encodeUtf8

-- ----------------------------------------------------------
-- Who can change the copy
-- ----------------------------------------------------------

{- | One member has one copy, and only the key they sign with now can replace
or delete it. A change without a copy deletes it.
-}
data Change = Change
    { changeIdentity :: Text
    , changeTime :: Integer
    -- ^ In milliseconds: each change is later than the one before
    , changeAfter :: Integer
    {- ^ The time of the change it was made from, 0 if it is the first: with
    another in between it is refused, so that nobody undoes what they have
    not seen
    -}
    , changePlace :: Text
    , changeCopy :: Maybe Text
    }
    deriving stock (Eq, Show)

-- | The change as it is sent, or nothing with keys that are not in use.
signChange :: [Seed] -> MemberKel -> Change -> Maybe Value
signChange seeds kel change = do
    signature <- signText seeds (statement change) kel
    pure $
        object
            [ "identity" .= changeIdentity change
            , "time" .= changeTime change
            , "after" .= changeAfter change
            , "place" .= changePlace change
            , "copy" .= changeCopy change
            , "signature" .= signature
            ]

{- | A change as it is received, and whether a history's present key signed
it.
-}
signedChange :: Value -> Parser (Change, MemberKel -> Bool)
signedChange = withObject "change" $ \o -> do
    change <-
        Change
            <$> o .: "identity"
            <*> o .: "time"
            <*> o .: "after"
            <*> o .: "place"
            <*> o .:? "copy"
    signature <- o .: "signature"
    pure (change, \kel -> signedText kel (statement change) signature)

-- | No KERI event begins like this, so neither signature serves as the other.
statement :: Change -> ByteString
statement Change{changeIdentity, changeTime, changeAfter, changePlace, changeCopy} =
    "reactivegas copy change 1\n"
        <> LB.toStrict (encode (changeIdentity, changeTime, changeAfter, changePlace, changeCopy))

-- ----------------------------------------------------------
-- Cryptography
-- ----------------------------------------------------------

stretch :: Int -> Text -> ByteString -> Maybe ByteString
stretch size password salt =
    maybeCryptoError $ Argon2.hash options (TE.encodeUtf8 password) salt size
  where
    options =
        Argon2.Options
            { Argon2.iterations = 3
            , Argon2.memory = 65536
            , Argon2.parallelism = 1
            , Argon2.variant = Argon2.Argon2id
            , Argon2.version = Argon2.Version13
            }

-- | XChaCha20-Poly1305: the nonce, the text, and the tag.
encrypt :: ByteString -> ByteString -> ByteString -> Kept -> Maybe Text
encrypt key nonce label kept = do
    start <- begin key nonce label
    let (sealed, end) = C.encrypt (LB.toStrict (encode kept)) start
    pure (hex (nonce <> sealed <> convert (C.finalize end)))

decrypt :: ByteString -> ByteString -> Text -> Maybe Kept
decrypt key label text = do
    bytes <- either (const Nothing) Just (convertFromBase Base16 (TE.encodeUtf8 text))
    let (nonce, rest) = B.splitAt 24 bytes
        (sealed, tag) = B.splitAt (B.length rest - 16) rest
    guard (B.length rest >= 16)
    start <- begin key nonce label
    let (plain, end) = C.decrypt sealed start
    guard (C.finalize end `constEq` tag)
    decode (LB.fromStrict plain)

begin :: ByteString -> ByteString -> ByteString -> Maybe C.State
begin key nonce label = maybeCryptoError $ do
    n <- C.nonce24 nonce
    C.finalizeAAD . C.appendAAD label <$> C.initializeX key n

hex :: ByteString -> Text
hex = TE.decodeUtf8 . convertToBase Base16

unhex :: Text -> Parser ByteString
unhex = either (fail . const "not hexadecimal") pure . convertFromBase Base16 . TE.encodeUtf8

sha256 :: ByteString -> ByteString
sha256 = convert . hashWith SHA256
