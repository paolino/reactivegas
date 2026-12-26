{- |
Module      : Main
Description : The published values of ML-KEM and the shared copies, in the page's build
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The page makes and opens the copies of a group's key with the same code as
the program, compiled to WebAssembly. This checks that build against the
values of FIPS 203 and against the copies kelgroups keeps for all who make
them. One object on standard input, @{"fips": .., "copies": ..}@, the two
files of kelgroups; any value that differs ends it.
-}
module Main (main) where

import Control.Monad (unless)
import Crypto.PubKey.ML_KEM
import Data.Aeson (Key, Object, Value, eitherDecode, withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (isJust)
import Data.Proxy (Proxy (Proxy))
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import KelGroups.Locked

kem :: Proxy ML_KEM_768
kem = Proxy

-- | A value written in hexadecimal.
hex :: Object -> Key -> Parser B.ByteString
hex o k = o .: k >>= either fail pure . convertFromBase Base16 . encodeUtf8

-- | A public key, when the bytes are one.
public :: B.ByteString -> Maybe (EncapsulationKey ML_KEM_768)
public = decode kem

keyGen, sealing, opening, keyCheck, copy :: Object -> Parser Bool
keyGen o = do
    (d, z, ek) <- (,,) <$> hex o "d" <*> hex o "z" <*> hex o "ek"
    pure $ fmap (encode . fst) (generateWith kem d z) == Just ek
sealing o = do
    (ek, m) <- (,) <$> hex o "ek" <*> hex o "m"
    (c, k) <- (,) <$> hex o "c" <*> hex o "k"
    let sealed (s, ct) = (convert s :: B.ByteString, convert ct :: B.ByteString)
    pure $ fmap sealed (public ek >>= (`encapsulateWith` m)) == Just (k, c)
opening o = do
    (dk, c, k) <- (,,) <$> hex o "dk" <*> hex o "c" <*> hex o "k"
    let opened = decapsulate <$> decode kem dk <*> decode kem c
    pure $ fmap (\s -> convert s :: B.ByteString) opened == Just k
keyCheck o = do
    (valid, ek) <- (,) <$> o .: "valid" <*> hex o "ek"
    pure $ isJust (public ek) == valid
copy o = do
    place <- Place <$> o .: "group" <*> o .: "head"
    key <- hex o "key" >>= maybe (fail "key") pure . groupKey
    seed <- hex o "seed"
    who <- o .: "member"
    keys <- Keys who <$> hex o "signing" <*> hex o "quantum"
    made <- hex o "copy"
    pure $
        copiesFor place key [keys] == [made]
            && fmap groupKeyBytes (openCopy place who seed made) == Just (groupKeyBytes key)

-- | Every list, with how many cases it has: a shorter file is not a pass.
checked :: Value -> Parser [(Text, Int, Int)]
checked = withObject "vectors" $ \o -> do
    fips <- o .: "fips"
    copies <- o .: "copies"
    sequence
        [ counted fips "keyGen" "keys" 5 keyGen
        , counted fips "encapsulate" "sealings" 5 sealing
        , counted fips "decapsulate" "openings" 10 opening
        , counted fips "encapsulationKeyCheck" "key checks" 10 keyCheck
        , counted copies "copies" "copies" 3 copy
        ]
  where
    counted o name said n check = do
        results <- o .: name >>= traverse check
        pure (said, n, length (filter id results))

main :: IO ()
main = do
    input <- LBS.getContents
    results <- either fail pure (eitherDecode input >>= parseEither checked)
    mapM_ print results
    unless (all (\(_, n, right) -> right == n) results) $
        fail "a value differs"
