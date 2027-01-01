{- |
Module      : Reactivegas.Short
Description : The code of a short link, and what it opens

A short link is a code of sixteen letters. It gives the place where what it
stands for is kept, and the key that opens it, each by a digest of its own: who
keeps it learns the place and not the code. The page does the same in its own
words (@web/src/Reactivegas/Invitation.js@).
-}
module Reactivegas.Short (
    isCode,
    place,
    locked,
    unlocked,
) where

import Control.Monad (guard)
import Crypto.Cipher.AES (AES256)
import Crypto.Cipher.Types (AEADMode (AEAD_GCM), AuthTag (..), aeadInit, aeadSimpleDecrypt, aeadSimpleEncrypt, cipherInit)
import Crypto.Error (maybeCryptoError)
import Crypto.Hash (SHA256 (SHA256), hashWith)
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base (Base16, Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- | Sixteen letters and digits, without those that look alike.
isCode :: Text -> Bool
isCode code = T.length code == 16 && T.all (`T.elem` "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz") code

-- | Where what this code stands for is kept.
place :: Text -> Text
place code = TE.decodeUtf8 (convertToBase Base16 (said "place" code))

-- | Lock this under the code, with twelve bytes never used before.
locked :: ByteString -> Text -> Text -> Maybe Text
locked nonce code plain = do
    cipher <- maybeCryptoError (cipherInit (said "key" code)) :: Maybe AES256
    aead <- maybeCryptoError (aeadInit AEAD_GCM cipher nonce)
    let (AuthTag tag, shut) = aeadSimpleEncrypt aead B.empty (TE.encodeUtf8 plain) 16
    pure (TE.decodeUtf8 (convertToBase Base64URLUnpadded (nonce <> shut <> convert tag)))

-- | Open what was kept there: twelve bytes, and the rest locked with them.
unlocked :: Text -> Text -> Maybe Text
unlocked code content = do
    whole <- either (const Nothing) Just (convertFromBase Base64URLUnpadded (TE.encodeUtf8 content) :: Either String ByteString)
    guard (B.length whole > 28)
    let (nonce, rest) = B.splitAt 12 whole
        (shut, tag) = B.splitAt (B.length rest - 16) rest
    cipher <- maybeCryptoError (cipherInit (said "key" code)) :: Maybe AES256
    aead <- maybeCryptoError (aeadInit AEAD_GCM cipher nonce)
    plain <- aeadSimpleDecrypt aead B.empty shut (AuthTag (convert tag))
    either (const Nothing) Just (TE.decodeUtf8' plain)

said :: Text -> Text -> ByteString
said what code = convert (hashWith SHA256 (TE.encodeUtf8 ("reactivegas link " <> what <> " " <> code)))
