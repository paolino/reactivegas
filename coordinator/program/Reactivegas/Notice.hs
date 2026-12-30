{- |
Module      : Reactivegas.Notice
Description : A notice for one browser, locked and signed
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A browser is reached through the service of who made it, which passes on what
it cannot read: the notice is locked for the browser (RFC 8291, in one record
of RFC 8188), and the server says who it is with a key of its own (RFC 8292).
-}
module Reactivegas.Notice (
    -- * The browser
    Browser (..),
    browserFrom,
    service,

    -- * Locking
    Once (..),
    onceFrom,
    lockedFor,

    -- * The server
    ServerSecret,
    serverSecret,
    secretBytes,
    publicText,
    signedFor,
) where

import Control.Monad (guard)
import Crypto.Cipher.AES (AES128)
import Crypto.Cipher.Types (AEADMode (AEAD_GCM), AuthTag (..), aeadInit, aeadSimpleEncrypt, cipherInit)
import Crypto.ECC (Curve_P256R1 (..))
import Crypto.Error (maybeCryptoError)
import Crypto.Hash.Algorithms (SHA256 (..))
import Crypto.MAC.HMAC (HMAC, hmac)
import Crypto.PubKey.ECC.P256 qualified as P256
import Crypto.PubKey.ECDSA qualified as ECDSA
import Crypto.Random (MonadRandom)
import Data.Aeson (encode, object, (.=))
import Data.Bits (shiftR)
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- | Where a browser is reached, and what locks a notice for it alone.
data Browser = Browser
    { endpoint :: Text
    , point :: P256.Point
    , auth :: ByteString
    }

{- | What a browser says of itself, if it can be reached: an address of a
service browsers use, and a key that is one. The server would otherwise ask
whatever address a member writes, from where it stands.
-}
browserFrom :: Text -> Text -> Text -> Maybe Browser
browserFrom endpoint key auth = do
    _ <- service endpoint
    guard (T.length endpoint <= 1000)
    point <- pointFrom =<< unwritten key
    secret <- unwritten auth
    guard (B.length secret == 16)
    pure Browser{endpoint, point, auth = secret}

{- | The service an address is of, as the server signs for it: those of Chrome
and the browsers made from it, Firefox, Safari and Edge.
-}
service :: Text -> Maybe Text
service address = do
    rest <- T.stripPrefix "https://" address
    let (host, path) = T.break (== '/') rest
    guard (not (T.null path) && T.all plain path)
    guard (host `elem` known || any (`T.isSuffixOf` host) families && T.all inName host)
    pure ("https://" <> host)
  where
    known = ["fcm.googleapis.com", "updates.push.services.mozilla.com", "web.push.apple.com"]
    families = [".push.apple.com", ".notify.windows.com", ".push.services.mozilla.com"]
    inName c = c `elem` ("abcdefghijklmnopqrstuvwxyz0123456789-." :: String)
    plain c = c > ' ' && c < '\DEL'

-- | What is used for one notice and never again.
data Once = Once {onceSecret :: P256.Scalar, salt :: ByteString}

onceFrom :: ByteString -> ByteString -> Maybe Once
onceFrom secret salt = do
    guard (B.length salt == 16)
    onceSecret <- scalarFrom secret
    pure Once{onceSecret, salt}

-- | The body of the request that brings this to the browser.
lockedFor :: Browser -> Once -> ByteString -> Maybe ByteString
lockedFor Browser{point, auth} Once{onceSecret, salt} said = do
    guard (B.length said <= 2000)
    cipher <- maybeCryptoError (cipherInit key) :: Maybe AES128
    aead <- maybeCryptoError (aeadInit AEAD_GCM cipher nonce)
    let (AuthTag tag, locked) = aeadSimpleEncrypt aead B.empty (said <> B.singleton 2) 16
    pure (B.concat [salt, size, B.singleton (fromIntegral (B.length ours)), ours, locked, convert tag])
  where
    ours = written (P256.toPoint onceSecret)
    shared = convert (P256.pointDh onceSecret point) :: ByteString
    material = mac (mac auth shared) (B.concat ["WebPush: info\0", written point, ours, B.singleton 1])
    prk = mac salt material
    key = B.take 16 (mac prk ("Content-Encoding: aes128gcm\0" <> B.singleton 1))
    nonce = B.take 12 (mac prk ("Content-Encoding: nonce\0" <> B.singleton 1))
    -- one record, of 4096 bytes at most
    size = B.pack [fromIntegral ((4096 :: Int) `shiftR` n) | n <- [24, 16, 8, 0]]

mac :: ByteString -> ByteString -> ByteString
mac key = convert . (hmac key :: ByteString -> HMAC SHA256)

-- | The key by which the services know this server.
newtype ServerSecret = ServerSecret P256.Scalar

serverSecret :: ByteString -> Maybe ServerSecret
serverSecret = fmap ServerSecret . scalarFrom

secretBytes :: ServerSecret -> ByteString
secretBytes (ServerSecret s) = P256.scalarToBinary s

-- | As a browser is given it when it asks to be told.
publicText :: ServerSecret -> Text
publicText (ServerSecret s) = text (written (P256.toPoint s))

{- | What says to a service who asks: until when, in seconds, and where its
owner is found.
-}
signedFor :: (MonadRandom m) => ServerSecret -> Text -> Integer -> Text -> m Text
signedFor secret@(ServerSecret s) audience ends owner = do
    signature <- ECDSA.sign (Proxy :: Proxy Curve_P256R1) s SHA256 (TE.encodeUtf8 claim)
    let (r, v) = ECDSA.signatureToIntegers (Proxy :: Proxy Curve_P256R1) signature
    pure ("vapid t=" <> claim <> "." <> text (wide r <> wide v) <> ", k=" <> publicText secret)
  where
    claim = part ["typ" .= ("JWT" :: Text), "alg" .= ("ES256" :: Text)] <> "." <> part ["aud" .= audience, "exp" .= ends, "sub" .= owner]
    part = text . LB.toStrict . encode . object
    wide n = B.pack [fromInteger (n `shiftR` (8 * i)) | i <- [31, 30 .. 0]]

-- | A point as browsers write it: not compressed, 65 bytes.
written :: P256.Point -> ByteString
written p = B.cons 4 (P256.pointToBinary p)

pointFrom :: ByteString -> Maybe P256.Point
pointFrom bytes = do
    (4, both) <- B.uncons bytes
    guard (B.length both == 64)
    p <- maybeCryptoError (P256.pointFromBinary both)
    guard (P256.pointIsValid p && not (P256.pointIsAtInfinity p))
    pure p

scalarFrom :: ByteString -> Maybe P256.Scalar
scalarFrom bytes = do
    guard (B.length bytes == 32)
    s <- maybeCryptoError (P256.scalarFromBinary bytes)
    guard (not (P256.scalarIsZero s))
    pure s

text :: ByteString -> Text
text = TE.decodeUtf8 . convertToBase Base64URLUnpadded

unwritten :: Text -> Maybe ByteString
unwritten = either (const Nothing) Just . convertFromBase Base64URLUnpadded . TE.encodeUtf8 . T.dropWhileEnd (== '=')
