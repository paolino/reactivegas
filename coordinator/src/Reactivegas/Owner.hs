{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Owner
Description : What the owner of a server signs
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Who runs a server decides who can create a group on it. They can say it from
the page: they start the server with a PIN, write it once in the page, and
from then on the server does what the key made there signs, and no other.

The key is made each time from the secret in the owner's browser and from a
password, and is kept nowhere. The browser without the password cannot make
it, nor the password without the browser. Another server has another key, so
that nothing said to one can be repeated to the other.

It decides who creates a group here, or brings one. Inside a group it is
nobody's key.
-}
module Reactivegas.Owner (
    ownerKey,
    Act (..),
    readAct,
    Said (..),
    say,
    said,
) where

import Control.Monad (unless)
import Crypto.Hash (SHA256 (SHA256), hashWith)
import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Reactivegas.Identity (Secret, Seed, derived, publicKeyText, seedFromBytes, signWith, signedByKey)
import Reactivegas.Locked (stretch)

-- | The key of the owner of this server, or nothing if it cannot be made.
ownerKey :: Secret -> Text -> Text -> Maybe Seed
ownerKey secret password server =
    stretch 32 password (B.take 16 (sha256 (derived secret "reactivegas owner 1" <> TE.encodeUtf8 (called server))))
        >>= seedFromBytes

-- | A browser and the server may write its name with other capitals.
called :: Text -> Text
called = T.toLower . T.strip

data Act
    = -- | This key speaks for the owner from now on, with the server's PIN
      TakeOver Text
    | -- | Let this person create a group, or this group move here
      Allow Text
    | -- | Take back a permission that was not used
      Disallow Text
    | -- | Who was allowed, and who created their group
      List
    deriving stock (Eq, Show)

-- | An act, to which server it is said, and when, in milliseconds.
data Said = Said {saidTo :: Text, saidAt :: Integer, act :: Act}
    deriving stock (Eq, Show)

-- | What the owner sends.
say :: Seed -> Said -> Value
say seed s@Said{saidTo, saidAt, act} =
    object
        [ "key" .= publicKeyText seed
        , "server" .= saidTo
        , "time" .= saidAt
        , "act" .= name
        , "identifier" .= about
        , "signature" .= signWith seed (statement s)
        ]
  where
    (name, about) = written act

{- | What was said, and the key that signed it. The server is given as it was
signed, so that what was said once is the same however it is written.
-}
said :: Value -> Parser (Text, Said)
said = withObject "what an owner says" $ \o -> do
    key <- o .: "key"
    about <- o .:? "identifier"
    name <- o .: "act"
    act <- maybe (fail "not something an owner says") pure (readAct name about)
    s <- Said <$> o .: "server" <*> o .: "time" <*> pure act
    signature <- o .: "signature"
    unless (signedByKey key (statement s) signature) $ fail "not signed by this key"
    pure (key, s{saidTo = called (saidTo s)})

written :: Act -> (Text, Maybe Text)
written = \case
    TakeOver pin -> ("takeOver", Just pin)
    Allow i -> ("allow", Just i)
    Disallow i -> ("disallow", Just i)
    List -> ("list", Nothing)

-- | An act by its name and the identifier it is about.
readAct :: Text -> Maybe Text -> Maybe Act
readAct name about = case (name, about) of
    ("takeOver", Just pin) -> Just (TakeOver pin)
    ("allow", Just i) -> Just (Allow i)
    ("disallow", Just i) -> Just (Disallow i)
    ("list", Nothing) -> Just List
    _ -> Nothing

-- | No KERI event and no other signed text here begins like this.
statement :: Said -> ByteString
statement Said{saidTo, saidAt, act} =
    "reactivegas owner says 1\n" <> LB.toStrict (encode (called saidTo, saidAt, written act))

sha256 :: ByteString -> ByteString
sha256 = convert . hashWith SHA256
