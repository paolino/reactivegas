{- |
Module      : Reactivegas.Request
Description : Asking to join a group, and showing who is asking
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Who wants to join a group makes an identity for it and hands an admin a
request: the first event of that identity, which names the group, and if
they like an introduction. The introduction is signed by the identity the
same person has in another group, and the first event holds its digest. So
an admin who is in that other group too can tell that both are one person,
and nobody else learns anything.
-}
module Reactivegas.Request (
    Request (..),
    Introduction (..),
    Vouching (..),
    Unchecked (..),
    isIdentifier,
    requestToJoin,
    writeRequest,
    readRequest,
    largestStep,
    fits,
    newcomer,
    introductionDigest,
    checkIntroduction,
    uncheckedName,
    uncheckedReason,
) where

import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LB
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import KelGroups.Kel (KelRefusal (NewerKind), MemberKel, currentKeys, kelHome, kelIntroduction, kelPrefix, replayKel)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import Keri.Cesr.Decode qualified as Cesr
import Keri.Cesr.DerivationCode (DerivationCode (Blake2bDigest))
import Keri.Cesr.Encode qualified as Cesr
import Keri.Cesr.Primitive (Primitive (..))
import Keri.Crypto.Digest (computeSaid)
import Keri.Event (Event (..), InceptionData (..))
import Keri.Kel (SignedEvent (..))
import Reactivegas.Identity (Purpose (Join), Secret, Seed, identityFor, signText, signedText)
import Reactivegas.Sentences (sentenceFor)

-- | What one identity says to show that another is the same person's.
data Introduction = Introduction
    { introducer :: Text
    -- ^ The identity that signs, in the other group
    , fromGroup :: Text
    , forGroup :: Text
    , introducedKeys :: [Text]
    -- ^ Of the identity being introduced, whose identifier cannot be named
    , nonceOf :: Text
    -- ^ Random, so that the digest tells nothing to somebody guessing
    , signature :: Text
    }
    deriving stock (Eq, Show)

data Request = Request
    { requestGroup :: Text
    , requestEvent :: SignedEvent
    , introduction :: Maybe Introduction
    }
    deriving stock (Eq, Show)

-- | What the identity in the other group needs to sign an introduction.
data Vouching = Vouching
    { voucherGroup :: Text
    , voucher :: MemberKel
    , voucherSeeds :: [Seed]
    , nonce :: Text
    }

-- | Why an introduction does not show who somebody is.
data Unchecked
    = NotOfThisRequest
    | NotAMemberThere
    | NotSignedByThem
    deriving stock (Eq, Show)

-- | The name the page has a sentence for, in each of its languages.
uncheckedName :: Unchecked -> Text
uncheckedName = \case
    NotOfThisRequest -> "notOfThisRequest"
    NotAMemberThere -> "notAMemberThere"
    NotSignedByThem -> "notSignedByThem"

-- | The reason, as an admin reads it.
uncheckedReason :: Unchecked -> Text
uncheckedReason = \case
    NotOfThisRequest -> "it was not made for this request"
    NotAMemberThere -> "who signed it is not a member of that group"
    NotSignedByThem -> "it is not signed with the present key of who it names"

{- | The request of the identity with this tag to join a group. Nothing if
there is no secret, or the one vouching does not hold its key in use.
-}
requestToJoin :: Text -> [Secret] -> Text -> Maybe Vouching -> Maybe Request
requestToJoin group secrets tag vouching = do
    plain <- identityFor (Join group) Nothing secrets tag
    introduced <- traverse (introducing (keysOf plain)) vouching
    event <- identityFor (Join group) (introductionDigest <$> introduced) secrets tag
    pure (Request group event introduced)
  where
    keysOf e = case Keri.Kel.event e of
        Inception InceptionData{keys = named} -> named
        _ -> []
    introducing named Vouching{voucherGroup, voucher, voucherSeeds, nonce} = do
        let unsigned = Introduction (kelPrefix voucher) voucherGroup group named nonce ""
        signed <- signText voucherSeeds (statement unsigned) voucher
        pure unsigned{signature = signed}

-- | No KERI event begins like this.
statement :: Introduction -> ByteString
statement Introduction{introducer, fromGroup, forGroup, introducedKeys, nonceOf} =
    "reactivegas introduction 1\n"
        <> LB.toStrict (encode (introducer, fromGroup, forGroup, introducedKeys, nonceOf))

introductionDigest :: Introduction -> Text
introductionDigest = computeSaid . statement

marker :: Text
marker = "reactivegas-request:"

-- | The request as one line, to be pasted into a message.
writeRequest :: Request -> Text
writeRequest Request{requestGroup, requestEvent, introduction} =
    marker <> TE.decodeUtf8 (convertToBase Base64URLUnpadded (LB.toStrict (encode value)))
  where
    value =
        object
            [ "group" .= requestGroup
            , "event" .= wire requestEvent
            , "introduction" .= fmap written introduction
            ]
    wire = either error id . eitherDecode @Value . encodingToLazyByteString . encodeSignedEvent
    written Introduction{introducer, fromGroup, forGroup, introducedKeys, nonceOf, signature} =
        object
            [ "by" .= introducer
            , "from" .= fromGroup
            , "for" .= forGroup
            , "keys" .= introducedKeys
            , "nonce" .= nonceOf
            , "signature" .= signature
            ]

{- | Whether this is written as an identifier is: a digest, in the one way
it is written. A group is named by the identifier of who founded it.
-}
isIdentifier :: Text -> Bool
isIdentifier text = case Cesr.decode text of
    Right primitive@Primitive{code} -> code == Blake2bDigest && Cesr.encode primitive == text
    Left _ -> False

-- | A request as pasted, with whatever spaces came with it.
readRequest :: Text -> Either Text Request
readRequest text = first (const "This is not a request to join: copy the whole of it.") $ do
    encoded <- maybe (Left "no marker") Right (T.stripPrefix marker (T.strip text))
    bytes <- convertFromBase Base64URLUnpadded (TE.encodeUtf8 encoded)
    value <- eitherDecode (LB.fromStrict (bytes :: ByteString))
    parseEither parser value
  where
    parser = withObject "request" $ \o -> do
        group <- o .: "group"
        event <- o .: "event" >>= either fail pure . decodeSignedEvent
        introduced <- o .:? "introduction" >>= traverse signedIntroduction
        pure (Request group event introduced)
    signedIntroduction = withObject "introduction" $ \o ->
        Introduction
            <$> o .: "by"
            <*> o .: "from"
            <*> o .: "for"
            <*> o .: "keys"
            <*> o .: "nonce"
            <*> o .: "signature"

{- | One step of an identity, in bytes: less than a thousand for one made by
these programs. A stranger may post them, and each key in one is tried when
that identity signs in: this has room for some eighty.
-}
largestStep :: Int
largestStep = 8192

{- | Whether a server takes the first event of who asks. Another program could
write a request with a great many keys.
-}
fits :: Request -> Bool
fits = (<= largestStep) . fromIntegral . LB.length . encodingToLazyByteString . encodeSignedEvent . requestEvent

{- | The identifier of who asks, if the request is a sound one for this
group.
-}
newcomer :: Text -> Request -> Either Text Text
newcomer group = fmap kelPrefix . hosted group

hosted :: Text -> Request -> Either Text MemberKel
hosted group asked@Request{requestGroup, requestEvent} = do
    unless (fits asked) $
        Left "This request has more keys than a server takes. Ask the person to ask again with one key."
    kel <- first damaged (replayKel requestEvent [])
    unless (requestGroup == group && kelHome kel == group) $
        Left "This request is to join another group."
    pure kel
  where
    damaged = \case
        NewerKind -> sentenceFor "newerKind" ""
        _ -> "The request is damaged."

{- | Whether the request's introduction shows that who asks is the one with
this history, given the members of the group the introduction comes from.
-}
checkIntroduction :: MemberKel -> [Text] -> Request -> Either Unchecked ()
checkIntroduction signer members request = do
    i <- maybe (Left NotOfThisRequest) Right (introduction request)
    kel <- first (const NotOfThisRequest) (hosted (requestGroup request) request)
    unless
        ( kelIntroduction kel == Just (introductionDigest i)
            && forGroup i == kelHome kel
            && introducedKeys i == fst (currentKeys kel)
            && introducer i == kelPrefix signer
        )
        $ Left NotOfThisRequest
    unless (introducer i `elem` members) $ Left NotAMemberThere
    unless (signedText signer (statement i) (signature i)) $ Left NotSignedByThem
