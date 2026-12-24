{- |
Module      : Reactivegas.Proof
Description : Why a sign-in was not taken
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A page that only learns that its proof was not taken has to guess whether the
group is somewhere else or the key was replaced. The refusal of @POST
/sessions@ says which in its detail: @notHere@ when the server has no history
of the reader, @olderKey@ when a key the reader had before signed the proof.
Anything else keeps the detail it had.

@notHere@ is told to anybody who names an identifier, so whoever knows one can
learn whether this server has a history of it. An identifier is known only to
those it was shown to, and the answer says nothing of any group. @olderKey@ is
told only to whoever holds such a key.
-}
module Reactivegas.Proof (
    sayWhy,
) where

import Data.Aeson (decode, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.List ((\\))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import KelGroups.Kel (currentKeys, everyKey)
import KelGroups.Kel.Store (MemberKels, lookupMemberKel)
import KelGroups.ReadProof (readProof)
import Network.HTTP.Types (hContentType, status401)
import Network.Wai
import Reactivegas.Identity (signedByKey)
import Reactivegas.Limits (replay)

sayWhy :: MemberKels s -> Middleware
sayWhy kels app req respond = case (requestMethod req, pathInfo req) of
    ("POST", ["sessions"]) -> do
        body <- strictRequestBody req
        again <- replay [body] req
        app again $ \answer ->
            if responseStatus answer /= status401
                then respond answer
                else why body >>= respond . maybe answer refused
    _ -> app req respond
  where
    why body = case (decode body >>= parseMaybe proof, host) of
        (Just (reader, challenge, signature), Just name) ->
            lookupMemberKel kels reader >>= \case
                Nothing -> pure (Just "notHere")
                Just kel -> do
                    let older = everyKey kel \\ fst (currentKeys kel)
                        signedBy key = signedByKey key (readProof name reader challenge) signature
                    pure $ if any signedBy older then Just "olderKey" else Nothing
        _ -> pure Nothing
    proof = withObject "proof" $ \o ->
        (,,) <$> o .: "reader" <*> o .: "challenge" <*> o .: "signature"
    host =
        requestHeaderHost req
            >>= either (const Nothing) (Just . T.toLower) . TE.decodeUtf8'
    refused :: Text -> Response
    refused word =
        responseLBS status401 [(hContentType, "application/json")] . encode $
            object ["error" .= ("notProven" :: Text), "detail" .= word]
