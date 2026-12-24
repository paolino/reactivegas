{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Page
Description : What the web page asks of the rules
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The page fetches, stores and draws; everything that decides something is
asked here, by one JSON question with one JSON answer. The answer is
@{"ok": ..}@ or @{"error": <name>, "detail": <sentence>}@.

> {"ask": "see", "group": .., "head": .., "histories": {<id>: [<event>]}, "now": n}
> {"ask": "join", "random": [<64 hex>, <64 hex>]}
> {"ask": "newKey", "history": [<event>], "secrets": [..], "random": [<64 hex>]}
> {"ask": "sign", "history": [<event>], "secrets": [..], "time": n,
>  "place": {"group": .., "head": ..} | null, "payload": <group payload>}

@see@ checks every history from its first event and replays the group and
its money; the other three answer with a signed event to be posted.
-}
module Reactivegas.Page
    ( answer
    , encodeGroup
    ) where

import Data.Aeson
    ( Value
    , eitherDecode
    , encode
    , object
    , withObject
    , (.:)
    , (.:?)
    , (.=)
    )
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString.Lazy (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (AppRules)
import KelGroups.Group
    ( Group (..)
    , Roster (..)
    , Payload (..)
    , Proposal (..)
    , actionAnchor
    , decodePayload
    , encodePayload
    , presentAdmins
    , silentMembers
    )
import KelGroups.Kel (MemberKel, replayKel)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.Replay (advanceTo, replayGroup)
import Keri.Event (eventPrefix)
import Keri.Kel (SignedEvent)
import Keri.Kel qualified as Keri
import Reactivegas.Identity
    ( Seed
    , inception
    , interaction
    , readSeed
    , rotation
    , seedText
    )
import Reactivegas.Json (encodeMoney)
import Reactivegas.Money (Money)
import Reactivegas.Rules (moneyRules)

-- | A question that cannot be answered: a name and a sentence.
data Trouble = Trouble Text Text

answer :: ByteString -> ByteString
answer question =
    encode $ case eitherDecode question of
        Left e -> trouble (Trouble "notAQuestion" (T.pack e))
        Right v -> case parseEither parse v of
            Left e -> trouble (Trouble "notAQuestion" (T.pack e))
            Right (Left t) -> trouble t
            Right (Right ok) -> object ["ok" .= ok]
  where
    trouble (Trouble name detail) =
        object ["error" .= name, "detail" .= detail]

parse :: Value -> Parser (Either Trouble Value)
parse = withObject "question" $ \o -> do
    ask <- o .: "ask"
    case ask :: Text of
        "see" -> do
            group <- o .: "group"
            headDigest <- o .: "head"
            histories <- o .: "histories"
            now <- o .: "now"
            pure $ do
                kels <- traverse history (histories :: Map Text [Value])
                state <-
                    first (Trouble "groupNotBelievable" . T.pack . show) $
                        replayGroup rules kels group headDigest
                pure (encodeGroup now (advanceTo rules now state))
        "join" -> do
            random <- o .: "random" >>= traverse seed
            case random of
                [current, next] ->
                    let event = inception current next
                     in pure . Right $
                            object
                                [ "identity" .= eventPrefix (Keri.event event)
                                , "secrets" .= map seedText random
                                , "event" .= wire event
                                ]
                _ -> fail "random: two are needed"
        "newKey" -> do
            events <- o .: "history"
            secrets <- o .: "secrets" >>= traverse seed
            random <- o .: "random" >>= traverse seed
            case random of
                [fresh] -> pure $ do
                    kel <- history events
                    event <- maybe wrongKeys Right (rotation secrets fresh kel)
                    pure $
                        object
                            [ "secrets" .= map seedText (secrets <> [fresh])
                            , "event" .= wire event
                            ]
                _ -> fail "random: one is needed"
        "sign" -> do
            events <- o .: "history"
            secrets <- o .: "secrets" >>= traverse seed
            time <- o .: "time"
            place <-
                o .:? "place" >>= traverse (withObject "place" $ \p ->
                    (,) <$> p .: "group" <*> p .: "head")
            payload <- o .: "payload" >>= either fail pure . decodePayload
            pure $ do
                kel <- history events
                event <-
                    maybe wrongKeys Right $
                        interaction secrets (actionAnchor time place payload) kel
                pure (object ["event" .= wire event])
        other -> fail ("unknown question " <> show other)
  where
    rules = moneyRules :: AppRules Money
    wrongKeys =
        Left (Trouble "wrongKeys" "The keys kept here are not the ones in use.")

seed :: Text -> Parser Seed
seed = maybe (fail "not a key") pure . readSeed

history :: [Value] -> Either Trouble MemberKel
history values = first (Trouble "historyNotBelievable" . T.pack) $ do
    events <- traverse decodeSignedEvent values
    case events of
        [] -> Left "an empty history"
        e : es -> first show (replayKel e es)

-- | The signed event as it is posted.
wire :: SignedEvent -> Value
wire =
    either error id . eitherDecode . encodingToLazyByteString . encodeSignedEvent

-- | A group and its money at a time, for pages and scripts.
encodeGroup :: Integer -> (Group, Money) -> Value
encodeGroup now (g, m) =
    object
        [ "time" .= now
        , "members" .= members (groupRoster g)
        , "admins" .= admins (groupRoster g)
        , "silent" .= silentMembers g
        , "presentAdmins" .= presentAdmins g
        , "rules" .= encodePayload (Genesis (config g))
        , "proposals" .= map proposal (proposals g)
        , "money" .= encodeMoney m
        ]
  where
    proposal Proposal{proposalId, proposer, mutation, approvals, due} =
        object
            [ "proposal" .= proposalId
            , "proposer" .= proposer
            , "change" .= encodePayload (Propose mutation)
            , "approvals" .= approvals
            , "due" .= due
            ]
