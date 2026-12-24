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
its money; with @"signed": <digest>@ it also says, as @recorded@, whether
that event is part of what it replayed. The other three answer with a
signed event to be posted and its digest as @signed@. @sign@ takes the digests
of earlier attempts as @tried@: if the history holds one, that one is the
answer, with no event. Otherwise the new event takes its place in the
history, which can never hold both.

> {"ask": "holds", "identity": .., "history": [<event>], "signed": <digest>}

@holds@ says, as @recorded@, whether one member's history has an event.
-}
module Reactivegas.Page (
    answer,
    encodeGroup,
) where

import Data.Aeson (
    Value (Null),
    eitherDecode,
    encode,
    object,
    withObject,
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString.Lazy (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.App (AppRules)
import KelGroups.Group (
    Group (..),
    Payload (..),
    Proposal (..),
    Roster (..),
    actionAnchor,
    decodePayload,
    encodePayload,
    presentAdmins,
    silentMembers,
 )
import KelGroups.Kel (MemberKel, kelEvents, kelPrefix, replayKel)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.Replay (advanceTo, replayGroup)
import Keri.Event (eventDigest, eventPrefix)
import Keri.Kel (SignedEvent)
import Keri.Kel qualified as Keri
import Reactivegas.Identity (
    Seed,
    inception,
    interaction,
    readSeed,
    rotation,
    seedText,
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
            asked <- o .: "now"
            mine <- o .:? "signed"
            pure $ do
                kels <- Map.traverseWithKey historyOf (histories :: Map Text [Value])
                state <-
                    first (Trouble "groupNotBelievable" . T.pack . show) $
                        replayGroup rules kels group headDigest
                let now = max asked (lastTime (fst state))
                pure $
                    encodeGroup
                        now
                        (advanceTo rules now state)
                        ( maybe
                            []
                            (\d -> ["recorded" .= any (d `elem`) (digests <$> kels)])
                            (mine :: Maybe Text)
                        )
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
                                , "signed" .= digest event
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
                            , "signed" .= digest event
                            ]
                _ -> fail "random: one is needed"
        "sign" -> do
            events <- o .: "history"
            secrets <- o .: "secrets" >>= traverse seed
            time <- o .: "time"
            place <-
                o .:? "place"
                    >>= traverse
                        ( withObject "place" $ \p ->
                            (,) <$> p .: "group" <*> p .: "head"
                        )
            tried <- maybe [] id <$> o .:? "tried"
            payload <- o .: "payload" >>= either fail pure . decodePayload
            pure $ do
                kel <- history events
                case filter (`elem` digests kel) (tried :: [Text]) of
                    there : _ -> pure (object ["event" .= Null, "signed" .= there])
                    [] -> do
                        event <-
                            maybe wrongKeys Right $
                                interaction secrets (actionAnchor time place payload) kel
                        pure $
                            object
                                [ "event" .= wire event
                                , "signed" .= digest event
                                ]
        "holds" -> do
            who <- o .: "identity"
            events <- o .: "history"
            mine <- o .: "signed"
            pure $ do
                kel <- historyOf who events
                pure (object ["recorded" .= ((mine :: Text) `elem` digests kel)])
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

-- | The history of one member: somebody else's is refused.
historyOf :: Text -> [Value] -> Either Trouble MemberKel
historyOf who values = do
    kel <- history values
    if kelPrefix kel == who
        then Right kel
        else Left (Trouble "historyNotBelievable" "the history of somebody else")

digests :: MemberKel -> [Text]
digests = map digest . kelEvents

digest :: SignedEvent -> Text
digest = eventDigest . Keri.event

-- | The signed event as it is posted.
wire :: SignedEvent -> Value
wire =
    either error id . eitherDecode . encodingToLazyByteString . encodeSignedEvent

-- | A group and its money at a time, for pages and scripts.
encodeGroup :: Integer -> (Group, Money) -> [Pair] -> Value
encodeGroup now (g, m) more =
    object $
        more
            <> [ "time" .= now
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
