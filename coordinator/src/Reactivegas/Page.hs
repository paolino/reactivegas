{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Page
Description : What the web page asks of the rules
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The page fetches, stores and draws; everything that decides something is
asked here, by one JSON question with one JSON answer. The answer is
@{"ok": ..}@ or @{"error": <name>, "detail": <sentence>}@.

> {"ask": "refusals"}
> {"ask": "see", "group": .., "head": .., "histories": {<id>: [<event>]}, "now": n,
>  "movedTo": <address> | null}
> {"ask": "place", "written": ..}
> {"ask": "copy", "copy": <text>, "holds": <digest>, "now": n}
> {"ask": "identity", "secrets": [..], "tag": .., "group": <id> | null}
> {"ask": "request", "secrets": [..], "tag": .., "group": .., "nonce": ..,
>  "vouching": {"group": .., "tag": .., "history": [<event>]} | null}
> {"ask": "replace", "secrets": [..], "tag": .., "history": [<event>]}
> {"ask": "sign", "history": [<event>], "secrets": [..], "tag": .., "time": n,
>  "place": {"group": .., "head": ..} | null, "payload": <group payload>}
> {"ask": "prove", "secrets": [..], "tag": .., "host": .., "reader": ..,
>  "challenge": .., "attempt": n}

@see@ checks every history from its first event and replays the group and
its money; with @"signed": <digest>@ it also says, as @recorded@, whether
that event is part of what it replayed. Its @movedTo@ is where the group is
opened now, if the server says that it moved and its admins voted that
address; a server that says anything else is not believed. @place@ reads the
address of a server as people write it, and @copy@ replays a whole group from
its copy, says where its admins put it, and whether it has an action.
@identity@, @request@, @replace@ and
@sign@ answer with a signed event to be posted and its digest as @signed@.
@replace@ gives the next rotation towards the newest secret, and no event once
the identity is there. @sign@ takes the digests of earlier attempts as
@tried@: if the history holds one, that one is the answer, with no event.
Otherwise the new event takes its place in the history, which can never hold
both. @prove@ signs a challenge of the server with one of the keys the
identity could have, counted by @attempt@.

An admin reads a request to join, and checks its introduction:

> {"ask": "asked", "request": .., "group": ..}
> {"ask": "introduced", "request": .., "history": [<event>], "members": [..]}

> {"ask": "holds", "identity": .., "history": [<event>], "signed": <digest>}

@holds@ says, as @recorded@, whether one member's history has an event.

What a person keeps (@kept@) is an object of @secrets@, @identities@ and
@names@. It is locked in a file, or in a copy for the server, and the list of
their groups is kept there too, see "Reactivegas.Locked":

> {"ask": "lock", "password": .., "kept": .., "random": [<64 hex>, <64 hex>]}
> {"ask": "unlock", "password": .., "file": ..}
> {"ask": "opener", "name": .., "password": ..}
> {"ask": "seal", "opener": .., "kept": .. | null, "history": [<event>],
>  "secrets": [..], "tag": .., "time": n, "after": n, "random": [<64 hex>]}
> {"ask": "open", "opener": .., "copy": ..}
> {"ask": "places", "secrets": [..]}
> {"ask": "sealList", "identities": [..], "secrets": [..], "time": n,
>  "after": n, "random": [<64 hex>]}
> {"ask": "openList", "secrets": [..], "list": ..}
-}
module Reactivegas.Page (
    answer,
    encodeGroup,
) where

import Control.Monad (forM, unless, when)
import Data.Aeson (
    ToJSON (toJSON),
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
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString qualified as B
import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy qualified as LB
import Data.Foldable (asum)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import KelGroups.Address (addressText)
import KelGroups.App (AppRules)
import KelGroups.Copy (Copy (copyGroup), StartRefusal (..))
import KelGroups.Group (
    Group (config, groupRoster, lastTime, proposals),
    Payload (..),
    Proposal (..),
    Roster (..),
    actionAnchor,
    decodePayload,
    encodePayload,
    presentAdmins,
    silentMembers,
 )
import KelGroups.Group qualified as Group
import KelGroups.Kel (MemberKel, kelEvents, kelPrefix, replayKel)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.ReadProof (readProof)
import KelGroups.Replay (advanceTo, replayGroup)
import Keri.Event (eventDigest, eventPrefix)
import Keri.Kel (SignedEvent)
import Keri.Kel qualified as Keri
import Reactivegas.Identity (
    Purpose (..),
    identityFor,
    interaction,
    keysFor,
    keysInTurn,
    readSecret,
    replacement,
    signWith,
 )
import Reactivegas.Json (encodeMoney)
import Reactivegas.Locked (Change (..), Opener (..), listPlace, lock, open, openList, opener, seal, sealList, signChange, signListChange, unlock)
import Reactivegas.Money (Money)
import Reactivegas.Request
import Reactivegas.Rules (moneyRules)
import Reactivegas.Sentences (Own (..), ownName, sentenceFor, sentences)
import Reactivegas.Whole qualified as Whole

-- | A question that cannot be answered: a name and a sentence.
data Trouble = Trouble Text Text

answer :: ByteString -> ByteString
answer question =
    encode $ case eitherDecode question of
        Left e -> trouble (Trouble (ownName NotAQuestion) (T.pack e))
        Right v -> case parseEither parse v of
            Left e -> trouble (Trouble (ownName NotAQuestion) (T.pack e))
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
            served <- o .:? "movedTo"
            pure $ do
                kels <- Map.traverseWithKey historyOf (histories :: Map Text [Value])
                state <-
                    first (Trouble (ownName GroupNotBelievable) . T.pack . show) $
                        replayGroup rules kels group headDigest
                let now = max asked (lastTime (fst state))
                    voted = Group.place (fst state)
                unless (isNothing served || served == fmap addressText voted) $ Left moved
                pure $
                    encodeGroup
                        now
                        (advanceTo rules now state)
                        ( maybe
                            []
                            (\d -> ["recorded" .= any (d `elem`) (digests <$> kels)])
                            (mine :: Maybe Text)
                            <> ["movedTo" .= (served *> (Whole.urlOf <$> voted) :: Maybe Text)]
                        )
        "place" -> do
            written <- o .: "written"
            pure $ case Whole.placeOf written of
                Left _ -> Left (refused NotAnAddress)
                Right there ->
                    Right $ object ["address" .= addressText there, "url" .= Whole.urlOf there]
        "copy" -> do
            body <- o .: "copy"
            asked <- o .: "now"
            action <- o .:? "holds"
            pure $ do
                whole <- first notWhole (Whole.checked asked (LB.fromStrict (encodeUtf8 body)))
                let there = Group.place (fst (Whole.state whole))
                pure $
                    object
                        [ "group" .= copyGroup (Whole.copy whole)
                        , "holds" .= maybe True (`Whole.holds` whole) action
                        , "address" .= fmap addressText there
                        , "movedTo" .= fmap Whole.urlOf there
                        ]
        "identity" -> do
            secrets <- secretsOf o
            tag <- o .: "tag"
            purpose <- maybe Found Join <$> o .:? "group"
            pure . maybe noSecret (Right . object . madeFields) $
                identityFor purpose Nothing secrets tag
        "request" -> do
            secrets <- secretsOf o
            tag <- o .: "tag"
            group <- o .: "group"
            nonce <- o .: "nonce"
            vouching <-
                o .:? "vouching"
                    >>= traverse
                        ( withObject "vouching" $ \v ->
                            (,,) <$> v .: "group" <*> v .: "tag" <*> v .: "history"
                        )
            pure $ do
                unless (isIdentifier group) $
                    Left (Trouble (ownName NotAnIdentifier) "An identifier has 44 letters and numbers.")
                by <- forM vouching $ \(there, theirs, events) -> do
                    kel <- history events
                    pure (Vouching there kel (keysFor secrets theirs) nonce)
                asked <- maybe wrongKeys Right (requestToJoin group secrets tag by)
                pure . object $
                    madeFields (requestEvent asked) <> ["request" .= writeRequest asked]
        "asked" -> do
            text <- o .: "request"
            group <- o .: "group"
            pure $ do
                asked <- named NotARequest (readRequest text)
                when (requestGroup asked /= group) . Left $
                    Trouble "madeForAnotherGroup" "This request is to join another group."
                who <- named DamagedRequest (newcomer group asked)
                pure $
                    object
                        [ "identity" .= who
                        , "introducedBy"
                            .= fmap
                                ( \i ->
                                    object ["identity" .= introducer i, "group" .= fromGroup i]
                                )
                                (introduction asked)
                        ]
        "introduced" -> do
            text <- o .: "request"
            events <- o .: "history"
            members <- o .: "members"
            pure $ do
                asked <- named NotARequest (readRequest text)
                kel <- history events
                pure . object $ case checkIntroduction kel members asked of
                    Right () -> ["checked" .= True]
                    Left why -> ["checked" .= False, "why" .= uncheckedName why]
        "prove" -> do
            secrets <- secretsOf o
            tag <- o .: "tag"
            host <- o .: "host"
            reader <- o .: "reader"
            challenge <- o .: "challenge"
            attempt <- o .: "attempt"
            pure . Right . object $
                [ "signature"
                    .= fmap
                        (`signWith` readProof host reader challenge)
                        (listToMaybe (drop attempt (keysInTurn secrets tag)))
                ]
        "replace" -> do
            secrets <- secretsOf o
            tag <- o .: "tag"
            events <- o .: "history"
            pure $ do
                kel <- history events
                next <- maybe wrongKeys Right (replacement secrets tag kel)
                pure . object $ maybe ["event" .= Null] madeFields next
        "sign" -> do
            events <- o .: "history"
            secrets <- keysOf o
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
        "lock" -> do
            password <- o .: "password"
            kept <- o .: "kept"
            random <- o .: "random" >>= traverse bytes
            case random of
                [one, two] ->
                    pure . maybe wrongPassword Right $
                        lock (B.take 16 one) (B.take 24 two) password kept
                _ -> fail "random: two are needed"
        "unlock" -> do
            password <- o .: "password"
            file <- o .: "file"
            pure (maybe wrongPassword (Right . toJSON) (unlock password file))
        "opener" -> do
            name <- o .: "name"
            password <- o .: "password"
            pure (maybe wrongPassword (Right . toJSON) (opener name password))
        "seal" -> do
            by <- o .: "opener"
            kept <- o .:? "kept"
            nonce <- nonceOfRandom o
            sent <- changeOf o
            pure $ do
                copy <- traverse (maybe wrongPassword Right . seal nonce by) kept
                sent (place by) copy
        "open" -> do
            by <- o .: "opener"
            copy <- o .: "copy"
            pure (maybe wrongPassword (Right . toJSON) (open by copy))
        "places" -> do
            secrets <- secretsOf o
            pure (Right (toJSON (map listPlace (reverse secrets))))
        "sealList" -> do
            secrets <- secretsOf o
            groups <- o .: "identities"
            nonce <- nonceOfRandom o
            time <- o .: "time"
            after <- o .: "after"
            pure $ do
                newest <- maybe noSecret Right (listToMaybe (reverse secrets))
                sealed <- maybe noSecret Right (sealList nonce newest groups)
                pure (signListChange newest time after sealed)
        "openList" -> do
            secrets <- secretsOf o
            sealed <- o .: "list"
            pure . maybe wrongKeys (Right . toJSON) $
                asum [openList s sealed | s <- reverse secrets]
        "refusals" -> pure (pure (object ["names" .= Map.keys sentences]))
        other -> fail ("unknown question " <> show other)
  where
    rules = moneyRules :: AppRules Money
    wrongKeys :: Either Trouble a
    wrongKeys =
        Left (Trouble (ownName WrongKeys) "The keys kept here are not the ones in use: you replaced them elsewhere. Bring the new ones here, from a file or from the copy on the server.")
    noSecret :: Either Trouble a
    noSecret = Left (Trouble (ownName NoSecret) "There is no secret here yet.")
    wrongPassword =
        Left (Trouble (ownName WrongPassword) "This does not open: the password is another one, or the content is damaged.")
    named own = first (Trouble (ownName own))
    refused own = Trouble (ownName own) (sentenceFor (ownName own) "")
    moved = Trouble (ownName GroupNotBelievable) "the server says that the group has moved where its admins did not vote"
    -- The names the group server gives the same refusals
    notWhole = \case
        Whole.Unreadable -> refused NotACopy
        Whole.BrokenMoney _ -> because "badLine"
        Whole.Broken why -> because $ case why of
            StillServed -> "stillServed"
            BadHistory _ -> "badHistory"
            NotOfThisGroup _ -> "notOfThisGroup"
            Diverges _ -> "diverges"
            BadLine _ -> "badLine"
            CopyAhead -> "copyAhead"
            NotMovedHere _ -> "notMovedHere"
    because name = Trouble name (sentenceFor name "")
    madeFields event =
        [ "identity" .= eventPrefix (Keri.event event)
        , "event" .= wire event
        , "signed" .= digest event
        ]
    secretsOf o =
        o .: "secrets" >>= maybe (fail "not a secret") pure . traverse readSecret
    keysOf o = keysFor <$> secretsOf o <*> o .: "tag"
    nonceOfRandom o =
        o .: "random" >>= traverse bytes >>= \case
            one : _ -> pure (B.take 24 one)
            [] -> fail "random: one is needed"
    -- A change of what the server keeps, signed by one of the identities
    changeOf o = do
        events <- o .: "history"
        keys <- keysOf o
        time <- o .: "time"
        after <- o .: "after"
        pure $ \at content -> do
            kel <- history events
            maybe wrongKeys Right . signChange keys kel $
                Change
                    { changeIdentity = kelPrefix kel
                    , changeTime = time
                    , changeAfter = after
                    , changePlace = at
                    , changeCopy = content
                    }

bytes :: Text -> Parser B.ByteString
bytes = either (const (fail "not random")) pure . convertFromBase Base16 . encodeUtf8

history :: [Value] -> Either Trouble MemberKel
history values = first (Trouble (ownName HistoryNotBelievable) . T.pack) $ do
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
        else Left (Trouble (ownName HistoryNotBelievable) "the history of somebody else")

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
