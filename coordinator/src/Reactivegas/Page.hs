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
>  "identity": .., "secrets": [..], "tag": .., "movedTo": <address> | null,
>  "waits": <address> | null, "had": <digest> | null,
>  "remembered": [[<digest>, n]], "knew": <bool>, "agreed": <key> | null,
>  "said": <what the server signs> | null, "saidBefore": <the same> | null}
> {"ask": "place", "written": .., "key": <key> | null}
> {"ask": "offered", "text": ..}
> {"ask": "cost", "goods": [..], "lines": [{"code": .., "quantity": n}]}
> {"ask": "copy", "copy": <text>, "holds": <digest>, "now": n}
> {"ask": "identity", "secrets": [..], "tag": .., "group": <id> | null}
> {"ask": "older", "secrets": [..], "tag": .., "group": .., "identity": ..}
> {"ask": "request", "secrets": [..], "tag": .., "group": .., "nonce": ..,
>  "vouching": {"group": .., "tag": .., "history": [<event>]} | null}
> {"ask": "written", "group": .., "history": [<event>]}
> {"ask": "replace", "secrets": [..], "tag": .., "history": [<event>]}
> {"ask": "sign", "history": [<event>], "secrets": [..], "tag": .., "time": n,
>  "place": {"group": .., "head": ..} | null, "payload": <group payload>,
>  "from": <what was kept> | null,
>  "histories": {<id>: [<event>]}, "random": [<64 hex>, <64 hex>]}
> {"ask": "prove", "secrets": [..], "tag": .., "host": .., "reader": ..,
>  "challenge": .., "attempt": n}

@see@ checks every history from its first event, replays the group and opens
what its members wrote for the identity that asks. What counts for nothing is
@notCounted@, and @countersigned@ is who let them in, with the admins who have
signed for the keys that gave them and those who have not.
With @"signed": <digest>@ it also says, as @recorded@, whether
that event is part of what it replayed. Its @movedTo@ is where the group is
opened now, if the server says that it moved and its admins voted that
address; a server that says anything else is not believed. Where the server
waits for the admins to say that the group comes to it, @waiting@ has where
that is, how old what it holds is, which admins have said so and how many
more must.
@question@ is what there is to ask before anything here takes the place of what
the person had, see 'questionOn': @key@ is what a yes is kept as, to be given
as @agreed@ the next time. There is none, and no yes to give, where an action
they had seen is not there and the @admins@ they knew do not stand by an
arrival. After such a yes, @gaveUp@ has what they had seen and is not there: it
is given as @givenUp@ from then on. @arrival@ is the last
time the group came somewhere by the admins' own signatures, after what was
@remembered@ and @had@, without theirs: when, where to, and the digest of the
signature that completed it. It is asked only of who @knew@ the group by some
record. What the group has come to is given as @kept@, to go on from it the next
time, only where nothing they had seen is missing: who gives it as @from@ gives
as @remembered@ only what they had not put away with it. Its @server@ is what
the signature of the server is worth, see "Reactivegas.ServerWord": @said@ is
there to be kept, and given as @saidBefore@ the next time. What is @missing@ has
a @proof@ when the server had signed it. @place@ reads the
address of a server as people write it, and the key it signs with if there is one, and @copy@ replays a whole group from
its copy, says where its admins put it, and whether it has an action.
@offered@ reads an offer as somebody or a program wrote it, with words around it or
not, and gives it back whole, or says what is wrong in it. @cost@ is what an order
costs by these goods, with tax.
@written@ writes the request again from the history a server keeps of who
asks, without an introduction, for a browser that was not the one to write it.
@identity@, @request@, @replace@ and
@sign@ answer with a signed event to be posted and its digest as @signed@.
@replace@ gives the next rotation towards the newest secret, and no event once
the identity is there. @sign@ locks what concerns the money, on the group as these histories have it;
to let somebody in they hold theirs too. It takes the digests of earlier attempts as
@tried@: if the history holds one, that one is the answer, with no event.
Otherwise the new event takes its place in the history, which can never hold
both. @prove@ signs a challenge of the server with one of the keys the
identity could have, counted by @attempt@.

An admin reads a request to join, and checks its introduction:

> {"ask": "asked", "request": .., "group": ..}
> {"ask": "introduced", "request": .., "history": [<event>], "members": [..]}

@asked@ gives back the request's first event too, which is sent before adding:
the server may have given its place to another since.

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

Whoever runs a server says from the page who can create a group there, see
"Reactivegas.Owner". @ownerSays@ gives what is sent to it, with the key that
signs. The key this browser took over with, if it is known, tells which secret
makes it, and whether the password is right.

> {"ask": "ownerSays", "secrets": [..], "password": .., "server": ..,
>  "key": .. | null, "act": "takeOver" | "allow" | "disallow" | "list",
>  "identifier": <the PIN, or an identifier> | null, "time": n}
-}
module Reactivegas.Page (
    answer,
    encodeGroup,
) where

import Control.Applicative ((<|>))
import Control.Monad (forM, guard, mfilter, unless, when)
import Data.Aeson (
    FromJSON (parseJSON),
    ToJSON (toJSON),
    Value (Null, Object),
    eitherDecode,
    encode,
    object,
    withObject,
    (.!=),
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.Encoding (encodingToLazyByteString)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair, Parser, parseEither, parseMaybe)
import Data.Bifunctor (first)
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString qualified as B
import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy qualified as LB
import Data.Either (fromLeft, lefts)
import Data.Foldable (asum, find, toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import KelGroups.Address (Address, addressText)
import KelGroups.App (AppRefusal (..))
import KelGroups.Checkpoint (standings)
import KelGroups.Copy (Copy (copyGroup), StartRefusal (..))
import KelGroups.Group (
    Config (rulesVersion),
    Group (config, groupRoster, proposals),
    Payload (..),
    Proposal (..),
    Roster (..),
    awaited,
    decodePayload,
    encodePayload,
    mayApprove,
    presentAdmins,
    silentMembers,
    viewOf,
 )
import KelGroups.Group qualified as Group
import KelGroups.Kel (KelRefusal (NewerKind), MemberKel, kelEvents, kelIntroduction, kelPrefix, replayKel, replayOn)
import KelGroups.Kel.Codec (decodeSignedEvent, encodeSignedEvent)
import KelGroups.Pieces (decodeKeyTold)
import KelGroups.ReadProof (readProof)
import KelGroups.Reading (Stopped (TooOld), Unwritten (..))
import KelGroups.Reading qualified as Reading (Stopped (BadCheckpoint, Broken, NoKeyYet))
import KelGroups.ServerKey (serverKey, serverKeyText)
import KelGroups.Vote.State (VoteState (openQuestions))
import KelGroups.Vote.State qualified as Vote
import Keri.Event (eventDigest, eventPrefix)
import Keri.Kel (SignedEvent)
import Keri.Kel qualified as Keri
import Reactivegas.Asked (Asked (..), Uneven (..), asked)
import Reactivegas.Buying (knowsByOpinion, sharesBySpending)
import Reactivegas.Changes qualified as Changes
import Reactivegas.Draft (encodeDraft, readDraft)
import Reactivegas.Identity (
    Purpose (..),
    holdsKey,
    identityFor,
    interaction,
    keysFor,
    keysInTurn,
    olderAs,
    publicKeyText,
    readSecret,
    replacement,
    signWith,
 )
import Reactivegas.Json (encodeMoney)
import Reactivegas.Kept (Kept (keptEarlier, keptPoint, keptReader), Past (boughtFrom, everCalled, moved, ordered, producerAsked, recordAsked), decodeKept, encodeKept, keptFrom, keptHave, keptOf, keptTips, pastOn, resumed)
import Reactivegas.Kept qualified as Kept
import Reactivegas.Locked (Change (..), Opener (..), listPlace, lock, open, openList, opener, seal, sealList, signChange, signListChange, unlock)
import Reactivegas.Money (Departure (..), Money (purchases, votes), Pledge (..), Purchase (purchaseId), departure)
import Reactivegas.Money qualified as Money
import Reactivegas.Movements (CancelledBy (..), Cause (..), History (..), Line (..), Lost (..), Movement (..), Outcome (..), Over (..), received)
import Reactivegas.Movements qualified as Movements
import Reactivegas.Owner (Said (..), ownerKey, readAct, say)
import Reactivegas.Producers (Notebook (written))
import Reactivegas.Producers qualified as Producers
import Reactivegas.Reading
import Reactivegas.Request
import Reactivegas.Sentences (Own (..), ownName, sentenceFor, sentences)
import Reactivegas.Sentences qualified as Sentences
import Reactivegas.ServerWord (Broken (..), Signed (..), Worth (..), brokenAfter, signedValue, worthAfter)
import Reactivegas.Supply (Offer (Offer), Poll (pollNo, pollYes), Producer (producerName, producerPoll), Supply (producers), counted, needed, noTerms, orderCost)
import Reactivegas.Supply qualified as Supply
import Reactivegas.SupplyJson (encodeBuy, encodeKnown, encodeOffered, encodeSupply, goodsOf, linesOf, readOffered)
import Reactivegas.Waiting (Lacking (..), Moot (..), Shortfall (..), approvalsMissing, electionTime, electionsStall, lacking, moot, othersDecide)
import Reactivegas.Walk (walkOn)
import Reactivegas.Whole qualified as Whole

-- | A question that cannot be answered: a name and a sentence.
data Trouble = Trouble Text Text

-- | A group that waits at an address for its admins to say that it goes on.
waitingThere :: Seen -> Address -> Value
waitingThere seen there =
    object
        [ "url" .= Whole.urlOf there
        , "address" .= addressText there
        , "signedUpTo" .= signedUpTo seen
        , "said" .= said
        , "needed" .= max 0 (length (admins (groupRoster g)) `div` 2 + 1 - length said)
        ]
  where
    g = latest seen
    said = saidToCome g there

-- | With whether something they had seen is not there.
questionOf :: Bool -> Question -> Value
questionOf lacks Question{yesTo, askedArrival} =
    object ["key" .= yesTo, "arrival" .= fmap arrivalOf askedArrival, "lacks" .= lacks]
  where
    arrivalOf Arrival{arrivedAt, arrivedTo, arrivalDigest} =
        object ["at" .= arrivedAt, "url" .= Whole.urlOf arrivedTo, "digest" .= arrivalDigest]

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
        "electionTime" -> do
            silence <- o .: "silence"
            wait <- o .: "wait"
            pure $ pure (toJSON (electionTime silence wait))
        "see" -> do
            group <- o .: "group"
            headDigest <- o .: "head"
            histories <- o .: "histories"
            asked <- o .: "now"
            mine <- o .:? "signed"
            who <- o .: "identity"
            keys <- keysOf o
            served <- o .:? "movedTo"
            waits <- o .:? "waits"
            had <- o .:? "had"
            hadTime <- o .:? "hadTime"
            givenUp <- o .:? "givenUp" .!= []
            knewAdmins <- o .:? "admins" .!= []
            knewEnds <- o .:? "ends" .!= mempty
            before <- o .:? "remembered" .!= []
            knew <- o .:? "knew" .!= False
            agreed <- o .:? "agreed"
            word <- saidOf o "said"
            wordBefore <- saidOf o "saidBefore"
            checks <- checksOfQuestion o
            from <- o .:? "from"
            told <- o .:? "keys" >>= traverse (mapM decodeKeyTold)
            -- a piece that somebody who comes back takes as if they had
            -- connected then: what there is to ask about it is asked
            theirs <- o .:? "theirs" .!= False
            pure $ do
                kept <- keptBy who from
                kels <- historiesSince kept histories
                seen <- seenBy kept (maybe id (readerOfPiece group) told (readerOf who keys)) asked kels checks group headDigest
                let voted = Group.place (latest seen)
                    (signed, timed) = walkOn seen
                    past = pastOn who (resumed kept seen) signed
                    past' = pastOn who past timed
                    changes = Changes.changesNow who (latest seen) (Kept.changes past')
                unless (isNothing served || served == fmap addressText voted) $ Left moved
                there <- traverse (either (const (Left (refused NotAnAddress))) Right . Whole.placeOf) (waits :: Maybe Text)
                let shown = map fst (actionsOf seen) <> toList (earlierLast (earlier seen))
                    shown' = Set.fromList shown
                    gone' = [a | a@(d, _) <- before, d `notElem` shown']
                    lastGone = guard (maybe True (isJust . earlierCame . keptEarlier) kept) *> listToMaybe (map fst (sortOn (Down . snd) gone'))
                    hadGone = mfilter (`notElem` shown) (had :: Maybe Text)
                    keysGone = goneEnds knewEnds kels
                    anyGone = hadGone <|> lastGone <|> listToMaybe (map snd keysGone)
                    -- What an identity file says was seen, and nothing else does
                    heard = guard (isJust hadGone && hadGone /= lastGone) *> hadTime
                    hadSeen = Set.fromList (map fst before <> toList had <> givenUp)
                    -- of a piece of a first reading that is not the end nothing
                    -- can be said yet
                    piece = guard (not theirs) *> (hadSeen <$ told)
                    asked' =
                        guard (isNothing piece)
                            *> questionOn
                                who
                                (Before hadSeen anyGone knew agreed knewAdmins heard)
                                (Held (isJust there) (isJust (served :: Maybe Text)))
                                seen
                    -- A server the group left has rightly less
                    -- What the person gives up with their yes is lost no more
                    goesBack = isNothing served && isJust anyGone && isNothing asked'
                    -- Who goes on from what they put away gives as remembered only
                    -- what is not in it
                    lost = guard (isNothing served && not goesBack && isNothing piece) *> missingFrom gone' (actionsOf seen) keysGone
                    whole = isNothing lost && notElem Nothing (yesTo <$> asked')
                pure $
                    encodeGroup
                        who
                        seen
                        past'
                        ( maybe
                            []
                            (\d -> ["recorded" .= any (d `elem`) (digests <$> kels)])
                            (mine :: Maybe Text)
                            <> [ "movedTo" .= (served *> (Whole.urlOf <$> voted) :: Maybe Text)
                               , "actions" .= actionsOf seen
                               , "ends" .= endsOf kels
                               , "waiting" .= fmap (waitingThere seen) there
                               , "question" .= fmap (questionOf (isJust anyGone)) asked'
                               , "checked" .= checksOf seen
                               , "count" .= (earlierCount (earlier seen) + length (actionsOf seen))
                               , "kept" .= (if whole then either (const Null) (keeping past seen) (keptOf who piece kels seen past) else Null)
                               , "gaveUp" .= (if goesBack then map fst gone' <> toList hadGone else [])
                               , "missing" .= (gone (brokenAfter (earlier seen) group wordBefore word (actionsOf seen)) <$> lost)
                               , "server" .= wordOf (worthAfter (earlier seen) (Group.acceptedKey (latest seen)) group (actionsOf seen) word)
                               ]
                            <> [ "votedWithout" .= Changes.votedWithout changes
                               , "takenBack" .= Changes.takenBack changes
                               , "pledgesChanged" .= map pledgeChange (Changes.pledgesChanged changes)
                               , "stopped" .= map stoppedProposal (Changes.stopped changes)
                               , "chosen" .= Changes.chosen changes
                               , "rulesChanged" .= Changes.rulesChanged changes
                               ]
                        )
        "place" -> do
            written <- o .: "written"
            typed <- o .:? "key"
            pure $ do
                there <- either (const (Left (refused NotAnAddress))) Right (Whole.placeOf written)
                key <- either (const (Left (refused NotAServerKey))) Right (traverse (serverKey . T.strip) typed)
                pure $
                    object
                        [ "address" .= addressText there
                        , "url" .= Whole.urlOf there
                        , "key" .= fmap serverKeyText key
                        ]
        "offered" -> do
            written <- o .: "text"
            pure . first (Trouble (ownName NotAnOffer) . T.pack) $
                encodeOffered <$> readOffered written
        "drafted" -> do
            written <- o .: "text"
            pure . first (Trouble (ownName NotADraft) . T.pack) $
                encodeDraft <$> readDraft written
        "cost" -> do
            goods <- goodsOf o
            wanted <- linesOf o
            pure $ pure (toJSON (orderCost (Offer "" "" "" Nothing Nothing "" noTerms goods) wanted))
        "copy" -> do
            body <- o .: "copy"
            asked <- o .: "now"
            action <- o .:? "holds"
            pure $ do
                whole <- first notWhole (Whole.checked asked (LB.fromStrict (encodeUtf8 body)))
                let there = Group.place (Whole.state whole)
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
        "older" -> do
            secrets <- secretsOf o
            tag <- o .: "tag"
            group <- o .: "group"
            who <- o .: "identity"
            pure . Right $ object ["older" .= (who `elem` olderAs (Join group) secrets tag)]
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
        "written" -> do
            group <- o .: "group"
            events <- o .: "history"
            pure $ do
                kel <- history events
                first' <- maybe (Left (Trouble (ownName HistoryNotBelievable) "an empty history")) Right (listToMaybe (kelEvents kel))
                let asked = Request group first' Nothing
                _ <- newcomerOf group asked
                pure $
                    object
                        [ "request" .= writeRequest asked
                        , -- said of them in another group, and not in this request
                          "introduced" .= isJust (kelIntroduction kel)
                        ]
        "asked" -> do
            text <- o .: "request"
            group <- o .: "group"
            pure $ do
                asked <- named NotARequest (readRequest text)
                when (requestGroup asked /= group) . Left $
                    Trouble "madeForAnotherGroup" "This request is to join another group."
                unless (fits asked) . Left $
                    Trouble "requestTooLarge" "This request has more keys than a server takes."
                who <- newcomerOf group asked
                pure $
                    object
                        [ "identity" .= who
                        , "event" .= wire (requestEvent asked)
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
            events <- o .:? "history" .!= []
            from <- o .:? "from"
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
            histories <- maybe Map.empty id <$> o .:? "histories"
            checks <- checksOfQuestion o
            fresh <- o .: "random" >>= traverse bytes >>= maybe (fail "random: two are needed") pure . freshFrom . B.take 56 . B.concat
            pure $ do
                kept <- traverse keptIn from
                kel <- case kept of
                    -- one's own is among those that go on from there
                    Just k -> historiesSince kept histories >>= maybe noSecret Right . Map.lookup (keptReader k)
                    Nothing -> case history events of
                        -- another's false history is told before one's own newer one
                        Left own | ofNewerProgram own -> Left (fromLeft own (historiesOf histories))
                        other -> other
                case filter (`elem` digests kel) (tried :: [Text]) of
                    there : _ -> pure (object ["event" .= Null, "signed" .= there])
                    [] -> do
                        others <- historiesSince kept histories
                        if holdsKey secrets kel then Right () else wrongKeys
                        let me = readerOf (kelPrefix kel) secrets
                            kels = Map.insert (kelPrefix kel) kel others
                        here <- forM place $ \(group, headDigest) ->
                            (group,) <$> seenBy kept me time kels checks group headDigest
                        anchor <- first unsigned (signedAnchor me kels here fresh time payload)
                        event <- maybe wrongKeys Right (interaction secrets anchor kel)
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
        "ownerSays" -> do
            secrets <- secretsOf o
            password <- o .: "password"
            at <- o .: "server"
            named' <- o .:? "key"
            time <- o .: "time"
            about <- o .:? "identifier"
            act <- o .: "act" >>= maybe (fail "not something an owner says") pure . (`readAct` about)
            pure $ do
                _ <- maybe noSecret Right (listToMaybe secrets)
                let seeds = reverse (mapMaybe (\s -> ownerKey s password at) secrets)
                    right seed = maybe True (== publicKeyText seed) named'
                seed <- maybe wrongPassword Right (find right seeds)
                pure (say seed (Said at time act))
        "refusals" -> pure (pure (object ["names" .= Map.keys sentences]))
        other -> fail ("unknown question " <> show other)
  where
    stoppedProposal Changes.Gone{Changes.goneMutation, Changes.goneProposer, Changes.goneWhy} =
        object $
            [ "change" .= encodePayload (Propose goneMutation)
            , "proposer" .= goneProposer
            , "pointless" .= case goneWhy of
                Changes.Pointless _ -> True
                _ -> False
            ]
                <> case goneWhy of
                    Changes.ProposerGone x -> reasonFor "notMember" (Just x)
                    Changes.ProposerNotAdmin x -> reasonFor "notAdmin" (Just x)
                    Changes.AdminCounts x -> reasonFor "adminCounts" (Just x)
                    Changes.WithdrawnBy x -> reasonFor "withdrawn" (Just x)
                    Changes.Pointless m -> pointless m
                    Changes.NotDone -> reasonFor "notDone" Nothing
    pledgeChange c =
        object
            [ "purchase" .= Changes.purchase c
            , "by" .= Changes.changedBy c
            , "from" .= Changes.was c
            , "to" .= Changes.became c
            , "refused" .= Changes.refused c
            ]
    seenBy kept me now kels checked group headDigest =
        first notRead (seeGroupFrom buyingProgram (keptFrom <$> kept) me now kels checked group headDigest)
    -- What this reader kept, and nobody else: another who uses the browser
    -- reads the group from its history
    keptBy who given = do
        kept <- traverse keptIn given
        unless (maybe True ((== who) . keptReader) kept) $ Left notKept
        pure kept
    keptIn = maybe (Left notKept) Right . decodeKept
    notKept = Trouble "notKept" "What was kept here of the group is of another program, or of somebody else: it is read again from its history."
    -- What to put away: how many of the rows shown are in it, the first ones
    keeping past seen kept =
        object
            [ "point" .= encodeKept kept
            , "have" .= keptHave kept
            , "tips" .= keptTips kept
            , "movements" .= length (movements (Kept.history past))
            , "over" .= length (over (Kept.history past))
            , "notCounted" .= length (notCounted seen)
            ]
    -- what was kept of earlier readings of the group, if anything was
    checksOfQuestion o = namesOfChecks <$> o .:? "checked"
    notRead e = Trouble (notReadName e) (unreadable e)
    notReadName = \case
        NotBelievable _ -> ownName GroupNotBelievable
        InClear -> ownName GroupOfBefore
        EarlierTrial -> ownName TrialRules
        NewerLock -> ownName Sentences.NewerRecipe
        Unreadable (TooOld _ _) -> ownName NewerRules
        Unreadable Reading.NoKeyYet -> ownName Sentences.NoKeyYet
        Unreadable (Reading.Broken _ _) -> ownName GroupNotBelievable
        Unreadable Reading.BadCheckpoint -> ownName GroupNotBelievable
    unsigned = \case
        Unwritten (Unread stopped) -> notRead (stoppedBy stopped)
        Unwritten (Refused AppRefusal{refusalClass, refusalDetail}) -> Trouble refusalClass refusalDetail
        Unwritten (NoCopyFor who) -> Trouble (ownName NoKeyFor) (T.intercalate ", " who)
        Unwritten (AsksForRules v) -> Trouble "rulesNotHere" (T.pack (show v))
        OutOfPlace -> Trouble (ownName NotAQuestion) "the group is there already, or not yet"
    wrongKeys :: Either Trouble a
    wrongKeys =
        Left (Trouble (ownName WrongKeys) "The keys kept here are not the ones in use: you replaced them elsewhere. Bring the new ones here, from a file or from the copy on the server.")
    noSecret :: Either Trouble a
    noSecret = Left (Trouble (ownName NoSecret) "There is no secret here yet.")
    wrongPassword =
        Left (Trouble (ownName WrongPassword) "This does not open: the password is another one, or the content is damaged.")
    named own = first (Trouble (ownName own))
    -- Who has a newer kind of key sent a request that is not damaged
    newcomerOf group asked = first refusedAs (newcomer group asked)
    refusedAs said
        | said == sentenceFor "newerKind" "" = newerKindTrouble
        | otherwise = Trouble (ownName DamagedRequest) said
    refused own = Trouble (ownName own) (sentenceFor (ownName own) "")
    moved = Trouble (ownName GroupNotBelievable) "the server says that the group has moved where its admins did not vote"
    -- The names the group server gives the same refusals
    notWhole = \case
        Whole.Unreadable -> refused NotACopy
        Whole.InClear _ -> because "badLine"
        Whole.Broken why
            | Whole.older why -> refused GroupOfBefore
            | Whole.newer why -> refused Sentences.NewerRecipe
            | Whole.newerKind why -> because "newerKind"
        Whole.Broken why -> because $ case why of
            StillServed -> "stillServed"
            BadHistory _ -> "badHistory"
            NotOfThisGroup _ -> "notOfThisGroup"
            Diverges _ -> "diverges"
            BadLine _ -> "badLine"
            CopyAhead -> "copyAhead"
            NotMovedHere _ -> "notMovedHere"
            SignedToComeHere -> "signedToComeHere"
            LacksRecorded -> "lacksRecorded"
    because name = Trouble name (sentenceFor name "")
    gone proven Missing{missingSince, missingCount, missingKeys} =
        object
            [ "since" .= missingSince
            , "count" .= missingCount
            , "keys" .= missingKeys
            , "signed" .= fmap (\Broken{signedAt, signedCount, byAnother, proof} -> object ["at" .= signedAt, "count" .= signedCount, "byAnother" .= byAnother, "proof" .= proof]) proven
            ]
    -- What cannot be read is as if it had not been signed
    saidOf o name = fmap (\(Signed s) -> s) . (>>= parseMaybe parseJSON) <$> (o .:? name :: Parser (Maybe Value))
    wordOf = \case
        Agreed said -> object ["worth" .= ("agreed" :: Text), "said" .= signedValue said]
        Denied -> object ["worth" .= ("denied" :: Text)]
        OtherKey k -> object ["worth" .= ("otherKey" :: Text), "key" .= serverKeyText k]
        Unsigned -> object ["worth" .= ("unsigned" :: Text)]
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
history values = do
    events <- first notBelieved (traverse decodeSignedEvent values)
    case events of
        [] -> Left (notBelieved "an empty history")
        e : es -> first refusedAs (replayKel e es)
  where
    notBelieved = Trouble (ownName HistoryNotBelievable) . T.pack
    -- What a newer program wrote is not said to be wrong
    refusedAs = \case
        NewerKind -> newerKindTrouble
        other -> notBelieved (show other)

newerKindTrouble :: Trouble
newerKindTrouble = Trouble "newerKind" (sentenceFor "newerKind" "")

ofNewerProgram :: Trouble -> Bool
ofNewerProgram (Trouble name _) = name == "newerKind"

{- | The histories of a group's people. A false one is told before one that a
newer program wrote, whatever their order, as kelgroups tells a file.
-}
historiesOf :: Map Text [Value] -> Either Trouble (Map Text MemberKel)
historiesOf given =
    maybe (sequence judged) Left (find (not . ofNewerProgram) (lefts (Map.elems judged)))
  where
    judged = Map.mapWithKey historyOf given

{- | The same where the reader kept what the group had come to: these are then
what was signed since, and whoever is new has theirs whole.
-}
historiesSince :: Maybe Kept -> Map Text [Value] -> Either Trouble (Map Text MemberKel)
historiesSince Nothing given = historiesOf given
historiesSince (Just kept) given = do
    before <- first (\(_, e) -> notBelieved e) (standings (keptPoint kept))
    since <- historiesOf (Map.withoutKeys given (Map.keysSet before))
    grown <- Map.traverseWithKey (\who kel -> on kel (Map.findWithDefault [] who given)) before
    pure (grown <> since)
  where
    on kel values = do
        events <- first (Trouble (ownName HistoryNotBelievable) . T.pack) (traverse decodeSignedEvent values)
        first notBelieved (replayOn kel events)
    notBelieved = \case
        NewerKind -> newerKindTrouble
        other -> Trouble (ownName HistoryNotBelievable) (T.pack (show other))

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

-- | Why a change can change nothing any more, and who it is about.
pointless :: Moot -> [Pair]
pointless = \case
    NotAMemberAnyMore x -> reasonFor "notMember" (Just x)
    NotAnAdminAnyMore x -> reasonFor "notAdmin" (Just x)
    AnAdminAlready x -> reasonFor "alreadyAdmin" (Just x)

reasonFor :: Text -> Maybe Text -> [Pair]
reasonFor name who = ["why" .= name, "who" .= who]

{- | For each open purchase with an offer, what the reader wrote in the request
it answers and has not ordered yet, with what it comes to: the page starts
their order from it. Who has ordered there once, or pledged, has nothing to
start from: a quantity taken back is not put in the field again.
-}
wished :: Integer -> Text -> Supply -> Money -> Set.Set Text -> Value
wished time reader supply kept orderedOnce =
    object
        [ Key.fromText c
            .= object
                [ "lines" .= [object ["code" .= Supply.lineCode l, "quantity" .= Supply.lineQuantity l] | l <- ls]
                , "cost" .= orderCost offer ls
                ]
        | Supply.Buy{Supply.buyPurchase = c, Supply.buyOffer, Supply.buyRequest, Supply.buyOrders, Supply.buyTaking, Supply.buyCloses} <- Supply.buys supply
        , buyTaking
        , maybe True (> time) buyCloses
        , reader `notElem` map fst buyOrders
        , reader `notElem` pledged c
        , c `Set.notMember` orderedOnce
        , Just offer <- [buyOffer >>= (`Supply.offerNamed` supply)]
        , Just request <- [buyRequest >>= (`Supply.requestNamed` supply)]
        , Just wish <- [lookup reader (Supply.requestWishes request)]
        , let ls = [l | g <- Supply.offerGoods offer, l <- Supply.wishLines wish, Supply.lineCode l == Supply.goodCode g]
        , not (null ls)
        ]
  where
    pledged c =
        [ pledgeMember pledge
        | p <- Money.purchases kept
        , Money.purchaseId p == c
        , pledge <- Money.accepted p <> Money.pending p
        ]

-- | A group and its money at a time, as one identity reads them.
encodeGroup :: Text -> Seen -> Past -> [Pair] -> Value
encodeGroup reader Seen{time, latest = g, money = whole, supply, notebook, sharingNow, partsOf, notCounted, countersigned} told more =
    object $
        more
            <> [ "time" .= time
               , "members" .= members (groupRoster g)
               , "admins" .= admins (groupRoster g)
               , "silent" .= silentMembers g
               , "presentAdmins" .= presentAdmins g
               , -- until when each of them is waited for, if they sign nothing more
                 "countsUntil" .= Map.fromList [(x, Map.findWithDefault 0 x (Group.seen g) + Group.silence (config g)) | x <- presentAdmins g]
               , "rules" .= encodePayload (Genesis (config g) (Group.acceptedKey g))
               , "proposals" .= map proposal (proposals g)
               , "money" .= encodeMoney m
               , "voted" .= votedOf m
               , "sharing" .= sharing
               , "supply" .= withWritten (encodeSupply supply)
               , "producerNames" .= names
               , "recordVotes" .= object [Key.fromText (Producers.knownId k) .= openChange (Producers.knownId k) c | k <- written notebook, Just c <- [Producers.knownChange k]]
               , "recordsDecided"
                    .= [ object
                            [ "producer" .= Movements.decidedOn d
                            , "carried" .= Movements.decidedCarried d
                            , "yes" .= Movements.decidedYes d
                            , "no" .= Movements.decidedNo d
                            ]
                       | d <- Movements.decidedRecords past
                       ]
               , "producerVotes" .= object [Key.fromText (producerName p) .= openPoll (producerName p) poll | p <- producers supply, Just poll <- [producerPoll p]]
               , "wished" .= wished time reader supply m (ordered told)
               , "lacking" .= object [Key.fromText q .= short (lacking g question) | (q, question) <- openQuestions (votes m)]
               , "departures" .= object [Key.fromText k .= leaving (departure (viewOf g) k m) | k <- members (groupRoster g)]
               , "notCounted" .= [object ["by" .= by, "time" .= at, "why" .= reasonName why] | NotCounted{by, at, why} <- notCounted]
               , "countersigned" .= fmap signers countersigned
               , "moved" .= moved told
               , "movements" .= map movement (movements past)
               , "endings"
                    .= [ object
                            [ "producer" .= Movements.endedOn e
                            , "listed" .= Movements.endedListed e
                            , "carried" .= Movements.endedCarried e
                            , "yes" .= Movements.endedYes e
                            , "no" .= Movements.endedNo e
                            ]
                       | e <- Movements.endings past
                       ]
               , "over" .= map ended (over past)
               , "uneven"
                    .= [ object ["purchase" .= purchaseId p, "member" .= unevenMember, "cost" .= unevenCost, "pledged" .= unevenPledged]
                       | (p, a) <- askedOfOpen
                       , Uneven{unevenMember, unevenCost, unevenPledged} <- uneven a
                       ]
               , "covered" .= object [Key.fromText (purchaseId p) .= covered a | (p, a) <- askedOfOpen]
               ]
  where
    bySpending = sharesBySpending (rulesVersion (config g))
    -- where members say what they think of a producer, what is written of each
    -- goes with it
    byOpinion = knowsByOpinion (rulesVersion (config g))
    known = Producers.everyone supply notebook
    withWritten = \case
        Object o
            | byOpinion ->
                Object (KeyMap.insert "written" (toJSON (map encodeKnown known)) (KeyMap.insert "nextProducer" (toJSON (Producers.nextNumber supply notebook)) o))
        v -> v
    -- what the producers are called, and those taken off that somebody bought from
    names =
        Map.fromList [(Producers.knownId k, nameOf k) | k <- known]
            `Map.union` Map.restrictKeys (everCalled told) (boughtFrom told)
    nameOf = Producers.recordName . Producers.knownRecord
    openChange i c =
        object
            [ "opened" .= Map.findWithDefault "" i (recordAsked told)
            , "missing" .= max 0 (Producers.enough threshold (viewOf g) c - length (filter (`elem` Producers.changeYes c) (Producers.counted (viewOf g) c)))
            , "toVote" .= filter (`notElem` Producers.changeYes c <> Producers.changeNo c) (Producers.counted (viewOf g) c)
            ]
    threshold = Group.thresholdOf (Group.threshold (config g))
    m = Money.onlyThisRound bySpending (Money.sharingRound sharingNow) (Money.onlyAnswers whole)
    -- what each would get of the fund if the admins were asked now, and of
    -- each vote about it, by its question
    sharing
        | bySpending =
            Just $
                object
                    [ "spent" .= rows (Money.sharingSpent sharingNow)
                    , -- none when nobody would get a cent: it is not asked about then
                      "parts" .= rows (if any ((> 0) . snd) (partsOf sharingNow) then partsOf sharingNow else [])
                    , "asked" .= object [Key.fromText q .= rows (partsOf what) | (q, Money.BySpending what) <- asks]
                    , -- the votes still open that decide nothing: their names are taken
                      "taken" .= [q | (q, _) <- openQuestions (Money.votes whole), q `notElem` map fst (openQuestions (Money.votes m))]
                    ]
        | otherwise = Nothing
    asks = Money.bindings m <> [(Money.authorizationQuestion a, Money.authorizationTarget a) | a <- Money.authorizations m]
    rows shares = [object ["member" .= u, "amount" .= v] | (u, v) <- shares]
    past = Movements.oldestFirst (Kept.history told)
    askedOfOpen = [(p, a) | p <- purchases m, Just a <- [asked (fixed past) supply p]]
    openPoll name poll =
        let who = counted (viewOf g) poll
         in object
                [ "opened" .= Map.findWithDefault "" name (producerAsked told)
                , "missing" .= max 0 (needed (viewOf g) poll - length (pollYes poll))
                , "toVote" .= filter (`notElem` pollYes poll <> pollNo poll) who
                ]
    short Lacking{missing, toVote, uncounted, silentCounted, shortfall} =
        object
            [ "missing" .= missing
            , "toVote" .= toVote
            , "uncounted" .= uncounted
            , "silentCounted" .= silentCounted
            , "noHolds" .= case shortfall of
                Just (NoHolds who) -> who
                _ -> []
            , "silentCanReturn" .= case shortfall of
                Just (SilentCanReturn who) -> who
                _ -> []
            ]
    leaving (Departure account cash cancelled pledges) =
        object
            [ "account" .= account
            , "cash" .= cash
            , "purchases" .= cancelled
            , "pledged" .= [object ["purchase" .= c, "amount" .= v] | (c, v) <- pledges]
            ]
    movement Movement{movedAt, movedBy, cause, entries, boxes, strangers} =
        object $
            [ "time" .= movedAt
            , "by" .= movedBy
            , "lines" .= map moving entries
            , "cash" .= map moving boxes
            , "strangers" .= strangers
            ]
                <> happened cause
    moving Line{account, amount, balanceAfter} = object ["account" .= account, "amount" .= amount, "after" .= balanceAfter]
    -- the names by which the page says what happened
    happened = \case
        Deposited -> named "deposit" Nothing Nothing Nothing
        Withdrawn -> named "withdrawal" Nothing Nothing Nothing
        Donated -> named "donation" Nothing Nothing Nothing
        DonatedCash -> named "cashDonation" Nothing Nothing Nothing
        Shared -> named "share" Nothing Nothing Nothing
        Pledged p -> named "pledge" (Just p) Nothing Nothing
        PledgeChanged p -> named "pledgeChanged" (Just p) Nothing Nothing
        PledgeRefused p -> named "pledgeRefused" (Just p) Nothing Nothing
        Handed who -> named "handed" Nothing Nothing (Just who)
        RestBack p -> named "restBack" (Just p) Nothing Nothing
        PurchaseCancelled p why -> named "cancelled" (Just p) (Just (cancelledBy why)) Nothing
        CashTaken who how -> named "cashTaken" Nothing (Just (lost how)) (Just who)
        AccountToFund who how -> named "accountToFund" Nothing (Just (lost how)) (Just who)
    named what purchase why who =
        [ "what" .= (what :: Text)
        , "purchase" .= (purchase :: Maybe Text)
        , "why" .= (why :: Maybe Text)
        , "who" .= (who :: Maybe Text)
        ]
    cancelledBy = \case
        ByBuyer -> "buyer"
        ByVote -> "vote"
        BuyerGone how -> lost how
    lost = \case
        LeftGroup -> "left"
        RemovedFromGroup -> "removed"
        NotAdminAnyMore -> "notAdmin"
    ended o@Over{overPurchase, boughtBy, shares, hadPledged, overAt, overBy, outcome, toFund, wasOf, overNth} =
        object
            [ "purchase" .= overPurchase
            , "buyer" .= boughtBy
            , "time" .= overAt
            , "by" .= overBy
            , "why" .= case outcome of
                Paid -> Nothing
                Cancelled why -> Just (cancelledBy why :: Text)
            , "shares" .= [object ["member" .= pledgeMember, "amount" .= pledgeAmount, "toFund" .= (pledgeMember `elem` toFund)] | Pledge{pledgeMember, pledgeAmount} <- shares]
            , "pledged" .= Map.fromList [(pledgeMember, pledgeAmount) | Pledge{pledgeMember, pledgeAmount} <- hadPledged]
            , "of" .= fmap encodeBuy wasOf
            , "covered" .= received supply o
            , "nth" .= overNth
            ]
    timeOf c = electionTime (Group.silence c) (Group.wait c)
    proposal p@Proposal{proposalId, proposer, mutation, approvals, due} =
        object
            [ "proposal" .= proposalId
            , "mayApprove" .= mayApprove reader g p
            , "awaited" .= awaited g p
            , "needs" .= approvalsMissing g p
            , "othersDecide" .= othersDecide reader g p
            , "moot" .= fmap (object . pointless) (moot g mutation)
            , -- rules whose periods leave no time to approve an election
              "noElection" .= or [electionsStall c | Group.Configure c <- [mutation]]
            , "electionTime" .= listToMaybe [timeOf c | Group.Configure c <- [mutation], not (electionsStall c), timeOf c /= timeOf (config g)]
            , "proposer" .= proposer
            , "change" .= encodePayload (Propose mutation)
            , "approvals" .= approvals
            , "due" .= due
            ]

{- | Who answered the vote about each purchase, once it is over and until what it
decided is used.
-}
votedOf :: Money.Money -> Map Text Value
votedOf m =
    Map.fromList
        [ (p, object ["yes" .= Vote.questionAssents q, "no" .= Vote.questionDissents q])
        | Money.Authorization i (Money.ClosePermission p) _ <- Money.authorizations m
        , Vote.ClosureRecord{Vote.closureQuestionId = closedId, Vote.closureQuestion = q} <- Vote.closed (Money.votes m)
        , closedId == i
        ]
