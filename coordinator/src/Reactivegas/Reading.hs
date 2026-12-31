{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Reading
Description : A group as one of its members reads it, and what they sign
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

What members write is locked with the key of their group. The server judges
who may sign and who has the key; the money is judged here, where a member
is, and by every member alike.
-}
module Reactivegas.Reading (
    buyingProgram,
    fingerprint,

    -- * Reading
    readerOf,
    Seen (..),
    Countersigned (..),
    signers,
    NotCounted (..),
    Why (..),
    reason,
    reasonName,
    seeGroup,
    seeGroupBy,
    seeGroupFrom,
    Earlier (..),
    nothingEarlier,
    earlierWith,
    checksOf,
    namesOfChecks,
    Unreadable (..),
    stoppedBy,
    unreadable,

    -- * A group that waits for its admins
    signedUpTo,
    saidToCome,
    carriedUpTo,

    -- * What there is to ask somebody
    Arrival (..),
    Before (..),
    Held (..),
    Question (..),
    questionOn,

    -- * What a member has seen
    Actions,
    actionsOf,
    Missing (..),
    missingFrom,

    -- * Signing
    freshFrom,
    signedAnchor,
    Unsigned (..),
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Aeson (Value (Object), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString, list, pair, pairs, text)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as LB
import Data.Foldable (toList)
import Data.List (groupBy, nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Address (Address)
import KelGroups.Group (
    Action (locking, payload, signer),
    Chain,
    Checkpoint (..),
    Coming (comeTo, comer),
    Config (rulesVersion),
    Group (acceptedKey, coming, config, groupRoster, lastTime, place),
    GroupRefusal (UnknownRecipe),
    Locking (content),
    Move (..),
    Payload (Add, App, Come, Genesis, Present),
    Roster (admins),
    actionAnchor,
    actionDigest,
    chainActions,
    chainLocked,
    emptyGroup,
    fromCheckpoint,
    head,
    moveOf,
    viewOf,
 )
import KelGroups.Kel (MemberKel)
import KelGroups.Locked (groupKey)
import KelGroups.Reading (
    Countersigned (..),
    Fresh (..),
    Program (..),
    Reader (..),
    Reading (..),
    Shown (..),
    Stopped (..),
    Unwritten (..),
    Why (..),
    found,
    readAt,
    readOn,
    write,
 )
import KelGroups.Replay (From (Founding, Own), ReplayError (ReplayRuleBroken), lineOf)
import KelGroups.ServerKey (ServerKey)
import Keri.Crypto.Digest (computeSaid)
import Numeric.Natural (Natural)
import Reactivegas.Buying (Buying (Buying, spending), Spending (leavers), judgeOf, knowsByOpinion, nothingYet, toShare)
import Reactivegas.Identity (Seed, publicKeyText, seedBytes)
import Reactivegas.Json (encodeMoney)
import Reactivegas.Money (Money (purchases), Pledge (..), Purchase (..), Sharing, paidParts)
import Reactivegas.Producers (Notebook, nothingWritten)
import Reactivegas.Producers qualified as Producers
import Reactivegas.Rules (buyingRules)
import Reactivegas.Saved (loadBuying, saveBuying)
import Reactivegas.Supply (Offer (offerName), Supply (memberContacts, offers, statements))
import Reactivegas.SupplyJson (encodeNotebook, encodeSupply)
import Prelude hiding (head)

buyingProgram :: Program Buying
buyingProgram =
    Program
        { start = nothingYet
        , version = fmap buyingRules . judgeOf
        , print' = fingerprint
        , save = saveBuying
        , load = loadBuying
        }

{- | What tells one state from another. Every signer locks the one they saw
into what they sign, so it is the same on every machine: keys in order,
numbers without a fraction. Offers and statements never change, so they are
there by name and number and signing stays quick.

An action counts only where this comes out as it did for its signer, so what a
release adds is left out until somebody uses it: else every group made before
would lose all it holds. The openings, and what each member spent, follow from
the actions before, which everybody has, and are left out always.
-}
fingerprint :: Buying -> Text
fingerprint (Buying money supply _ notebook) = computeSaid (LB.toStrict (encodingToLazyByteString (canonical value)))
  where
    value =
        object $
            [ "producers" .= encodeNotebook notebook | notebook /= nothingWritten
            ]
                <> [ "money" .= encodeMoney money
                   , "pledges"
                        .= [ (purchaseId p, map one (accepted p), map one (pending p))
                           | p <- purchases money
                           ]
                   , "supply" .= asSigned (encodeSupply supply{offers = [], statements = []})
                   , "offers" .= map offerName (offers supply)
                   , "statements" .= length (statements supply)
                   ]
    asSigned = \case
        Object o ->
            Object . KeyMap.delete "openings" $
                if null (memberContacts supply) then KeyMap.delete "contacts" o else o
        v -> v
    one Pledge{pledgeMember, pledgeAmount} = (pledgeMember, pledgeAmount)

canonical :: Value -> Encoding
canonical = \case
    Aeson.Object o ->
        pairs . mconcat $
            [pair (Key.fromText k) (canonical v) | (k, v) <- sortOn fst (first Key.toText <$> KeyMap.toList o)]
    Aeson.Array a -> list canonical (foldr (:) [] a)
    Aeson.String t -> text t
    v -> Aeson.toEncoding v

-- | A member as the group knows them, with every key they have had.
readerOf :: Text -> [Seed] -> Reader
readerOf who seeds =
    Reader who (Map.fromList [(publicKeyText s, seedBytes s) | s <- seeds])

-- | A group as it is now for one of its members.
data Seen = Seen
    { chain :: Chain
    , begun :: (Group, Buying)
    -- ^ What the reading goes on from: nothing, or what the reader kept
    , earlier :: Earlier
    -- ^ Of the actions before that
    , reading :: Reading Buying
    -- ^ After the last action
    , latest :: Group
    -- ^ Now, with who is silent by now
    , money :: Money
    , supply :: Supply
    , notebook :: Notebook
    -- ^ What is written of the producers, where members say what they think of them
    , sharingNow :: Sharing
    -- ^ What the admins would be asked about if one asked to share out the fund
    , partsOf :: Sharing -> [(Text, Integer)]
    -- ^ What each member would be paid of it now
    , time :: Integer
    , notCounted :: [NotCounted]
    -- ^ Oldest first
    , countersigned :: Maybe Countersigned
    {- ^ Which admins have signed for the keys the reader was let in with;
    nothing for who founded the group
    -}
    }

-- | An action that is in the history and counts for nothing.
data NotCounted = NotCounted
    { by :: Text
    , at :: Integer
    , why :: Why
    }

{- | What is still to be known of the actions that a reader has put away with
what they came to.
-}
data Earlier = Earlier
    { earlierCount :: Int
    , earlierLast :: Maybe Text
    , earlierSigned :: Integer
    -- ^ 'signedUpTo' them
    , earlierCarried :: Maybe Text
    -- ^ 'carriedUpTo' them
    , earlierIn :: Bool
    -- ^ Whether the reader was let in by one of them
    , earlierComing :: [Address]
    -- ^ Where the reader said by their signature that the group comes
    }
    deriving stock (Eq, Show)

nothingEarlier :: Earlier
nothingEarlier = Earlier 0 Nothing 0 Nothing False []

-- | The same once the actions here are put away too, by who reads.
earlierWith :: Text -> Seen -> Earlier
earlierWith who seen@Seen{chain, earlier} =
    Earlier
        { earlierCount = earlierCount earlier + length actions
        , earlierLast = Just (head chain)
        , earlierSigned = signedUpTo seen
        , earlierCarried = carriedUpTo seen
        , earlierIn = earlierIn earlier || any (letsIn who) actions
        , earlierComing = nub (earlierComing earlier <> [to | a <- actions, signer a == who, Just (to, _) <- [comesTo a]])
        }
  where
    actions = chainActions chain

letsIn :: Text -> Action -> Bool
letsIn who a = case payload a of
    Genesis{} -> signer a == who
    Add x -> x == who
    _ -> False

{- | When the last action before any admin said that the group comes
somewhere else was signed: how old what is carried there is.
-}
signedUpTo :: Seen -> Integer
signedUpTo Seen{chain, earlier} =
    maximum (earlierSigned earlier : [moveTime (moveOf a) | a <- chainActions chain, not (comes (payload a))])
  where
    comes Come{} = True
    comes _ = False

-- | The newest action of what was carried to where a group waits.
carriedUpTo :: Seen -> Maybe Text
carriedUpTo Seen{chain, earlier} =
    listToMaybe [actionDigest a | a <- reverse (chainActions chain), isNothing (comesTo a)] <|> earlierCarried earlier

-- | Where an action says that the group comes, if it says so.
comesTo :: Action -> Maybe (Address, ServerKey)
comesTo a = case payload a of
    Come to k -> Just (to, k)
    _ -> Nothing

-- | A group come to a server by its admins' own signatures.
data Arrival = Arrival
    { arrivedAt :: Integer
    , arrivedTo :: Address
    , arrivalDigest :: Text
    -- ^ Of the signature that completed it: that arrival, by those admins
    }

{- | The last time the group came somewhere by its admins' own signatures,
after the last action the person had seen, and without their own: the
server it was on then recorded no vote. A vote taken since does not hide it.
Who was let in after it is not asked: the group was there already.

While a server waits it takes of the group only these signatures, so those
of one arrival are next to each other. The group did arrive if something
else was signed after them, or if it is there now.
-}
cameBySignatures :: Text -> Set Text -> Seen -> Maybe Arrival
cameBySignatures who seen Seen{chain, earlier, latest = g} =
    listToMaybe
        [ Arrival (moveTime (moveOf completing)) to (actionDigest completing)
        | (later, run@(completing : _), older) <- zip3 (Nothing : map Just runs) runs olders
        , Just (to, k) <- [comesTo completing]
        , maybe (place g == Just to && acceptedKey g == k) (any (isNothing . comesTo)) later
        , who `notElem` map signer run
        , earlierIn earlier || any (letsIn who) older
        ]
  where
    newestFirst = reverse (chainActions chain)
    runs = groupBy together (takeWhile ((`Set.notMember` seen) . actionDigest) newestFirst)
    -- what was signed before each run
    olders = drop 1 (scanl (flip (drop . length)) newestFirst runs)
    together a b = isJust (comesTo a) && comesTo a == comesTo b

{- | What somebody had seen of a group, by whatever record there is of it,
and the question they said yes to last.
-}
data Before = Before
    { hadSeen :: Set Text
    -- ^ Actions, by digest
    , notHere :: Maybe Text
    -- ^ The last of them that is not in the group as it is shown
    , knewIt :: Bool
    -- ^ Whether anything says they had seen the group, if only where it was
    , saidYes :: Maybe Text
    }

-- | How the server that shows the group has it.
data Held = Held
    { waitsThere :: Bool
    , leftThere :: Bool
    -- ^ The admins moved the group from it
    }

-- | Something to ask before what is shown takes the place of anything.
data Question = Question
    { yesTo :: Text
    -- ^ What a yes is kept as: it holds for what was shown, and no other
    , askedLacking :: Bool
    , askedArrival :: Maybe Arrival
    }

{- | The one rule, for every program that shows a group.

Nothing is asked on a server the group has left: there is nothing to go on
with there. While a server waits, only what is missing is asked about, and
the yes is for what was brought there. Once it is open, an arrival by the
admins' signatures is asked about on its own, and the yes holds for that
arrival. With no arrival to ask about, what is missing is asked about again
if something else is shown than was; who signed there for the group to come
has said what there is to say of it.
-}
questionOn :: Text -> Before -> Held -> Seen -> Maybe Question
questionOn who Before{hadSeen, notHere, knewIt, saidYes} Held{waitsThere, leftThere} seen@Seen{chain, earlier, latest = g}
    | leftThere = Nothing
    | waitsThere = lacking
    | knewIt
    , Just came <- cameBySignatures who hadSeen seen =
        unsaid (Question ("arrived " <> arrivalDigest came) (isJust notHere) (Just came))
    | signed
    , Just gone <- notHere
    , Just yes <- saidYes
    , ("lacks " <> gone <> " ") `T.isPrefixOf` yes =
        Nothing
    | otherwise = lacking
  where
    unsaid q = q <$ guard (saidYes /= Just (yesTo q))
    lacking =
        notHere >>= \gone ->
            unsaid (Question ("lacks " <> gone <> " " <> fromMaybe "" (carriedUpTo seen)) True Nothing)
    signed =
        maybe False (`elem` earlierComing earlier) (place g)
            || any (\a -> signer a == who && fmap fst (comesTo a) == place g) (chainActions chain)

{- | The admins of a group that waits at an address who have said that it
goes on there.
-}
saidToCome :: Group -> Address -> [Text]
saidToCome g there =
    [x | x <- admins (groupRoster g), any (\c -> comer c == x && comeTo c == there) (coming g)]

{- | What a member has seen of a group: every action, by digest, and when
it was signed. Oldest first, and none that the reader has put away.
-}
type Actions = [(Text, Integer)]

actionsOf :: Seen -> Actions
actionsOf Seen{chain} = [(actionDigest a, moveTime (moveOf a)) | a <- chainActions chain]

-- | Actions somebody had seen, which a group no longer holds.
data Missing = Missing
    { missingSince :: Integer
    -- ^ When the first of them was signed
    , missingCount :: Int
    }
    deriving stock (Eq, Show)

{- | What of the actions seen before is not among those of now. A server put
back to an older file holds fewer: a group only grows otherwise, and takes
them all with it where it moves.
-}
missingFrom :: Actions -> Actions -> Maybe Missing
missingFrom before now = case [t | (d, t) <- before, d `Set.notMember` held] of
    [] -> Nothing
    times -> Just (Missing (minimum times) (length times))
  where
    held = Set.fromList (map fst now)

-- | Why a group cannot be shown.
data Unreadable
    = -- | The histories do not hold together
      NotBelievable ReplayError
    | -- | A group from before what members write was locked
      InClear
    | -- | A group made with a version of the money's rules tried out before
      EarlierTrial
    | -- | Its key was locked by a recipe this program does not know
      NewerLock
    | Unreadable Stopped

-- | Why a group cannot be shown, where reading it stops.
stoppedBy :: Stopped -> Unreadable
stoppedBy = \case
    TooOld 1 _ -> EarlierTrial
    other -> Unreadable other

unreadable :: Unreadable -> Text
unreadable = \case
    NotBelievable e -> T.pack (show e)
    InClear -> "This group was made by an older version, which this one does not read."
    EarlierTrial -> "This group was made with an earlier trial version, and has to be started again."
    NewerLock -> "This group locks its key in a newer way than this program knows. Get the newer one."
    Unreadable (TooOld n _) ->
        "The admins chose newer rules for the money (version "
            <> T.pack (show n)
            <> "), which are not in this program. Get the newer one."
    Unreadable NoKeyYet ->
        "You are in the group, and the key you were given does not open what is written in it. You will read it when any other member has signed something."
    Unreadable (Broken _ _) -> "An action of this group breaks the rules."
    Unreadable BadCheckpoint -> "This checkpoint of the group is not what its history comes to."

{- | Why the histories give no line of actions. A recipe this program does
not know is one it is behind on: nothing says the histories are wrong.
-}
lineRefused :: ReplayError -> Unreadable
lineRefused = \case
    ReplayRuleBroken _ UnknownRecipe -> NewerLock
    e -> NotBelievable e

{- | The names of the checks of changes of key that came out right in this
reading, to be given to the next one, which then makes no copy of those. A
reading that stops has none: whoever keeps them keeps the old ones.
-}
checksOf :: Seen -> Set Text
checksOf Seen{reading} = readChecked reading

{- | The names of checks as they were kept: the texts of a list. Anything
else was damaged, and costs no more than making the checks again.
-}
namesOfChecks :: Maybe Value -> Set Text
namesOfChecks = \case
    Just (Aeson.Array items) -> Set.fromList [t | Aeson.String t <- toList items]
    _ -> Set.empty

{- | The group with this identifier and last action, at this time or later,
read by who kept these names of checks.
-}
seeGroup :: Reader -> Integer -> Map Text MemberKel -> Set Text -> Text -> Text -> Either Unreadable Seen
seeGroup = seeGroupBy buyingProgram

-- | The same, by a program that is not the one everybody has.
seeGroupBy :: Program Buying -> Reader -> Integer -> Map Text MemberKel -> Set Text -> Text -> Text -> Either Unreadable Seen
seeGroupBy program = seeGroupFrom program Nothing

{- | The same from the reader's own checkpoint, with what is still to be known of
what came before it, and histories that go on from there.
-}
seeGroupFrom :: Program Buying -> Maybe (Checkpoint, Earlier, Maybe Countersigned) -> Reader -> Integer -> Map Text MemberKel -> Set Text -> Text -> Text -> Either Unreadable Seen
seeGroupFrom program from me now kels checked group digest = do
    chain <- first lineRefused (lineOf (maybe Founding (\(c, _, _) -> Own c) from) kels group digest)
    if isNothing (chainLocked chain) then Left InClear else Right ()
    let on = readOn (from >>= \(_, _, signedFor) -> signedFor) program me kels
    begun <- case from of
        Nothing -> Right (emptyGroup, start program)
        Just (c, _, _) -> (pointState c,) . readState <$> first stoppedBy (on Set.empty (fromCheckpoint c))
    reading <- first stoppedBy (on checked chain)
    let time = max now (lastTime (readGroup reading))
        newest = rulesVersion (config (readGroup reading))
    (latest, now'@(Buying money supply _ notebook)) <-
        maybe (Left (stoppedBy (TooOld newest digest))) Right $
            readAt program time reading
    pure
        Seen
            { chain
            , begun
            , earlier = maybe nothingEarlier (\(_, e, _) -> e) from
            , reading
            , latest
            , money
            , -- where no vote puts a producer on a list, all of them are known
              supply = if knowsByOpinion (rulesVersion (config latest)) then Producers.known supply else supply
            , notebook
            , sharingNow = toShare now'
            , partsOf = paidParts (leavers (spending now')) (viewOf latest)
            , time
            , notCounted =
                [ NotCounted (signer a) (moveTime (moveOf a)) w
                | (a, _, NotValid w) <- readShown reading
                ]
            , countersigned = readCountersigned reading
            }

reason :: Why -> Text
reason = \case
    NotReadable -> "it does not open with the key of the group"
    SawOther -> "whoever signed it saw other accounts"
    RulesRefused _ -> "it breaks the rules of the money"

-- | For a program that has its own sentences.
reasonName :: Why -> Text
reasonName = \case
    NotReadable -> "notReadable"
    SawOther -> "sawOther"
    RulesRefused _ -> "againstTheRules"

{- | A new key and a new nonce from 56 random bytes, which are never used
again.
-}
freshFrom :: ByteString -> Maybe Fresh
freshFrom bytes = do
    guard (B.length bytes == 56)
    let (key, freshNonce) = B.splitAt 32 bytes
    freshKey <- groupKey key
    pure Fresh{freshKey, freshNonce}

-- | Why something is not signed.
data Unsigned
    = Unwritten Unwritten
    | -- | The group exists already, or not yet
      OutOfPlace
    deriving stock (Eq, Show)

{- | What to sign for a payload on the group as seen, or on none to found one.
What concerns the money goes locked, with the state it was chosen on; the
server sees only that somebody signed.
-}
signedAnchor ::
    Reader ->
    Map Text MemberKel ->
    Maybe (Text, Seen) ->
    Fresh ->
    Integer ->
    Payload ->
    Either Unsigned Value
signedAnchor me kels here fresh now payload = case (here, payload) of
    (Nothing, Genesis{}) -> do
        kel <- maybe missing Right (Map.lookup (readerId me) kels)
        actionAnchor now Nothing payload
            <$> maybe missing Right (found kel fresh)
    (Just (group, Seen{chain, reading}), _) -> do
        let (shown, given) = case payload of
                App d -> (Present, Just d)
                _ -> (payload, Nothing)
            move = Move "" (readerId me) now shown
        actionAnchor now (Just (group, head chain)) shown
            <$> first Unwritten (write buyingProgram me kels chain reading fresh move given)
    _ -> Left OutOfPlace
  where
    missing = Left (Unwritten (NoCopyFor [readerId me]))

-- | The admins who signed for a newcomer's keys, as JSON.
signers :: Countersigned -> Value
signers Countersigned{letInBy, signedBy, notSignedBy, enoughSigned} =
    object ["by" .= letInBy, "signed" .= signedBy, "missing" .= notSignedBy, "enough" .= enoughSigned]
