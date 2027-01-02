{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

{- |
Module      : Reactivegas.Kept
Description : What a member's device keeps of a group, in place of its history
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

A history only grows. A member's device reads each action once: it keeps what
the group has come to, the reader's own checkpoint ("KelGroups.Checkpoint"),
and goes on from there with what is signed later, which is put away in its
turn. That the group is then the same as with the whole history is proven in
kelgroups (Lean @goes_on_the_same@).

Beside the checkpoint goes what the page tells and no state holds: which votes
ended, what changed under the reader's feet, what they were let in with. The
lists that grow for ever, what moved the money and the purchases that are over,
are given out once, as 'Rows', to be stored apart and read when somebody looks
at them.

All of this is of one reader, who made it, and nobody else is asked to believe
it.
-}
module Reactivegas.Kept (
    -- * What is told of the past
    Past (..),
    noPast,
    pastOn,

    -- * What is kept
    Kept (..),
    keptOf,
    encodeKept,
    decodeKept,
    keptHave,
    keptTips,
    keptFrom,
    resumed,
) where

import Control.Monad ((<=<))
import Data.Aeson (Value, toJSON)
import Data.Aeson.Types (parseMaybe)
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import KelGroups.Address (address, addressText)
import KelGroups.Checkpoint (decodeCheckpoint, encodeCheckpoint)
import KelGroups.GoingBack (Arrived (..))
import KelGroups.Group (Checkpoint (..), Group, emptyGroup, encodeMutation, parseMutation)
import KelGroups.Kel (MemberKel, Standing (..))
import KelGroups.Reading (Countersigned (..), Reading (readState), Uncut, checkpointOf)
import Reactivegas.Buying (Buying (Buying, money, notebook, supply))
import Reactivegas.Changes (Changes (..), Gone (..), PledgeChange (..), Why (..), changesOn, noChanges)
import Reactivegas.Money (Money (purchases), Purchase (purchaseId))
import Reactivegas.Money qualified as Money
import Reactivegas.Movements (Decided (..), Ended (..), History (..), Line (..), Movement (..), Over (..), historyOn, noHistory)
import Reactivegas.Producers (Known (..), Notebook (written))
import Reactivegas.Producers qualified as Producers
import Reactivegas.Reading (Came (..), Earlier (..), Seen (Seen, begun, chain, countersigned, reading), buyingProgram, earlierWith)
import Reactivegas.Saved
import Reactivegas.Supply qualified as Supply
import Reactivegas.Waiting (Moot (..))
import Reactivegas.Walk (Step)
import Reactivegas.Walk qualified as Walk

-- | What the page tells that is in no state, for one reader.
data Past = Past
    { history :: History
    {- ^ With the newest first, and of the lists that grow only what is not
    put away
    -}
    , changes :: (Group, Changes)
    -- ^ With the group after the last step
    , everCalled :: Map Text Text
    -- ^ What each producer written down was last called, also those taken off
    , boughtFrom :: Set Text
    -- ^ The producers of the purchases that are over
    , recordAsked :: Map Text Text
    -- ^ The action that opened the latest vote on what is written of each
    , producerAsked :: Map Text Text
    -- ^ The same of the votes that put a producer on the list
    , ordered :: Set Text
    -- ^ The purchases in which the reader has ordered since they were opened
    , moved :: Bool
    -- ^ Whether anything was ever recorded on the reader's account
    }

noPast :: Past
noPast = Past noHistory (emptyGroup, noChanges) Map.empty Set.empty Map.empty Map.empty Set.empty False

-- | One step after the other, for this reader.
pastOn :: Text -> Past -> [Step] -> Past
pastOn reader past steps =
    (foldl' one past steps)
        { history = after
        , changes = changesOn reader (changes past) steps
        , boughtFrom = boughtFrom past <> Set.fromList [Supply.buyProducer b | Over{wasOf = Just b} <- over after]
        , moved = moved past || any (any ((== reader) . account) . entries) (movements after)
        }
  where
    after = historyOn (history past) steps
    one sofar step = case Walk.what step of
        Walk.Wrote _ event ->
            asked
                step
                (case event of Producers.ProposeRecord i _ -> Just i; _ -> Nothing)
                sofar{everCalled = foldl' called (everCalled sofar) (written (Walk.notedAfter step))}
        Walk.Arranged who (Supply.PlaceOrder c _)
            | who == reader -> sofar{ordered = Set.insert c (ordered sofar)}
        Walk.Arranged _ event
            | Just name <- proposed event
            , Just digest <- Walk.signedAs step ->
                sofar{producerAsked = Map.insert name digest (producerAsked sofar)}
        -- a name may have served before
        Walk.Did _ (Money.OpenPurchase c) -> sofar{ordered = Set.delete c (ordered sofar)}
        _ -> sofar
    asked step on sofar = case (on, Walk.signedAs step) of
        (Just i, Just digest) -> sofar{recordAsked = Map.insert i digest (recordAsked sofar)}
        _ -> sofar
    called names k = Map.insert (knownId k) (Producers.recordName (knownRecord k)) names
    proposed = \case
        Supply.ProposeProducer n _ -> Just n
        Supply.ProposeChange n -> Just n
        _ -> Nothing

{- | All a device needs of a group to go on with it, except the rows it has put
away.
-}
data Kept = Kept
    { keptReader :: Text
    , keptPoint :: Checkpoint
    , keptEarlier :: Earlier
    , keptSigned :: Maybe Countersigned
    , keptPast :: Past
    }

{- | What to keep after this reading, with the past as the signed actions leave
it, and nothing of what time alone did since. There is none just after members
changed, until somebody signs: what was kept before stays, and what was signed
since is read again. Of a piece of the history that is not its end, with what the
reader had seen of the group before.
-}
keptOf :: Text -> Maybe (Set Text) -> Map Text MemberKel -> Seen -> Past -> Either Uncut Kept
keptOf who piece kels seen@Seen{chain, reading, countersigned} past = do
    point <- checkpointOf buyingProgram kels chain reading
    pure
        Kept
            { keptReader = who
            , keptPoint = point
            , keptEarlier = earlierWith who piece seen
            , keptSigned = countersigned
            , keptPast =
                past
                    { history = (history past){movements = [], over = []}
                    , everCalled = Map.restrictKeys (everCalled past) (boughtFrom past <> Set.fromList (map knownId (written notebook)))
                    , recordAsked = Map.restrictKeys (recordAsked past) (Set.fromList [knownId k | k <- written notebook, Just _ <- [knownChange k]])
                    , producerAsked = Map.restrictKeys (producerAsked past) (Set.fromList [Supply.producerName p | p <- Supply.producers supply, Just _ <- [Supply.producerPoll p]])
                    , ordered = Set.intersection (ordered past) (Set.fromList (map purchaseId (purchases money)))
                    }
            }
  where
    Buying{money, supply, notebook} = readState reading

-- | How far each history goes that is not needed any more, by its last event.
keptHave :: Kept -> Map Text Int
keptHave Kept{keptPoint} = Map.fromList [(standingPrefix s, standingSn s) | s <- pointPeople keptPoint]

-- | The digest of that event, by which a server says where each history ends.
keptTips :: Kept -> Map Text Text
keptTips Kept{keptPoint} = Map.fromList [(standingPrefix s, standingTip s) | s <- pointPeople keptPoint]

-- | What a reading goes on from, see 'Reactivegas.Reading.seeGroupFrom'.
keptFrom :: Kept -> (Checkpoint, Earlier, Maybe Countersigned)
keptFrom Kept{keptPoint, keptEarlier, keptSigned} = (keptPoint, keptEarlier, keptSigned)

{- | The past that was kept, for a reading that goes on from there: what it says
twice of the state is taken from the state.
-}
resumed :: Maybe Kept -> Seen -> Past
resumed before Seen{begun = (group, state)} = case before of
    Nothing -> noPast
    Just Kept{keptPast = past} ->
        past
            { history = (history past){replayed = money state}
            , changes = (group, snd (changes past))
            }

-- ----------------------------------------------------------
-- As it is stored
-- ----------------------------------------------------------

encodeKept :: Kept -> Value
encodeKept = write kept

{- | What 'encodeKept' wrote. Nothing for anything else, as what another program
wrote: the group is then read from its history once more.
-}
decodeKept :: Value -> Maybe Kept
decodeKept = parseMaybe (load kept)

kept :: Way Kept
kept =
    record $
        (\() -> Kept)
            <$> always "kept" (const ()) (oneWord "reactivegas 2")
            <*> always "reader" keptReader text
            <*> always "point" keptPoint (Way encodeCheckpoint (either fail pure . decodeCheckpoint))
            <*> always "earlier" keptEarlier theEarlier
            <*> always "countersigned" keptSigned (perhaps theCountersigned)
            <*> always "past" keptPast thePast

-- | This word, and no other: another one is of another way to keep it.
oneWord :: Text -> Way ()
oneWord w = Way (const (toJSON w)) $ \v -> do
    w' <- load text v
    if w' == w then pure () else fail "kept by another program"

count' :: Way Int
count' = plain

theEarlier :: Way Earlier
theEarlier =
    record $
        Earlier
            <$> always "count" earlierCount count'
            <*> always "last" earlierLast (perhaps text)
            <*> always "signed" earlierSigned number
            <*> always "in" earlierIn truth
            <*> sometimes Nothing "came" earlierCame (perhaps (listOf theComing))

theComing :: Way Came
theComing =
    record $
        (\d t at with since known new within -> Came (Arrived d t at with since) known new within)
            <$> always "arrival" (arrival . came) text
            <*> always "on" (arrivedOn . came) number
            <*> always "at" (arrivedAt . came) (Way (toJSON . addressText) (either (fail . show) pure . address <=< load text))
            <*> always "with" (cameWith . came) (listOf text)
            <*> always "since" (signedSince . came) (listOf text)
            <*> always "known" cameKnown truth
            <*> always "new" cameNew truth
            <*> always "in" cameIn truth

theCountersigned :: Way Countersigned
theCountersigned =
    record $
        Countersigned
            <$> always "by" letInBy text
            <*> always "signed" signedBy (listOf text)
            <*> always "missing" notSignedBy (listOf text)
            <*> always "enough" enoughSigned truth

thePast :: Way Past
thePast =
    record $
        Past
            <$> always "history" history theHistory
            <*> always "changes" changes (Way (write theChanges . snd) (fmap (emptyGroup,) . load theChanges))
            <*> always "called" everCalled (byName text)
            <*> always "boughtFrom" boughtFrom plain
            <*> always "recordAsked" recordAsked (byName text)
            <*> always "producerAsked" producerAsked (byName text)
            <*> always "ordered" ordered plain
            <*> always "moved" moved truth

-- | Without what is put away, and without the money, which is in the state.
theHistory :: Way History
theHistory =
    record $
        (\f e d t -> noHistory{fixed = f, endings = e, decidedRecords = d, timesOver = t})
            <$> always "fixed" fixed (listOf (pairOf text text))
            <*> always "endings" endings (listOf ending)
            <*> always "decided" decidedRecords (listOf decided)
            <*> always "times" timesOver (byName count')
  where
    ending =
        record $
            Ended
                <$> always "on" endedOn text
                <*> always "listed" endedListed truth
                <*> always "carried" endedCarried truth
                <*> always "yes" endedYes count'
                <*> always "no" endedNo count'
    decided =
        record $
            Decided
                <$> always "on" decidedOn text
                <*> always "carried" decidedCarried truth
                <*> always "yes" decidedYes count'
                <*> always "no" decidedNo count'

theChanges :: Way Changes
theChanges =
    record $
        Changes
            <$> always "votedWithout" votedWithout (byName (listOf text))
            <*> always "takenBack" takenBack (byName text)
            <*> always "pledges" pledgesChanged (listOf pledgeChange)
            <*> always "stopped" stopped (listOf gone)
            <*> always "chosen" chosen (listOf text)
            <*> always "rules" rulesChanged truth
  where
    pledgeChange =
        record $
            PledgeChange
                <$> always "purchase" purchase text
                <*> always "by" changedBy text
                <*> always "was" was number
                <*> always "became" became number
                <*> always "refused" refused truth
    gone =
        record $
            Gone
                <$> always "mutation" goneMutation (Way encodeMutation parseMutation)
                <*> always "proposer" goneProposer text
                <*> always "why" goneWhy why

why :: Way Why
why =
    cases
        ( \case
            ProposerGone x -> ("gone", write text x)
            ProposerNotAdmin x -> ("notAdmin", write text x)
            AdminCounts x -> ("counts", write text x)
            WithdrawnBy x -> ("withdrawn", write text x)
            Pointless (NotAMemberAnyMore x) -> ("notMemberAnyMore", write text x)
            Pointless (NotAnAdminAnyMore x) -> ("notAdminAnyMore", write text x)
            Pointless (AnAdminAlready x) -> ("alreadyAdmin", write text x)
            NotDone -> ("notDone", write plain ())
        )
        [ ("gone", fmap ProposerGone . load text)
        , ("notAdmin", fmap ProposerNotAdmin . load text)
        , ("counts", fmap AdminCounts . load text)
        , ("withdrawn", fmap WithdrawnBy . load text)
        , ("notMemberAnyMore", fmap (Pointless . NotAMemberAnyMore) . load text)
        , ("notAdminAnyMore", fmap (Pointless . NotAnAdminAnyMore) . load text)
        , ("alreadyAdmin", fmap (Pointless . AnAdminAlready) . load text)
        , ("notDone", fmap (\() -> NotDone) . load plain)
        ]
