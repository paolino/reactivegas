{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Producers
Description : What the group knows of a producer, and what its members think of it
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Haskell form of the Lean module @Reactivegas.Producers@. Any member writes a
producer down and says what they think of it; an opinion forbids nothing. The
record of a producer, its name too, changes by the admins' vote, and an admin
takes off what is dead, wrong or junk. A producer is known by an identifier that
never changes and is never used again; one of the older rules, by the name it had.
-}
module Reactivegas.Producers (
    Entry (..),
    Record (..),
    Opinion (..),
    Change (..),
    Known (..),
    Notebook (..),
    nothingWritten,
    Event (..),
    idOf,
    nextNumber,
    isKnown,
    find,
    everyone,
    counted,
    enough,
    known,
    inUse,
    step,
    after,
) where

import Control.Monad (guard, when)
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.GroupView (GroupView, admins, hasAdmin, isAdmin, isMember, members, present)
import KelGroups.Vote.Types (Ballot (..), Threshold)
import Reactivegas.Supply (About (..), Buy (..), Name, Offer (..), Producer (..), Refusal (..), Request (..), Statement (..), Supply (..), offerNamed, producerNamed, requestNamed)

-- | One line of a record: a heading, and what stands under it.
data Entry = Entry
    { entryTitle :: Text
    , entryText :: Text
    }
    deriving stock (Eq, Ord, Show)

-- | What the group says of a producer.
data Record = Record
    { recordName :: Name
    , recordAbout :: Text
    , recordEntries :: [Entry]
    }
    deriving stock (Eq, Ord, Show)

-- | What one member thinks, and the edition of the record they spoke of.
data Opinion = Opinion
    { opinionAuthor :: Text
    , opinionWouldBuy :: Bool
    , opinionWhy :: Text
    , opinionEdition :: Integer
    }
    deriving stock (Eq, Ord, Show)

-- | How somebody proposes the record should read, and the admins' votes on it.
data Change = Change
    { changeProposer :: Text
    , changeRecord :: Record
    , changeYes :: [Text]
    , changeNo :: [Text]
    }
    deriving stock (Eq, Ord, Show)

data Known = Known
    { knownId :: Name
    , knownRecord :: Record
    , knownEdition :: Integer
    -- ^ How many times the record has changed
    , knownChange :: Maybe Change
    , knownOpinions :: [Opinion]
    }
    deriving stock (Eq, Ord, Show)

data Notebook = Notebook
    { lastNumber :: Integer
    , written :: [Known]
    }
    deriving stock (Eq, Show)

nothingWritten :: Notebook
nothingWritten = Notebook 0 []

data Event
    = -- | Write a producer down, under a number higher than any before
      Introduce Integer Record
    | {- | What the signer thinks, in place of what they said before; nothing
      takes it away
      -}
      Think Name (Maybe (Bool, Text))
    | ProposeRecord Name Record
    | VoteRecord Name Ballot
    | WithdrawRecord Name
    | TakeOff Name
    deriving stock (Eq, Ord, Show)

-- --------------------------------------------------------
-- Reading
-- --------------------------------------------------------

-- | The identifier a number stands for.
idOf :: Integer -> Name
idOf = T.pack . show

-- | The number to write the next producer down under.
nextNumber :: Supply -> Notebook -> Integer
nextNumber s w = fromMaybe 0 (List.find (not . (`isKnown` s) . idOf) [lastNumber w + 1 ..])

-- | A producer of the older rules, as it is known here (Lean @fromList@).
fromList :: Producer -> Known
fromList Producer{producerName, producerAbout} =
    Known producerName (Record producerName producerAbout []) 0 Nothing []

isKnown :: Name -> Supply -> Bool
isKnown i = isJust . producerNamed i

find :: Name -> Supply -> Notebook -> Maybe Known
find i s w = (\p -> fromMaybe (fromList p) (List.find ((== i) . knownId) (written w))) <$> producerNamed i s

-- | All the producers known, in the order they were first written down.
everyone :: Supply -> Notebook -> [Known]
everyone s w = [k | p <- producers s, Just k <- [find (producerName p) s w]]

put :: Known -> Notebook -> Notebook
put k w = w{written = filter ((/= knownId k) . knownId) (written w) <> [k]}

-- --------------------------------------------------------
-- The admins' vote on a change
-- --------------------------------------------------------

-- | Who counts: the admins present, and those who voted before going silent.
counted :: GroupView -> Change -> [Text]
counted view c = filter counts (members view)
  where
    counts k = hasAdmin k view && (k `elem` present view || k `elem` changeYes c || k `elem` changeNo c)

-- | How many of them have to say yes.
enough :: Threshold -> GroupView -> Change -> Int
enough threshold view = fromIntegral . threshold . fromIntegral . length . counted view

cast :: Text -> Ballot -> Change -> Change
cast k ballot c = case ballot of
    Assent -> c{changeYes = k : yes, changeNo = no}
    Dissent -> c{changeYes = yes, changeNo = k : no}
  where
    yes = filter (/= k) (changeYes c)
    no = filter (/= k) (changeNo c)

{- | Judge the change proposed: the record reads as proposed once enough said yes,
and stays as it was once they cannot be enough any more (Lean @judge@).
-}
judge :: Threshold -> GroupView -> Known -> Known
judge threshold view k = case knownChange k of
    Just c
        | null (admins view) -> k
        | need c <= length (said changeYes c) ->
            k{knownRecord = changeRecord c, knownEdition = knownEdition k + 1, knownChange = Nothing}
        | length (counted view c) < need c + length (said changeNo c) -> k{knownChange = Nothing}
    _ -> k
  where
    need = enough threshold view
    said votes c = filter (`elem` votes c) (counted view c)

-- --------------------------------------------------------
-- Taking off
-- --------------------------------------------------------

-- | Whether it is about the producer, its offers or the requests for it.
concerns :: Supply -> Name -> About -> Bool
concerns s i = \case
    AboutProducer n -> n == i
    AboutOffer n -> maybe False ((== i) . offerProducer) (offerNamed n s)
    AboutRequest n -> maybe False ((== i) . requestProducer) (requestNamed n s)
    _ -> False

-- | Whether some open purchase is from this producer, or by an offer of it.
inUse :: Name -> Supply -> Bool
inUse i s = any from (buys s)
  where
    from b = buyProducer b == i || maybe False ((== i) . offerProducer) (buyOffer b >>= (`offerNamed` s))

-- | Everything there is of a producer goes.
takenOff :: Name -> Supply -> Supply
takenOff i s =
    s
        { producers = filter ((/= i) . producerName) (producers s)
        , offers = filter ((/= i) . offerProducer) (offers s)
        , requests = filter ((/= i) . requestProducer) (requests s)
        , statements = filter (not . concerns s i . statementAbout) (statements s)
        }

-- --------------------------------------------------------
-- The step
-- --------------------------------------------------------

{- | The producers of the older rules, as these take them: all known, and nobody
votes on whether they are.
-}
known :: Supply -> Supply
known s = s{producers = [p{producerListed = True, producerPoll = Nothing} | p <- producers s]}

-- | What one member's event does, or why it is refused (Lean @step@).
step :: Threshold -> GroupView -> Text -> Event -> Supply -> Notebook -> Either Refusal (Supply, Notebook)
step threshold view signer event s w = do
    demand SignerNotMember (isMember signer view)
    case event of
        Introduce number record -> do
            wellFormed record
            demand NumberUsed (number > lastNumber w && not (isKnown (idOf number) s))
            pure
                ( s{producers = producers s <> [Producer (idOf number) "" True Nothing]}
                , (put (Known (idOf number) record 0 Nothing []) w){lastNumber = number}
                )
        Think i opinion -> do
            k <- find' i
            let others = filter ((/= signer) . opinionAuthor) (knownOpinions k)
                mine = [Opinion signer yes why (knownEdition k) | Just (yes, why) <- [opinion]]
            when (null mine) $ demand NoOpinionYet (length others < length (knownOpinions k))
            pure (s, put k{knownOpinions = others <> mine} w)
        ProposeRecord i record -> do
            k <- find' i
            wellFormed record
            when (isJust (knownChange k)) (Left VoteAlreadyOpen)
            demand SameRecord (record /= knownRecord k)
            pure (s, put k{knownChange = Just (Change signer record [] [])} w)
        VoteRecord i ballot -> do
            (k, c) <- voted i
            byAdmin
            pure (s, put (judge threshold view k{knownChange = Just (cast signer ballot c)}) w)
        WithdrawRecord i -> do
            (k, c) <- voted i
            demand NotYourProposal (changeProposer c == signer)
            pure (s, put k{knownChange = Nothing} w)
        TakeOff i -> do
            byAdmin
            demand NoSuchProducer (isKnown i s)
            demand StillBuying (not (inUse i s))
            pure (takenOff i s, w{written = filter ((/= i) . knownId) (written w)})
  where
    demand r ok = if ok then Right () else Left r
    byAdmin = demand SignerNotAdmin (isAdmin signer view)
    find' i = maybe (Left NoSuchProducer) Right (find i s w)
    voted i = do
        k <- find' i
        maybe (Left NoVoteOpen) (Right . (,) k) (knownChange k)
    wellFormed r = do
        demand NameMissing (not (T.null (recordName r)))
        demand EntryEmpty (not (any (\e -> T.null (entryTitle e) || T.null (entryText e)) (recordEntries r)))

{- | Who is no member any more has no opinion here and proposes nothing; who is no
admin any more has no vote. Then every change is judged again (Lean @after@).
-}
after :: Threshold -> GroupView -> Notebook -> Notebook
after threshold view w = w{written = map (judge threshold view . stays) (written w)}
  where
    stays k =
        k
            { knownOpinions = filter ((`isMember` view) . opinionAuthor) (knownOpinions k)
            , knownChange = do
                c <- knownChange k
                guard (isMember (changeProposer c) view)
                pure c{changeYes = ofAdmins (changeYes c), changeNo = ofAdmins (changeNo c)}
            }
    ofAdmins = filter (`hasAdmin` view)
