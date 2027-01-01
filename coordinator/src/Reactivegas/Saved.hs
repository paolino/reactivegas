{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

{- |
Module      : Reactivegas.Saved
Description : All that the application has come to, as a checkpoint keeps it
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Whatever is left out here is lost for a group that goes on from a checkpoint.
So each type is described once, for writing and for reading alike, by its
constructor: a field or a constructor added to a type does not compile until it
is said here.

All admins have to write the same bytes, also with programs of different age.
What is new in a type is written only where it is used ('sometimes'), so that
who does not use it writes what earlier programs do.
-}
module Reactivegas.Saved (
    saveBuying,
    loadBuying,

    -- * One description for both ways
    Way (..),
    record,
    always,
    sometimes,
    plain,
    text,
    number,
    truth,
    listOf,
    perhaps,
    pairOf,
    byName,
    cases,
    buy,
) where

import Control.Monad ((>=>))
import Data.Aeson (Object, Value (Null), object, parseJSON, toJSON, withObject)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (FromJSON, Pair, Parser, ToJSON, parseMaybe)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import KelGroups.Vote.State (ClosureRecord (..), Question (..), VoteState (..))
import KelGroups.Vote.Types (ClosureCause (..), QuestionKind (..), Verdict (..))
import Reactivegas.Buying (Buying (..), Spending (..), nothingYet)
import Reactivegas.Money (Authorization (..), Money (..), Pledge (..), Purchase (..), Sharing (..), Target (..))
import Reactivegas.Producers (Change (..), Entry (..), Known (..), Notebook (..), Opinion (..), Record (..))
import Reactivegas.Supply

-- | The whole state, always in the same way.
saveBuying :: Buying -> Value
saveBuying = write buying

{- | What 'saveBuying' wrote. Nothing for anything else: a word this program
does not know was written by a later one, and is not passed over.
-}
loadBuying :: Value -> Maybe Buying
loadBuying = parseMaybe (load buying)

-- ----------------------------------------------------------
-- One description for both ways
-- ----------------------------------------------------------

data Way a = Way
    { write :: a -> Value
    , load :: Value -> Parser a
    }

-- | The fields of a type @r@ that make an @a@.
data Fields r a = Fields [Text] (r -> [Pair]) (Object -> Parser a)

instance Functor (Fields r) where
    fmap f (Fields ks w l) = Fields ks w (fmap f . l)

instance Applicative (Fields r) where
    pure x = Fields [] (const []) (const (pure x))
    Fields ks w l <*> Fields ks' w' l' =
        Fields (ks <> ks') (w <> w') (\o -> l o <*> l' o)

-- | An object with these fields and no other.
record :: Fields r r -> Way r
record (Fields ks w l) =
    Way (object . w) . withObject "saved" $ \o ->
        case filter (`notElem` ks) (map Key.toText (KeyMap.keys o)) of
            [] -> l o
            k : _ -> fail ("saved by a later program: " <> show k)

always :: Text -> (r -> a) -> Way a -> Fields r a
always k get way =
    Fields [k] (\r -> [(Key.fromText k, write way (get r))]) $ \o ->
        maybe (fail ("missing " <> show k)) (load way) (KeyMap.lookup (Key.fromText k) o)

-- | Written only where it is not this.
sometimes :: (Eq a) => a -> Text -> (r -> a) -> Way a -> Fields r a
sometimes usual k get way =
    Fields [k] (\r -> [(Key.fromText k, write way (get r)) | get r /= usual]) $ \o ->
        case KeyMap.lookup (Key.fromText k) o of
            Nothing -> pure usual
            Just v -> do
                x <- load way v
                -- one way to write it
                if x == usual then fail ("said for nothing: " <> show k) else pure x

plain :: (ToJSON a, FromJSON a) => Way a
plain = Way toJSON parseJSON

text :: Way Text
text = plain

number :: Way Integer
number = plain

truth :: Way Bool
truth = plain

listOf :: Way a -> Way [a]
listOf way = Way (toJSON . map (write way)) (parseJSON >=> traverse (load way))

perhaps :: Way a -> Way (Maybe a)
perhaps way = Way (maybe Null (write way)) $ \case
    Null -> pure Nothing
    v -> Just <$> load way v

pairOf :: Way a -> Way b -> Way (a, b)
pairOf a b =
    Way (\(x, y) -> toJSON [write a x, write b y]) $
        parseJSON >=> \case
            [x, y] -> (,) <$> load a x <*> load b y
            _ -> fail "not a pair"

-- | By name, sorted.
byName :: Way a -> Way (Map Text a)
byName way =
    Way (object . map (\(k, x) -> (Key.fromText k, write way x)) . Map.toAscList) $
        withObject "by name" $
            fmap Map.fromList . traverse (\(k, x) -> (Key.toText k,) <$> load way x) . KeyMap.toList

-- | What a word this program does not know leads to.
unknown :: Parser a
unknown = fail "a word of a later program"

-- | One of these, each by its word.
oneOf :: [a] -> (a -> Text) -> Way a
oneOf xs word = Way (toJSON . word) $ \v -> do
    w <- parseJSON v
    maybe unknown pure (lookup w [(word x, x) | x <- xs])

{- | A type with several constructors, each by its word: how all of them are
written, and how each is read.
-}
cases :: (a -> (Text, Value)) -> [(Text, Value -> Parser a)] -> Way a
cases said readers =
    Way (\x -> let (w, v) = said x in object [(Key.fromText w, v)]) $
        withObject "saved" $ \o -> case KeyMap.toList o of
            [(k, v)] -> maybe unknown ($ v) (lookup (Key.toText k) readers)
            _ -> fail "not one of several"

-- ----------------------------------------------------------
-- The state
-- ----------------------------------------------------------

buying :: Way Buying
buying =
    record $
        Buying
            <$> always "money" money theMoney
            <*> always "supply" supply theSupply
            <*> sometimes (spending nothingYet) "spending" spending theSpending
            <*> sometimes (notebook nothingYet) "notebook" notebook theNotebook

theSpending :: Way Spending
theSpending =
    record $
        Spending
            <$> always "round" spendingRound number
            <*> always "spent" spent (byName number)
            <*> always "leavers" leavers (listOf text)

-- ----------------------------------------------------------
-- The money
-- ----------------------------------------------------------

theMoney :: Way Money
theMoney =
    record $
        Money
            <$> always "accounts" accounts (byName number)
            <*> always "cash" cashBoxes (byName number)
            <*> always "purchases" purchases (listOf purchase)
            <*> always "votes" votes theVotes
            <*> always "bindings" bindings (listOf (pairOf text target))
            <*> always "authorizations" authorizations (listOf authorization)

purchase :: Way Purchase
purchase =
    record $
        Purchase
            <$> always "id" purchaseId text
            <*> always "buyer" referente text
            <*> always "permitted" permitted truth
            <*> always "accepted" accepted (listOf pledge)
            <*> always "pending" pending (listOf pledge)
            <*> always "ownWaits" ownWaits truth

pledge :: Way Pledge
pledge =
    record $
        Pledge
            <$> always "member" pledgeMember text
            <*> always "amount" pledgeAmount number

target :: Way Target
target =
    cases
        ( \case
            ClosePermission p -> ("close", write text p)
            EqualShare n -> ("equal", write number n)
            BySpending s -> ("spending", write sharing s)
        )
        [ ("close", fmap ClosePermission . load text)
        , ("equal", fmap EqualShare . load number)
        , ("spending", fmap BySpending . load sharing)
        ]

sharing :: Way Sharing
sharing =
    record $
        Sharing
            <$> always "round" sharingRound number
            <*> always "fund" sharingFund number
            <*> always "spent" sharingSpent (listOf (pairOf text number))
            <*> always "left" sharingLeft plain

authorization :: Way Authorization
authorization =
    record $
        Authorization
            <$> always "question" authorizationQuestion text
            <*> always "target" authorizationTarget target
            <*> always "verdict" authorizationVerdict verdict

theVotes :: Way VoteState
theVotes =
    record $
        VoteState
            <$> always "open" openQuestions (listOf (pairOf text question))
            <*> always "closed" closed (listOf closure)

question :: Way Question
question =
    record $
        Question
            <$> always "kind" questionKind kind
            <*> always "proposer" questionProposer text
            <*> always "assents" questionAssents (listOf text)
            <*> always "dissents" questionDissents (listOf text)

kind :: Way QuestionKind
kind =
    cases
        ( \case
            Collective -> ("collective", write plain ())
            Permission x -> ("permission", write text x)
        )
        [ ("collective", fmap (\() -> Collective) . load plain)
        , ("permission", fmap Permission . load text)
        ]

closure :: Way ClosureRecord
closure =
    record $
        ClosureRecord
            <$> always "id" closureQuestionId text
            <*> always "question" closureQuestion question
            <*> always "verdict" closureVerdict verdict
            <*> always "cause" closureCause cause

verdict :: Way Verdict
verdict = oneOf [Positive, Negative, Open] $ \case
    Positive -> "positive"
    Negative -> "negative"
    Open -> "open"

cause :: Way ClosureCause
cause = oneOf [Tally, FranchiseChange, ProposerDeparted, Renounced] $ \case
    Tally -> "tally"
    FranchiseChange -> "franchise"
    ProposerDeparted -> "departed"
    Renounced -> "renounced"

-- ----------------------------------------------------------
-- What is bought, and from whom
-- ----------------------------------------------------------

theSupply :: Way Supply
theSupply =
    record $
        Supply
            <$> always "producers" producers (listOf producer)
            <*> always "offers" offers (listOf offer)
            <*> always "requests" requests (listOf request)
            <*> always "buys" buys (listOf buy)
            <*> always "statements" statements (listOf statement)
            <*> always "usedRequests" usedRequests (listOf text)
            <*> always "names" memberNames (listOf (pairOf text text))
            <*> always "group" groupName (perhaps text)
            <*> always "openings" openings (listOf text)
            <*> always "contacts" memberContacts (listOf (pairOf text (listOf contact)))

producer :: Way Producer
producer =
    record $
        Producer
            <$> always "name" producerName text
            <*> always "about" producerAbout text
            <*> always "listed" producerListed truth
            <*> always "poll" producerPoll (perhaps poll)

poll :: Way Poll
poll =
    record $
        Poll
            <$> always "proposer" pollProposer text
            <*> always "yes" pollYes (listOf text)
            <*> always "no" pollNo (listOf text)

offer :: Way Offer
offer =
    record $
        Offer
            <$> always "name" offerName text
            <*> always "producer" offerProducer text
            <*> always "author" offerAuthor text
            <*> always "from" validFrom (perhaps text)
            <*> always "until" validUntil (perhaps text)
            <*> always "note" offerNote text
            <*> always "terms" offerTerms terms
            <*> always "goods" offerGoods (listOf good)

terms :: Way Terms
terms =
    record $
        Terms
            <$> always "boxes" minBoxes (perhaps number)
            <*> always "amount" minAmount (perhaps number)
            <*> always "transport" transport (perhaps number)
            <*> always "freeFrom" freeFrom (perhaps number)

good :: Way Good
good =
    record $
        Good
            <$> always "code" goodCode text
            <*> always "title" goodTitle text
            <*> always "measure" goodMeasure measure
            <*> always "price" goodPrice number
            <*> always "per" goodPer number
            <*> always "tax" goodTax number
            <*> always "box" goodBox (perhaps number)

measure :: Way Measure
measure = oneOf [minBound .. maxBound] $ \case
    Piece -> "piece"
    Gram -> "gram"
    Millilitre -> "millilitre"

request :: Way Request
request =
    record $
        Request
            <$> always "name" requestName text
            <*> always "asker" requestAsker text
            <*> always "producer" requestProducer text
            <*> always "offer" requestOffer (perhaps text)
            <*> always "text" requestText text
            <*> always "wishes" requestWishes (listOf (pairOf text wish))
            <*> always "taken" requestTaken (perhaps text)

wish :: Way Wish
wish =
    record $
        Wish
            <$> always "text" wishText text
            <*> always "lines" wishLines (listOf line)

line :: Way Line
line =
    record $
        Line
            <$> always "code" lineCode text
            <*> always "quantity" lineQuantity number

buy :: Way Buy
buy =
    record $
        Buy
            <$> always "purchase" buyPurchase text
            <*> always "buyer" buyBuyer text
            <*> always "producer" buyProducer text
            <*> always "offer" buyOffer (perhaps text)
            <*> always "request" buyRequest (perhaps text)
            <*> always "orders" buyOrders (listOf (pairOf text (listOf line)))
            <*> always "taking" buyTaking truth
            <*> always "bound" buyBound truth
            <*> always "closes" buyCloses (perhaps number)
            <*> always "arrives" buyArrives (perhaps text)

statement :: Way Statement
statement =
    record $
        Statement
            <$> always "author" statementAuthor text
            <*> always "about" statementAbout about
            <*> always "text" statementText text

about :: Way About
about =
    cases
        ( \case
            AboutGroup -> ("group", write plain ())
            AboutProducer x -> ("producer", write text x)
            AboutOffer x -> ("offer", write text x)
            AboutRequest x -> ("request", write text x)
            AboutPurchase x n -> ("purchase", write (pairOf text number) (x, n))
        )
        [ ("group", fmap (\() -> AboutGroup) . load plain)
        , ("producer", fmap AboutProducer . load text)
        , ("offer", fmap AboutOffer . load text)
        , ("request", fmap AboutRequest . load text)
        , ("purchase", fmap (uncurry AboutPurchase) . load (pairOf text number))
        ]

contact :: Way Contact
contact =
    record $
        Contact
            <$> always "kind" contactKind text
            <*> always "value" contactValue text

-- ----------------------------------------------------------
-- What is written of the producers
-- ----------------------------------------------------------

theNotebook :: Way Notebook
theNotebook =
    record $
        Notebook
            <$> always "last" lastNumber number
            <*> always "written" written (listOf known)

known :: Way Known
known =
    record $
        Known
            <$> always "id" knownId text
            <*> always "record" knownRecord noted
            <*> always "edition" knownEdition number
            <*> always "change" knownChange (perhaps change)
            <*> always "opinions" knownOpinions (listOf opinion)

noted :: Way Record
noted =
    record $
        Record
            <$> always "name" recordName text
            <*> always "about" recordAbout text
            <*> always "entries" recordEntries (listOf entry)

entry :: Way Entry
entry =
    record $
        Entry
            <$> always "title" entryTitle text
            <*> always "text" entryText text

change :: Way Change
change =
    record $
        Change
            <$> always "proposer" changeProposer text
            <*> always "record" changeRecord noted
            <*> always "yes" changeYes (listOf text)
            <*> always "no" changeNo (listOf text)

opinion :: Way Opinion
opinion =
    record $
        Opinion
            <$> always "author" opinionAuthor text
            <*> always "wouldBuy" opinionWouldBuy truth
            <*> always "why" opinionWhy text
            <*> always "edition" opinionEdition number
