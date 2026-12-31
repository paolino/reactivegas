{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.Supply
Description : Producers, offers, requests and orders
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

Haskell form of the Lean module @Reactivegas.Supply@: what a group decides
about whom it buys from, and what its members would like to buy. None of it
moves money.

The producers a group buys from are decided by all its members, admins or
not. An offer never changes and its name is never used again. An order is how
much of each good a member wants from one purchase.

As in "Reactivegas.Money", the Lean step answers a refusal without a reason
and each guard here has its own.
-}
module Reactivegas.Supply (
    -- * Vocabulary
    Name,
    Poll (..),
    Producer (..),
    Measure (..),
    Good (..),
    Terms (..),
    noTerms,
    Offer (..),
    Line (..),
    Wish (..),
    Request (..),
    Buy (..),
    About (..),
    Statement (..),
    Contact (..),
    Event (..),
    Refusal (..),

    -- * State
    Supply (..),
    noSupply,
    producerNamed,
    offerNamed,
    requestNamed,
    buyOf,
    onBuy,
    timesOpened,
    contactsOf,
    isListed,
    counted,
    needed,
    cost,
    orderCost,

    -- * Steps
    step,
    canOpen,
    opened,
    unordered,
    settle,
    without,
    sweep,
) where

import Control.Monad (unless, when)
import Data.List (find, nub)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.GroupView (GroupView, hasAdmin, isMember, members, present)
import KelGroups.Vote.Types (Ballot (..))
import Reactivegas.Money (PurchaseId)

-- | What people call a producer, an offer or a request.
type Name = Text

{- | An open vote about a producer: to put it on the list when it is not
there, to take it off when it is. Each voter is in one of the two, once.
-}
data Poll = Poll
    { pollProposer :: Text
    , pollYes :: [Text]
    , pollNo :: [Text]
    }
    deriving stock (Eq, Ord, Show)

data Producer = Producer
    { producerName :: Name
    , producerAbout :: Text
    , producerListed :: Bool
    , producerPoll :: Maybe Poll
    }
    deriving stock (Eq, Ord, Show)

-- | Quantities are whole numbers of these.
data Measure = Piece | Gram | Millilitre
    deriving stock (Eq, Ord, Show, Enum, Bounded)

data Good = Good
    { goodCode :: Text
    , goodTitle :: Text
    , goodMeasure :: Measure
    , goodPrice :: Integer
    -- ^ Cents without tax, for 'goodPer'
    , goodPer :: Integer
    , goodTax :: Integer
    -- ^ Hundredths of a percent: 400 is 4%
    , goodBox :: Maybe Integer
    -- ^ How much the producer packs together, when it sells whole boxes
    }
    deriving stock (Eq, Ord, Show)

{- | What the producer asks of a whole order, sums in cents without tax. It is
said to people and refuses nothing.
-}
data Terms = Terms
    { minBoxes :: Maybe Integer
    , minAmount :: Maybe Integer
    , transport :: Maybe Integer
    , freeFrom :: Maybe Integer
    }
    deriving stock (Eq, Ord, Show)

noTerms :: Terms
noTerms = Terms Nothing Nothing Nothing Nothing

data Offer = Offer
    { offerName :: Name
    , offerProducer :: Name
    , offerAuthor :: Text
    , validFrom :: Maybe Text
    , validUntil :: Maybe Text
    , offerNote :: Text
    , offerTerms :: Terms
    , offerGoods :: [Good]
    }
    deriving stock (Eq, Ord, Show)

data Line = Line
    { lineCode :: Text
    , lineQuantity :: Integer
    }
    deriving stock (Eq, Ord, Show)

-- | What one member would take: words, and goods when there is an offer.
data Wish = Wish
    { wishText :: Text
    , wishLines :: [Line]
    }
    deriving stock (Eq, Ord, Show)

data Request = Request
    { requestName :: Name
    , requestAsker :: Text
    , requestProducer :: Name
    , requestOffer :: Maybe Name
    , requestText :: Text
    , requestWishes :: [(Text, Wish)]
    , requestTaken :: Maybe PurchaseId
    -- ^ The purchase that answers it
    }
    deriving stock (Eq, Ord, Show)

-- | What an open purchase is of.
data Buy = Buy
    { buyPurchase :: PurchaseId
    , buyBuyer :: Text
    , buyProducer :: Name
    , buyOffer :: Maybe Name
    , buyRequest :: Maybe Name
    , buyOrders :: [(Text, [Line])]
    , buyTaking :: Bool
    -- ^ The buyer takes orders
    , buyBound :: Bool
    {- ^ Ordering pledges what the order comes to. Only purchases by an offer
    opened by earlier programs are not so: there the two were signed apart
    -}
    , buyCloses :: Maybe Integer
    {- ^ The instant from which nobody orders any more. Purchases opened by
    earlier programs have none until their buyer says one
    -}
    , buyArrives :: Maybe Text
    -- ^ The day the goods arrive, when it is known
    }
    deriving stock (Eq, Ord, Show)

data About
    = AboutGroup
    | AboutProducer Name
    | AboutOffer Name
    | AboutRequest Name
    | {- | The purchase opened with this name for the so many-th time, open or
      over: once it is over its name can be used again
      -}
      AboutPurchase PurchaseId Integer
    deriving stock (Eq, Ord, Show)

{- | One way to reach somebody outside the group. Nothing checks that it is
theirs.
-}
data Contact = Contact
    { contactKind :: Text
    , contactValue :: Text
    }
    deriving stock (Eq, Ord, Show)

data Statement = Statement
    { statementAuthor :: Text
    , statementAbout :: About
    , statementText :: Text
    }
    deriving stock (Eq, Ord, Show)

data Supply = Supply
    { producers :: [Producer]
    , offers :: [Offer]
    , requests :: [Request]
    , buys :: [Buy]
    , statements :: [Statement]
    , usedRequests :: [Name]
    , memberNames :: [(Text, Name)]
    -- ^ What members said they are called
    , groupName :: Maybe Name
    -- ^ What an admin said the group is called
    , openings :: [PurchaseId]
    -- ^ The name of every purchase ever opened, once for each time
    , memberContacts :: [(Text, [Contact])]
    -- ^ How members say they can be reached
    }
    deriving stock (Eq, Show)

noSupply :: Supply
noSupply = Supply [] [] [] [] [] [] [] Nothing [] []

data Event
    = -- | Make a producer known and ask for it to be listed: the signer says yes
      ProposeProducer Name Text
    | -- | Ask to change where a known producer stands: the signer says yes
      ProposeChange Name
    | VoteProducer Name Ballot
    | WithdrawProposal Name
    | Say About Text
    | AddOffer Name Name (Maybe Text) (Maybe Text) Text Terms [Good]
    | AskFor Name Name (Maybe Name) Text Wish
    | JoinRequest Name Wish
    | LeaveRequest Name
    | TakeBackRequest Name
    | -- | The signer's whole order; no lines takes it away
      PlaceOrder PurchaseId [Line]
    | StopOrders PurchaseId
    | TakeOrders PurchaseId
    | -- | The buyer says what day the goods arrive, or that it is not known
      ArriveOn PurchaseId (Maybe Text)
    | -- | What the signer wants to be called
      CallMe Name
    | -- | What the group is called, said by an admin
      CallGroup Name
    | {- | How the signer can be reached, in place of what they said before; no
      contacts takes it away
      -}
      ReachMe [Contact]
    deriving stock (Eq, Ord, Show)

data Refusal
    = SignerNotMember
    | NameMissing
    | NameUsed
    | NoSuchProducer
    | ProducerNotListed
    | VoteAlreadyOpen
    | NoVoteOpen
    | NotYourProposal
    | NothingSaid
    | NothingToTalkAbout
    | NoGoods
    | BadGood
    | CodeTwice
    | NoSuchOffer
    | OfferOfAnother
    | NoSuchRequest
    | RequestTaken
    | RequestOfAnother
    | NotYourRequest
    | AskerCannotLeave
    | NotJoined
    | NotInOffer
    | NoQuantity
    | NoOffer
    | NoOrder
    | NoSuchBuy
    | OrdersStopped
    | OrdersOpen
    | SignerNotBuyer
    | -- | The goods arrive on that day already
      SameArrival
    | -- | Only an admin says what the group is called
      NamerNotAdmin
    | -- | A contact that does not say what it is, or says nothing
      ContactEmpty
    | -- | Only an admin votes on a producer's record, or takes a producer off
      SignerNotAdmin
    | -- | The number for a new producer was taken meanwhile
      NumberUsed
    | -- | A line of a producer's record without a heading, or with nothing under it
      EntryEmpty
    | -- | The record reads so already
      SameRecord
    | -- | The member had said nothing of this producer
      NoOpinionYet
    | -- | A purchase from this producer is still open
      StillBuying
    | -- | These rules have no list to vote producers onto
      NoListAnyMore
    | -- | These rules still vote producers onto a list
      NoRecordsYet
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- --------------------------------------------------------
-- Reading
-- --------------------------------------------------------

producerNamed :: Name -> Supply -> Maybe Producer
producerNamed n = find ((== n) . producerName) . producers

offerNamed :: Name -> Supply -> Maybe Offer
offerNamed n = find ((== n) . offerName) . offers

-- | How many purchases of this name were ever opened: the last is that one.
timesOpened :: PurchaseId -> Supply -> Integer
timesOpened c = fromIntegral . length . filter (== c) . openings

contactsOf :: Text -> Supply -> [Contact]
contactsOf k = fromMaybe [] . lookup k . memberContacts

requestNamed :: Name -> Supply -> Maybe Request
requestNamed n = find ((== n) . requestName) . requests

buyOf :: PurchaseId -> Supply -> Maybe Buy
buyOf c = find ((== c) . buyPurchase) . buys

isListed :: Name -> Supply -> Bool
isListed n = maybe False producerListed . producerNamed n

{- | What a quantity costs in cents with tax, to the nearest cent, a half up
(Lean @cost@).
-}
cost :: Good -> Integer -> Integer
cost Good{goodPrice, goodPer, goodTax} quantity =
    (2 * over + under) `div` (2 * under)
  where
    over = quantity * goodPrice * (10_000 + goodTax)
    under = goodPer * 10_000

orderCost :: Offer -> [Line] -> Integer
orderCost offer ls =
    sum
        [ cost good lineQuantity
        | Line{lineCode, lineQuantity} <- ls
        , Just good <- [find ((== lineCode) . goodCode) (offerGoods offer)]
        ]

-- | Who counts: the members present, and those who voted before going silent.
counted :: GroupView -> Poll -> [Text]
counted view poll = filter counts (members view)
  where
    counts k = k `elem` present view || k `elem` pollYes poll || k `elem` pollNo poll

-- | More than half of those who count.
needed :: GroupView -> Poll -> Int
needed view poll = length (counted view poll) `div` 2 + 1

-- --------------------------------------------------------
-- The step
-- --------------------------------------------------------

demand :: Refusal -> Bool -> Either Refusal ()
demand r ok = unless ok (Left r)

-- | Judge the open vote about a producer (Lean @judge@).
judge :: GroupView -> Producer -> Producer
judge view p = case producerPoll p of
    Just poll
        | null (present view) -> p
        | length (pollYes poll) >= needed view poll ->
            p{producerListed = not (producerListed p), producerPoll = Nothing}
        -- half saying no is enough: the others cannot be more than half
        | 2 * length (pollNo poll) >= length (counted view poll) -> p{producerPoll = Nothing}
    _ -> p

cast :: Text -> Ballot -> Poll -> Poll
cast k ballot poll = case ballot of
    Assent -> poll{pollYes = k : yes, pollNo = no}
    Dissent -> poll{pollYes = yes, pollNo = k : no}
  where
    yes = filter (/= k) (pollYes poll)
    no = filter (/= k) (pollNo poll)

onProducer :: Name -> (Producer -> Producer) -> Supply -> Supply
onProducer n f s =
    s{producers = [if producerName p == n then f p else p | p <- producers s]}

onRequest :: Name -> (Request -> Request) -> Supply -> Supply
onRequest n f s =
    s{requests = [if requestName r == n then f r else r | r <- requests s]}

onBuy :: PurchaseId -> (Buy -> Buy) -> Supply -> Supply
onBuy c f s = s{buys = [if buyPurchase b == c then f b else b | b <- buys s]}

-- | Each good once, some of it, and all of them in the offer.
linesFit :: Supply -> Maybe Name -> [Line] -> Either Refusal ()
linesFit s offer ls = do
    demand CodeTwice (distinct (map lineCode ls))
    demand NoQuantity (all ((> 0) . lineQuantity) ls)
    case offer >>= (`offerNamed` s) of
        Just o ->
            demand NotInOffer $
                all ((`elem` map goodCode (offerGoods o)) . lineCode) ls
        Nothing -> demand NoOffer (null ls)

distinct :: (Eq a) => [a] -> Bool
distinct xs = length (nub xs) == length xs

-- | What one member's event does, or why it is refused (Lean @step@).
step :: GroupView -> Text -> Event -> Supply -> Either Refusal Supply
step view signer event s = do
    demand SignerNotMember (isMember signer view)
    case event of
        ProposeProducer n about -> do
            named n
            demand NameUsed (isNothing (producerNamed n s))
            pure
                s
                    { producers =
                        producers s
                            <> [judge view (Producer n about False (Just newPoll))]
                    }
        ProposeChange n -> do
            p <- known n
            when (isJust (producerPoll p)) (Left VoteAlreadyOpen)
            pure (onProducer n (\q -> judge view q{producerPoll = Just newPoll}) s)
        VoteProducer n ballot -> do
            poll <- openPoll n
            pure $
                onProducer
                    n
                    (\q -> judge view q{producerPoll = Just (cast signer ballot poll)})
                    s
        WithdrawProposal n -> do
            poll <- openPoll n
            demand NotYourProposal (pollProposer poll == signer)
            pure (onProducer n (\q -> q{producerPoll = Nothing}) s)
        Say about words' -> do
            when (T.null words') (Left NothingSaid)
            demand NothingToTalkAbout $ case about of
                AboutGroup -> True
                AboutProducer n -> isJust (producerNamed n s)
                AboutOffer n -> isJust (offerNamed n s)
                AboutRequest n -> isJust (requestNamed n s)
                AboutPurchase c time -> 0 < time && time <= timesOpened c s
            pure s{statements = statements s <> [Statement signer about words']}
        AddOffer n producer from until' note terms goods -> do
            named n
            demand NameUsed (isNothing (offerNamed n s))
            _ <- known producer
            demand NoGoods (not (null goods))
            demand BadGood (all wellFormed goods)
            demand CodeTwice (distinct (map goodCode goods))
            pure
                s
                    { offers =
                        offers s <> [Offer n producer signer from until' note terms goods]
                    }
        AskFor n producer offer words' wish -> do
            named n
            demand NameUsed (n `notElem` usedRequests s)
            _ <- known producer
            mapM_ (`offeredBy` producer) offer
            linesFit s offer (wishLines wish)
            pure
                s
                    { usedRequests = n : usedRequests s
                    , requests =
                        requests s
                            <> [Request n signer producer offer words' [(signer, wish)] Nothing]
                    }
        JoinRequest n wish -> do
            r <- free n
            linesFit s (requestOffer r) (wishLines wish)
            pure $
                onRequest
                    n
                    ( \q ->
                        q
                            { requestWishes =
                                filter ((/= signer) . fst) (requestWishes q) <> [(signer, wish)]
                            }
                    )
                    s
        LeaveRequest n -> do
            r <- free n
            demand AskerCannotLeave (requestAsker r /= signer)
            demand NotJoined (any ((== signer) . fst) (requestWishes r))
            pure (onRequest n (dropWish signer) s)
        TakeBackRequest n -> do
            r <- free n
            demand NotYourRequest (requestAsker r == signer)
            pure s{requests = filter ((/= n) . requestName) (requests s)}
        PlaceOrder c ls -> do
            b <- bought c
            demand OrdersStopped (buyTaking b)
            linesFit s (buyOffer b) ls
            when (null ls) $
                demand NoOrder (any ((== signer) . fst) (buyOrders b))
            let others = filter ((/= signer) . fst)
            pure $
                onBuy
                    c
                    (\q -> q{buyOrders = others (buyOrders q) <> [(signer, ls) | not (null ls)]})
                    s
        StopOrders c -> do
            b <- own c
            demand OrdersStopped (buyTaking b)
            pure (onBuy c (\q -> q{buyTaking = False}) s)
        TakeOrders c -> do
            b <- own c
            demand OrdersOpen (not (buyTaking b))
            pure (onBuy c (\q -> q{buyTaking = True}) s)
        ArriveOn c day -> do
            b <- own c
            demand SameArrival (day /= buyArrives b)
            pure (onBuy c (\q -> q{buyArrives = day}) s)
        CallMe n -> do
            named n
            pure s{memberNames = filter ((/= signer) . fst) (memberNames s) <> [(signer, n)]}
        CallGroup n -> do
            named n
            demand NamerNotAdmin (hasAdmin signer view)
            pure s{groupName = Just n}
        ReachMe contacts -> do
            demand ContactEmpty (not (any (\c -> T.null (contactKind c) || T.null (contactValue c)) contacts))
            pure s{memberContacts = filter ((/= signer) . fst) (memberContacts s) <> [(signer, contacts) | not (null contacts)]}
  where
    newPoll = Poll signer [signer] []
    named n = when (T.null n) (Left NameMissing)
    known n = maybe (Left NoSuchProducer) Right (producerNamed n s)
    openPoll n = known n >>= maybe (Left NoVoteOpen) Right . producerPoll
    offeredBy o producer = offerFrom o producer s
    free n = do
        r <- maybe (Left NoSuchRequest) Right (requestNamed n s)
        when (isJust (requestTaken r)) (Left RequestTaken)
        pure r
    bought c = maybe (Left NoSuchBuy) Right (buyOf c s)
    own c = do
        b <- bought c
        demand SignerNotBuyer (buyBuyer b == signer)
        pure b
    wellFormed g =
        not (T.null (goodCode g))
            && goodPer g > 0
            && goodPrice g >= 0
            && goodTax g >= 0
            && maybe True (> 0) (goodBox g)

dropWish :: Text -> Request -> Request
dropWish k r = r{requestWishes = filter ((/= k) . fst) (requestWishes r)}

offerFrom :: Name -> Name -> Supply -> Either Refusal ()
offerFrom o producer s = case offerNamed o s of
    Nothing -> Left NoSuchOffer
    Just found -> demand OfferOfAnother (offerProducer found == producer)

-- --------------------------------------------------------
-- Purchases, as the money rules open and end them
-- --------------------------------------------------------

{- | Whether a purchase can be opened from this producer, by this offer, in
answer to this request (Lean @canOpen@).
-}
canOpen :: Name -> Maybe Name -> Maybe Name -> Supply -> Either Refusal ()
canOpen producer offer request s = do
    demand NoSuchProducer (isJust (producerNamed producer s))
    demand ProducerNotListed (isListed producer s)
    mapM_ (\o -> offerFrom o producer s) offer
    mapM_ answers request
  where
    answers n = do
        r <- maybe (Left NoSuchRequest) Right (requestNamed n s)
        demand RequestOfAnother (requestProducer r == producer)
        when (isJust (requestTaken r)) (Left RequestTaken)

-- | An order goes with the money pledged for it, given back by the buyer.
unordered :: Text -> PurchaseId -> Supply -> Supply
unordered who c = onBuy c (\q -> q{buyOrders = filter ((/= who) . fst) (buyOrders q)})

-- | Record what a purchase just opened is of (Lean @opened@).
opened ::
    Text -> PurchaseId -> Name -> Maybe Name -> Maybe Name -> Bool -> Maybe Integer -> Maybe Text -> Supply -> Supply
opened buyer c producer offer request bound closes arrives s =
    taken
        { buys = buys s <> [Buy c buyer producer offer request [] True bound closes arrives]
        , openings = c : openings s
        }
  where
    taken = fromMaybe s $ do
        r <- request
        pure (onRequest r (\q -> q{requestTaken = Just c}) s)

{- | Follow the purchases still open. One that was paid takes its request with
it; one that ended otherwise leaves it to be picked up again (Lean @settle@).
-}
settle :: (PurchaseId -> Bool) -> Maybe PurchaseId -> Supply -> Supply
settle stillOpen paid s =
    s
        { buys = filter (stillOpen . buyPurchase) (buys s)
        , requests = map free (filter unanswered (requests s))
        }
  where
    unanswered r = isNothing (requestTaken r) || requestTaken r /= paid
    free r
        | maybe False (not . stillOpen) (requestTaken r) = r{requestTaken = Nothing}
        | otherwise = r

{- | Somebody left or was removed: their ballots, wishes and contacts go, and so
do their requests nobody has picked up. Their orders stay with their pledges
(Lean @without@).
-}
without :: Text -> Supply -> Supply
without k s =
    s
        { producers = [p{producerPoll = unvoted <$> producerPoll p} | p <- producers s]
        , requests =
            [ dropWish k r
            | r <- requests s
            , isJust (requestTaken r) || requestAsker r /= k
            ]
        , memberContacts = filter ((/= k) . fst) (memberContacts s)
        }
  where
    unvoted poll =
        poll
            { pollYes = filter (/= k) (pollYes poll)
            , pollNo = filter (/= k) (pollNo poll)
            }

-- | Judge every open vote again: who counts may have changed (Lean @sweep@).
sweep :: GroupView -> Supply -> Supply
sweep view s = s{producers = map (judge view) (producers s)}
