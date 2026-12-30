{- |
Module      : Reactivegas.Listing
Description : Producers, offers, requests and orders as a person reads them
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

What the command line prints of what a group decides about whom it buys
from, and what to do after a command that is refused. Who reads is named in
the lists and spoken to in the sentences.
-}
module Reactivegas.Listing (
    Reading (..),
    readBy,
    producerList,
    producerCalled,
    changeState,
    offerList,
    offerShown,
    daysOver,
    offeredShown,
    offeredWrong,
    requestList,
    ordersShown,
    unevenShown,
    purchaseSource,
    said,
    saidOfOpen,
    contactList,
    news,
    voteState,
    lineWords,
    next,
    nextToOpen,
    quoted,
) where

import Data.Char (isAlphaNum)
import Data.List (find, nub, partition)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import KelGroups.Group (viewOf)
import KelGroups.Group qualified as Group
import KelGroups.GroupView (GroupView)
import KelGroups.Vote.Types (Threshold)
import Reactivegas.Amount (showAmount, showQuantity, showSum)
import Reactivegas.Asked (Asked (..), Uneven (..), asked)
import Reactivegas.Buying (knowsByOpinion, sharesBySpending)
import Reactivegas.Money (Money (purchases), Pledge (..), Purchase (..), PurchaseId, Sharing (sharingRound), onlyThisRound)
import Reactivegas.Movements qualified as Movements
import Reactivegas.Producers (Change (..), Entry (..), Known (..), Notebook, Opinion (..), Record (..), enough, everyone)
import Reactivegas.Producers qualified as Producers
import Reactivegas.Reading qualified as Seen
import Reactivegas.Supply
import Reactivegas.SupplyJson (Offered (..))

-- | Who reads, how they call the members, and what there is to read.
data Reading = Reading
    { self :: Text
    , called :: Text -> Text
    , view :: GroupView
    , supply :: Supply
    , buying :: Money
    -- ^ The purchases that are open, with what is pledged to them
    , fixed :: [(PurchaseId, Text)]
    -- ^ Whose accepted pledge the buyer set themselves for their order
    , most :: Bool
    -- ^ Whether a pledge is the most a member pays
    , notes :: Notebook
    -- ^ What is written of the producers
    , byOpinion :: Maybe Threshold
    {- ^ The group's rule for the admins' votes, where members say what they
    think of a producer and none is voted onto a list
    -}
    }

-- | What this member, who calls the others so, reads of a group.
readBy :: Text -> (Text -> Text) -> Seen.Seen -> Reading
readBy self called seen =
    Reading
        { self
        , called
        , view = viewOf (Seen.latest seen)
        , supply = Seen.supply seen
        , buying = onlyThisRound (sharesBySpending version) (sharingRound (Seen.sharingNow seen)) (Seen.money seen)
        , fixed = Movements.fixed (Movements.history seen)
        , most = version >= 3
        , notes = Seen.notebook seen
        , byOpinion = if knowsByOpinion version then Just (Group.thresholdOf rule) else Nothing
        }
  where
    Group.Config{Group.threshold = rule, Group.rulesVersion = version} = Group.config (Seen.latest seen)

-- | What somebody has pledged to a purchase, once its buyer accepted it.
pledgedTo :: Reading -> PurchaseId -> Text -> Integer
pledgedTo r c k =
    sum [pledgeAmount q | p <- purchases (buying r), purchaseId p == c, q <- accepted p, pledgeMember q == k]

askedIn :: Reading -> PurchaseId -> Maybe Asked
askedIn r c = asked (fixed r) (supply r) =<< find ((== c) . purchaseId) (purchases (buying r))

{- | The accepted pledges that are not what the order comes to, and how the
buyer puts them right. Where a pledge is the most a member pays there is nothing to put
right: only its member changes it, and closing says what each part came to.
-}
unevenShown :: Reading -> PurchaseId -> [Text]
unevenShown r c = if most r then [] else concatMap shown (maybe [] uneven (askedIn r c))
  where
    buyer = maybe "" buyBuyer (buyOf c (supply r))
    shown Uneven{unevenMember = k, unevenCost, unevenPledged}
        | unevenCost == 0 =
            (whose k "orders" "order" <> " nothing, and " <> whose' k <> " " <> money unevenPledged <> " pledged.")
                : [ "Give it back with: " <> change k 0 <> ", or leave it so with: " <> change k unevenPledged
                  | buyer == self r
                  ]
        | otherwise =
            ( (if k == self r then "Your order" else called r k <> ": the order")
                <> " comes to "
                <> money unevenCost
                <> ", and "
                <> money unevenPledged
                <> " are pledged."
                <> if unevenCost > unevenPledged && unevenPledged > 0
                    then " Until this is put right the producer is not asked for it, and paying spends the pledge all the same."
                    else ""
            )
                : [ "Put it right with: "
                        <> change k unevenCost
                        <> if unevenPledged > 0 && unevenPledged < unevenCost
                            then ", once the account holds it, or the order is made smaller. Or leave the order out with: " <> change k 0
                            else ", or leave it so with: " <> change k unevenPledged
                  | buyer == self r
                  ]
    whose k his mine = if k == self r then "You " <> mine else called r k <> " " <> his
    whose' k = if k == self r then "have" else "has"
    change k v = "reactivegas purchase change " <> quoted c <> " " <> T.pack (showAmount v) <> (if k == self r then "" else " --member " <> quoted (called r k))

-- | Somebody inside a sentence.
them :: Reading -> Text -> Text
them r k = if k == self r then "you" else called r k

voters :: Reading -> [Text] -> Text
voters _ [] = "nobody"
voters r ks = T.intercalate ", " (map (them r) ks)

counted' :: Int -> Text -> Text -> Text
counted' n one many = T.pack (show n) <> " " <> (if n == 1 then one else many)

indented :: [Text] -> [Text]
indented = map ("  " <>) . concatMap T.lines

money :: Integer -> Text
money = T.pack . showSum

quantity :: Measure -> Integer -> Text
quantity m = T.pack . showQuantity m

-- | What members have said of one thing, each after their name.
said :: Reading -> About -> [Text]
said r about = case [s | s <- statements (supply r), statementAbout s == about] of
    [] -> []
    some ->
        "Said:"
            : indented [called r (statementAuthor s) <> ": " <> statementText s | s <- some]

-- | What was said of an open purchase: the last opened with its name.
saidOfOpen :: Reading -> PurchaseId -> [Text]
saidOfOpen r c = said r (AboutPurchase c (timesOpened c (supply r)))

contactList :: Reading -> [Text]
contactList r = case memberContacts (supply r) of
    [] -> ["Nobody has said how they can be reached. Say how with: reactivegas contact set KIND VALUE"]
    some -> concat [called r k : indented [contactKind c <> ": " <> contactValue c | c <- cs] | (k, cs) <- some]

-- --------------------------------------------------------
-- Producers
-- --------------------------------------------------------

producerList :: Reading -> [Text]
producerList r
    | Just threshold <- byOpinion r = case everyone (supply r) (notes r) of
        [] -> ["The group knows no producer yet. Write one down with: reactivegas producer propose NAME TEXT"]
        some -> concatMap (written threshold) some
    | null (producers (supply r)) =
        ["The group knows no producer yet. Propose one with: reactivegas producer propose NAME TEXT"]
    | otherwise = concatMap shown (producers (supply r))
  where
    written threshold k@Known{knownId, knownRecord, knownEdition, knownChange, knownOpinions} =
        (recordName knownRecord <> ", number " <> knownId)
            : indented
                ( ofRecord knownRecord
                    <> [opinion knownEdition o | o <- knownOpinions]
                    <> maybe [] (changeState threshold r k) knownChange
                    <> said r (AboutProducer knownId)
                )
    opinion edition Opinion{opinionAuthor, opinionWouldBuy, opinionWhy, opinionEdition} =
        them r opinionAuthor
            <> (if opinionWouldBuy then ": would buy" else ": would rather not")
            <> (if T.null opinionWhy then "" else ": " <> opinionWhy)
            <> (if opinionEdition < edition then " (said before what is written here changed)" else "")
    shown p =
        (producerName p <> ": " <> (if producerListed p then "on the list" else "not on the list"))
            : indented
                ( [producerAbout p]
                    <> maybe [] (pure . voteState r p) (producerPoll p)
                    <> said r (AboutProducer (producerName p))
                )

-- | What is written of a producer, without its name.
ofRecord :: Record -> [Text]
ofRecord Record{recordAbout, recordEntries} =
    [recordAbout | not (T.null recordAbout)] <> [entryTitle e <> ": " <> entryText e | e <- recordEntries]

-- | What a producer is called, from the identifier it is known by.
producerCalled :: Reading -> Name -> Text
producerCalled r i = maybe i (recordName . knownRecord) (Producers.find i (supply r) (notes r))

-- | A change proposed to what is written of a producer, and the admins' vote on it.
changeState :: Threshold -> Reading -> Known -> Change -> [Text]
changeState threshold r k c@Change{changeProposer, changeRecord, changeYes, changeNo} =
    ("Change proposed by " <> them r changeProposer <> ", which the admins vote on:")
        : indented
            ( ["name: " <> recordName changeRecord | recordName changeRecord /= recordName (knownRecord k)]
                <> ofRecord changeRecord
            )
            <> [ "Yes: "
                    <> voters r changeYes
                    <> ", no: "
                    <> voters r changeNo
                    <> ". "
                    <> counted' (enough threshold (view r) c - length (filter (`elem` changeYes) (Producers.counted (view r) c))) "more yes is" "more yes are"
                    <> " needed."
               ]

-- | An open vote about a producer, in a sentence.
voteState :: Reading -> Producer -> Poll -> Text
voteState r p poll =
    "Vote to "
        <> (if producerListed p then "take it off the list" else "put it on the list")
        <> ", proposed by "
        <> them r (pollProposer poll)
        <> ": yes: "
        <> voters r (pollYes poll)
        <> ", no: "
        <> voters r (pollNo poll)
        <> ". "
        <> counted' (needed (view r) poll - length (pollYes poll)) "more yes is" "more yes are"
        <> " needed."

-- --------------------------------------------------------
-- Offers
-- --------------------------------------------------------

offerList :: Reading -> [Text]
offerList r
    | null (offers (supply r)) =
        ["The group has no offer yet. Add one with: reactivegas offer add NAME --from PRODUCER FILE"]
    | otherwise =
        [ header r o <> ": " <> counted' (length (offerGoods o)) "good" "goods" <> days (validFrom o) (validUntil o)
        | o <- offers (supply r)
        ]

header :: Reading -> Offer -> Text
header r o = offerName o <> ", of " <> producerCalled r (offerProducer o) <> ", by " <> them r (offerAuthor o)

days :: Maybe Text -> Maybe Text -> Text
days from until' =
    maybe "" (", from " <>) from <> maybe "" (", until " <>) until'

offerShown :: Reading -> Text -> Offer -> [Text]
offerShown r today o =
    (header r o <> days (validFrom o) (validUntil o))
        : indented
            ( daysOver today (validUntil o)
                <> contents (offerNote o) (offerTerms o) (offerGoods o)
                <> said r (AboutOffer (offerName o))
            )

-- | What is said of an offer whose last day is before today.
daysOver :: Text -> Maybe Text -> [Text]
daysOver today until' =
    [ "Its days are over: ask the producer if these prices still hold."
    | Just lastDay <- [until']
    , lastDay < today
    ]

-- | An offer read from a file, as it was understood.
offeredShown :: Text -> Offered -> [Text]
offeredShown today o =
    ("An offer" <> days (offeredFrom o) (offeredUntil o))
        : indented
            ( daysOver today (offeredUntil o)
                <> contents (offeredNote o) (offeredTerms o) (offeredGoods o)
            )

-- | What the group would not take of it, if anything.
offeredWrong :: Offered -> [Text]
offeredWrong o =
    ["An offer needs at least one thing to buy." | null (offeredGoods o)]
        <> ["A good has no code." | any (T.null . goodCode) (offeredGoods o)]
        <> [ "The code " <> c <> " is there twice."
           | c <- nub codes
           , length (filter (== c) codes) > 1
           ]
        <> [ "The price of " <> goodCode g <> " is for a quantity of nothing."
           | g <- offeredGoods o
           , goodPer g <= 0
           ]
        <> [ "A box of " <> goodCode g <> " holds nothing."
           | g <- offeredGoods o
           , maybe False (<= 0) (goodBox g)
           ]
  where
    codes = map goodCode (offeredGoods o)

contents :: Text -> Terms -> [Good] -> [Text]
contents note Terms{minBoxes, minAmount, transport, freeFrom} goods =
    [note | not (T.null note)]
        <> ["The producer takes orders of at least " <> counted' (fromIntegral n) "box." "boxes." | Just n <- [minBoxes]]
        <> ["The producer takes orders of at least " <> money v <> " without tax." | Just v <- [minAmount]]
        <> [ "Transport: " <> money v <> " without tax" <> maybe "." (\f -> ", free from " <> money f <> ".") freeFrom
           | Just v <- [transport]
           ]
        <> map good goods
  where
    good g =
        goodCode g
            <> "  "
            <> goodTitle g
            <> "  "
            <> maybe (net g) (withTax g) (hadTax g)
            <> maybe "" (\b -> ", boxes of " <> quantity (goodMeasure g) b) (goodBox g)
    net g =
        money (goodPrice g)
            <> " "
            <> per (goodMeasure g) (goodPer g)
            <> (if goodTax g == 0 then "" else " plus " <> percent (goodTax g) <> " tax")
    withTax g gross =
        money gross
            <> " "
            <> per (goodMeasure g) (one (goodMeasure g))
            <> " with "
            <> percent (goodTax g)
            <> " tax"
    -- A price that had its tax in it, and is no whole number of cents without,
    -- is kept for an amount: it is said for one and with the tax, as written
    hadTax g
        | goodTax g > 0
        , goodPer g > 0
        , (goodPrice g * n) `mod` goodPer g /= 0
        , rest == 0 =
            Just gross
        | otherwise = Nothing
      where
        n = one (goodMeasure g)
        (gross, rest) = (goodPrice g * n * (10_000 + goodTax g)) `divMod` (goodPer g * 10_000)
    one = \case
        Piece -> 1
        _ -> 1000
    per m n = case (m, n) of
        (Piece, 1) -> "each"
        (Gram, 1000) -> "per kg"
        (Millilitre, 1000) -> "per l"
        _ -> "per " <> quantity m n
    percent hundredths =
        let (w, f) = hundredths `divMod` 100
            digits = T.dropWhileEnd (== '0') (T.drop 1 (T.pack (show (100 + f))))
         in T.pack (show w) <> (if T.null digits then "" else "." <> digits) <> "%"

-- --------------------------------------------------------
-- Requests
-- --------------------------------------------------------

requestList :: Reading -> [Text]
requestList r
    | null (requests (supply r)) =
        ["Nothing is asked for. Ask with: reactivegas request make NAME --from PRODUCER TEXT"]
    | otherwise = concatMap shown (requests (supply r))
  where
    shown q =
        ( requestName q
            <> ", from "
            <> producerCalled r (requestProducer q)
            <> maybe "" (", by the offer " <>) (requestOffer q)
            <> maybe ": open" (": answered by the purchase " <>) (requestTaken q)
        )
            : indented
                ( ("Asked by " <> them r (requestAsker q) <> ": " <> requestText q)
                    : [ wish (offerOf q) k w
                      | (k, w) <- requestWishes q
                      ]
                        <> said r (AboutRequest (requestName q))
                )
    offerOf q = requestOffer q >>= (`offerNamed` supply r)
    wish offer k w =
        called r k
            <> detail
                [ t
                | t <- [wishText w, lineWords offer (wishLines w)]
                , not (T.null t)
                ]
    detail [] = ""
    detail parts = ": " <> T.intercalate "; " parts

-- | How much of each good, in the words of the offer's measures.
lineWords :: Maybe Offer -> [Line] -> Text
lineWords offer ls = T.intercalate ", " (map one ls)
  where
    one (Line code n) = code <> " " <> quantity (measure code) n
    measure code =
        maybe Piece goodMeasure (offer >>= find ((== code) . goodCode) . offerGoods)

-- --------------------------------------------------------
-- Purchases
-- --------------------------------------------------------

{- | Until when one can order from an open purchase and when the goods arrive, at
this time. Purchases opened by earlier programs may say neither.
-}
purchaseDays :: Integer -> (Integer -> Text) -> Buy -> [Text]
purchaseDays now day b =
    [ (if closes > now then "last day to order: " else "orders ended on ") <> day (closes - 1)
    | Just closes <- [buyCloses b]
    ]
        <> ["the goods arrive on " <> arrives | Just arrives <- [buyArrives b]]
        <> ["not known yet when the goods arrive" | Just _ <- [buyCloses b], Nothing <- [buyArrives b]]

-- | What an open purchase is of, under its line in the group.
purchaseSource :: Integer -> (Integer -> Text) -> Reading -> PurchaseId -> [Text]
purchaseSource now day r c = case buyOf c (supply r) of
    Nothing -> []
    Just b ->
        ( "from "
            <> producerCalled r (buyProducer b)
            <> maybe "" (", by the offer " <>) (buyOffer b)
            <> maybe "" (", for the request " <>) (buyRequest b)
        )
            : purchaseDays now day b
                <> [ buyProducer b <> " is not on the group's list any more."
                   | not (isListed (buyProducer b) (supply r))
                   ]
                <> [ counted' (length (buyOrders b)) "member has" "members have"
                        <> " ordered"
                        <> (if buyTaking b then "." else ", and no more changes are taken.")
                   | Just _ <- [buyOffer b]
                   ]

ordersShown :: Integer -> (Integer -> Text) -> Reading -> PurchaseId -> [Text]
ordersShown now day r c = case buyOf c (supply r) of
    Nothing -> ["There is no open purchase " <> c <> "."]
    Just b -> case buyOffer b >>= (`offerNamed` supply r) of
        Nothing -> [c <> " is not by an offer: members pledge a sum of money to it."]
        Just offer ->
            [ "Orders for " <> c <> ", from " <> producerCalled r (buyProducer b) <> ", by the offer " <> offerName offer <> "."
            , if buyTaking b
                then "The buyer takes changes."
                else "The buyer takes no more changes."
            ]
                <> map sentence (purchaseDays now day b)
                <> case buyOrders b of
                    [] -> ["Nobody has ordered yet."]
                    orders ->
                        concat
                            [ [ called r k <> "  " <> money (orderCost offer ls) <> instead b (orderCost offer ls) (pledgedTo r c k)
                              , "  " <> lineWords (Just offer) ls
                              ]
                            | (k, ls) <- orders
                            ]
                            <> asking offer orders
                <> unevenShown r c
                <> saidOfOpen r c
  where
    sentence t = T.toUpper (T.take 1 t) <> T.drop 1 t <> "."
    instead b cost pledged
        | pledged == cost = ""
        | buyBound b = "  (waits to be accepted)"
        | otherwise = "  (accepted pledge " <> money pledged <> ")"
    asking offer orders =
        let (paidFor, left) = partition ((`elem` maybe [] covered (askedIn r c)) . fst) orders
         in ( if null paidFor
                then ["Nothing to ask the producer for yet."]
                else
                    [ "To ask the producer for: " <> lineWords (Just offer) (together (concatMap snd paidFor))
                    , "Total: " <> money (sum (map (orderCost offer . snd) paidFor))
                    ]
            )
                <> ["Left out, because no accepted pledge covers it: " <> T.intercalate ", " (map (called r . fst) left) | not (null left)]
    together ls =
        [ Line code (sum [n | Line c' n <- ls, c' == code])
        | code <- nub (map lineCode ls)
        ]

-- --------------------------------------------------------
-- What the group's page says
-- --------------------------------------------------------

-- | Sections of the group as a page of text, each with its title and lines.
news :: Reading -> [(Text, [Text])]
news r =
    [
        ( "Producers"
        , [open p poll | p <- producers s, Just poll <- [producerPoll p]]
            <> [ recordName (knownRecord k) <> ": " <> T.intercalate " " (map T.strip (changeState threshold r k c))
               | Just threshold <- [byOpinion r]
               , k@Known{knownChange = Just c} <- everyone s (notes r)
               ]
        )
    , ("Requests", [request q | q <- requests s, isNothing (requestTaken q)])
    , ("Offers", [offerName o <> ", of " <> producerCalled r (offerProducer o) | o <- offers s])
    ,
        ( "Said to the group"
        , [ called r (statementAuthor x) <> ": " <> T.unwords (T.lines (statementText x))
          | x <- statements s
          , statementAbout x == AboutGroup
          ]
        )
    ]
  where
    s = supply r
    open p poll =
        producerName p
            <> ": "
            <> voteState r p poll
            <> if self r `elem` pollYes poll <> pollNo poll
                then ""
                else " Vote with: reactivegas producer vote " <> quoted (producerName p) <> " yes|no"
    request q =
        requestName q
            <> ", from "
            <> producerCalled r (requestProducer q)
            <> ", asked by "
            <> them r (requestAsker q)
            <> ": "
            <> counted' (length (requestWishes q)) "member takes" "members take"
            <> " part."

{- | A word of a command as a shell reads it, so that a suggested command can
be pasted as it is.
-}
quoted :: Text -> Text
quoted word
    | not (T.null word) && T.all plain word = word
    | otherwise = "'" <> T.replace "'" "'\\''" word <> "'"
  where
    plain c = isAlphaNum c || c `elem` ("-_.,:/@%+=" :: String)

-- --------------------------------------------------------
-- What to do after a refusal
-- --------------------------------------------------------

-- | The command that helps, after one about producers, offers, requests or orders is refused.
next :: Supply -> Event -> Refusal -> Maybe Text
next s event refusal = case refusal of
    SignerNotMember -> Just "reactivegas group list"
    NameMissing -> Nothing
    NameUsed -> Just (listOf event)
    NoSuchProducer -> Just "reactivegas producer list, or reactivegas producer propose NAME TEXT"
    ProducerNotListed -> Just "reactivegas producer list"
    VoteAlreadyOpen -> onProducer (\n -> "reactivegas producer vote " <> quoted n <> " yes|no")
    NoVoteOpen -> onProducer (\n -> "reactivegas producer change " <> quoted n)
    NotYourProposal -> onProducer (\n -> "reactivegas producer vote " <> quoted n <> " no")
    NothingSaid -> Nothing
    NothingToTalkAbout -> Just (listOf event)
    NoGoods -> Just "reactivegas offer check FILE"
    BadGood -> Just "reactivegas offer check FILE"
    CodeTwice -> case event of
        AddOffer{} -> Just "reactivegas offer check FILE"
        _ -> Nothing
    NoSuchOffer -> Just "reactivegas offer list"
    OfferOfAnother -> Just "reactivegas offer list"
    NoSuchRequest -> Just "reactivegas request list"
    RequestTaken -> case taken of
        Just c
            | isJust (buyOf c s >>= buyOffer) -> Just ("reactivegas purchase orders " <> quoted c <> ", or reactivegas purchase order " <> quoted c <> " CODE=QUANTITY")
            | otherwise -> Just ("reactivegas purchase pledge " <> quoted c <> " AMOUNT")
        Nothing -> Just "reactivegas request list"
    RequestOfAnother -> Just "reactivegas request list"
    NotYourRequest -> onRequest (\n -> "reactivegas request leave " <> quoted n)
    AskerCannotLeave -> onRequest (\n -> "reactivegas request take-back " <> quoted n)
    NotJoined -> onRequest (\n -> "reactivegas request join " <> quoted n <> " TEXT")
    NotInOffer -> (\o -> "reactivegas offer show " <> quoted o) <$> offerUsed
    NoQuantity -> Nothing
    NoOffer -> case event of
        PlaceOrder c _ -> Just ("reactivegas purchase pledge " <> quoted c <> " AMOUNT")
        _ -> Nothing
    NoOrder -> onPurchase (\c -> "reactivegas purchase orders " <> quoted c)
    NoSuchBuy -> Just "reactivegas group show"
    OrdersStopped -> onPurchase (\c -> "reactivegas purchase orders " <> quoted c)
    OrdersOpen -> Nothing
    SignerNotBuyer -> onPurchase (\c -> "reactivegas purchase orders " <> quoted c)
    SameArrival -> Nothing
    NamerNotAdmin -> Nothing
    ContactEmpty -> Just "reactivegas contact set KIND VALUE"
    NoListAnyMore -> Just "reactivegas producer think NAME yes|no WHY"
    _ -> Nothing
  where
    listOf = \case
        AddOffer{} -> "reactivegas offer list"
        AskFor{} -> "reactivegas request list"
        Say (AboutOffer _) _ -> "reactivegas offer list"
        Say (AboutRequest _) _ -> "reactivegas request list"
        Say (AboutPurchase _ _) _ -> "reactivegas group show"
        _ -> "reactivegas producer list"
    onProducer f =
        f <$> case event of
            ProposeChange n -> Just n
            VoteProducer n _ -> Just n
            WithdrawProposal n -> Just n
            _ -> Nothing
    requested = case event of
        JoinRequest n _ -> Just n
        LeaveRequest n -> Just n
        TakeBackRequest n -> Just n
        _ -> Nothing
    onRequest f = f <$> requested
    taken = requested >>= (`requestNamed` s) >>= requestTaken
    onPurchase f =
        f <$> case event of
            PlaceOrder c _ -> Just c
            StopOrders c -> Just c
            TakeOrders c -> Just c
            ArriveOn c _ -> Just c
            _ -> Nothing
    offerUsed = case event of
        PlaceOrder c _ -> buyOf c s >>= buyOffer
        JoinRequest n _ -> requestNamed n s >>= requestOffer
        AskFor _ _ o _ _ -> o
        _ -> Nothing

-- | The command that helps, after a purchase cannot be opened as asked.
nextToOpen :: Supply -> Name -> Refusal -> Maybe Text
nextToOpen s producer = \case
    NoSuchProducer -> Just "reactivegas producer list, or reactivegas producer propose NAME TEXT"
    ProducerNotListed
        | Just Producer{producerPoll = Just _} <- producerNamed producer s ->
            Just ("reactivegas producer vote " <> quoted producer <> " yes|no")
        | otherwise -> Just ("reactivegas producer change " <> quoted producer)
    NoSuchOffer -> Just "reactivegas offer list"
    OfferOfAnother -> Just "reactivegas offer list"
    NoSuchRequest -> Just "reactivegas request list"
    RequestOfAnother -> Just "reactivegas request list"
    RequestTaken -> Just "reactivegas request list"
    _ -> Nothing
