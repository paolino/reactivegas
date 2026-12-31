{-# LANGUAGE NamedFieldPuns #-}

{- |
Module      : Reactivegas.SupplyJson
Description : Wire form of producers, offers, requests and orders
Copyright   : (c) 2026 Paolo Veronelli
License     : BSD-3-Clause

The events of the whole application: those of "Reactivegas.Json", where the
opening of a purchase also says from whom, and those of "Reactivegas.Supply".
A field that can be left out is absent, never null.

What people write has a largest length, so that one action always fits in what
a server takes and a page can show it.
-}
module Reactivegas.SupplyJson (
    encodeBuyingEvent,
    decodeBuyingEvent,
    encodeSupply,
    encodeKnown,
    encodeNotebook,
    encodeBuy,
    encodeOffered,
    goodsOf,
    linesOf,
    parseOffered,
    readOffered,
    Offered (..),
    supplyRefusalName,
    largestName,
    largestText,
    largestContact,
    mostContacts,
    mostGoods,
    mostEntries,
    largestGoods,
) where

import Control.Monad (unless, when)
import Data.Aeson (Object, ToJSON (toJSON), Value (Object, String), eitherDecodeStrict, encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.ByteString.Lazy qualified as LB
import Data.Char (digitToInt, isControl, isDigit)
import Data.Functor (($>))
import Data.Int (Int64)
import Data.List (nub)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Reactivegas.Buying (Event (..))
import Reactivegas.Json
import Reactivegas.Producers (Entry (..), Known (..), Notebook (..), Opinion (..), Record (..))
import Reactivegas.Producers qualified as Producers
import Reactivegas.Supply hiding (Event (..))
import Reactivegas.Supply qualified as Supply

-- --------------------------------------------------------
-- Events
-- --------------------------------------------------------

encodeBuyingEvent :: Event -> Value
encodeBuyingEvent = \case
    OfMoney e -> encodeEvent e
    OpenFrom c producer offer request closes arrives ->
        tagged "openPurchase" $
            ["purchase" .= c, "producer" .= producer]
                <> given "offer" offer
                <> given "request" request
                <> given "orders" ("pledge" <$ offer)
                <> ["own" .= ("accepted" :: Text)]
                <> number "closes" closes
                <> given "arrives" arrives
    CloseOn c closes -> tagged "closeOn" ["purchase" .= c, "closes" .= closes]
    Settle c spent ->
        tagged "settle" ["purchase" .= c, "spent" .= [object ["member" .= u, "amount" .= v] | (u, v) <- spent]]
    AskSharing q -> tagged "askSharing" ["question" .= q]
    PaySharing q -> tagged "paySharing" ["question" .= q]
    OfProducer e -> case e of
        Producers.Introduce number' record -> tagged "introduce" ["number" .= number', "record" .= encodeRecord record]
        Producers.Think i opinion ->
            tagged "think" $
                ("producer" .= i) : maybe [] (\(yes, why) -> ["wouldBuy" .= yes, "why" .= why]) opinion
        Producers.ProposeRecord i record -> tagged "proposeRecord" ["producer" .= i, "record" .= encodeRecord record]
        Producers.VoteRecord i b -> tagged "voteRecord" ["producer" .= i, "ballot" .= ballotName b]
        Producers.WithdrawRecord i -> tagged "withdrawRecord" ["producer" .= i]
        Producers.TakeOff i -> tagged "takeOff" ["producer" .= i]
    OpenBefore c producer offer request pledging ->
        tagged "openPurchase" $
            ["purchase" .= c, "producer" .= producer]
                <> given "offer" offer
                <> given "request" request
                <> ["orders" .= ("pledge" :: Text) | pledging]
    OfSupply e -> case e of
        Supply.ProposeProducer n about ->
            tagged "proposeProducer" ["producer" .= n, "about" .= about]
        Supply.ProposeChange n -> tagged "proposeChange" ["producer" .= n]
        Supply.VoteProducer n b ->
            tagged "voteProducer" ["producer" .= n, "ballot" .= ballotName b]
        Supply.WithdrawProposal n -> tagged "withdrawProposal" ["producer" .= n]
        Supply.Say about words' ->
            tagged "say" ["about" .= encodeAbout about, "text" .= words']
        Supply.AddOffer n producer from until' note terms goods ->
            tagged "addOffer" $
                offerFields (Offer n producer "" from until' note terms goods)
        Supply.AskFor n producer offer words' wish ->
            tagged "request" $
                [ "request" .= n
                , "producer" .= producer
                , "text" .= words'
                , "wish" .= encodeWish wish
                ]
                    <> given "offer" offer
        Supply.JoinRequest n wish ->
            tagged "joinRequest" ["request" .= n, "wish" .= encodeWish wish]
        Supply.LeaveRequest n -> tagged "leaveRequest" ["request" .= n]
        Supply.TakeBackRequest n -> tagged "takeBackRequest" ["request" .= n]
        Supply.PlaceOrder c ls ->
            tagged "order" ["purchase" .= c, "lines" .= map encodeLine ls]
        Supply.StopOrders c -> tagged "stopOrders" ["purchase" .= c]
        Supply.TakeOrders c -> tagged "takeOrders" ["purchase" .= c]
        Supply.ArriveOn c arrives -> tagged "arriveOn" (("purchase" .= c) : given "arrives" arrives)
        Supply.CallMe n -> tagged "callMe" ["name" .= n]
        Supply.CallGroup n -> tagged "callGroup" ["name" .= n]
        Supply.ReachMe contacts -> tagged "reachMe" ["contacts" .= map encodeContact contacts]

given :: Text -> Maybe Text -> [Pair]
given k = maybe [] (\v -> [Key.fromText k .= v])

number :: Text -> Maybe Integer -> [Pair]
number k = maybe [] (\v -> [Key.fromText k .= v])

decodeBuyingEvent :: Value -> Either String Event
decodeBuyingEvent v = case v of
    Object o | Just (String t) <- KeyMap.lookup "t" o, Just p <- lookup t ours -> parseEither p o
    _ -> OfMoney <$> decodeEvent v

ours :: [(Text, Object -> Parser Event)]
ours =
    [
        ( "openPurchase"
        , \o -> do
            exactlyWith o ["purchase", "producer"] ["offer", "request", "orders", "own", "closes", "arrives"]
            c <- name o "purchase"
            producer <- o .: "producer"
            offer <- o .:? "offer"
            request <- o .:? "request"
            orders <- o .:? "orders"
            own <- o .:? "own"
            closes <- o .:? "closes" >>= traverse instant
            arrives <- day o "arrives"
            pledging <- case (offer, orders :: Maybe Text) of
                (Just _, Just "pledge") -> pure True
                (_, Nothing) -> pure False
                _ -> fail "orders pledge only in a purchase by an offer"
            case own :: Maybe Text of
                Nothing
                    | isJust closes || isJust arrives -> fail "a purchase of an earlier program has no days"
                    | otherwise -> pure (OpenBefore c producer offer request pledging)
                Just "accepted"
                    | isNothing closes && isJust arrives -> fail "arrives: without a last day to order"
                    | pledging == isJust offer -> pure (OpenFrom c producer offer request closes arrives)
                _ -> fail "whoever opens a purchase accepts their own pledge with it, and orders pledge"
        )
    , supply "proposeProducer" ["producer", "about"] [] $ \o ->
        Supply.ProposeProducer <$> name o "producer" <*> text o "about"
    , supply "proposeChange" ["producer"] [] $ \o ->
        Supply.ProposeChange <$> o .: "producer"
    , supply "voteProducer" ["producer", "ballot"] [] $ \o ->
        Supply.VoteProducer <$> o .: "producer" <*> (o .: "ballot" >>= parseBallot)
    , supply "withdrawProposal" ["producer"] [] $ \o ->
        Supply.WithdrawProposal <$> o .: "producer"
    , producer "introduce" ["number", "record"] [] $ \o ->
        Producers.Introduce <$> (o .: "number" >>= natural) <*> (o .: "record" >>= parseRecord)
    , producer "think" ["producer"] ["wouldBuy", "why"] $ \o -> do
        i <- o .: "producer"
        yes <- o .:? "wouldBuy"
        why <- if KeyMap.member "why" o then Just <$> text o "why" else pure Nothing
        Producers.Think i <$> case (yes, why) of
            (Just y, Just w) -> pure (Just (y, w))
            (Nothing, Nothing) -> pure Nothing
            _ -> fail "wouldBuy and why go together"
    , producer "proposeRecord" ["producer", "record"] [] $ \o ->
        Producers.ProposeRecord <$> o .: "producer" <*> (o .: "record" >>= parseRecord)
    , producer "voteRecord" ["producer", "ballot"] [] $ \o ->
        Producers.VoteRecord <$> o .: "producer" <*> (o .: "ballot" >>= parseBallot)
    , producer "withdrawRecord" ["producer"] [] $ \o ->
        Producers.WithdrawRecord <$> o .: "producer"
    , producer "takeOff" ["producer"] [] $ \o ->
        Producers.TakeOff <$> o .: "producer"
    , supply "say" ["about", "text"] [] $ \o ->
        Supply.Say <$> (o .: "about" >>= parseAbout) <*> text o "text"
    ,
        ( "addOffer"
        , \o -> do
            exactlyWith o ["offer", "producer", "note", "terms", "goods"] ["from", "until"]
            (from, until') <- days o
            OfSupply
                <$> ( Supply.AddOffer
                        <$> name o "offer"
                        <*> o .: "producer"
                        <*> pure from
                        <*> pure until'
                        <*> text o "note"
                        <*> (o .: "terms" >>= parseTerms)
                        <*> goodsOf o
                    )
        )
    , supply "request" ["request", "producer", "text", "wish"] ["offer"] $ \o ->
        Supply.AskFor
            <$> name o "request"
            <*> o .: "producer"
            <*> o .:? "offer"
            <*> text o "text"
            <*> (o .: "wish" >>= parseWish)
    , supply "joinRequest" ["request", "wish"] [] $ \o ->
        Supply.JoinRequest <$> o .: "request" <*> (o .: "wish" >>= parseWish)
    , supply "leaveRequest" ["request"] [] $ \o ->
        Supply.LeaveRequest <$> o .: "request"
    , supply "takeBackRequest" ["request"] [] $ \o ->
        Supply.TakeBackRequest <$> o .: "request"
    , supply "order" ["purchase", "lines"] [] $ \o ->
        Supply.PlaceOrder <$> o .: "purchase" <*> linesOf o
    , supply "stopOrders" ["purchase"] [] $ \o ->
        Supply.StopOrders <$> o .: "purchase"
    , supply "takeOrders" ["purchase"] [] $ \o ->
        Supply.TakeOrders <$> o .: "purchase"
    ,
        ( "closeOn"
        , \o -> do
            exactlyWith o ["purchase", "closes"] []
            CloseOn <$> o .: "purchase" <*> (o .: "closes" >>= instant)
        )
    ,
        ( "settle"
        , \o -> do
            exactlyWith o ["purchase", "spent"] []
            let figure = withObject "a figure" $ \f -> do
                    plain f ["member", "amount"] []
                    (,) <$> f .: "member" <*> (f .: "amount" >>= bounded)
            Settle <$> o .: "purchase" <*> (o .: "spent" >>= traverse figure)
        )
    , ("askSharing", \o -> exactlyWith o ["question"] [] *> (AskSharing <$> o .: "question"))
    , ("paySharing", \o -> exactlyWith o ["question"] [] *> (PaySharing <$> o .: "question"))
    , supply "arriveOn" ["purchase"] ["arrives"] $ \o ->
        Supply.ArriveOn <$> o .: "purchase" <*> day o "arrives"
    , supply "callMe" ["name"] [] $ \o -> Supply.CallMe <$> name o "name"
    , supply "callGroup" ["name"] [] $ \o -> Supply.CallGroup <$> name o "name"
    , supply "reachMe" ["contacts"] [] $ \o -> do
        contacts <- o .: "contacts"
        when (length contacts > mostContacts) $ fail "contacts: too many"
        Supply.ReachMe <$> traverse parseContact contacts
    ]
  where
    supply t fields optional p =
        (t, \o -> exactlyWith o fields optional *> (OfSupply <$> p o))
    producer t fields optional p =
        (t, \o -> exactlyWith o fields optional *> (OfProducer <$> p o))

-- --------------------------------------------------------
-- The parts
-- --------------------------------------------------------

largestName, largestText, mostGoods, largestContact, mostContacts, mostEntries :: Int
largestName = 80
largestText = 2000
mostGoods = 600
largestContact = 200
mostContacts = 20
mostEntries = 20

{- | The bytes all the goods of an offer can take. Locked they grow by a third,
and with what else is signed they still fit in what a server takes of one
action, 262144 bytes.
-}
largestGoods :: Int64
largestGoods = 180_000

-- | What names something: one line, without spaces around it.
name :: Object -> Text -> Parser Text
name = line largestName

line :: Int -> Object -> Text -> Parser Text
line largest o k = do
    t <- o .: Key.fromText k
    when (T.length t > largest) $ fail (T.unpack k <> ": too long")
    when (T.strip t /= t || T.any isControl t) $
        fail (T.unpack k <> ": spaces around it, or more than a line")
    pure t

text :: Object -> Text -> Parser Text
text o k = do
    t <- o .: Key.fromText k
    when (T.length t > largestText) $ fail (T.unpack k <> ": too long")
    pure t

-- | The first and the last day, in this order.
days :: Object -> Parser (Maybe Text, Maybe Text)
days o = do
    from <- day o "from"
    until' <- day o "until"
    when (maybe False (\u -> maybe False (> u) from) until') (fail "until: before from")
    pure (from, until')

-- | An instant in seconds, up to the end of the year 9999.
instant :: Integer -> Parser Integer
instant t
    | t > 0 && t < 253_402_300_800 = pure t
    | otherwise = fail "closes: not a time"

-- | A day of the calendar as 2026-12-31.
day :: Object -> Text -> Parser (Maybe Text)
day o k = o .:? Key.fromText k >>= traverse check
  where
    check t
        | [y, m, d] <- T.splitOn "-" t
        , T.length y == 4
        , T.length m == 2
        , T.length d == 2
        , all (T.all isDigit) [y, m, d]
        , inCalendar (number' y) (number' m) (number' d) =
            pure t
        | otherwise = fail (T.unpack k <> ": not a day, as 2026-12-31")
    number' = T.foldl' (\n c -> 10 * n + digitToInt c) 0
    inCalendar y m d = m >= 1 && m <= 12 && d >= 1 && d <= lengthOf y m
    lengthOf y m
        | m == 2 = if y `mod` 4 == 0 && (y `mod` 100 /= 0 || y `mod` 400 == 0) then 29 else 28
        | m `elem` [4, 6, 9, 11] = 30
        | otherwise = 31 :: Int

encodeAbout :: About -> Value
encodeAbout = \case
    AboutGroup -> tagged "group" []
    AboutProducer n -> tagged "producer" ["name" .= n]
    AboutOffer n -> tagged "offer" ["name" .= n]
    AboutRequest n -> tagged "request" ["name" .= n]
    AboutPurchase c time -> tagged "purchase" ["name" .= c, "time" .= time]

parseAbout :: Value -> Parser About
parseAbout = withObject "about" $ \o -> do
    t <- o .: "t"
    case t :: Text of
        "group" -> exactly o [] $> AboutGroup
        "producer" -> exactly o ["name"] *> (AboutProducer <$> o .: "name")
        "offer" -> exactly o ["name"] *> (AboutOffer <$> o .: "name")
        "request" -> exactly o ["name"] *> (AboutRequest <$> o .: "name")
        "purchase" -> exactly o ["name", "time"] *> (AboutPurchase <$> o .: "name" <*> (o .: "time" >>= natural))
        other -> fail ("unknown subject " <> show other)

encodeContact :: Contact -> Value
encodeContact Contact{contactKind, contactValue} =
    object ["kind" .= contactKind, "value" .= contactValue]

parseContact :: Value -> Parser Contact
parseContact = withObject "contact" $ \o ->
    plain o ["kind", "value"] [] *> (Contact <$> name o "kind" <*> line largestContact o "value")

encodeRecord :: Record -> Value
encodeRecord Record{recordName, recordAbout, recordEntries} =
    object
        [ "name" .= recordName
        , "about" .= recordAbout
        , "entries" .= [object ["title" .= entryTitle, "text" .= entryText] | Entry{entryTitle, entryText} <- recordEntries]
        ]

parseRecord :: Value -> Parser Record
parseRecord = withObject "record" $ \o -> do
    plain o ["name", "about", "entries"] []
    entries <- o .: "entries"
    when (length entries > mostEntries) $ fail "entries: too many"
    Record <$> name o "name" <*> text o "about" <*> traverse entry entries
  where
    entry = withObject "entry" $ \o ->
        plain o ["title", "text"] [] *> (Entry <$> name o "title" <*> text o "text")

encodeLine :: Line -> Value
encodeLine Line{lineCode, lineQuantity} =
    object ["code" .= lineCode, "quantity" .= lineQuantity]

linesOf :: Object -> Parser [Line]
linesOf o = do
    ls <- o .: "lines"
    when (length ls > mostGoods) $ fail "lines: too many"
    traverse parseLine ls

parseLine :: Value -> Parser Line
parseLine = withObject "line" $ \o -> do
    plain o ["code", "quantity"] []
    Line <$> o .: "code" <*> (o .: "quantity" >>= bounded)

encodeWish :: Wish -> Value
encodeWish Wish{wishText, wishLines} =
    object ["text" .= wishText, "lines" .= map encodeLine wishLines]

parseWish :: Value -> Parser Wish
parseWish = withObject "wish" $ \o -> do
    plain o ["text", "lines"] []
    Wish <$> text o "text" <*> linesOf o

encodeTerms :: Terms -> Value
encodeTerms Terms{minBoxes, minAmount, transport, freeFrom} =
    object $
        number "minBoxes" minBoxes
            <> number "minAmount" minAmount
            <> number "transport" transport
            <> number "freeFrom" freeFrom

parseTerms :: Value -> Parser Terms
parseTerms = withObject "terms" $ \o -> do
    plain o [] ["minBoxes", "minAmount", "transport", "freeFrom"]
    let sumOf k = o .:? k >>= traverse natural
    Terms <$> sumOf "minBoxes" <*> sumOf "minAmount" <*> sumOf "transport" <*> sumOf "freeFrom"

natural :: Integer -> Parser Integer
natural v
    | v < 0 = fail "a number below zero"
    | otherwise = bounded v

measureName :: Measure -> Text
measureName = \case
    Piece -> "piece"
    Gram -> "gram"
    Millilitre -> "millilitre"

encodeGood :: Good -> Value
encodeGood Good{goodCode, goodTitle, goodMeasure, goodPrice, goodPer, goodTax, goodBox} =
    object $
        [ "code" .= goodCode
        , "title" .= goodTitle
        , "measure" .= measureName goodMeasure
        , "price" .= goodPrice
        , "per" .= goodPer
        , "tax" .= goodTax
        ]
            <> number "box" goodBox

parseGood :: Value -> Parser Good
parseGood = withObject "good" $ \o -> do
    plain o ["code", "title", "measure", "price", "per", "tax"] ["box"]
    m <- o .: "measure"
    measure <- case m :: Text of
        "piece" -> pure Piece
        "gram" -> pure Gram
        "millilitre" -> pure Millilitre
        other -> fail ("unknown measure " <> show other)
    title <- o .: "title"
    when (T.length title > 200) $ fail "title: too long"
    Good
        <$> name o "code"
        <*> pure title
        <*> pure measure
        <*> (o .: "price" >>= natural)
        <*> (o .: "per" >>= natural)
        <*> (o .: "tax" >>= natural)
        <*> (o .:? "box" >>= traverse natural)

goodsOf :: Object -> Parser [Good]
goodsOf o = do
    gs <- o .: "goods"
    when (length gs > mostGoods) $ fail "goods: too many"
    when (LB.length (encode gs) > largestGoods) $ fail "goods: too much text"
    traverse parseGood gs

-- | An object without a tag: these fields, some that can be left out, no other.
plain :: Object -> [Text] -> [Text] -> Parser ()
plain o required optional =
    unless (all (`elem` keys) required && all (`elem` required <> optional) keys) $
        fail ("expected exactly the fields " <> T.unpack (T.intercalate ", " (required <> map (<> " (if any)") optional)))
  where
    keys = map Key.toText (KeyMap.keys o)

offerFields :: Offer -> [Pair]
offerFields Offer{offerName, offerProducer, validFrom, validUntil, offerNote, offerTerms, offerGoods} =
    [ "offer" .= offerName
    , "producer" .= offerProducer
    , "note" .= offerNote
    , "terms" .= encodeTerms offerTerms
    , "goods" .= map encodeGood offerGoods
    ]
        <> given "from" validFrom
        <> given "until" validUntil

-- | An offer as a file has it: no name, no producer, no author yet.
data Offered = Offered
    { offeredFrom :: Maybe Text
    , offeredUntil :: Maybe Text
    , offeredNote :: Text
    , offeredTerms :: Terms
    , offeredGoods :: [Good]
    }
    deriving stock (Eq, Show)

encodeOffered :: Offered -> Value
encodeOffered Offered{offeredFrom, offeredUntil, offeredNote, offeredTerms, offeredGoods} =
    object $
        [ "note" .= offeredNote
        , "terms" .= encodeTerms offeredTerms
        , "goods" .= map encodeGood offeredGoods
        ]
            <> given "from" offeredFrom
            <> given "until" offeredUntil

parseOffered :: Value -> Either String Offered
parseOffered = parseEither . withObject "offer" $ \o -> do
    plain o ["note", "terms", "goods"] ["from", "until"]
    (from, until') <- days o
    Offered from until'
        <$> text o "note"
        <*> (o .: "terms" >>= parseTerms)
        <*> goodsOf o

{- | An offer as somebody or a program wrote it: what lies from the first @{@
to the last @}@, whatever stands before and after.
-}
readOffered :: Text -> Either String Offered
readOffered written = do
    let inside = T.dropWhileEnd (/= '}') (T.dropWhile (/= '{') written)
    when (T.null inside) $ Left "there is no { and }"
    eitherDecodeStrict (encodeUtf8 inside) >>= parseOffered

-- --------------------------------------------------------
-- The state
-- --------------------------------------------------------

encodeOffer :: Offer -> Value
encodeOffer o = object (("author" .= offerAuthor o) : offerFields o)

-- | What a purchase is of, open or not any more.
encodeBuy :: Buy -> Value
encodeBuy Buy{buyPurchase, buyBuyer, buyProducer, buyOffer, buyRequest, buyOrders, buyTaking, buyBound, buyCloses, buyArrives} =
    object $
        [ "purchase" .= buyPurchase
        , "buyer" .= buyBuyer
        , "producer" .= buyProducer
        , "taking" .= buyTaking
        , "orders" .= [object ["member" .= k, "lines" .= map encodeLine ls] | (k, ls) <- buyOrders]
        ]
            <> given "offer" buyOffer
            <> given "request" buyRequest
            -- not said of the others: what was signed on them stays readable
            <> ["ordersPledge" .= True | buyBound]
            <> number "closes" buyCloses
            <> given "arrives" buyArrives

{- | What is known of producers and purchases, for reading by people and pages.
What each member's order costs is there when the purchase is by an offer.
-}
encodeSupply :: Supply -> Value
encodeSupply s =
    object $
        [ "producers" .= map producer (producers s)
        , "offers" .= map encodeOffer (offers s)
        , "requests" .= map request (requests s)
        , "buys" .= map buy (buys s)
        , "statements" .= map statement (statements s)
        , "called" .= [object ["member" .= k, "name" .= n] | (k, n) <- memberNames s]
        , "contacts" .= [object ["member" .= k, "ways" .= map encodeContact cs] | (k, cs) <- memberContacts s]
        , "openings" .= [object ["purchase" .= c, "times" .= timesOpened c s] | c <- nub (openings s)]
        ]
            <> given "groupName" (groupName s)
  where
    producer Producer{producerName, producerAbout, producerListed, producerPoll} =
        object $
            [ "producer" .= producerName
            , "about" .= producerAbout
            , "listed" .= producerListed
            ]
                <> maybe [] (\p -> ["vote" .= poll p]) producerPoll
    poll Poll{pollProposer, pollYes, pollNo} =
        object ["proposer" .= pollProposer, "yes" .= pollYes, "no" .= pollNo]
    request Request{requestName, requestAsker, requestProducer, requestOffer, requestText, requestWishes, requestTaken} =
        object $
            [ "request" .= requestName
            , "asker" .= requestAsker
            , "producer" .= requestProducer
            , "text" .= requestText
            , "wishes"
                .= [ object
                        [ "member" .= k
                        , "text" .= wishText w
                        , "lines" .= map encodeLine (wishLines w)
                        ]
                   | (k, w) <- requestWishes
                   ]
            ]
                <> given "offer" requestOffer
                <> given "purchase" requestTaken
    buy b = case encodeBuy b of
        Object o ->
            Object (KeyMap.insert "costs" (toJSON (costs b)) o)
        v -> v
    costs Buy{buyOffer, buyOrders} =
        [ object ["member" .= k, "cost" .= orderCost offer ls]
        | Just offer <- [buyOffer >>= (`offerNamed` s)]
        , (k, ls) <- buyOrders
        ]
    statement Statement{statementAuthor, statementAbout, statementText} =
        object
            [ "author" .= statementAuthor
            , "about" .= encodeAbout statementAbout
            , "text" .= statementText
            ]

{- | What is known of a producer under the rules where members say what they think
of it.
-}
encodeKnown :: Known -> Value
encodeKnown Known{knownId, knownRecord, knownEdition, knownChange, knownOpinions} =
    object $
        [ "producer" .= knownId
        , "record" .= encodeRecord knownRecord
        , "edition" .= knownEdition
        , "opinions" .= map opinion knownOpinions
        ]
            <> maybe [] (\c -> ["change" .= change c]) knownChange
  where
    opinion Opinion{opinionAuthor, opinionWouldBuy, opinionWhy, opinionEdition} =
        object
            [ "author" .= opinionAuthor
            , "wouldBuy" .= opinionWouldBuy
            , "why" .= opinionWhy
            , "edition" .= opinionEdition
            ]
    change c =
        object
            [ "proposer" .= Producers.changeProposer c
            , "record" .= encodeRecord (Producers.changeRecord c)
            , "yes" .= Producers.changeYes c
            , "no" .= Producers.changeNo c
            ]

-- | All that is written of the producers, as a signer saw it.
encodeNotebook :: Notebook -> Value
encodeNotebook Notebook{lastNumber, written} =
    object ["last" .= lastNumber, "known" .= map encodeKnown written]

{- | Stable machine-readable name of a refusal. Two are those of the money
rules, because they say the same.
-}
supplyRefusalName :: Refusal -> Text
supplyRefusalName = \case
    SignerNotMember -> "notAMember"
    NoSuchBuy -> "noSuchPurchase"
    SignerNotBuyer -> "signerNotReferente"
    SameArrival -> "sameArrival"
    NamerNotAdmin -> "signerNotAdmin"
    r -> case T.pack (show r) of
        t -> T.toLower (T.take 1 t) <> T.drop 1 t
