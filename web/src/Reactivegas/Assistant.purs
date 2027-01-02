-- | What an assistant is told of a group, and what it proposes to do there, in
-- | words. It writes actions as they are signed, or a little simpler: here what
-- | the page knows better is put in, a name becomes a member. Nothing is signed
-- | here, and what cannot be said in words is never offered to be signed.
module Reactivegas.Assistant
  ( Reader
  , Said
  , Step
  , orderOf
  , priced
  , proposed
  , sentence
  , told
  , unpriced
  ) where

import Prelude

import Data.Argonaut.Core (Json, caseJson, fromArray, fromBoolean, fromNumber, fromObject, fromString, jsonNull, toArray, toNumber, toObject, toString)
import Data.Argonaut.Decode (decodeJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..), hush, note)
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Days as Days
import Reactivegas.Model (Good, Line, Names, View, aside, at, boughtTime, buyOf, called, closing, costOf, isAdmin, offerOf, officialName, ordered, producerCalled, questionsOn)
import Reactivegas.Supply (bare, portion)
import Reactivegas.Tell as Tell
import Reactivegas.Words (Words)

-- | Who reads, in which group, and what they call everybody.
type Reader = { view :: View, me :: String, names :: Names, words :: Words }

-- | An action as it is signed, and for an order what it comes to, once the rules
-- | have said it.
type Step = { payload :: Json, cost :: Maybe Number }

-- | What a step would do, and what goes with it.
type Said = { does :: String, more :: Array String }

-- | The group for an assistant. The members are numbered, with what the reader
-- | calls them only if they chose to tell it.
told :: Boolean -> Reader -> Json
told withNames r = bare $ renamed short $ encodeJson
  { today: Days.dayAfter 0
  , you: { who: r.me, admin: isAdmin v r.me, account: at r.me v.money.accounts, inPurchases: aside v r.me, cash: cashOf r.me }
  , names: if withNames then Just (Object.fromFoldable (map (\i -> Tuple i (called r.names i)) v.members)) else Nothing
  , members: v.members
  , admins: v.admins
  , accounts: v.money.accounts
  , cash: v.money.cashBoxes
  , commonFund: v.money.commonFund
  , purchases: map purchase v.money.purchases
  , offers: map offer (Array.filter wanted v.supply.offers)
  , producers: v.supply.producers <#> \p -> { producer: p.producer, name: producerCalled v p.producer, about: p.about, canBuyFrom: p.listed }
  , requests: Array.filter (isNothing <<< _.purchase) v.supply.requests <#> \x ->
      { request: x.request, asker: x.asker, producer: x.producer, offer: x.offer, text: x.text, wishes: x.wishes }
  , proposals: v.proposals <#> \p ->
      { proposal: p.proposal, by: p.proposer, what: Tell.change r.words numbered r.me p.change, yes: p.approvals, youCanApprove: p.mayApprove }
  , sharingVotes: Array.filter (\q -> map _.t q.target == Just "sharing") v.money.questions <#> \q -> { question: q.question, yes: q.yes, no: q.no }
  , youOrderedBefore: Array.takeEnd 10 (Array.mapMaybe before v.over)
  }
  where
  v = r.view
  numbered = Object.fromFoldable (Array.mapWithIndex (\n i -> Tuple i (number n)) v.members)
  short s = fromMaybe s (Object.lookup s numbered)
  cashOf i = if Array.elem i v.admins then Just (at i v.money.cashBoxes) else Nothing
  purchase p =
    { purchase: p.purchase
    , openedBy: p.referente
    , producer: map _.producer buy
    , offer: buy >>= _.offer
    , takesOrders: map (\b -> b.taking && maybe true Days.toCome b.closes) buy
    , lastDay: map (Days.lastDay "en") (buy >>= _.closes)
    , arrives: buy >>= _.arrives
    , votedYes: p.permitted
    , votes: questionsOn v (closing p.purchase) <#> \q -> { question: q.question, yes: q.yes, no: q.no }
    , orders: map _.orders buy
    , moneyAccepted: p.accepted
    , moneyWaiting: p.pending
    }
    where
    buy = buyOf v p.purchase
  offer o = { offer: o.offer, producer: o.producer, note: o.note, from: o.from, until: o.until, terms: o.terms, goods: o.goods }
  -- those something is bought by now, and the latest of each producer
  wanted o = Array.any (\b -> b.offer == Just o.offer) v.supply.buys
    || map _.offer (Array.last (Array.filter (\x -> x.producer == o.producer) v.supply.offers)) == Just o.offer
  before o = do
    of' <- o.of
    lines <- map _.lines (Array.find (\x -> x.member == r.me) of'.orders)
    let goods = maybe [] _.goods (of'.offer >>= offerOf v)
    if Array.null lines then Nothing
    else Just { purchase: o.purchase, producer: of'.producer, order: lines, said: map (portion r.words goods) lines }

number :: Int -> String
number n = "member-" <> show (n + 1)

-- | Every text, and every name of a field, changed so.
renamed :: (String -> String) -> Json -> Json
renamed f json = caseJson (const jsonNull) fromBoolean fromNumber (fromString <<< f) (fromArray <<< map (renamed f))
  (\o -> fromObject (Object.fromFoldable (map (\(Tuple k x) -> Tuple (f k) (renamed f x)) (Object.toUnfoldable o :: Array (Tuple String Json)))))
  json

-- | The actions in what an assistant wrote, in their order, as they are signed;
-- | or why one of them cannot be read. Words may stand before and after them.
proposed :: Reader -> String -> Either (Words -> String) (Array Json)
proposed r text = do
  json <- lmap (const _.assistant.unreadable) (jsonParser inside)
  written <- note _.assistant.unreadable (toObject json)
  steps <- case Object.lookup "steps" written of
    Nothing -> Right [ json ]
    Just some -> note _.assistant.unreadable (toArray some)
  if Array.null steps then Left _.assistant.nothingThere else traverse (completed r) steps
  where
  inside = String.take (maybe 0 (_ + 1) (String.lastIndexOf (String.Pattern "}") from)) from
  from = maybe "" (\n -> String.drop n text) (String.indexOf (String.Pattern "{") text)

-- | One action with what the page knows put in.
completed :: Reader -> Json -> Either (Words -> String) Json
completed r json = do
  o <- note _.assistant.unreadable (toObject (bare json) >>= \x -> if textIn x "t" == Just "app" then Object.lookup "data" x >>= toObject else Just x)
  t <- note _.assistant.unreadable (textIn o "t")
  let people = if Array.elem t [ "deposit", "withdraw", "acceptPledge", "refusePledge" ] then [ "member" ] else if t == "transferCash" then [ "from" ] else []
  named <- foldM person o people
  case t of
    "approve" -> Right (fromObject named)
    "askVote" -> do
      purchase <- note _.assistant.unreadable (textIn named "purchase")
      Right (app (encodeJson { t: "askMoney", question: free purchase 1, target: { t: "purchase", purchase } }))
    "openPurchase" -> do
      dated <- day named
      Right $ app $ fromObject $ Object.insert "own" (fromString "accepted") $
        if Object.member "offer" dated then Object.insert "orders" (fromString "pledge") dated else dated
    "closeOn" -> app <<< fromObject <$> day named
    "donate" -> Right (app (fromObject (Object.insert "from" (fromString "account") named)))
    "say" -> Right (app (fromObject (Object.update (Just <<< timed) "about" named)))
    _ -> Right (app (fromObject named))
  where
  v = r.view
  app event = encodeJson { t: "app", data: event }
  person o key = do
    said <- note _.assistant.unreadable (textIn o key)
    who <- member r said
    Right (Object.insert key (fromString who) o)
  -- the last day is written as a day, and signed as the instant it is over
  day o = case textIn o "closes" of
    Nothing -> Right o
    Just said -> do
      over <- note (\w -> w.assistant.noDay said) (Days.overAt said)
      Right (Object.insert "closes" (fromNumber over) o)
  free stem n = let q = stem <> "-" <> show n in if Array.elem q taken then free stem (n + 1) else q
  taken = map _.question v.money.questions <> map _.question v.money.decisions <> maybe [] _.taken v.sharing
  timed about = fromMaybe about do
    o <- toObject about
    name <- textIn o "name"
    if textIn o "t" == Just "purchase" && not (Object.member "time" o) then Just (fromObject (Object.insert "time" (encodeJson (boughtTime v name)) o)) else Nothing

-- | The member an assistant means: by their number, their identifier, or what
-- | the reader calls them, with capitals or without.
member :: Reader -> String -> Either (Words -> String) String
member r said = case Array.findMap identity [ byNumber, byIdentifier ] of
  Just i -> Right i
  Nothing -> case Array.filter (Array.elem (plain said) <<< map plain <<< namesOf) r.view.members of
    [ i ] -> Right i
    [] -> Left \w -> w.assistant.noMember said
    _ -> Left \w -> w.assistant.twoMembers said
  where
  plain = String.toLower <<< String.trim
  byNumber = Array.findMap identity (Array.mapWithIndex (\n i -> if number n == said then Just i else Nothing) r.view.members)
  byIdentifier = Array.find (_ == said) r.view.members
  namesOf i = Array.catMaybes [ Object.lookup i r.names, officialName r.names i ]

textIn :: Object Json -> String -> Maybe String
textIn o key = Object.lookup key o >>= toString

-- | The event about purchases and money in an action, if it is one.
eventOf :: Json -> Maybe (Object Json)
eventOf payload = toObject payload >>= \o -> if textIn o "t" == Just "app" then Object.lookup "data" o >>= toObject else Just o

-- | The order an action places.
orderOf :: Json -> Maybe { purchase :: String, lines :: Array Line }
orderOf payload = do
  o <- eventOf payload
  if textIn o "t" == Just "order" then do
    purchase <- textIn o "purchase"
    lines <- Object.lookup "lines" o >>= decodeJson >>> hush
    Just { purchase, lines }
  else Nothing

-- | What is to be asked of the rules before this step can be read: the cost of an
-- | order in a purchase that is open.
unpriced :: View -> Step -> Maybe { goods :: Array Good, lines :: Array Line }
unpriced v s = do
  o <- if isJust s.cost then Nothing else orderOf s.payload
  offer <- buyOf v o.purchase >>= _.offer >>= offerOf v
  if Array.all (\l -> Array.any (\g -> g.code == l.code) offer.goods) o.lines then Just { goods: offer.goods, lines: o.lines } else Nothing

priced :: Number -> Step -> Step
priced cost = _ { cost = Just cost }

-- | What signing this would do in the group as it is, said whole; or why it
-- | cannot be said. Before it is signed the group is read again and this is said
-- | anew: if it comes out different, it is read by the person first.
sentence :: Reader -> Step -> Either (Words -> String) Said
sentence r step = note _.assistant.unreadable (eventOf step.payload) >>= \o ->
  let
    text key = note _.assistant.unreadable (textIn o key)
    amount = map w.amount (note _.assistant.unreadable (Object.lookup "amount" o >>= toNumber))
    who key = map name (text key)
    only does = { does, more: [] }
    bought = text "purchase" >>= \p -> if open p then Right p else Left \l -> l.assistant.notOpen p
    request = text "request" >>= \q -> if Array.any (\x -> x.request == q) v.supply.requests then Right q else Left \l -> l.assistant.noRequest q
  in
    case textIn o "t" of
      Just "order" -> do
        p <- bought
        order <- note _.assistant.unreadable (orderOf step.payload)
        buy <- note (\l -> l.assistant.notOpen p) (buyOf v p)
        offer <- note _.assistant.ordersNothing (buy.offer >>= offerOf v)
        let
          unknown = Array.filter (\l -> not (Array.any (\g -> g.code == l.code) offer.goods)) order.lines
          said = String.joinWith ", " <<< map (portion w offer.goods)
          had = ordered buy r.me
        if not (Array.null unknown) then Left \l -> l.supply.unknownCodes (String.joinWith ", " (map _.code unknown))
        else if Array.null order.lines then
          if Array.null had then Left _.assistant.ordersNothing else Right { does: w.assistant.takeOrderAway p, more: map (portion w offer.goods) had }
        else do
          cost <- note _.assistant.unpriced step.cost
          Right
            { does: w.assistant.order p (w.amount cost)
            , more: map (portion w offer.goods) order.lines <> (if Array.null had then [] else [ w.supply.replaces (said had <> " (" <> w.amount (costOf buy r.me) <> ")") ])
            }
      Just "deposit" -> only <$> (w.assistant.deposit <$> who "member" <*> amount)
      Just "withdraw" -> only <$> (w.assistant.withdraw <$> who "member" <*> amount)
      Just "transferCash" -> only <$> (w.assistant.collect <$> who "from" <*> amount)
      Just "donate" -> only <<< w.assistant.donate <$> amount
      Just "openPurchase" -> do
        p <- text "purchase"
        producer <- text "producer"
        offer <- traverse (\i -> note (\l -> l.assistant.noOffer i) (offerOf v i)) (textIn o "offer")
        Right
          { does: w.assistant.open p (producerCalled v producer)
          , more: Array.catMaybes
              [ map (\x -> w.assistant.byOffer (String.joinWith ", " (map _.title (Array.take 5 x.goods)) <> if Array.length x.goods > 5 then "…" else "")) offer
              , map w.assistant.forRequest (textIn o "request")
              , map (w.assistant.lastDay <<< Days.lastDay w.code) (Object.lookup "closes" o >>= toNumber)
              , map (w.assistant.arrives <<< Days.dayNamed w.code) (textIn o "arrives")
              ]
          }
      Just "closeOn" -> do
        p <- bought
        t <- note _.assistant.unreadable (Object.lookup "closes" o >>= toNumber)
        Right (only (w.assistant.closeOn p (Days.lastDay w.code t)))
      Just "arriveOn" -> bought <#> \p -> only (maybe (w.assistant.arrivesUnknown p) (w.assistant.arriveOn p <<< Days.dayNamed w.code) (textIn o "arrives"))
      Just "stopOrders" -> only <<< w.assistant.stopOrders <$> bought
      Just "takeOrders" -> only <<< w.assistant.takeOrders <$> bought
      Just t | t == "acceptPledge" || t == "refusePledge" -> do
        p <- bought
        i <- text "member"
        money <- note (\l -> l.assistant.noOrderWaits (name i) p) (Array.find (\x -> x.purchase == p) v.money.purchases >>= \x -> Object.lookup i x.pending)
        let
          buy = buyOf v p
          goods = maybe [] _.goods (buy >>= _.offer >>= offerOf v)
        Right
          { does: (if t == "acceptPledge" then w.assistant.accept else w.assistant.refuse) (name i) p (w.amount money)
          , more: maybe [] (\b -> map (portion w goods) (ordered b i)) buy
          }
      Just "askMoney" -> do
        target <- note _.assistant.unsaid (Object.lookup "target" o >>= toObject)
        p <- note _.assistant.unsaid (if textIn target "t" == Just "purchase" then textIn target "purchase" else Nothing)
        if open p then Right (only (w.assistant.askVote p)) else Left \l -> l.assistant.notOpen p
      Just "vote" -> do
        q <- text "question"
        ballot <- text "ballot"
        asked <- note _.assistant.noVote (Array.find (\x -> x.question == q) v.money.questions)
        about <- note _.assistant.unsaid case asked.target of
          Just { t: "purchase", purchase: Just p } -> Just (w.assistant.thePurchase p)
          Just { t: "sharing" } -> Just w.assistant.theSharing
          _ -> Nothing
        Right (only ((if ballot == "yes" then w.assistant.voteYes else w.assistant.voteNo) about))
      Just "approve" -> do
        i <- text "proposal"
        p <- note _.assistant.noProposal (Array.find (\x -> x.proposal == i) v.proposals)
        Right { does: w.assistant.approve (name p.proposer), more: [ Tell.change w r.names r.me p.change ] }
      Just "request" -> do
        q <- text "request"
        producer <- text "producer"
        said <- wish (Just o)
        Right { does: w.assistant.request q (producerCalled v producer), more: said (textIn o "offer") }
      Just "joinRequest" -> do
        q <- request
        said <- wish (Just o)
        Right { does: w.assistant.joinRequest q, more: said (Array.find (\x -> x.request == q) v.supply.requests >>= _.offer) }
      Just "leaveRequest" -> only <<< w.assistant.leaveRequest <$> request
      Just "takeBackRequest" -> only <<< w.assistant.takeBackRequest <$> request
      Just "say" -> do
        said <- text "text"
        about <- note _.assistant.unreadable (Object.lookup "about" o >>= toObject)
        Right { does: maybe w.assistant.sayGroup w.assistant.say (textIn about "name" <#> \n -> if textIn about "t" == Just "producer" then producerCalled v n else n), more: [ said ] }
      Just "think" -> do
        producer <- text "producer"
        why <- text "why"
        would <- note _.assistant.unreadable (Object.lookup "wouldBuy" o >>= decodeJson >>> hush)
        Right { does: (if would then w.assistant.wouldBuy else w.assistant.wouldNotBuy) (producerCalled v producer), more: if why == "" then [] else [ why ] }
      _ -> Left _.assistant.unsaid
  where
  v = r.view
  w = r.words
  name i = Tell.them w (called r.names) r.me i
  open p = Array.any (\x -> x.purchase == p) v.money.purchases
  -- what somebody wishes: their words, and how much of what
  wish o = do
    wished <- note _.assistant.unreadable (o >>= Object.lookup "wish" >>= toObject)
    lines <- note _.assistant.unreadable (Object.lookup "lines" wished >>= decodeJson >>> hush)
    Right \offer -> Array.filter (_ /= "") [ fromMaybe "" (textIn wished "text") ]
      <> map (portion w (maybe [] _.goods (offer >>= offerOf v))) (lines :: Array Line)
