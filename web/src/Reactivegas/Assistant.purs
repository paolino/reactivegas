-- | What an assistant is told of a group, and what it proposes to do there, in
-- | words. It writes actions as they are signed, or a little simpler: here what
-- | the page knows better is put in, a name becomes a member. Nothing is signed
-- | here, and what cannot be said in words is never offered to be signed.
module Reactivegas.Assistant
  ( Reader
  , Said
  , Step
  , alike
  , eventOf
  , numbers
  , orderOf
  , priced
  , proposed
  , renumbered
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
import Data.Foldable (foldM, sum)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Days as Days
import Reactivegas.Gone as Gone
import Reactivegas.May (Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Good, Line, Names, Part, ProducerRecord, Purchase, Settings, View, aside, at, boughtTime, buyOf, contactsOf, bySpending, called, closing, costOf, isAdmin, mostPaid, newestRules, offerOf, officialName, ordered, producerCalled, questionsOn, uneven)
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

-- | What the reader calls each member, by the number an assistant has for them.
numbers :: Reader -> Object String
numbers r = Object.fromFoldable (Array.mapWithIndex (\n i -> Tuple (number n) (called r.names i)) r.view.members)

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
  , producers: v.supply.producers <#> \p ->
      { producer: p.producer
      , name: producerCalled v p.producer
      , about: p.about
      , canBuyFrom: p.listed
      , written: map _.record (known p.producer)
      , opinions: known p.producer <#> \k -> k.opinions <#> \x -> { by: x.author, wouldBuy: x.wouldBuy, why: x.why }
      , openVote: voteOn p
      }
  , requests: Array.filter (isNothing <<< _.purchase) v.supply.requests <#> \x ->
      { request: x.request, asker: x.asker, producer: x.producer, offer: x.offer, text: x.text, wishes: x.wishes }
  , proposals: v.proposals <#> \p ->
      { proposal: p.proposal, by: p.proposer, what: Tell.change r.words numbered r.me p.change, yes: p.approvals, youCanApprove: p.mayApprove, moreYesNeeded: p.needs }
  , silentAdmins: v.silent
  , rules: Tell.settingsText r.words v.rules.config
  , sharingAgreed: isJust (agreedSharing v)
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
    , youCanPayIt: May.pay v r.me p == Offered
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
  known i = Array.find (\k -> k.producer == i) (fromMaybe [] v.supply.written)
  voteOn p = case known p.producer >>= _.change, p.vote of
    Just x, _ -> Just { by: x.proposer, toWrite: Just x.record, yes: x.yes, no: x.no }
    Nothing, Just x -> Just { by: x.proposer, toWrite: Nothing, yes: x.yes, no: x.no }
    Nothing, Nothing -> Nothing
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
  if Array.null steps then Left _.assistant.nothingThere else map (renumbered v) <<< Array.concat <$> traverse (completed r) steps
  where
  v = r.view
  inside = String.take (maybe 0 (_ + 1) (String.lastIndexOf (String.Pattern "}") from)) from
  from = maybe "" (\n -> String.drop n text) (String.indexOf (String.Pattern "{") text)

-- | A producer written down gets the next number there is, which is another once
-- | the one before it is signed.
renumbered :: View -> Json -> Json
renumbered v json = fromMaybe json do
  o <- eventOf json
  next <- v.supply.nextProducer
  if textIn o "t" == Just "introduce" then Just (app (fromObject (Object.insert "number" (encodeJson next) o))) else Nothing

app :: Json -> Json
app event = encodeJson { t: "app", data: event }

-- | One action with what the page knows put in, and the one that has to come
-- | before it, if any.
completed :: Reader -> Json -> Either (Words -> String) (Array Json)
completed r json = do
  o <- note _.assistant.unreadable (toObject (bare json) >>= \x -> if textIn x "t" == Just "app" then Object.lookup "data" x >>= toObject else Just x)
  t <- note _.assistant.unreadable (textIn o "t")
  let people = if Array.elem t [ "deposit", "withdraw", "takeOutOrder", "acceptPledge", "refusePledge", "proposeAdmin", "proposeNoAdmin", "proposeRemoval" ] && not (Object.member "proposal" o) then [ "member" ] else if t == "transferCash" then [ "from" ] else []
  named <- foldM person o people
  let
    text key = note _.assistant.unreadable (textIn named key)
    number key = traverse (note _.assistant.unreadable <<< toNumber) (Object.lookup key named)
    one = Right <<< Array.singleton
    -- where something is done by hand, for what the page is not to fill
    reach change = { kind: _, value: _ } <$> text "kind" <*> text "value" <#> \x ->
      [ app (encodeJson { t: "reachMe", contacts: change x (Array.filter (_ /= x) (contactsOf v r.me)) }) ]
    about change = text "member" <#> \m -> [ encodeJson { t: "propose", mutation: { t: change m, member: m } } ]
    written = do
      name <- text "name"
      entries <- maybe (Right []) (note _.assistant.unreadable <<< hush <<< decodeJson) (Object.lookup "entries" named)
      Right ({ name, about: fromMaybe "" (textIn named "about"), entries } :: ProducerRecord)
  case t of
    _ | Array.elem t [ "approve", "propose", "present" ] || (t == "withdraw" && Object.member "proposal" named) -> one (fromObject named)
    "look" -> one (fromObject named)
    "takeOutOrder" -> do
      member' <- text "member"
      purchase <- text "purchase"
      one (app (encodeJson { t: "correctPledge", member: member', purchase, amount: 0 }))
    "writeOffer" -> do
      offer <- text "name"
      one $ app $ fromObject $ Object.insert "t" (fromString "addOffer") $ Object.insert "offer" (fromString offer)
        $ Object.union (Object.delete "name" named)
        $ Object.fromHomogeneous { note: fromString "", terms: fromObject Object.empty }
    "addContact" -> reach \x others -> others <> [ x ]
    "removeContact" -> reach \_ others -> others
    "withdrawProducerChange" -> text "producer" <#> \producer -> [ app (encodeJson { t: "withdrawRecord", producer }) ]
    "withdrawProposal" -> text "proposal" <#> \proposal -> [ encodeJson { t: "withdraw", proposal } ]
    "proposeAdmin" -> about \m -> if May.elect v r.me m then "elect" else "grant"
    "proposeNoAdmin" -> about (const "revoke")
    "proposeRemoval" -> about (const "remove")
    "proposeRules" -> do
      silence <- number "silenceDays"
      wait <- number "waitDays"
      let newest = (Object.lookup "newest" named >>= decodeJson >>> hush) == Just true
      -- the newest rules are taken by a button of their own, as the others are now
      when (newest && Array.any (flip Object.member named) [ "silenceDays", "waitDays", "purchaseNeeds" ]) (Left _.assistant.newestAlone)
      threshold <- traverse (\x -> note _.assistant.unreadable (Object.lookup x thresholds)) (textIn named "purchaseNeeds")
      let
        was = v.rules.config
        new = was
          { silence = maybe was.silence (_ * 86400.0) silence
          , wait = maybe was.wait (_ * 86400.0) wait
          , threshold = fromMaybe was.threshold threshold
          , rules = if newest then Just newestRules else was.rules
          }
      one (encodeJson { t: "propose", mutation: { t: "configure", config: bare (encodeJson new) } })
    "pay" -> do
      name <- text "purchase"
      p <- note (\w -> w.assistant.notOpen name) (Array.find (\x -> x.purchase == name) v.money.purchases)
      said <- maybe (Right Object.empty) (note _.assistant.unreadable <<< toObject) (Object.lookup "spent" named)
      spent <- Object.fromFoldable <$> traverse
        (\(Tuple who x) -> Tuple <$> member r who <*> note _.assistant.unreadable (toNumber x))
        (Object.toUnfoldable said :: Array (Tuple String Json))
      case Array.find (\i -> not (Object.member i p.accepted)) (Object.keys spent) of
        Just i -> Left \w -> w.assistant.noPart (Tell.them w (called r.names) r.me i) name
        Nothing | not (mostPaid v.rules.config) && not (Object.isEmpty spent) -> Left _.assistant.wholeOnly
        Nothing -> Right $ map app $
          (if p.permitted then [] else [ encodeJson { t: "grantPermission", purchase: name } ]) <>
            if mostPaid v.rules.config then
              [ encodeJson { t: "settle", purchase: name, spent: map (\(Tuple i most) -> { member: i, amount: fromMaybe most (Object.lookup i spent) }) (Object.toUnfoldable p.accepted :: Array (Tuple String Number)) } ]
            else [ encodeJson { t: "closePurchase", purchase: name } ]
    "cancelPurchase" -> text "purchase" <#> \name ->
      let refused = Array.any (\x -> x.purchase == name && May.close v r.me x == Offered) v.money.purchases
      in [ app (encodeJson { t: if refused then "denyPermission" else "failPurchase", purchase: name }) ]
    "askSharing" -> one (app (encodeJson { t, question: free "share" 1 }))
    "payOutFund" -> note _.assistant.noSharing (agreedSharing v) <#> \question -> [ app (encodeJson { t: "paySharing", question }) ]
    "takeBackVote" -> text "question" <#> \question -> [ app (encodeJson { t: "renounce", question }) ]
    "writeProducer" -> written <#> \record -> Array.singleton $ app
      if isJust v.supply.written then encodeJson { t: "introduce", number: 1, record }
      else encodeJson { t: "proposeProducer", producer: record.name, about: String.joinWith "\n" (Array.filter (_ /= "") ([ record.about ] <> map (\e -> e.title <> ": " <> e.text) record.entries)) }
    "changeProducer" -> do
      producer <- text "producer"
      record <- written
      one (app (encodeJson { t: "proposeRecord", producer, record }))
    "voteProducer" -> one (app (fromObject (if isJust v.supply.written then Object.insert "t" (fromString "voteRecord") named else named)))
    "removeProducer" -> text "producer" <#> \producer -> [ app (encodeJson { t: "takeOff", producer }) ]
    "think" -> one (app (fromObject (if Object.member "why" named then named else Object.insert "why" (fromString "") named)))
    "askVote" -> do
      purchase <- note _.assistant.unreadable (textIn named "purchase")
      one (app (encodeJson { t: "askMoney", question: free purchase 1, target: { t: "purchase", purchase } }))
    "openPurchase" -> do
      dated <- day named
      one $ app $ fromObject $ Object.insert "own" (fromString "accepted") $
        if Object.member "offer" dated then Object.insert "orders" (fromString "pledge") dated else dated
    "closeOn" -> Array.singleton <<< app <<< fromObject <$> day named
    "donate" -> one (app (fromObject (Object.insert "from" (fromString "account") named)))
    "say" -> one (app (fromObject (Object.update (Just <<< timed) "about" named)))
    _ -> one (app (fromObject named))
  where
  v = r.view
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

thresholds :: Object { t :: String, num :: Int, den :: Int }
thresholds = Object.fromFoldable
  [ Tuple "moreThanHalf" { t: "moreThan", num: 1, den: 2 }
  , Tuple "twoThirds" { t: "atLeast", num: 2, den: 3 }
  , Tuple "everyone" { t: "atLeast", num: 1, den: 1 }
  ]

-- | The vote that said yes to sharing out the common fund, not used yet.
agreedSharing :: View -> Maybe String
agreedSharing v = _.question <$> Array.find (\a -> a.target.t == "sharing" && a.result == "yes") v.money.authorizations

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

-- | Whether two actions are the same thing to do. An amount, a day or a text may
-- | differ: who was given a form filled can change them in it.
alike :: Json -> Json -> Boolean
alike a b = same a == same b && isJust (same a)
  where
  same json = do
    o <- eventOf json
    t <- textIn o "t"
    let
      inside key = fromMaybe Object.empty (Object.lookup key o >>= toObject)
      kind = if Array.elem t [ "grantPermission", "closePurchase" ] then "settle" else t
      on = case t of
        "openPurchase" -> []
        "request" -> []
        "introduce" -> []
        "addOffer" -> [ "producer" ]
        "askMoney" -> []
        "askSharing" -> []
        _ -> [ "purchase", "proposal", "request", "producer", "question", "member", "from", "ballot" ]
    pure
      { kind
      , on: map (textIn o) on
      , target: textIn (inside "target") "purchase"
      , mutation: map (textIn (inside "mutation")) [ "t", "member" ]
      , rules: bare <$> (Object.lookup "config" (inside "mutation") >>= toObject >>= Object.lookup "rules")
      , about: map (textIn (inside "about")) [ "t", "name" ]
      , wouldBuy: Object.lookup "wouldBuy" o
      }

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
sentence r step = note _.assistant.unreadable (eventOf step.payload) >>= \o -> theirs o *>
  let
    text key = note _.assistant.unreadable (textIn o key)
    amount = map w.amount (note _.assistant.unreadable (Object.lookup "amount" o >>= toNumber))
    who key = map name (text key)
    only does = { does, more: [] }
    bought = text "purchase" >>= \p -> if open p then Right p else Left \l -> l.assistant.notOpen p
    payable :: (Purchase -> Either (Words -> String) Said) -> Either (Words -> String) Said
    payable go = do
      p <- purchaseIn o
      ready (May.pay v r.me p)
      if Array.null (uneven v p) then go p else Left _.supply.settleFirst
    stopping may = do
      p <- purchaseIn o
      ready (may v r.me p)
      Right (only (w.assistant.cancelPurchase p.purchase (w.amount (sum (Object.values p.accepted) + sum (Object.values p.pending)))))
    recorded = note _.assistant.unreadable (Object.lookup "record" o >>= decodeJson >>> hush) :: Either (Words -> String) ProducerRecord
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
      Just "withdraw" | Just i <- textIn o "proposal" -> do
        p <- note _.assistant.noProposal (Array.find (\x -> x.proposal == i) v.proposals)
        if p.proposer == r.me then Right { does: w.assistant.withdrawProposal, more: [ Tell.change w r.names r.me p.change ] } else Left _.assistant.notYourProposal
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
        when (maybe false (t <= _) (buyOf v p >>= _.closes)) (Left _.days.onlyLater)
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
        Right { does: w.assistant.approve (name p.proposer), more: [ Tell.change w r.names r.me p.change ] <> (p.change.mutation # maybe [] \m -> goes m.t m.member) }
      Just "propose" -> do
        m <- note _.assistant.unreadable (Object.lookup "mutation" o >>= toObject)
        kind <- note _.assistant.unreadable (textIn m "t")
        config <- traverse (\x -> note _.assistant.unreadable (hush (decodeJson x))) (Object.lookup "config" m)
        let
          who' = textIn m "member"
          change = { t: "change", mutation: Just { t: kind, member: who', config, to: Nothing, key: Nothing } }
          said = Tell.change w r.names r.me change
          here f = maybe false f who'
          can = case kind of
            "remove" -> here (\i -> Array.elem i v.members)
            "revoke" -> here (isAdmin v)
            "grant" -> here (\i -> Array.elem i v.members && not (isAdmin v i))
            "elect" -> here (May.elect v r.me)
            "configure" -> maybe false (_ /= (v.rules.config :: Settings)) config
            _ -> false
        if not (Array.elem kind [ "remove", "revoke", "grant", "elect", "configure" ]) then Left _.assistant.unsaid
        else if not can then Left _.assistant.changesNothing
        else if Array.any (\p -> Tell.change w r.names r.me p.change == said) v.proposals then Left _.assistant.proposedAlready
        else Right { does: w.assistant.propose, more: [ said ] <> goes kind who' }
      Just "present" ->
        if Array.elem r.me v.silent && (isAdmin v r.me || Array.null v.presentAdmins) then Right (only w.assistant.present) else Left _.assistant.changesNothing
      Just "correctPledge" -> do
        p <- purchaseIn o
        i <- text "member"
        if not (May.owner v r.me p) then Left _.assistant.notForYou
        else note (\l -> l.assistant.noPart (name i) p.purchase) (Object.lookup i p.accepted) <#> only <<< w.assistant.takeOut (name i) p.purchase <<< w.amount
      Just "addOffer" -> do
        producer <- text "producer"
        offer <- text "offer"
        if Array.any (\x -> x.producer == producer) v.supply.producers then Right (only (w.assistant.writeOffer offer (producerCalled v producer)))
        else Left \l -> l.assistant.noProducer producer
      Just "callMe" -> only <<< w.assistant.callMe <$> text "name"
      Just "callGroup" -> if isAdmin v r.me then only <<< w.assistant.callGroup <$> text "name" else Left _.assistant.notForYou
      Just "reachMe" -> Right (only w.assistant.reachMe)
      Just "withdrawRecord" -> text "producer" >>= producerKnown >>= \k ->
        if map _.proposer k.change == Just r.me then Right (only (w.assistant.withdrawRecord (producerCalled v k.producer))) else Left _.assistant.notYourProposal
      Just "look" -> Right (only w.assistant.look)
      Just "grantPermission" -> payable \p -> Right (only (w.assistant.permit p.purchase))
      Just "settle" -> payable \p -> do
        spent <- note _.assistant.unreadable (Object.lookup "spent" o >>= decodeJson >>> hush) :: Either (Words -> String) (Array Part)
        let back x = at x.member p.accepted - x.amount
        if Array.sort (map _.member spent) /= Array.sort (Object.keys p.accepted) then Left _.problem.ordersChanged
        else if Array.any (\x -> x.amount < 0.0 || back x < 0.0) spent then Left _.refusals.moreThanPledged
        else Right
          { does: w.assistant.pay p.purchase (w.amount (sum (map _.amount spent)))
          , more: spent <#> \x -> w.assistant.part (name x.member) (w.amount x.amount) <> if back x > 0.0 then w.assistant.comesBack (w.amount (back x)) else ""
          }
      Just "closePurchase" -> payable \p -> Right
        { does: w.assistant.pay p.purchase (w.amount (sum (Object.values p.accepted)))
        , more: (Object.toUnfoldable p.accepted :: Array (Tuple String Number)) <#> \(Tuple i x) -> w.assistant.part (name i) (w.amount x)
        }
      Just "failPurchase" -> stopping May.cancel
      Just "denyPermission" -> stopping May.close
      Just "askSharing" -> do
        s <- note _.assistant.noSharing (if bySpending v.rules.config then v.sharing else Nothing)
        Right { does: w.assistant.askSharing, more: parts s.parts }
      Just "paySharing" -> do
        q <- text "question"
        if agreedSharing v /= Just q then Left _.assistant.noSharing
        else do
          let out = fromMaybe [] (v.sharing >>= \s -> Object.lookup q s.asked)
          ready (May.fromFund v r.me (sum (map _.amount out)))
          Right { does: w.assistant.payOutFund, more: parts out }
      Just "renounce" -> do
        q <- text "question"
        asked <- note _.assistant.noVote (Array.find (\x -> x.question == q && x.proposer == r.me) v.money.questions)
        Right (only (w.assistant.takeBackVote (case asked.target of
          Just { t: "purchase", purchase: Just p } -> w.assistant.thePurchase p
          _ -> w.assistant.theSharing)))
      Just "introduce" -> recorded <#> \x -> { does: w.assistant.writeProducer x.name, more: reads x }
      Just "proposeProducer" -> text "producer" <#> \p -> { does: w.assistant.proposeProducer p, more: Array.filter (_ /= "") [ fromMaybe "" (textIn o "about") ] }
      Just "proposeRecord" -> do
        k <- text "producer" >>= producerKnown
        x <- recorded
        if x == k.record then Left _.assistant.changesNothing
        else Right { does: w.assistant.changeProducer (producerCalled v k.producer), more: [ x.name ] <> reads x }
      Just "voteRecord" -> do
        k <- text "producer" >>= producerKnown
        ballot <- text "ballot"
        x <- note _.assistant.noVote k.change
        Right { does: (if ballot == "yes" then w.assistant.voteYes else w.assistant.voteNo) (w.assistant.theRecord (producerCalled v k.producer)), more: [ x.record.name ] <> reads x.record }
      Just "voteProducer" -> do
        i <- text "producer"
        ballot <- text "ballot"
        p <- note (\l -> l.assistant.noProducer i) (Array.find (\x -> x.producer == i) v.supply.producers)
        if isNothing p.vote then Left _.assistant.noVote
        else Right (only ((if ballot == "yes" then w.assistant.voteYes else w.assistant.voteNo) ((if p.listed then w.assistant.theDelisting else w.assistant.theListing) (producerCalled v i))))
      Just "takeOff" -> text "producer" >>= producerKnown >>= \k ->
        if Array.any (\b -> b.producer == k.producer) v.supply.buys then Left _.opinions.inUse
        else Right { does: w.assistant.removeProducer (producerCalled v k.producer), more: [ w.opinions.removeThink ] }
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
        producer <- _.producer <$> (text "producer" >>= producerKnown)
        why <- text "why"
        would <- note _.assistant.unreadable (Object.lookup "wouldBuy" o >>= decodeJson >>> hush)
        Right { does: (if would then w.assistant.wouldBuy else w.assistant.wouldNotBuy) (producerCalled v producer), more: if why == "" then [] else [ why ] }
      _ -> Left _.assistant.unsaid
  where
  v = r.view
  w = r.words
  name i = Tell.them w (called r.names) r.me i
  open p = Array.any (\x -> x.purchase == p) v.money.purchases
  seen = { view: v, words: w, reader: r.me, name: called r.names, names: r.names }
  -- what goes with who is removed, or with an admin's role
  goes kind who = case kind, who of
    "remove", Just i | Array.elem i v.members -> Gone.withRemoval seen i
    "revoke", Just i | isAdmin v i -> Gone.withRole seen i
    _, _ -> []
  -- who has no button for it in the page is told why, and not taken there
  theirs o = case fromMaybe "" (textIn o "t") of
    "deposit" -> admin *> ready (May.deposit v r.me) *> notOwn o "member"
    "withdraw" | isNothing (textIn o "proposal") -> admin *> ready (May.giveBack v r.me) *> notOwn o "member"
    "transferCash" -> admin *> notOwn o "from"
    "propose" -> if (Object.lookup "mutation" o >>= toObject >>= flip textIn "t") == Just "elect" then Right unit else admin
    "approve" -> if Array.any (\x -> Just x.proposal == textIn o "proposal" && not x.mayApprove) v.proposals then Left _.assistant.notYourYes else Right unit
    t | Array.elem t [ "openPurchase", "askMoney", "vote", "voteRecord", "takeOff", "askSharing", "paySharing" ] -> admin
      | Array.elem t [ "closeOn", "arriveOn", "stopOrders", "takeOrders", "acceptPledge", "refusePledge" ] ->
          purchaseIn o >>= \p -> if May.owner v r.me p then Right unit else Left _.assistant.notForYou
      | otherwise -> Right unit
  notOwn o key = if textIn o key == Just r.me then Left _.assistant.ownCash else Right unit
  admin = if isAdmin v r.me then Right unit else Left _.assistant.onlyAdmins
  ready = case _ of
    Offered -> Right unit
    Lacking m -> Left \l -> Tell.lacking l m
    NotYours -> Left _.assistant.notForYou
  purchaseIn o = do
    n <- note _.assistant.unreadable (textIn o "purchase")
    note (\l -> l.assistant.notOpen n) (Array.find (\x -> x.purchase == n) v.money.purchases)
  parts = map \x -> w.assistant.part (name x.member) (w.amount x.amount)
  producerKnown i = if isNothing v.supply.written then Left _.assistant.olderRules else note (\l -> l.assistant.noProducer i) (Array.find (\k -> k.producer == i) (fromMaybe [] v.supply.written))
  reads :: ProducerRecord -> Array String
  reads x = Array.filter (_ /= "") [ x.about ] <> map (\e -> e.title <> ": " <> e.text) x.entries
  -- what somebody wishes: their words, and how much of what
  wish o = do
    wished <- note _.assistant.unreadable (o >>= Object.lookup "wish" >>= toObject)
    lines <- note _.assistant.unreadable (Object.lookup "lines" wished >>= decodeJson >>> hush)
    Right \offer -> Array.filter (_ /= "") [ fromMaybe "" (textIn wished "text") ]
      <> map (portion w (maybe [] _.goods (offer >>= offerOf v))) (lines :: Array Line)
