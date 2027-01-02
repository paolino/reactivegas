-- | Orders in a purchase that is by an offer: each says what they want, and
-- | pledges what it comes to; the buyer reads them all together.
module Reactivegas.Page.Orders
  ( about
  , against
  , notReached
  , beforeAccepting
  , beforePaying
  , changedSince
  , goneSaid
  , order
  , orderShown
  , openDraft
  , orders
  , readDraft
  , takeOut
  , takenAway
  , takesNow
  , tookIt
  , yourOrder
  ) where

import Prelude

import Data.Argonaut.Core (stringifyWithIndent)
import Data.Argonaut.Encode (encodeJson)
import Control.Alt ((<|>))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number as Number
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Data.Foldable (for_, sum, traverse_)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Reactivegas.Model (Buy, Good, Line, Offering, Purchase, View, at, buyOf, called, closing, costOf, covered, decided, isAdmin, offerOf, ordered, pledgedByOrder, producerCalled, questionsOn, seenBy, uneven, mostPaid)
import Reactivegas.Days (dayNamed, lastDay, toCome)
import Reactivegas.Page.Days (closedBy, closedWhy, dayPast)
import Reactivegas.Page.Html (Card, Html, button, cls, folded, line, lines, listed, longField, note, row, slot, strong, them, toOthers, tookIn, keyed, strongKeyed, typed)
import Reactivegas.Page.Offers (chosen, inBox, picker, quantityTyped)
import Reactivegas.Page.Opinions (thoughts)
import Reactivegas.Page.Part (Part(..), purchaseThing)
import Reactivegas.Page.Requests (wishesOf)
import Reactivegas.Page.State (Action(..), Handler, complain, failed, fresh, goTo, inView, money, sign, signUnless)
import Reactivegas.Past (dayOver)
import Reactivegas.Past as Past
import Reactivegas.Rules (ask)
import Reactivegas.Still as Still
import Reactivegas.Supply (asks, bare, boxesOf, linesOf, portion, quantity, quantityKey, totals, vatSaid)
import Reactivegas.Talk (decoded)
import Reactivegas.Words (Words)

-- | Whom it is from, by which offer, and the request it answers.
about :: forall m. Card -> Buy -> Array (Html m)
about c b =
  [ note
      ( maybe (w.supply.from producer) (w.supply.fromBy producer) b.offer
          <> maybe "" (\r -> if r == b.purchase then "" else " " <> w.supply.answers r) b.request
      )
  ]
    <> (if maybe false dayOver (b.offer >>= offerOf c.view >>= _.until) then [ note w.supply.daysOver ] else [])
    <> thoughts c b.producer
    <> case b.request >>= \r -> Array.find (\x -> x.request == r) c.view.supply.requests of
      Just r -> [ folded w.supply.wanted ((if takesNow b && not (Array.any (\x -> x.member == c.me) b.orders) then [ note w.supply.wantedHow ] else []) <> (if r.text == "" then [] else [ HH.p_ [ HH.text r.text ] ]) <> wishesOf c r) ]
      Nothing -> []
  where
  w = c.words
  producer = producerCalled c.view b.producer

-- | What the offer asks of a whole order, against what is ordered now: said, it
-- | refuses nothing and adds nothing to what each one pays.
against :: forall m. Card -> Purchase -> Buy -> Offering -> Array (Html m)
against c p b offer =
  halves <> if Array.null said then []
  else
    ( if Array.null going then []
      else
        [ note (if with == netOf offer b.orders then w.supply.against.orderedInAll (w.amount with) else w.supply.against.ordered (w.amount with) (w.amount (netOf offer b.orders))) ]
          <>
            if Array.length going == Array.length b.orders then []
            else map note (vatSaid w offer.goods [ w.supply.against.notCovered (w.amount (netOf offer going)) ])
    ) <> map note said
  where
  w = c.words
  -- what is ordered by all, accepted or not, and would leave a box not full
  halves = case Array.mapMaybe half (sums b.orders) of
    [] -> []
    some -> [ note (w.supply.against.halfBoxes (String.joinWith ", " some)) ]
  half (Tuple g n) = g.box >>= \box ->
    if Number.remainder n box == 0.0 then Nothing else Just (g.title <> " (" <> fromMaybe "" (boxesOf w g n) <> ")")
  with = sum (map _.cost b.costs)
  -- only what an accepted pledge covers goes to the producer
  going = Array.filter (covered c.view p <<< _.member) b.orders
  sums some = totals offer.goods (map _.lines some)
  said = vatSaid w offer.goods $ asks w w.amount offer.terms
    (if Array.null going then Nothing else Just { net: netOf offer going, full: fullBoxes offer going })

-- | The same in short, where a purchase is seen, voted on and ordered from: what
-- | is missing for the producer to take the order at all. It is known from the
-- | first moment, so it is said before anybody has ordered.
notReached :: forall m. Card -> Buy -> Offering -> Array (Html m)
notReached c b offer = map note $ Array.take asked $ vatSaid w offer.goods $ asks w w.amount offer.terms
  (Just { net: netOf offer b.orders, full: fullBoxes offer b.orders })
  where
  w = c.words
  asked = Array.length (Array.catMaybes [ offer.terms.minAmount, offer.terms.minBoxes ])

-- | The full boxes these orders make.
fullBoxes :: Offering -> Array { member :: String, lines :: Array Line } -> Number
fullBoxes offer some = sum (totals offer.goods (map _.lines some) <#> \(Tuple g n) -> maybe 0.0 (\box -> Number.floor (n / box)) g.box)

-- | What these orders come to without tax.
netOf :: Offering -> Array { member :: String, lines :: Array Line } -> Number
netOf offer some = sum (totals offer.goods (map _.lines some) <#> \(Tuple g n) -> Number.round (g.price * n / g.per))

stemOf :: Purchase -> String
stemOf p = "take " <> p.purchase

-- | Whether orders are taken now: the buyer takes them, and the last day is
-- | not over.
takesNow :: Buy -> Boolean
takesNow b = b.taking && maybe true toCome b.closes

-- | Said in place of the order one would write.
isClosed :: forall m. Card -> Buy -> Html m
isClosed c b = note (fromMaybe (closedBy c b) (closedWhy c b))

-- | The reader's order and the button that pledges what it comes to.
yourOrder :: forall m. Card -> Purchase -> Buy -> Offering -> Array (Html m)
yourOrder c p b offer
  | pledgedByOrder b = orderPledging c p b offer
  | otherwise = orderApart c p b offer

-- | What an order does not hold: the delivery, which the group shares by itself.
besides :: forall m. Card -> Buy -> Offering -> Array (Html m)
besides c b offer = case offer.terms.transport of
  Just cost | cost > 0.0 && maybe true (_ > netOf offer b.orders) offer.terms.freeFrom -> map note (vatSaid c.words offer.goods [ c.words.supply.besides (c.words.amount cost) ])
  _ -> []

-- | An order of the reader's that whoever takes care of the purchase refused or
-- | took out, if they have not ordered there since.
takenAway :: View -> String -> Buy -> Maybe { refused :: Boolean, buyer :: String }
takenAway v me b
  | b.buyer == me || not (Array.null (ordered b me)) = Nothing
  | otherwise = { refused: _, buyer: b.buyer } <<< _.refused <$> Array.last (Array.filter (\x -> x.purchase == b.purchase && x.to == 0.0) v.pledgesChanged)

goneSaid :: Card -> { refused :: Boolean, buyer :: String } -> String
goneSaid c gone = (if gone.refused then c.words.supply.refusedBy else c.words.supply.takenOutBy) (c.name gone.buyer)

-- | The reader's order where ordering is pledging: one button does both, and
-- | there is none when the account does not hold what the order comes to.
orderPledging :: forall m. Card -> Purchase -> Buy -> Offering -> Array (Html m)
orderPledging c p b offer =
  if me == "" then []
  else
    [ HH.p_ [ HH.strong_ [ HH.text w.supply.yourOrder ] ]
    , slot (if open && decided v (closing p.purchase) == Just "no" && not p.permitted && Array.null (questionsOn v (closing p.purchase)) then [ note w.supply.votedNo ] else [])
    -- before what was written in it, which would seem to stand
    , slot gone
    ]
      <> [ slot (if open && Array.null base && want == Right [] then lastTime c b offer stem else []) ]
      <> (if open then [ slot (picker c stem offer.goods base) ] else [ isClosed c b ] <> map read standing)
      <> maybe [] (\cents -> if cents > 0.0 then [ note (w.supply.total (w.amount cents)) ] else []) cost
      <> besides c b offer
      <> (if open then [ note (canCome w has (has - at me v.money.accounts)) ] else [])
      <> [ slot (if open && changed && not (Array.null standing) then [ note (w.supply.replaces (String.joinWith ", " (map (portion w offer.goods) standing))) ] else []) ]
      <> (if open then next else [])
      <> stands
      <> (if open then [ assisted c p b offer { lines: standing, canSpend: max 0.0 has } ] else [])
  where
  { st, me, name } = c
  v = c.view
  w = c.words
  stem = stemOf p
  standing = ordered b me
  wished = Object.lookup p.purchase v.wished
  base = maybe standing _.lines wished
  want = chosen c stem offer.goods base
  changed = want /= Right standing
  waits = Object.lookup me p.pending
  taken = Object.lookup me p.accepted
  -- what is pledged here already goes towards the order that takes its place
  before = fromMaybe 0.0 waits + fromMaybe 0.0 taken
  has = at me v.money.accounts + before
  open = takesNow b
  cost = case Object.lookup stem st.costs of
    Just typed | open, want == Right typed.lines -> Just typed.cost
    _
      | not open -> stood
      | Just asking <- wished, want == Right base -> Just asking.cost
      | changed -> Nothing
      | otherwise -> stood
  stood = map _.cost (Array.find (\x -> x.member == me) b.costs)
  read l = HH.p_ [ HH.text (portion w offer.goods l) ]
  sends = OrderPledging p { standing, cost: if want == Right [] then Just 0.0 else cost, none: false }
  sending = strongKeyed keys st sends
  next = case want of
    Left g -> [ row [ keyed keys st (Unwritten \x -> x.supply.problem.quantity g.title) w.supply.order ] ]
    Right [] | Array.null standing -> [ row [ keyed keys st (Unwritten _.supply.problem.nothingChosen) w.supply.order ] ]
    Right [] -> [ row [ keyed keys st sends w.supply.removeOrder ] ]
    Right _
      | not changed -> [ row [ button st (OrderPledging p { standing, cost: Just 0.0, none: true }) w.supply.removeOrder ] ]
      | otherwise -> case cost of
          Nothing -> [ row [ sending w.supply.order ] ]
          Just cents
            | cents > before && v.money.stalled -> [ note w.missing.fundNegative ]
            | cents > has -> [ note (w.supply.cannotOrder (w.amount has) (w.amount cents) <> " " <> more) ]
            | cents == 0.0 -> [ row [ sending w.supply.order ] ]
            | otherwise -> [ row [ sending ((if Array.null standing then w.supply.orderAndPledge else w.supply.orderAndChange) (w.amount cents)) ] ]
  -- how the order that is there stands with whoever takes care of it
  stands
    | isJust waits = [ note (if b.buyer == me then w.supply.waitsForYou else w.supply.waitsFor (name b.buyer)) ]
    | maybe false (_ > 0.0) taken = [ note (if b.buyer == me then w.supply.acceptedByYou else (if open then w.supply.acceptedBy else w.supply.acceptedAsItIs) (name b.buyer)) ]
    | otherwise = []
  gone
    | isJust waits || maybe false (_ > 0.0) taken = []
    | Just away <- takenAway v me b = [ note (goneSaid c away <> if open then " " <> w.supply.orderAgain else "") ]
    | otherwise = []
  -- nobody records their own cash
  more
    | not (isAdmin v me) = w.supply.moreCash
    | v.admins == [ me ] = w.supply.moreCashOnlyAdmin
    | otherwise = w.supply.moreCashAdmin
  keys = map (quantityKey stem <<< _.code) offer.goods

-- | The same order through an assistant: what it is given, and its answer, which
-- | goes in the boxes above and is signed from there as any order.
assisted :: forall m. Card -> Purchase -> Buy -> Offering -> { lines :: Array Line, canSpend :: Number } -> Html m
assisted { st, words: w } p b offer mine = folded w.supply.withAssistant
  [ note w.supply.assistantDoes
  , note w.supply.assistantSees
  , row
      [ case st.orderForAi of
          Just how -> button st (Copy _.supply.copiedForAssistant (how <> "\n" <> shown)) w.supply.copyForAssistant
          Nothing -> HH.a [ cls "button", HP.href "order-for-ai.txt", HP.target "_blank" ] [ HH.text w.supply.copyForAssistant ]
      ]
  , longField st (answerOf p) w.supply.assistantAnswer
  , row [ button st (if String.trim (typed st (answerOf p)) == "" then Unwritten _.supply.problem.paste else ReadDraft p) w.supply.fillOrder ]
  ]
  where
  shown = stringifyWithIndent 1 $ bare $ encodeJson
    { purchase: p.purchase
    , lastDay: map (lastDay w.code) b.closes
    , arrives: b.arrives
    , terms: offer.terms
    , note: offer.note
    , goods: offer.goods
    , ordered: mine.lines
    , canSpend: mine.canSpend
    }

answerOf :: Purchase -> String
answerOf p = "assistant " <> stemOf p

-- | Put the order of an assistant's answer in the boxes. It is the whole order:
-- | what it does not name is emptied. Nothing is signed.
readDraft :: forall o m. MonadAff m => Purchase -> Handler o m
readDraft p = do
  text <- H.gets \st -> typed st (answerOf p)
  orderIn text \name lines ->
    if name /= p.purchase then complain \w -> w.supply.otherPurchase name
    else fill p.purchase lines

-- | The same for a draft that came in a link: the order it is for is opened.
openDraft :: forall o m. MonadAff m => String -> Handler o m
openDraft text = orderIn text \name lines -> do
  goTo Purchases (purchaseThing name "order")
  fill name lines

-- | The one order a draft holds, or why there is none.
orderIn :: forall o m. MonadAff m => String -> (String -> Array Line -> Handler o m) -> Handler o m
orderIn text go = do
  r <- liftAff (ask (encodeJson { ask: "drafted", text }))
  case r >>= decoded of
    Left _ -> complain _.supply.notADraft
    Right (draft :: { steps :: Array { data :: Maybe { t :: String, purchase :: Maybe String, lines :: Maybe (Array Line) } } }) ->
      case Array.filter (\e -> e.t == "order") (Array.mapMaybe _."data" draft.steps) of
        [ { purchase: Just name, lines: Just lines } ] -> go name lines
        _ -> complain _.supply.noOrderThere

-- | Write these lines, and nothing else, in the boxes of the order.
fill :: forall o m. MonadAff m => String -> Array Line -> Handler o m
fill name lines = do
  st <- H.get
  inView >>= traverse_ \entry -> case found =<< st.loaded of
    Nothing -> complain _.changed.gone
    Just { v, p, b, offer } -> case Array.filter (\x -> not (Array.any (\g -> g.code == x.code) offer.goods)) lines of
      [] -> do
        H.modify_ \s -> s { inputs = Object.delete (answerOf p) s.inputs }
        quantityTyped (stemOf p) offer.goods (fromMaybe (ordered b entry.identity) (map _.lines (Object.lookup name v.wished)))
          (Object.fromFoldable (map (boxed st.words p) offer.goods))
        H.modify_ _ { noted = Just { refused: false, what: if Array.null lines then _.supply.emptied else _.supply.filled } }
      unknown -> complain \w -> w.supply.unknownCodes (String.joinWith ", " (map _.code unknown))
  where
  found l = do
    p <- Array.find (\x -> x.purchase == name) l.view.money.purchases
    b <- buyOf l.view name
    offer <- offerOf l.view =<< b.offer
    if takesNow b then Just { v: l.view, p, b, offer } else Nothing
  boxed w p g = Tuple (quantityKey (stemOf p) g.code)
    (maybe "" (inBox w g <<< _.quantity) (Array.find (\x -> x.code == g.code) lines))

-- | What the reader ordered the last time something was bought from this producer,
-- | in the purchase of the same name if there was one,
-- | and a button that writes it in the boxes: they sign it, or not, as any order.
-- | A code can be that of another good in another offer: only what has the same
-- | code, the same name and the same measure is the same.
lastTime :: forall m. Card -> Buy -> Offering -> String -> Array (Html m)
lastTime c b offer stem = case Array.last (Array.filter (\was -> was.purchase == b.purchase) before) <|> Array.last before of
  Nothing -> []
  Just was ->
    let
      again = Array.mapMaybe (\l -> map (\g -> Tuple (quantityKey stem g.code) (inBox w g l.quantity)) (same was.goods l.code)) was.lines
      gone = Array.filter (isNothing <<< same was.goods <<< _.code) was.lines
      said = String.joinWith ", " <<< map (portion w was.goods)
    in
      [ note (w.supply.lastTime was.purchase (said was.lines)) ]
        <> (if Array.null gone then [] else [ note (w.supply.notOffered (said gone)) ])
        <> (if Array.null again then [] else [ row [ button c.st (Quantity stem offer.goods [] (Object.fromFoldable again)) w.supply.sameAgain ] ])
  where
  w = c.words
  before = Array.mapMaybe mine c.view.over
  mine o = do
    of' <- o.of
    lines <- map _.lines (Array.find (\x -> x.member == c.me) of'.orders)
    goods <- map _.goods (of'.offer >>= offerOf c.view)
    if of'.producer == b.producer && not (Array.null lines) then Just { purchase: o.purchase, lines, goods } else Nothing
  same goods code = do
    then' <- Array.find (\g -> g.code == code) goods
    Array.find (\g -> g.code == code && g.title == then'.title && g.measure == then'.measure) offer.goods

-- | Whoever takes care of the purchase gives back the money of an order they
-- | accepted, and the order goes with it.
takeOut :: forall m. Card -> Purchase -> String -> Number -> Html m
takeOut { st, words: w, name, reader, view } p member pledged = row
  [ button st
      ( SignShown (Still.accepted { name, reader } p.purchase member pledged (maybe 0.0 (\b -> costOf b member) (buyOf view p.purchase)))
          (\l -> if member == reader then l.supply.tookOutYours (l.amount pledged) else l.supply.tookOut (name member) (l.amount pledged))
          (money (encodeJson { t: "correctPledge", member, purchase: p.purchase, amount: 0.0 }))
      )
      (w.supply.takeOut (w.amount pledged))
  ]

-- | The same in a purchase opened when the order and its pledge were signed
-- | apart.
orderApart :: forall m. Card -> Purchase -> Buy -> Offering -> Array (Html m)
orderApart c p b offer =
  if me == "" then []
  else
    [ HH.p_ [ HH.strong_ [ HH.text w.supply.yourOrder ] ] ]
      <> (if open then [ choosing ] else [ isClosed c b ] <> map read standing)
      <> maybe [] (\cents -> if cents > 0.0 then [ note (w.supply.total (w.amount cents)) ] else []) cost
      <> besides c b offer
      <> (if open then [ note (canCome w has (has - at me v.money.accounts)) ] else [])
      <> what
      <> asked
  where
  { st, me, name } = c
  v = c.view
  w = c.words
  stem = stemOf p
  standing = ordered b me
  -- the order starts from what was written in the request, if anything was
  wished = Object.lookup p.purchase v.wished
  base = maybe standing _.lines wished
  want = chosen c stem offer.goods base
  changed = want /= Right standing
  pending = Object.lookup me p.pending
  has = at me v.money.accounts + fromMaybe 0.0 pending
  open = takesNow b
  cost = case Object.lookup stem st.costs of
    Just typed | open, want == Right typed.lines -> Just typed.cost
    _
      | not open -> stood
      | Just asking <- wished, want == Right base -> Just asking.cost
      | changed -> Nothing
      | otherwise -> stood
  stood = map _.cost (Array.find (\x -> x.member == me) b.costs)
  choosing = slot (picker c stem offer.goods base)
  read l = HH.p_ [ HH.text (portion w offer.goods l) ]
  -- an order without its money is not asked for: its owner is told so
  asked =
    if Array.null standing || changed || covered v p me || settles then []
    else [ note (if b.buyer == me then w.supply.notAskedOwn else w.supply.notAsked (them c b.buyer)) ]
  taken = Object.lookup me p.accepted
  -- the buyer finds the buttons that put their own pledge right just below
  settles = b.buyer == me && not changed && Array.any (\x -> x.member == me) (uneven v p)
  -- a pledge given back is said so beside the order it leaves uncovered; with
  -- no order, below in the purchase
  already amount
    -- where a pledge is the most one pays its member changes it, just below
    | mostPaid v.rules.config = note ((if dayPast b then w.supply.pledgeIs else w.supply.pledgeApart) (w.amount amount))
    | amount /= 0.0 = note (if b.buyer == me then w.supply.acceptedYourOwn (w.amount amount) else w.supply.acceptedAlready (name b.buyer) (w.amount amount))
    | Array.null standing = HH.text ""
    | otherwise = note (if b.buyer == me then w.purchase.gaveBackOwn else w.purchase.gaveBack (name b.buyer))
  what = if dayPast b then before else case want of
    Left g -> [ row [ keyed keys st (Unwritten \x -> x.supply.problem.quantity g.title) w.supply.order ] ]
    Right [] | Array.null standing ->
      maybe [] (\amount -> if amount > 0.0 then [ already amount ] else []) taken
        <> (if open then [ row [ keyed keys st (Unwritten _.supply.problem.nothingChosen) w.supply.order ] ] else [])
    Right [] -> [ row [ keyed keys st (Order p true) w.supply.removeOrder ] ]
    Right _ -> case cost, taken of
      Nothing, _ -> [ row [ strongKeyed keys st (Order p true) w.supply.order ] ]
      Just cents, Just amount ->
        (if amount == cents || settles then [] else [ already amount ])
          <> (if changed then [ row [ strongKeyed keys st (Order p false) w.supply.order ] ] else [])
      Just cents, Nothing
        | v.money.stalled || cents == 0.0 -> if changed then [ row [ strongKeyed keys st (Order p false) w.supply.order ] ] else []
        | cents > has -> [ note (w.supply.short (w.amount has) (w.amount cents)) ]
            <> (if changed then [ row [ strongKeyed keys st (Order p false) w.supply.orderOnly ] ] else [])
        | changed || pending /= Just cents ->
            [ row [ strongKeyed keys st (Order p true) ((if isJust pending then w.supply.orderAndChange else w.supply.orderAndPledge) (w.amount cents)) ] ]
        | otherwise -> []
  -- once the last day is over there is nothing to press: what is there is said
  before = case taken of
    Just amount | stood /= Just amount && not settles -> [ already amount ]
    _ -> []
  keys = map (quantityKey stem <<< _.code) offer.goods

-- | A pledge that is not what its member's order comes to.
apart :: Card -> { member :: String, cost :: Number, pledged :: Number } -> String
apart { words: w, name, reader } x
  | x.cost == 0.0 =
      if x.member == reader then w.supply.orderGoneYours (w.amount x.pledged)
      else w.supply.orderGone (name x.member) (w.amount x.pledged)
  | x.member == reader = w.supply.orderChangedYours (w.amount x.cost) (w.amount x.pledged)
  | otherwise = w.supply.orderChanged (name x.member) (w.amount x.cost) (w.amount x.pledged)

-- | What the buyer should know before accepting a pledge: the order it is of,
-- | or that it is not what the order comes to.
beforeAccepting :: forall m. Card -> Purchase -> String -> Number -> Array (Html m)
beforeAccepting c p member pledged = case buyOf c.view p.purchase of
  Just b | pledgedByOrder b, Just offer <- b.offer >>= offerOf c.view -> if c.me /= p.referente then [] else map (\l -> HH.p [ cls "note took" ] [ HH.text (portion c.words offer.goods l) ]) (ordered b member)
  Just b | isJust b.offer, costOf b member /= pledged -> [ note (apart c { member, cost: costOf b member, pledged }) ]
  _ -> []

-- | Whose order the producer is not asked for, beside the button that pays.
beforePaying :: forall m. Card -> Purchase -> Array (Html m)
beforePaying c p = case buyOf c.view p.purchase of
  Just b | isJust b.offer ->
    let
      left = Array.filter (not <<< covered c.view p) (map _.member b.orders)
    in
      ( if Array.null left then [] else [ note (c.words.supply.leftOut (listed c left)) ] )
        <> delivery b
  _ -> []
  where
  -- who pays the producer pays the delivery too, out of the group's books
  delivery b = case b.offer >>= offerOf c.view of
    Just offer | told <- besides c b offer, not (Array.null told) -> told <> [ note c.words.supply.besidesPaid ]
    _ -> []

-- | The accepted pledges that are not what the order comes to, and that nobody
-- | set so: said to everybody, and put right by the buyer with one button.
changedSince :: forall m. Card -> Purchase -> Array (Html m)
changedSince c p = uneven c.view p <#> \x ->
  let
    closed = buyOf c.view p.purchase >>= \b -> if dayPast b then closedWhy c b else Nothing
    enough = at x.member c.view.money.accounts + x.pledged >= x.cost
    settle amount done = SignShown (Still.accepted { name, reader } p.purchase x.member x.pledged x.cost) done
      (money (encodeJson { t: "correctPledge", member: x.member, purchase: p.purchase, amount }))
    -- some share the delivery out: more than the order can stay pledged. Less
    -- cannot: the rest would be paid outside the group's books
    asItIs
      | x.pledged > x.cost = Just $ button st (settle x.pledged \l -> l.supply.keptIt (l.amount x.pledged)) (w.supply.keepIt (w.amount x.pledged))
      | x.pledged > 0.0 = if enough then Nothing else Just $ button st (settle 0.0 _.supply.leftOutSo) w.supply.leaveOut
      | otherwise = Just $ button st (settle x.pledged _.supply.leftOutSo) w.supply.leaveOut
    short = if enough then "" else " " <> w.supply.accountShort
  in
    HH.div_
      ( [ HH.p_ [ HH.text (apart c { member: x.member, cost: x.cost, pledged: x.pledged } <> short) ] ]
          <>
            if me /= p.referente then []
            -- one's own is put right only while the last day is to come
            else if x.member == me && isJust closed then map note (Array.fromFoldable closed)
            else
              [ row
                  ( ( if not enough then []
                      else [ strong st (settle x.cost \w' -> if x.member == reader then w'.done.yoursChanged (w'.amount x.cost) else w'.done.pledgeChanged (w'.amount x.cost) (name x.member)) (if x.cost == 0.0 then w.supply.giveBack (w.amount x.pledged) else w.supply.pledgeNow (w.amount x.cost)) ]
                    )
                      <> Array.fromFoldable asItIs
                  )
              ]
      )
  where
  { st, me, name, reader } = c
  w = c.words

-- | All the orders: what to ask the producer for, which is what an accepted
-- | pledge covers, and what each one takes.
orders :: forall m. Card -> Purchase -> Buy -> Offering -> Html m
orders c p b offer = HH.div_ $
  if Array.null b.orders then [ note w.supply.nobodyOrdered ] <> taking
  else
    (if Array.null left then [] else [ HH.p_ [ HH.text c.words.supply.against.toAsk ] ]) <>
    [ HH.ul [ cls "past" ] $ sums <#> \(Tuple g n) ->
        HH.li_
          [ HH.span [ cls "what" ] [ HH.text g.title ]
          -- how much first: what it makes of a box is read after
          , HH.span [ cls "note" ] [ HH.text (quantity w g.measure n) ]
          , HH.span [ cls "note boxes" ] [ HH.text (fromMaybe "" (boxesOf w g n)) ]
          ]
    ]
      <> (if Array.null left then [] else [ note (w.supply.leftOut (listed c (map _.member left))) ])
      <> Array.concatMap each b.orders
      <>
        ( if Array.null paidFor then []
          else
            [ row
                [ button st (Copy _.supply.listCopied list) w.supply.copyList
                , button st (Copy _.supply.sharesCopied shares) w.supply.copyShares
                ]
            ]
        )
      <> taking
  where
  { st, me, name } = c
  w = c.words
  { yes: paidFor, no: left } = Array.partition (covered c.view p <<< _.member) b.orders
  sums = totals offer.goods (map _.lines paidFor)
  each x =
    let
      pledged = fromMaybe 0.0 (Object.lookup x.member (Object.union p.accepted p.pending))
      cost = costOf b x.member
    in
      [ HH.p_ [ HH.text (w.supply.whoOrdered (name x.member) (w.amount cost) <> if pledged == cost then "" else " (" <> w.supply.pledgedInstead (w.amount pledged) <> ")") ] ]
        <> map (\l -> HH.p [ cls "note took" ] [ HH.text (portion w offer.goods l) ]) x.lines
  -- once the last day is over a later one comes first, and it is said here,
  -- where whoever wants to take orders again is sent
  taking =
    if me /= b.buyer then []
    else if dayPast b then [ note w.days.moveFirst, lines st [ line (purchaseThing b.purchase "until") w.days.lastTitle "" "" ] ]
    else
      [ row
          [ if b.taking then button st (Sign _.supply.stopped (event "stopOrders")) w.supply.stop
            else button st (Sign _.supply.taking (event "takeOrders")) w.supply.take
          ]
      ]
  event t = money (encodeJson { t, purchase: b.purchase })
  list = String.joinWith "\n" $ sums <#> \(Tuple g n) ->
    (if g.code == g.title then "" else g.code <> "  ") <> g.title <> ": " <> quantity w g.measure n
  shares = sharesText w p.purchase b.arrives (map (\x -> { who: toOthers c x.member, took: map (portion w offer.goods) x.lines }) paidFor)

-- | Who takes what, to be sent to the group when the goods arrive.
sharesText :: Words -> String -> Maybe String -> Array { who :: String, took :: Array String } -> String
sharesText w purchase arrives each = String.joinWith "\n" ([ purchase ] <> arrival w arrives <> map (\x -> x.who <> ": " <> String.joinWith ", " x.took) each)

-- | The day the goods arrive, where it was said.
arrival :: Words -> Maybe String -> Array String
arrival w = maybe [] \day -> [ w.days.arrival (dayNamed w.code day) ]

-- | Sign the order the fields say, where that is pledging: only over the order
-- | the button was drawn on, and only for the amount it said.
orderShown :: forall o m. MonadAff m => Purchase -> { standing :: Array Line, cost :: Maybe Number, none :: Boolean } -> Handler o m
orderShown p shown = fresh \l -> do
  st <- H.get
  inView >>= traverse_ \entry -> do
    let
      still = Still.ordering { name: called (seenBy entry.identity st.names), reader: entry.identity } p.purchase shown.standing
    case still l.view, buyOf l.view p.purchase >>= \b -> Tuple b <$> (b.offer >>= offerOf l.view) of
      Just why, _ -> complain why
      _, Just (Tuple b offer) -> do
        let base = maybe shown.standing _.lines (Object.lookup p.purchase l.view.wished)
        -- taking it away asks for no quantity to be written
        case if shown.none then Right [] else linesOf st.inputs stem offer.goods base of
          Left g -> complain \w -> w.supply.problem.quantity g.title
          Right lines
            | not b.taking -> complain _.refusals.ordersStopped
            | not (takesNow b) -> complain _.refusals.ordersClosed
            | otherwise -> liftAff (ask (encodeJson { ask: "cost", goods: map (bare <<< encodeJson) offer.goods, lines })) >>= case _ of
                Left t -> failed t
                Right json -> case decoded json of
                  Left t -> failed t
                  Right (cents :: Number)
                    | Just cents /= shown.cost -> do
                        H.modify_ \s -> s { costs = Object.insert stem { lines, cost: cents } s.costs }
                        complain \w -> w.supply.comesTo (w.amount cents)
                    | otherwise -> do
                        signUnless (still <<< _.view)
                          (\w -> if Array.null lines then w.supply.orderBack else if cents == 0.0 then w.supply.ordered else w.supply.orderedPledged (w.amount cents))
                          (money (encodeJson { t: "order", purchase: p.purchase, lines }))
                        written stem offer.goods
      _, _ -> complain _.changed.gone
  where
  stem = stemOf p

-- | What was written is in the order now, unless it was refused.
written :: forall o m. MonadAff m => String -> Array Good -> Handler o m
written stem goods = do
  after <- H.get
  when (isNothing after.trouble) $
    H.modify_ \s -> s { costs = Object.delete stem s.costs, inputs = Array.foldr (Object.delete <<< quantityKey stem <<< _.code) s.inputs goods }

-- | The same in a purchase opened when the order and its pledge were signed
-- | apart: pledges what it comes to if asked. The two are separate actions: the
-- | order stays when the pledge is refused.
order :: forall o m. MonadAff m => Purchase -> Boolean -> Handler o m
order p pledging = fresh \l -> do
  st <- H.get
  inView >>= traverse_ \entry -> case buyOf l.view p.purchase of
    Just b | Just offer <- b.offer >>= offerOf l.view -> do
      let
        me = entry.identity
        standing = ordered b me
        base = maybe standing _.lines (Object.lookup p.purchase l.view.wished)
      case linesOf st.inputs stem offer.goods base of
        Left g -> complain \w -> w.supply.problem.quantity g.title
        Right lines
          | lines /= standing && not b.taking -> complain _.refusals.ordersStopped
          | lines /= standing && not (takesNow b) -> complain _.refusals.ordersClosed
          | otherwise -> liftAff (ask (encodeJson { ask: "cost", goods: map (bare <<< encodeJson) offer.goods, lines })) >>= case _ of
              Left t -> failed t
              Right json -> case decoded json of
                Left t -> failed t

                Right (cents :: Number) -> do
                  when (lines /= standing) do
                    sign (ordering (called (seenBy me st.names)) (b.buyer == me || mostPaid l.view.rules.config) b (Array.null lines) cents (Object.lookup me (acceptedIn l.view)))
                      (money (encodeJson { t: "order", purchase: p.purchase, lines }))
                  written stem offer.goods
                  after <- H.get
                  when (isNothing after.trouble && pledging) (pledge me cents (lines /= standing))
    _ -> complain _.changed.gone
  where
  stem = stemOf p

  acceptedIn v = maybe Object.empty _.accepted (Array.find (\x -> x.purchase == p.purchase) v.money.purchases)
  -- a pledge the buyer accepted does not follow the order: its owner is told, and
  -- who changes it, they or the buyer
  ordering name own b none cents taken w = case taken of
    Just amount | amount > 0.0 && amount /= cents ->
      if none then (if own then w.supply.noOrderPledgedOwn else w.supply.noOrderPledged (name b.buyer)) (w.amount amount)
      else (if own then w.supply.orderedPledgeStaysOwn else w.supply.orderedPledgeStays (name b.buyer)) (w.amount amount)
    _ -> if none then w.supply.noOrder else w.supply.ordered
  pledge me cents again = do
    now <- H.gets _.loaded
    for_ (now >>= \l -> Array.find (\x -> x.purchase == p.purchase) l.view.money.purchases) \there -> do
      let
        done w = if cents == 0.0 then w.supply.noOrder else w.supply.orderedPledged (w.amount cents)
        signing = sign done <<< money
      case Object.lookup me there.pending, Object.lookup me there.accepted of
        Just before, _ | before /= cents -> signing (encodeJson { t: "correctPledge", member: me, purchase: p.purchase, amount: cents })
        Nothing, Nothing | cents > 0.0 -> signing (encodeJson { t: "pledge", member: me, purchase: p.purchase, amount: cents })
        _, _ -> pure unit
      after <- H.get
      for_ after.trouble \why -> when again $ complain \w -> w.supply.notPledged (why w)

-- | What there is to do with a purchase that was paid: know when to come for
-- | the goods, and say who takes what.
tookIt :: forall m. Card -> Past.Over -> Array (Html m)
tookIt c o =
  if isJust o.why then []
  else map note (arrival c.words arrives)
    <> if Array.null each then [] else [ row [ button c.st (Copy _.supply.sharesCopied (sharesText c.words o.purchase arrives each)) c.words.supply.copyShares ], note c.words.supply.sharesAsOrdered ]
      <> if o.buyer == c.me && isJust arrives then [ note c.words.supply.sayArrived ] else []
  where
  arrives = o.of >>= _.arrives
  each = Array.filter (not <<< Array.null <<< _.took) (map (\s -> { who: toOthers c s.member, took: tookIn (portion c.words) c o s.member }) o.shares)

-- | How much an order can come to: what is pledged here already, and what is
-- | left on the account.
canCome :: Words -> Number -> Number -> String
canCome w has pledged =
  if pledged > 0.0 then w.supply.canPledgeMore (w.amount pledged) (w.amount (max 0.0 (has - pledged))) (w.amount (max 0.0 has))
  else w.supply.canPledge (w.amount (max 0.0 has))
