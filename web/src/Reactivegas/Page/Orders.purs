-- | Orders in a purchase that is by an offer: each says what they want, and
-- | pledges what it comes to; the buyer reads them all together.
module Reactivegas.Page.Orders
  ( about
  , against
  , beforeAccepting
  , beforePaying
  , changedSince
  , order
  , orders
  , tookIt
  , yourOrder
  ) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number as Number
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Data.Foldable (for_, sum, traverse_)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Reactivegas.Model (Buy, Offering, Purchase, at, buyOf, called, costOf, covered, offerOf, ordered, seenBy, uneven)
import Reactivegas.Page.Html (Card, Html, button, cls, folded, listed, note, reading, row, slot, strong, them)
import Reactivegas.Page.Offers (chosen, picker)
import Reactivegas.Page.Requests (wishesOf)
import Reactivegas.Page.State (Action(..), Handler, complain, failed, fresh, inView, money, sign)
import Reactivegas.Past (dayOver)
import Reactivegas.Past as Past
import Reactivegas.Rules (ask)
import Reactivegas.Still as Still
import Reactivegas.Supply (bare, boxesOf, linesOf, portion, quantity, totals)
import Reactivegas.Talk (decoded)

-- | Whom it is from, by which offer, and the request it answers.
about :: forall m. Card -> Buy -> Array (Html m)
about c b =
  [ note
      ( maybe (w.supply.from b.producer) (w.supply.fromBy b.producer) b.offer
          <> maybe "" (\r -> if r == b.purchase then "" else " " <> w.supply.answers r) b.request
      )
  ]
    <> (if maybe false dayOver (b.offer >>= offerOf c.view >>= _.until) then [ note w.supply.daysOver ] else [])
    <> case b.request >>= \r -> Array.find (\x -> x.request == r) c.view.supply.requests of
      Just r -> [ folded w.supply.wanted ((if r.text == "" then [] else [ HH.p_ [ HH.text r.text ] ]) <> wishesOf c r) ]
      Nothing -> []
  where
  w = c.words

-- | What the offer asks of a whole order, against what is ordered now: said, it
-- | refuses nothing and adds nothing to what each one pays.
against :: forall m. Card -> Purchase -> Buy -> Offering -> Array (Html m)
against c p b offer =
  if Array.null said then []
  else
    [ note (w.supply.against.ordered (w.amount with) (w.amount net)) ]
      <> (if Array.all (covered c.view p <<< _.member) b.orders then [] else [ note w.supply.against.notCovered ])
      <> map note said
  where
  w = c.words
  t = offer.terms
  with = sum (map _.cost b.costs)
  sums = totals offer.goods (map _.lines b.orders)
  net = sum (sums <#> \(Tuple g n) -> Number.round (g.price * n / g.per))
  full = sum (sums <#> \(Tuple g n) -> maybe 0.0 (\box -> Number.floor (n / box)) g.box)
  whether reached = if reached then w.supply.against.reached else w.supply.against.notReached
  said = Array.catMaybes
    [ t.minAmount <#> \least -> w.supply.against.least (w.amount least) <> " " <>
        if net >= least then w.supply.against.reached else w.supply.against.short (w.amount (least - net))
    , t.minBoxes <#> \least ->
        w.supply.against.boxes (show (Int.round least)) (show (Int.round full)) <> " " <> whether (full >= least)
    , t.freeFrom <#> \from -> w.supply.against.freeFrom (w.amount from) <> " " <> whether (net >= from)
    , t.transport <#> \cost -> w.supply.against.delivery (w.amount cost)
    , if isJust t.transport && maybe true (net < _) t.freeFrom then Just w.supply.against.share else Nothing
    ]

stemOf :: Purchase -> String
stemOf p = "take " <> p.purchase

-- | The reader's order and the button that pledges what it comes to.
yourOrder :: forall m. Card -> Purchase -> Buy -> Offering -> Array (Html m)
yourOrder c p b offer =
  if me == "" then []
  else
    [ HH.p_ [ HH.strong_ [ HH.text w.supply.yourOrder ] ] ]
      <> (if b.taking then [ choosing ] else [ note w.supply.ordersClosed ] <> map read standing)
      <> maybe [] (\cents -> if cents > 0.0 then [ note (w.supply.total (w.amount cents)) ] else []) cost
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
  cost = case Object.lookup stem st.costs of
    Just cents -> Just cents
    Nothing
      | Just asking <- wished, want == Right base -> Just asking.cost
      | changed -> Nothing
      | otherwise -> map _.cost (Array.find (\x -> x.member == me) b.costs)
  choosing = slot (picker c stem offer.goods base)
  read l = HH.p_ [ HH.text (portion w offer.goods l) ]
  -- an order without its money is not asked for: its owner is told so
  asked =
    if Array.null standing || changed || covered v p me then []
    else [ note (w.supply.notAsked (them c b.buyer)) ]
  taken = Object.lookup me p.accepted
  -- a pledge given back is said so beside the order it leaves uncovered; with
  -- no order, below in the purchase
  already amount
    | amount /= 0.0 = note (if b.buyer == me then w.supply.acceptedYourOwn (w.amount amount) else w.supply.acceptedAlready (name b.buyer) (w.amount amount))
    | Array.null standing = HH.text ""
    | otherwise = note (if b.buyer == me then w.purchase.gaveBackOwn else w.purchase.gaveBack (name b.buyer))
  what = case want of
    Left g -> [ row [ button st (Unwritten \x -> x.supply.problem.quantity g.title) w.supply.order ] ]
    Right [] | Array.null standing ->
      maybe [] (\amount -> if amount > 0.0 then [ already amount ] else []) taken
        <> (if b.taking then [ row [ button st (Unwritten _.supply.problem.nothingChosen) w.supply.order ] ] else [])
    Right [] -> [ row [ button st (Order p true) w.supply.removeOrder ] ]
    Right _ -> case cost, taken of
      Nothing, _ -> [ row [ strong st (Order p true) w.supply.order ] ]
      Just cents, Just amount ->
        (if amount == cents then [] else [ already amount ])
          <> (if changed then [ row [ strong st (Order p false) w.supply.order ] ] else [])
      Just cents, Nothing
        | v.money.stalled || cents == 0.0 -> if changed then [ row [ strong st (Order p false) w.supply.order ] ] else []
        | cents > has -> [ note (w.supply.short (w.amount has) (w.amount cents)) ]
            <> (if changed then [ row [ strong st (Order p false) w.supply.orderOnly ] ] else [])
        | changed || pending /= Just cents ->
            [ row [ strong st (Order p true) ((if isJust pending then w.supply.orderAndChange else w.supply.orderAndPledge) (w.amount cents)) ] ]
        | otherwise -> []

-- | A pledge that is not what its member's order comes to.
apart :: Card -> { member :: String, cost :: Number, pledged :: Number } -> String
apart { words: w, name, reader } x
  | x.cost == 0.0 =
      if x.member == reader then w.supply.orderGoneYours (w.amount x.pledged)
      else w.supply.orderGone (name x.member) (w.amount x.pledged)
  | x.member == reader = w.supply.orderChangedYours (w.amount x.cost) (w.amount x.pledged)
  | otherwise = w.supply.orderChanged (name x.member) (w.amount x.cost) (w.amount x.pledged)

-- | What the buyer should know before accepting a pledge that is not what the
-- | order comes to.
beforeAccepting :: forall m. Card -> Purchase -> String -> Number -> Array (Html m)
beforeAccepting c p member pledged = case buyOf c.view p.purchase of
  Just b | isJust b.offer, costOf b member /= pledged -> [ note (apart c { member, cost: costOf b member, pledged }) ]
  _ -> []

-- | Whose order the producer is not asked for, and whose own pledge is less than
-- | their order, beside the button that pays. What another pledged beyond their
-- | order does not cover it.
beforePaying :: forall m. Card -> Purchase -> Array (Html m)
beforePaying c p = case buyOf c.view p.purchase of
  Just b | isJust b.offer ->
    let
      { yes: asked, no: left } = Array.partition (covered c.view p) (map _.member b.orders)
      lacks x = costOf b x - at x p.accepted
      partly = Array.filter (\x -> lacks x > 0.0) asked
    in
      (if Array.null left then [] else [ note (c.words.supply.leftOut (listed c left)) ])
        <> if Array.null partly then [] else [ note (c.words.supply.notCovered (c.words.amount (sum (map lacks partly))) (listed c partly)) ]
  _ -> []

-- | The accepted pledges that are not what the order comes to, and that nobody
-- | set so: said to everybody, and put right by the buyer with one button.
changedSince :: forall m. Card -> Purchase -> Array (Html m)
changedSince c p = uneven c.view p <#> \x ->
  let
    enough = at x.member c.view.money.accounts + x.pledged >= x.cost
    settle amount done = SignShown (Still.accepted { name, reader } p.purchase x.member x.pledged x.cost) done
      (money (encodeJson { t: "correctPledge", member: x.member, purchase: p.purchase, amount }))
    -- some share the delivery out, or make up what is missing: what leaving the
    -- pledge as it is does with the order
    asItIs
      | x.pledged > x.cost = button st (settle x.pledged \l -> l.supply.keptIt (l.amount x.pledged)) (w.supply.keepIt (w.amount x.pledged))
      | x.pledged > 0.0 = button st (settle x.pledged \l -> l.supply.orderedAnyway (l.amount (x.cost - x.pledged))) (w.supply.orderAnyway (w.amount x.pledged))
      | otherwise = button st (settle x.pledged _.supply.leftOutSo) w.supply.leaveOut
    short = if enough then "" else " " <> w.supply.accountShort
  in
    HH.div_
      ( [ HH.p_ [ HH.text (apart c { member: x.member, cost: x.cost, pledged: x.pledged } <> short) ] ]
          <>
            if me /= p.referente then []
            else
              [ row
                  ( ( if not enough then []
                      else [ strong st (settle x.cost \w' -> if x.member == reader then w'.done.yoursChanged (w'.amount x.cost) else w'.done.pledgeChanged (w'.amount x.cost) (name x.member)) (if x.cost == 0.0 then w.supply.giveBack (w.amount x.pledged) else w.supply.pledgeNow (w.amount x.cost)) ]
                    )
                      <> [ asItIs ]
                  )
              ]
      )
  where
  { st, me, name, reader } = c
  w = c.words

-- | All the orders: what to ask the producer for, which is what an accepted
-- | pledge covers, and what each one takes.
orders :: forall m. Card -> Purchase -> Buy -> Offering -> Html m
orders c p b offer = folded w.supply.overview $
  if Array.null b.orders then [ note w.supply.nobodyOrdered ] <> taking
  else
    [ HH.ul [ cls "past" ] $ sums <#> \(Tuple g n) ->
        HH.li_
          [ HH.span [ cls "what" ] [ HH.text g.title ]
          , HH.span [ cls "note" ] [ HH.text (fromMaybe "" (boxesOf w g n)) ]
          , HH.span [ cls "amount" ] [ HH.text (quantity w g.measure n) ]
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
  taking =
    if me /= b.buyer then []
    else
      [ row
          [ if b.taking then button st (Sign _.supply.stopped (event "stopOrders")) w.supply.stop
            else button st (Sign _.supply.taking (event "takeOrders")) w.supply.take
          ]
      ]
  event t = money (encodeJson { t, purchase: b.purchase })
  list = String.joinWith "\n" $ sums <#> \(Tuple g n) ->
    (if g.code == g.title then "" else g.code <> "  ") <> g.title <> ": " <> quantity w g.measure n
  shares = sharesText p.purchase (map (\x -> { who: name x.member, took: map (portion w offer.goods) x.lines }) paidFor)

-- | Who takes what, to be sent to the group when the goods arrive.
sharesText :: String -> Array { who :: String, took :: Array String } -> String
sharesText purchase each = String.joinWith "\n" ([ purchase ] <> map (\x -> x.who <> ": " <> String.joinWith ", " x.took) each)

-- | Sign the order the fields say, and pledge what it comes to if asked. The
-- | two are separate actions: the order stays when the pledge is refused.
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
          | otherwise -> liftAff (ask (encodeJson { ask: "cost", goods: map (bare <<< encodeJson) offer.goods, lines })) >>= case _ of
              Left t -> failed t
              Right json -> case decoded json of
                Left t -> failed t
                Right (cents :: Number) -> do
                  when (lines /= standing) do
                    sign (ordering (called (seenBy me st.names)) b me (Array.null lines) cents (Object.lookup me (acceptedIn l.view)))
                      (money (encodeJson { t: "order", purchase: p.purchase, lines }))
                  after <- H.get
                  when (isNothing after.trouble) do
                    H.modify_ \s -> s { costs = Object.delete stem s.costs, inputs = Object.filterKeys (isNothing <<< String.stripPrefix (String.Pattern (stem <> " "))) s.inputs }
                    when pledging (pledge me cents (lines /= standing))
    _ -> complain _.changed.gone
  where
  stem = stemOf p
  acceptedIn v = maybe Object.empty _.accepted (Array.find (\x -> x.purchase == p.purchase) v.money.purchases)
  -- a pledge the buyer accepted does not follow the order: its owner is told
  ordering name b me none cents taken w = case taken of
    Just amount | amount > 0.0 && amount /= cents ->
      if none then (if b.buyer == me then w.supply.noOrderPledgedOwn else w.supply.noOrderPledged (name b.buyer)) (w.amount amount)
      else (if b.buyer == me then w.supply.orderedPledgeStaysOwn else w.supply.orderedPledgeStays (name b.buyer)) (w.amount amount)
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

-- | What there is to do with a purchase that was paid: say who takes what.
tookIt :: forall m. Card -> Past.Over -> Array (Html m)
tookIt c o =
  if isJust o.why || Array.null each then []
  else [ row [ button c.st (Copy _.supply.sharesCopied (sharesText o.purchase each)) c.words.supply.copyShares ] ]
  where
  each = Array.filter (not <<< Array.null <<< _.took) (map (\s -> { who: c.name s.member, took: (reading c).took o s.member }) o.shares)
