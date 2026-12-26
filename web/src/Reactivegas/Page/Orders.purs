-- | Orders in a purchase that is by an offer: each says what they want, and
-- | pledges what it comes to; the buyer reads them all together.
module Reactivegas.Page.Orders
  ( about
  , order
  , orders
  , yourOrder
  ) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Data.Foldable (for_, traverse_)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Reactivegas.Model (Buy, Offering, Purchase, at, buyOf, offerOf, ordered)
import Reactivegas.Page.Html (Card, Html, button, cls, folded, note, row, slot, strong)
import Reactivegas.Page.Offers (chosen, picker)
import Reactivegas.Page.Requests (wishesOf)
import Reactivegas.Page.State (Action(..), Handler, complain, failed, fresh, inView, money, sign)
import Reactivegas.Rules (ask)
import Reactivegas.Supply (bare, boxesOf, linesOf, quantity, totals)
import Reactivegas.Talk (decoded)

-- | Whom it is from, by which offer, and the request it answers.
about :: forall m. Card -> Buy -> Array (Html m)
about c b =
  [ note
      ( maybe (w.supply.from b.producer) (w.supply.fromBy b.producer) b.offer
          <> maybe "" (\r -> if r == b.purchase then "" else " " <> w.supply.answers r) b.request
      )
  ]
    <> case b.request >>= \r -> Array.find (\x -> x.request == r) c.view.supply.requests of
      Just r -> [ folded w.supply.wanted ((if r.text == "" then [] else [ HH.p_ [ HH.text r.text ] ]) <> wishesOf c r) ]
      Nothing -> []
  where
  w = c.words

stemOf :: Purchase -> String
stemOf p = "take " <> p.purchase

-- | The reader's order and the button that pledges what it comes to.
yourOrder :: forall m. Card -> Purchase -> Buy -> Offering -> Array (Html m)
yourOrder c p b offer =
  if me == "" then []
  else
    [ HH.p_ [ HH.strong_ [ HH.text w.supply.yourOrder ] ] ]
      <> (if b.taking then asAsked <> [ choosing ] else [ note w.supply.ordersClosed ] <> map read standing)
      <> maybe [] (\cents -> if cents > 0.0 then [ note (w.supply.total (w.amount cents)) ] else []) cost
      <> what
  where
  { st, me, name } = c
  v = c.view
  w = c.words
  stem = stemOf p
  standing = ordered b me
  want = chosen c stem offer.goods standing
  changed = want /= Right standing
  pending = Object.lookup me p.pending
  has = at me v.money.accounts + fromMaybe 0.0 pending
  cost = case Object.lookup stem st.costs of
    Just cents -> Just cents
    Nothing
      | changed -> Nothing
      | otherwise -> map _.cost (Array.find (\x -> x.member == me) b.costs)
  choosing = slot (picker c stem offer.goods standing)
  read l = HH.p_ [ HH.text (maybe l.code (\g -> g.title <> " " <> quantity w g.measure l.quantity) (Array.find (\g -> g.code == l.code) offer.goods)) ]
  -- somebody who joined the request said already what they want
  wished = maybe [] _.lines do
    asked <- b.request
    r <- Array.find (\x -> x.request == asked) v.supply.requests
    Array.find (\x -> x.member == me) r.wishes
  asAsked =
    if Array.null wished || not (Array.null standing) || changed then []
    else [ row [ button st (Quantity stem offer.goods standing (filled wished)) w.supply.asAsked ] ]
  filled lines = Object.fromFoldable $ Array.mapMaybe
    (\l -> Array.find (\g -> g.code == l.code) offer.goods <#> \g -> Tuple (stem <> " " <> l.code) (String.takeWhile (_ /= String.codePointFromChar ' ') (quantity w g.measure l.quantity)))
    lines
  what = case want of
    Left g -> [ row [ button st (Unwritten \x -> x.supply.problem.quantity g.title) w.supply.order ] ]
    Right [] | Array.null standing -> [ row [ button st (Unwritten _.supply.problem.nothingChosen) w.supply.order ] ]
    Right [] -> [ row [ button st (Order p true) w.supply.removeOrder ] ]
    Right _ -> case cost, Object.lookup me p.accepted of
      Nothing, _ -> [ row [ strong st (Order p true) w.supply.order ] ]
      Just cents, Just taken ->
        (if taken == cents then [] else [ note (if b.buyer == me then w.supply.acceptedYourOwn (w.amount taken) else w.supply.acceptedAlready (name b.buyer) (w.amount taken)) ])
          <> (if changed then [ row [ strong st (Order p false) w.supply.order ] ] else [])
      Just cents, Nothing
        | v.money.stalled || cents == 0.0 -> if changed then [ row [ strong st (Order p false) w.supply.order ] ] else []
        | cents > has -> [ note (w.supply.short (w.amount has) (w.amount cents)) ]
            <> (if changed then [ row [ strong st (Order p false) w.supply.orderOnly ] ] else [])
        | changed || pending /= Just cents ->
            [ row [ strong st (Order p true) ((if isJust pending then w.supply.orderAndChange else w.supply.orderAndPledge) (w.amount cents)) ] ]
        | otherwise -> []

-- | All the orders: what to ask the producer for, and what each one's comes to.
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
      <> map each b.costs
      <> [ row [ button st (Copy _.supply.listCopied list) w.supply.copyList ] ]
      <> taking
  where
  { st, me, name } = c
  w = c.words
  sums = totals offer.goods (map _.lines b.orders)
  each x =
    let
      pledged = fromMaybe 0.0 (Object.lookup x.member (Object.union p.accepted p.pending))
    in
      HH.p_ [ HH.text (w.supply.whoOrdered (name x.member) (w.amount x.cost) <> if pledged == x.cost then "" else " (" <> w.supply.pledgedInstead (w.amount pledged) <> ")") ]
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
      <> maybe "" (\boxes -> " (" <> boxes <> ")") (boxesOf w g n)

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
      case linesOf st.inputs stem offer.goods standing of
        Left g -> complain \w -> w.supply.problem.quantity g.title
        Right lines
          | lines /= standing && not b.taking -> complain _.refusals.ordersStopped
          | otherwise -> liftAff (ask (encodeJson { ask: "cost", goods: map (bare <<< encodeJson) offer.goods, lines })) >>= case _ of
              Left t -> failed t
              Right json -> case decoded json of
                Left t -> failed t
                Right (cents :: Number) -> do
                  when (lines /= standing) do
                    sign (if Array.null lines then _.supply.noOrder else _.supply.ordered)
                      (money (encodeJson { t: "order", purchase: p.purchase, lines }))
                  after <- H.get
                  when (isNothing after.trouble) do
                    H.modify_ \s -> s { costs = Object.delete stem s.costs, inputs = Object.filterKeys (isNothing <<< String.stripPrefix (String.Pattern (stem <> " "))) s.inputs }
                    when pledging (pledge me cents (lines /= standing))
    _ -> complain _.changed.gone
  where
  stem = stemOf p
  pledge me cents ordering = do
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
      for_ after.trouble \why -> when ordering $ complain \w -> w.supply.notPledged (why w)
