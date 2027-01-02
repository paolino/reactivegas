-- | What members ask for: asking, joining in, and an admin who opens the
-- | purchase for it.
module Reactivegas.Page.Requests
  ( askCard
  , latestOffer
  , openFrom
  , offersOf
  , opens
  , requestCard
  , requestLine
  , wishesOf
  ) where

import Prelude

import Control.Alt ((<|>))

import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Foreign.Object as Object
import Halogen.HTML as HH
import Reactivegas.Model (Line, Offering, Request, View, buyOf, offerOf, producerCalled)
import Reactivegas.Page.Days (askArrival, askLast)
import Reactivegas.Page.Html (Card, Html, Entry, explain, line, button, card, field, folded, listed, longField, note, only, pick, row, slot, them, typed, keyed, strongKeyed)
import Reactivegas.Page.Offers (offerRow, picker, wishLines)
import Reactivegas.Page.Opinions (thoughts)
import Reactivegas.Page.Part (Part(..), purchaseThing)
import Reactivegas.Page.State (Action(..), money)
import Reactivegas.Page.Statements (statements)
import Reactivegas.Past (dayOver)
import Reactivegas.Still as Still
import Reactivegas.Supply (bare, portion, quantityKey)

-- | The line of a request: who asked, and how many want it.
requestLine :: Card -> Request -> Entry
requestLine c r = line [ "request", r.request ] r.request (w.supply.requestOf (them c r.asker) (producerCalled c.view r.producer)) (w.why.people (Array.length r.wishes))
  where
  w = c.words

-- | One request nobody has opened a purchase for.
requestCard :: forall m. Card -> Request -> Html m
requestCard c r = card r.request
  [ only st this shown
  , only st (this <> [ "until" ]) (if admin && onList then askLast c { stem: nameKey <> " ", orders, next: this <> [ "until", "arrives" ] } else [])
  , only st (this <> [ "until", "arrives" ]) (if admin && onList then askArrival c { stem: nameKey <> " ", orders, open: w.purchase.open } opening else [])
  ]
  where
  { st, me, admin } = c
  v = c.view
  w = c.words
  this = [ "request", r.request ]
  shown =
    [ note (w.supply.requestOf (them c r.asker) (producerCalled v r.producer))
    , slot (if Array.elem r.asker v.members then [] else [ note w.supply.askerGone ])
    , slot (thoughts c r.producer)
    , slot (if r.text == "" then [] else [ HH.p_ [ HH.text r.text ] ])
    , slot (map (offerRow c) (Array.fromFoldable offer))
    , note (w.supply.alsoWant (Array.length r.wishes))
    , slot (wishesOf c r)
    , slot
        if me == "" then []
        else
          [ (if isJust mine then folded w.supply.changeWish else HH.div_)
              ( wishFields c stem offer lines
                  <> [ row [ (if isJust mine then keyed else strongKeyed) (wishKeys stem offer) st joining (if isJust mine then w.supply.changeWish else w.supply.joinIt) ] ]
                  <> (if isJust mine then [] else [ note w.supply.joinFree ])
              )
          ]
    , slot (if r.asker /= me || Array.null others then [] else [ note (w.supply.takeBackOthers (listed c others)) ])
    , slot
        [ row
            ( (if isJust mine && r.asker /= me then [ button st (Sign _.supply.left (event "leaveRequest")) w.supply.leaveIt ] else [])
                <> (if r.asker == me then [ button st (Sign _.supply.takenBack (event "takeBackRequest")) w.supply.takeBack ] else [])
            )
        ]
    , slot
        if not admin then []
        else if not onList then [ note if voted then w.supply.waitsVote else w.supply.needsListed ]
        else
          -- a request that names no offer leaves the choice to who opens it
          (if isNothing r.offer then offersOf c { st = st { inputs = Object.insert offerKey chosen st.inputs } } offerKey r.producer else [])
            <> [ row [ shownField, strongKeyed [ nameKey ] st next w.supply.openForIt ] ]
    , slot (statements c { t: "request", name: Just r.request })
    ]
  offer = r.offer >>= offerOf v
  mine = Array.find (\x -> x.member == me) r.wishes
  others = Array.filter (_ /= me) (map _.member r.wishes)
  lines = maybe [] _.lines mine
  stem = "wish " <> r.request
  onList = Array.any (\p -> p.producer == r.producer && p.listed) v.supply.producers
  voted = Array.any (\p -> p.producer == r.producer && isJust p.vote) v.supply.producers
  event t = money (encodeJson { t, request: r.request })
  joining = case wishLines c stem offer lines of
    Left why -> Unwritten why
    Right some -> SignWritten (Array.cons stem (map (\l -> quantityKey stem l.code) some)) _.supply.joined
      (money (encodeJson { t: "joinRequest", request: r.request, wish: { text: wishText, lines: some } }))
  wishText = String.trim (fromMaybe (maybe "" _.text mine) (Object.lookup stem st.inputs))
  -- the purchase is called like the request, unless something else is written
  nameKey = "open " <> r.request
  offerKey = "open-offer " <> r.request
  -- their latest offer, unless another is chosen, or none
  chosen = fromMaybe (fromMaybe "" (latestOffer v r.producer)) (Object.lookup offerKey st.inputs)
  picked = Array.find (\o -> o.offer == chosen && o.producer == r.producer) v.supply.offers
  shownField = field st { inputs = Object.insert nameKey itsName st.inputs } nameKey w.supply.purchaseCalled
  itsName = fromMaybe r.request (Object.lookup nameKey st.inputs)
  next
    | String.trim itsName == "" = Unwritten _.problem.purchaseName
    -- the name is written down with the press: without it, the page was read
    -- again, and what was chosen here is gone
    | otherwise = ThenOpen (this <> [ "until" ]) (Type nameKey itsName)
  by = r.offer <|> map _.offer picked
  orders = isJust by
  opening x = ThenOpen (purchaseThing (String.trim itsName) "") $ SignWrittenIf (Still.opening { name: c.name, reader: c.reader } r.producer (openFrom v r.producer)) ([ nameKey, offerKey ] <> x.keys) _.done.opened
    (money (opens { purchase: String.trim itsName, producer: r.producer, offer: by, request: Just r.request, closes: x.closes, arrives: x.arrives }))

-- | The opening of a purchase. By an offer, ordering pledges what it comes to. The
-- | pledges of whoever opens it are accepted as they make them.
opens :: { purchase :: String, producer :: String, offer :: Maybe String, request :: Maybe String, closes :: Number, arrives :: Maybe String } -> Json
opens x = bare (encodeJson { t: "openPurchase", purchase: x.purchase, producer: x.producer, offer: x.offer, request: x.request, orders: "pledge" <$ x.offer, own: "accepted", closes: x.closes, arrives: x.arrives })

-- | What each of them wants.
wishesOf :: forall m. Card -> Request -> Array (Html m)
wishesOf c r = r.wishes <#> \x ->
  let
    said = Array.filter (_ /= "") (Array.cons x.text (map (portion c.words goods) x.lines))
  in
    HH.p_ [ HH.strong_ [ HH.text (c.name x.member) ], HH.text (if Array.null said then "" else ": " <> String.joinWith ", " said) ]
  where
  goods = maybe [] _.goods (r.offer >>= offerOf c.view)

-- | The names of the fields that say what one wishes.
wishKeys :: String -> Maybe Offering -> Array String
wishKeys stem = maybe [ stem ] \o -> map (quantityKey stem <<< _.code) o.goods

wishFields :: forall m. Card -> String -> Maybe Offering -> Array Line -> Array (Html m)
wishFields c stem offer lines = case offer of
  Nothing -> [ field c.st stem c.words.supply.myWish ]
  Just o -> picker c stem o.goods lines

-- | Ask the group for something.
askCard :: forall m. Card -> Html m
askCard c = card w.supply.askFor
  if Array.null v.supply.producers then
    [ explain w.supply.requestsExplain
    , note (if opinions then w.opinions.none else w.supply.noProducers)
    , note w.supply.notWritten
    , row [ button st write (if opinions then w.opinions.goWrite else w.supply.goPropose) ]
    ]
  else
    [ note w.supply.requestsExplain
    , field st "request" w.supply.askWhat
    , pick st "request-producer" w.supply.fromWhom w.supply.choose
        ( map
            ( \p ->
                { value: p.producer
                , label: producerCalled v p.producer <>
                    if isJust p.vote then " (" <> w.supply.beingVoted <> ")"
                    else if p.listed then ""
                    else " (" <> w.supply.notListed <> ")"
                }
            )
            (parted.yes <> parted.no)
        )
    , slot (if producer == "" then [ note w.supply.notWritten, row [ button st write (if opinions then w.opinions.goWrite else w.supply.goPropose) ] ] else offersOf c "request-offer" producer)
    -- how much, and the rest, once it is said from whom
    , slot
        ( if producer == "" then []
          else wishFields c "request-wish" offer [] <> [ longField st "request-text" w.supply.askDetails ]
        )
    , row [ strongKeyed (Array.cons "request" (wishKeys "request-wish" offer)) st asking w.supply.askIt ]
    ]
  where
  { st } = c
  v = c.view
  w = c.words
  opinions = isJust v.supply.written
  -- the form itself, and not the list it is opened from
  write = if opinions then Begin Producers [ "propose" ] [] else GoTo Producers
  parted = Array.partition _.listed v.supply.producers
  producer = typed st "request-producer"
  offer = offerOf v (typed st "request-offer") >>= \o -> if o.producer == producer then Just o else Nothing
  named = String.trim (typed st "request")
  asking
    | named == "" = Unwritten _.supply.problem.name
    | producer == "" = Unwritten _.supply.problem.producer
    | otherwise = case wishLines c "request-wish" offer [] of
        Left why -> Unwritten why
        Right some -> ThenOpen [] $ SignWritten
          ([ "request", "request-producer", "request-offer", "request-wish", "request-text" ] <> map (\l -> "request-wish " <> l.code) some)
          _.supply.asked
          ( money
              ( bare
                  ( encodeJson
                      { t: "request"
                      , request: named
                      , producer
                      , offer: map _.offer offer
                      , text: String.trim (typed st "request-text")
                      , wish: { text: if isNothing offer then String.trim (typed st "request-wish") else "", lines: some }
                      }
                  )
              )
          )

-- | The names of the purchases open from this producer.
openFrom :: View -> String -> Array String
openFrom v producer = map _.purchase (Array.filter (\p -> maybe false (\b -> b.producer == producer) (buyOf v p.purchase)) v.money.purchases)

-- | The last offer written for this producer whose days are not over.
latestOffer :: View -> String -> Maybe String
latestOffer v producer = map _.offer (Array.last (Array.filter (\o -> o.producer == producer && not (maybe false dayOver o.until)) v.supply.offers))

-- | The offers of the producer chosen, if there are any.
offersOf :: forall m. Card -> String -> String -> Array (Html m)
offersOf c key producer =
  if Array.null theirs then (if key == "purchase-offer" && producer /= "" then [ note w.supply.withoutOffer ] else if key == "request-offer" then [ note w.supply.askWithoutOffer ] else [])
  else
    [ pick c.st key w.supply.whichOffer w.supply.noOffer (map named theirs) ]
      <> if key /= "request-offer" && typed c.st key /= "" then [ note w.supply.orderPledges ] else []
  where
  w = c.words
  theirs = Array.filter (\o -> o.producer == producer) c.view.supply.offers
  named o =
    { value: o.offer
    , label: o.offer <> if maybe false dayOver o.until then " (" <> w.supply.oldOffer <> ")" else ""
    }
