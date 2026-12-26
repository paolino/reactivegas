-- | What members ask for: asking, joining in, and an admin who opens the
-- | purchase for it.
module Reactivegas.Page.Requests
  ( askCard
  , offersOf
  , requestCard
  , wishesOf
  ) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Foreign.Object as Object
import Halogen.HTML as HH
import Reactivegas.Model (Line, Offering, Request, offerOf)
import Reactivegas.Page.Html (Card, Html, button, card, field, folded, longField, note, pick, row, slot, strong, them, typed)
import Reactivegas.Page.Offers (offerRow, picker, wishLines)
import Reactivegas.Page.Part (Part(..))
import Reactivegas.Page.State (Action(..), money)
import Reactivegas.Page.Statements (statements)
import Reactivegas.Supply (bare, quantity)

-- | One request nobody has opened a purchase for.
requestCard :: forall m. Card -> Request -> Html m
requestCard c r = card r.request
  [ note (w.supply.requestOf (them c r.asker) r.producer)
  , slot (if r.text == "" then [] else [ HH.p_ [ HH.text r.text ] ])
  , slot (map (offerRow c) (Array.fromFoldable offer))
  , note (w.supply.alsoWant (Array.length r.wishes))
  , slot (wishesOf c r)
  , slot
      if me == "" then []
      else
        [ (if isJust mine then folded w.supply.changeWish else HH.div_)
            ( wishFields c stem offer lines
                <> [ row [ (if isJust mine then button else strong) st joining (if isJust mine then w.supply.changeWish else w.supply.joinIt) ] ]
            )
        ]
  , slot
      [ row
          ( (if isJust mine && r.asker /= me then [ button st (Sign _.supply.left (event "leaveRequest")) w.supply.leaveIt ] else [])
              <> (if r.asker == me then [ button st (Sign _.supply.takenBack (event "takeBackRequest")) w.supply.takeBack ] else [])
          )
      ]
  , slot
      if not admin then []
      else if not onList then [ note w.supply.needsListed ]
      else [ row [ shownField, strong st opening w.supply.openForIt ] ]
  , slot (statements c { t: "request", name: Just r.request })
  ]
  where
  { st, me, admin, name } = c
  v = c.view
  w = c.words
  offer = r.offer >>= offerOf v
  mine = Array.find (\x -> x.member == me) r.wishes
  lines = maybe [] _.lines mine
  stem = "wish " <> r.request
  onList = Array.any (\p -> p.producer == r.producer && p.listed) v.supply.producers
  event t = money (encodeJson { t, request: r.request })
  joining = case wishLines c stem offer lines of
    Left why -> Unwritten why
    Right some -> SignWritten (Array.cons stem (map (\l -> stem <> " " <> l.code) some)) _.supply.joined
      (money (encodeJson { t: "joinRequest", request: r.request, wish: { text: wishText, lines: some } }))
  wishText = String.trim (fromMaybe (maybe "" _.text mine) (Object.lookup stem st.inputs))
  -- the purchase is called like the request, unless something else is written
  nameKey = "open " <> r.request
  shownField = field st { inputs = Object.insert nameKey itsName st.inputs } nameKey w.supply.purchaseCalled
  itsName = fromMaybe r.request (Object.lookup nameKey st.inputs)
  opening
    | String.trim itsName == "" = Unwritten _.problem.purchaseName
    | otherwise = SignWritten [ nameKey ] _.done.opened
        (money (bare (encodeJson { t: "openPurchase", purchase: String.trim itsName, producer: r.producer, offer: r.offer, request: r.request })))

-- | What each of them wants.
wishesOf :: forall m. Card -> Request -> Array (Html m)
wishesOf c r = r.wishes <#> \x ->
  let
    said = Array.filter (_ /= "") (Array.cons x.text (map line x.lines))
  in
    HH.p_ [ HH.strong_ [ HH.text (c.name x.member) ], HH.text (if Array.null said then "" else ": " <> String.joinWith ", " said) ]
  where
  goods = maybe [] _.goods (r.offer >>= offerOf c.view)
  line l = case Array.find (\g -> g.code == l.code) goods of
    Just g -> g.title <> " " <> quantity c.words g.measure l.quantity
    Nothing -> l.code

wishFields :: forall m. Card -> String -> Maybe Offering -> Array Line -> Array (Html m)
wishFields c stem offer lines = case offer of
  Nothing -> [ field c.st stem c.words.supply.myWish ]
  Just o -> picker c stem o.goods lines

-- | Ask the group for something.
askCard :: forall m. Card -> Html m
askCard c = card w.supply.askFor
  if Array.null v.supply.producers then
    [ note w.supply.requestsExplain
    , note w.supply.noProducers
    , row [ button st (GoTo Producers) w.supply.goPropose ]
    ]
  else
    [ note w.supply.requestsExplain
    , field st "request" w.supply.askWhat
    , pick st "request-producer" w.supply.fromWhom w.supply.choose
        ( map
            (\p -> { value: p.producer, label: p.producer <> if p.listed then "" else " (" <> w.supply.notListed <> ")" })
            (parted.yes <> parted.no)
        )
    , slot (if producer == "" then [] else offersOf c "request-offer" producer)
    -- how much, and the rest, once it is said from whom
    , slot
        ( if producer == "" then []
          else wishFields c "request-wish" offer [] <> [ longField st "request-text" w.supply.askDetails ]
        )
    , row [ strong st asking w.supply.askIt ]
    ]
  where
  { st } = c
  v = c.view
  w = c.words
  parted = Array.partition _.listed v.supply.producers
  producer = typed st "request-producer"
  offer = offerOf v (typed st "request-offer") >>= \o -> if o.producer == producer then Just o else Nothing
  named = String.trim (typed st "request")
  asking
    | named == "" = Unwritten _.supply.problem.name
    | producer == "" = Unwritten _.supply.problem.producer
    | otherwise = case wishLines c "request-wish" offer [] of
        Left why -> Unwritten why
        Right some -> SignWritten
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

-- | The offers of the producer chosen, if there are any.
offersOf :: forall m. Card -> String -> String -> Array (Html m)
offersOf c key producer =
  if Array.null theirs then []
  else [ pick c.st key w.supply.whichOffer w.supply.noOffer (map (\o -> { value: o.offer, label: o.offer }) theirs) ]
  where
  w = c.words
  theirs = Array.filter (\o -> o.producer == producer) c.view.supply.offers
