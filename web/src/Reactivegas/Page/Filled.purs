-- | Where each thing an assistant prepared is done by hand, and what is written
-- | there for it: the reader finds the form filled, reads it, changes it if they
-- | like, and presses the button the form has always had.
module Reactivegas.Page.Filled (Place, Goods, place) where

import Prelude

import Data.Argonaut.Core (Json, toNumber, toObject, toString)
import Data.Argonaut.Decode (decodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Assistant (Reader, eventOf)
import Reactivegas.Contacts (kinds)
import Reactivegas.Days as Days
import Reactivegas.Model (Contact, Line, Part, ProducerRecord, Settings, contactsOf, mostPaid, talkKey)
import Reactivegas.Page.Days (arrivalKey, lastKey, unknown)
import Reactivegas.Page.Opinions (textKey, titleKey)
import Reactivegas.Page.Part (Part(..), Thing, offerThing, purchaseThing) as Part
import Reactivegas.Page.Purchases (bareAmount)
import Reactivegas.Page.Settings (chosenAs)
import Reactivegas.Page.State (partKey)

-- | So much of some goods, in the boxes named from this stem, for this offer.
type Goods = { stem :: String, offer :: String, lines :: Array Line }

type Place =
  { part :: Part.Part
  , thing :: Part.Thing
  , fields :: Array (Tuple String String)
  , goods :: Maybe Goods
  }

-- | The form for this action in this group, and what goes in its fields.
place :: Reader -> String -> Json -> Maybe Place
place r group payload = do
  o <- eventOf payload
  t <- text o "t"
  let
    v = r.view
    w = r.words
    money key = maybe "" (bareAmount w) (Object.lookup key o >>= toNumber)
    said key = fromMaybe "" (text o key)
    purchase which = at Part.Purchases (Part.purchaseThing (said "purchase") which)
    producer which = at Part.Producers [ which, said "producer" ]
    request thing = at Part.Purchases ([ "request", said "request" ] <> thing)
    day stem = Tuple (lastKey stem) (maybe "" Days.dayOf (Object.lookup "closes" o >>= toNumber))
    arrival stem = Tuple (arrivalKey stem) (fromMaybe unknown (text o "arrives"))
    member key = Tuple key (said "member")
    wish = Object.lookup "wish" o >>= toObject
    lines = fromMaybe [] (wish >>= Object.lookup "lines" >>= decodeJson >>> hush)
    wished = fromMaybe "" (wish >>= flip text "text")
    record = Object.lookup "record" o >>= decodeJson >>> hush
  case t of
    "order" -> Just (purchase "order" [])
    "deposit" -> Just (at Part.Money [ "cash" ] [ member "cash-member", Tuple "cash" (money "amount") ])
    "withdraw" | isJust (text o "proposal") -> Just (at Part.Group [ "proposals" ] [])
    "withdraw" -> Just (at Part.Money [ "cash" ] [ member "cash-member", Tuple "cash" (money "amount") ])
    "transferCash" -> Just (at Part.Money [ "between" ] [ Tuple "between-from" (said "from"), Tuple "between-cash" (money "amount") ])
    "donate" -> Just (at Part.Money [ "fund" ] [ Tuple "donate" (money "amount") ])
    "askSharing" -> Just (at Part.Money [ "fund" ] [])
    "paySharing" -> Just (at Part.Money [ "fund" ] [])
    "openPurchase" | Just q <- text o "request" ->
      let stem = "open " <> q <> " " in
      Just (request [ "until", "arrives" ] [ Tuple ("open " <> q) (said "purchase"), Tuple ("open-offer " <> q) (said "offer"), day stem, arrival stem ])
    "openPurchase" -> Just $ at Part.Purchases [ "open", "until", "arrives" ]
      [ Tuple "purchase" (said "purchase"), Tuple "purchase-producer" (said "producer"), Tuple "purchase-offer" (said "offer"), day "purchase-", arrival "purchase-" ]
    "closeOn" -> Just (purchase "until" [ day (said "purchase" <> " ") ])
    "arriveOn" -> Just (purchase "arrives" [ arrival (said "purchase" <> " ") ])
    "settle" -> Just $ purchase "close" $
      fromMaybe [] (Object.lookup "spent" o >>= decodeJson >>> hush) <#> \(x :: Part) -> Tuple (partKey (said "purchase") x.member) (bareAmount w x.amount)
    "grantPermission" | mostPaid v.rules.config -> Just (purchase "close" [])
    "failPurchase" -> Just (purchase "stop" [])
    "denyPermission" -> Just (purchase "stop" [])
    "stopOrders" -> Just (purchase "all" [])
    "takeOrders" -> Just (purchase "all" [])
    "correctPledge" -> Just (purchase "all" [])
    _ | Array.elem t [ "grantPermission", "closePurchase", "acceptPledge", "refusePledge" ] -> Just (purchase "" [])
    "askMoney" -> do
      target <- Object.lookup "target" o >>= toObject
      name <- text target "purchase"
      Just (at Part.Purchases (Part.purchaseThing name "") [])
    _ | t == "vote" || t == "renounce" -> Just case voted v (said "question") of
      Just name -> at Part.Purchases (Part.purchaseThing name "") []
      Nothing -> at Part.Money [ "fund" ] []
    "approve" -> Just (at Part.Group [ "proposals" ] [])
    "propose" -> Object.lookup "mutation" o >>= toObject <#> \m ->
      case Object.lookup "config" m >>= decodeJson >>> hush of
        Just (config :: Settings) -> at Part.Group [ "rules" ] (chosenAs group config)
        Nothing -> at Part.Group [ "members" ] (if Array.length v.members > 12 then [ Tuple "find-member" (fromMaybe "" (text m "member")) ] else [])
    "present" -> Just (at Part.Group [ "absent" ] [])
    "introduce" -> record <#> \x -> at Part.Producers [ "propose" ] (written "producer-" 0 x)
    "proposeProducer" -> Just (at Part.Producers [ "propose" ] [ Tuple "producer" (said "producer"), Tuple "producer-about" (said "about") ])
    "proposeRecord" -> record <#> \x ->
      producer "change" (written ("record " <> said "producer" <> " ") (maybe 0 (\k -> Array.length k.record.entries) (known v (said "producer"))) x)
    _ | Array.elem t [ "voteRecord", "voteProducer", "withdrawRecord" ] -> Just (producer "vote" [])
    "takeOff" -> Just (producer "remove" [])
    "think" -> Just (producer "producer" [ Tuple ("think " <> said "producer") (said "why") ])
    "addOffer" -> Just (producer "producer" [])
    "request" -> Just
      (at Part.Purchases [ "ask" ]
        [ Tuple "request" (said "request"), Tuple "request-producer" (said "producer"), Tuple "request-offer" (said "offer")
        , Tuple "request-text" (said "text"), Tuple "request-wish" wished
        ]) { goods = text o "offer" <#> \offer -> { stem: "request-wish", offer, lines } }
    "joinRequest" ->
      let stem = "wish " <> said "request" in
      Just (request [] [ Tuple stem wished ])
        { goods = (Array.find (\q -> q.request == said "request") v.supply.requests >>= _.offer) <#> \offer -> { stem, offer, lines } }
    _ | t == "leaveRequest" || t == "takeBackRequest" -> Just (request [] [])
    "say" -> do
      about <- Object.lookup "about" o >>= toObject
      let
        name = fromMaybe "" (text about "name")
        time = fromMaybe 1 (Object.lookup "time" about >>= toNumber >>= Int.fromNumber)
      kind <- text about "t"
      case kind of
        "group" -> Just (at Part.Group [ "said" ] [ Tuple "say group " (said "text") ])
        "purchase" -> Just (at Part.Purchases (Part.purchaseThing name "talk") [ Tuple ("say purchase " <> talkKey name time) (said "text") ])
        "producer" -> Just (at Part.Producers [ "producer", name ] [ Tuple ("say producer " <> name) (said "text") ])
        "request" -> Just (at Part.Purchases [ "request", name ] [ Tuple ("say request " <> name) (said "text") ])
        "offer" -> Array.find (\x -> x.offer == name) v.supply.offers <#> \x ->
          at Part.Producers (Part.offerThing x.producer name) [ Tuple ("say offer " <> name) (said "text") ]
        _ -> Nothing
    "callMe" -> Just (at Part.You [ "called" ] [ Tuple "own-name" (said "name") ])
    "callGroup" -> Just (at Part.Group [ "group" ] [ Tuple "group-name" (said "name") ])
    "reachMe" -> Just $ at Part.You [ "reach" ] case Array.find (\x -> not (Array.elem x (contactsOf v r.me))) (fromMaybe [] (Object.lookup "contacts" o >>= decodeJson >>> hush)) of
      Nothing -> []
      Just (one :: Contact) ->
        (if Array.elem one.kind kinds then [ Tuple "reach-kind" one.kind ] else [ Tuple "reach-kind" "other", Tuple "reach-other" one.kind ])
          <> [ Tuple "reach-value" one.value ]
    "look" -> text o "page" >>= case _ of
      "invite" -> Just (at Part.Group [ "members" ] [])
      "members" -> Just (at Part.Group [ "members" ] [])
      "proposals" -> Just (at Part.Group [ "proposals" ] [])
      "rules" -> Just (at Part.Group [ "rules" ] [])
      "copy" -> Just (at Part.Group [ "copy" ] [])
      "move" -> Just (at Part.Group [ "group" ] [ Tuple "move" (said "address") ])
      "group name" -> Just (at Part.Group [ "group" ] [])
      "past purchases" -> Just (at Part.Purchases [ "over" ] [])
      "movements" -> Just (at Part.Money [ "moves" ] [])
      "cash" -> Just (at Part.Money [ "held" ] [])
      "common fund" -> Just (at Part.Money [ "fund" ] [])
      "leave" -> Just (at Part.You [ "leave" ] [])
      "identity" -> Just (at Part.You [ "identity" ] [])
      "alerts" -> Just (at Part.You [ "alerts" ] [])
      "language" -> Just (at Part.You [ "language" ] [])
      "names" -> Just (at Part.You [ "names" ] [])
      "purchase" -> if isJust (text o "name") then Just (at Part.Purchases (Part.purchaseThing (said "name") "") []) else Nothing
      "producer" -> if isJust (text o "name") then Just (at Part.Producers [ "producer", said "name" ] []) else Nothing
      _ -> Nothing
    _ -> Nothing
  where
  at part thing fields = { part, thing, fields, goods: Nothing } :: Place
  text :: Object Json -> String -> Maybe String
  text o key = Object.lookup key o >>= toString
  voted v question = Array.find (\q -> q.question == question) v.money.questions >>= _.target >>= _.purchase
  known v i = Array.find (\k -> k.producer == i) (fromMaybe [] v.supply.written)

-- | A record in its fields. The lines there are now and not in it are emptied.
written :: String -> Int -> ProducerRecord -> Array (Tuple String String)
written stem now x =
  [ Tuple (stem <> "name") x.name, Tuple (stem <> "about") x.about ]
    <> Array.concat (Array.mapWithIndex (\n e -> line n e.title e.text) x.entries)
    <> Array.concatMap (\n -> line n "" "") (if now > many then Array.range many (now - 1) else [])
  where
  many = Array.length x.entries
  line n title text = [ Tuple (titleKey stem n) title, Tuple (textKey stem n) text ]
