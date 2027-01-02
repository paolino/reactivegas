-- | Quantities and prices as people write and read them, and what is written in
-- | the page's fields read as an order. What something costs is worked out by
-- | the rules, not here.
module Reactivegas.Supply
  ( asked
  , asks
  , bare
  , boxesOf
  , linesOf
  , matching
  , netPrice
  , partOfBox
  , portion
  , price
  , quantity
  , isQuantity
  , quantityKey
  , readQuantity
  , signedOffer
  , totals
  , vatSaid
  ) where

import Prelude

import Data.Argonaut.Core (Json, caseJson, fromArray, fromBoolean, fromNumber, fromObject, fromString, isNull, jsonNull, stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (sum)
import Data.Int (toNumber)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as Number
import Data.Number.Format as Format
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Model (Good, Line, Offered, Terms)
import Reactivegas.Words (Words)

-- | How many of the measure make one of what people say, and its sign.
spoken :: String -> { of :: Number, sign :: String }
spoken = case _ of
  "gram" -> { of: 1000.0, sign: " kg" }
  "millilitre" -> { of: 1000.0, sign: " l" }
  _ -> { of: 1.0, sign: "" }

-- | "1.5 kg", "2 l", or a bare number of pieces.
quantity :: Words -> String -> Number -> String
quantity w measure n = w.supply.decimal (Format.toString (n / u.of)) <> u.sign
  where
  u = spoken measure

-- | Some of a good, as one line: "2 × Olive oil, 0.75 l", "Flour 2.5 kg".
portion :: Words -> Array Good -> Line -> String
portion w goods l = case Array.find (\g -> g.code == l.code) goods of
  Nothing -> l.code
  Just g
    | (spoken g.measure).of > 1.0 -> g.title <> " " <> quantity w g.measure l.quantity
    | otherwise -> quantity w g.measure l.quantity <> " × " <> g.title

-- | What was written for a quantity, in the measure of the rules: kilos and
-- | litres may have up to three decimals, pieces have none.
readQuantity :: String -> String -> Maybe Number
readQuantity measure text = case String.split (String.Pattern ".") (dotted (String.trim text)) of
  [ whole ] | digits whole -> map (\n -> toNumber n * u.of) (Int.fromString whole)
  [ whole, part ] | u.of > 1.0 && digits whole && digits part && String.length part <= 3 -> do
    a <- Int.fromString whole
    b <- Int.fromString (String.take 3 (part <> "00"))
    pure (toNumber a * u.of + toNumber b)
  _ -> Nothing
  where
  u = spoken measure
  dotted = String.replace (String.Pattern ",") (String.Replacement ".")
  digits s = s /= "" && Array.all (_ `Array.elem` String.split (String.Pattern "") "0123456789") (String.split (String.Pattern "") s)

-- | The price with its tax, for a piece, a kilo or a litre, and the box.
price :: Words -> Good -> String
price w g = w.amount shown.cents <> shown.for <> fromMaybe "" (map (\b -> ", " <> w.supply.boxOf (quantity w g.measure b)) g.box)
  where
  u = spoken g.measure
  taxed = g.price * (10000.0 + g.tax) / 10000.0
  whole within = Number.abs (taxed / g.per - Number.round (taxed / g.per)) < within
  shown
    | u.of > 1.0 = { cents: Number.round (taxed * u.of / g.per), for: " /" <> u.sign }
    | g.per == 1.0 = { cents: Number.round taxed, for: "" }
    -- a price that had its tax in it is one a piece, as it was written; so is
    -- one kept for a hundred pieces
    | whole 0.000001 || g.per >= 100.0 && whole 0.01 = { cents: Number.round (taxed / g.per), for: "" }
    | otherwise = { cents: Number.round taxed, for: " / " <> Format.toString g.per }

-- | The price of a good as it is signed, without its tax, from what was written
-- | for one piece, one kilo or one litre; nothing where the group would take no
-- | such amount. A price is an amount for a quantity: where the tax was in it
-- | and the price of one without it is no whole number of cents, it is written
-- | exactly all the same, P for q with r% in it being 100·P for (100+r)·q
-- | without, in the smallest numbers that say so.
netPrice :: Boolean -> String -> Number -> Number -> Maybe { price :: Number, per :: Number }
netPrice included measure cents tax = if kept.price > largest then Nothing else Just kept
  where
  one = if measure == "piece" then 1.0 else 1000.0
  -- the tax is in hundredths of a percent: 400 is 4%
  taxed = 10000.0 + tax
  net = Number.round (cents * 10000.0 / taxed)
  kept
    | not included = { price: cents, per: one }
    | net * taxed == cents * 10000.0 = { price: net, per: one }
    | otherwise =
        let
          first = gcd 10000.0 (one * taxed)
          second = gcd cents (one * taxed / first)
        in
          { price: cents / second * (10000.0 / first), per: one * taxed / first / second }
  gcd a b = if b == 0.0 then a else gcd b (Number.remainder a b)
  -- the largest amount the rules read
  largest = 1000000000000.0

-- | What a producer asks of a whole order, as their offer says it.
asked :: Words -> (Number -> String) -> Terms -> Array String
asked w amount t = Array.catMaybes
  [ map (w.supply.terms.minBoxes <<< show <<< Int.round) t.minBoxes
  , map (w.supply.terms.minAmount <<< amount) t.minAmount
  , map (w.supply.terms.transport <<< amount) t.transport
  , map (w.supply.terms.freeFrom <<< amount) t.freeFrom
  ]

-- | What is said of those terms against what would go to the producer now,
-- | and with nothing to go only what they ask. Delivery is spoken of once the
-- | least they take is there, and its charge only where it would be paid.
asks :: Words -> (Number -> String) -> Terms -> Maybe { net :: Number, full :: Number } -> Array String
asks w amount t = case _ of
  Nothing -> asked w amount t
  Just going ->
    let
      whether reached = if reached then w.supply.against.reached else w.supply.against.notReached
      least = t.minAmount <#> \a -> w.supply.against.least (amount a) <> " " <>
        if going.net >= a then w.supply.against.reached else w.supply.against.short (amount (a - going.net))
      boxes = t.minBoxes <#> \n ->
        w.supply.against.boxes (show (Int.round n)) (show (Int.round going.full)) <> " " <> whether (going.full >= n)
      enough = maybe true (going.net >= _) t.minAmount && maybe true (going.full >= _) t.minBoxes
      delivery = case t.transport of
        Just cost | enough -> case t.freeFrom of
          Just from | going.net >= from -> [ w.supply.against.free ]
          free ->
            maybe [] (\from -> [ w.supply.against.freeFrom (amount from) <> " " <> w.supply.against.short (amount (from - going.net)) ]) free
              <> [ w.supply.against.delivery (amount cost), w.supply.against.share ]
        _ -> []
    in
      Array.catMaybes [ least, boxes ] <> delivery

-- | An offer that says no VAT has prices as they are paid: nothing said of its
-- | terms is without VAT then.
vatSaid :: Words -> Array Good -> Array String -> Array String
vatSaid w goods = if Array.any (\g -> g.tax > 0.0) goods then identity else map (String.replace (String.Pattern w.supply.beforeVat) (String.Replacement ""))

-- | Whether a field is the quantity of a good.
isQuantity :: String -> Boolean
isQuantity key = String.take 2 key == "[\""

-- | The field for how much of a good is wanted: the form it is in and the
-- | good, kept as two things whatever the names are.
quantityKey :: String -> String -> String
quantityKey stem code = stringify (encodeJson [ stem, code ])

-- | The order the fields say, starting from this one; or the good whose
-- | quantity is no number. None of something is not a line.
linesOf :: Object String -> String -> Array Good -> Array Line -> Either Good (Array Line)
linesOf inputs stem goods now = map Array.catMaybes (traverse one goods)
  where
  one g = case Object.lookup (quantityKey stem g.code) inputs of
    Nothing -> Right (Array.find (\l -> l.code == g.code) now)
    Just text
      | String.trim text == "" -> Right Nothing
      | otherwise -> case readQuantity g.measure text of
          Nothing -> Left g
          Just n -> Right (if n == 0.0 then Nothing else Just { code: g.code, quantity: n })

-- | The goods to show: with a long list, those looked for and those wanted.
matching :: String -> (String -> Boolean) -> Array Good -> { shown :: Array Good, more :: Int }
matching find wanted goods
  | Array.length goods <= few = { shown: goods, more: 0 }
  | otherwise =
      let
        sought = String.toLower (String.trim find)
        fits g = sought /= "" && String.contains (String.Pattern sought) (String.toLower g.title)
        some = if sought == "" then Array.take few goods else Array.take most (Array.filter fits goods)
        codes = map _.code some
        shown = Array.filter (\g -> wanted g.code || Array.elem g.code codes) goods
      in
        { shown, more: Array.length goods - Array.length shown }

-- | How many show of a long list, and how many of those looked for.
few :: Int
few = 12

most :: Int
most = 40

-- | How much of each good all these orders come to, in the order of the offer.
totals :: Array Good -> Array (Array Line) -> Array (Tuple Good Number)
totals goods orders = Array.filter (\(Tuple _ n) -> n > 0.0) $ map
  (\g -> Tuple g (sum (map _.quantity (Array.filter (\l -> l.code == g.code) (Array.concat orders)))))
  goods

-- | A total in boxes, for what comes in boxes, and what the next one lacks.
boxesOf :: Words -> Good -> Number -> Maybe String
boxesOf w g n = g.box <#> \box ->
  let
    full = Number.floor (n / box)
    rest = n - full * box
    lack = quantity w g.measure (box - rest)
    whole = w.supply.boxes (Format.toString full)
  in
    if rest == 0.0 then whole
    else if full == 0.0 then w.supply.firstBox lack
    else w.supply.andMore whole (quantity w g.measure rest) lack

-- | How much of a box this many kilos or litres are: what is written in them is
-- | easily taken for a number of boxes.
partOfBox :: Words -> Good -> Number -> Maybe String
partOfBox w g n = do
  box <- g.box
  if (spoken g.measure).of <= 1.0 || n <= 0.0 then Nothing
  else do
    let
      full = Number.floor (n / box)
      rest = n - full * box
      by = common (Int.round rest) (Int.round box)
      part = show (Int.round rest / by) <> "/" <> show (Int.round box / by)
      whole = w.supply.boxes (Format.toString full)
    pure
      if rest == 0.0 then whole
      else (if full == 0.0 then "" else whole <> " + ") <> w.supply.ofBox part
  where
  common a b = if b == 0 then a else common b (a `mod` b)

-- | What is signed to add this offer.
signedOffer :: String -> String -> String -> Offered -> Json
signedOffer producer offer note o = bare $ encodeJson
  { t: "addOffer", offer, producer, note, terms: o.terms, goods: o.goods, from: o.from, until: o.until }

-- | Without the fields that hold nothing: the rules want them left out.
bare :: Json -> Json
bare json = caseJson (const jsonNull) fromBoolean fromNumber fromString (fromArray <<< map bare)
  (fromObject <<< map bare <<< Object.filter (not <<< isNull))
  json
