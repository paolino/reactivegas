-- | The two days of a purchase: the last one to order, which whoever opens it
-- | says and can move later, and the one the goods arrive, when it is known.
-- | Each is a question with the screen to itself.
module Reactivegas.Page.Days
  ( arriving
  , askArrival
  , arrivalKey
  , askLast
  , closedBy
  , closedWhy
  , dayPast
  , daysOf
  , daysLines
  , moveArrival
  , lastKey
  , moveLast
  , unknown
  ) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust, maybe)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.Days (dayAfter, dayNamed, dayShort, lastDay, lastDayShort, overAt, toCome, wholeDay)
import Reactivegas.Model (Buy)
import Reactivegas.Page.Html (Card, Entry, Html, cls, explain, line, note, row, slot, strong, strongKeyed, typed)
import Reactivegas.Page.Part (Thing, purchaseThing)
import Reactivegas.Page.State (Action(..), money)
import Reactivegas.Supply (bare)
import Reactivegas.Words (Words)

-- | The names the answers are kept under.
lastKey :: String -> String
lastKey stem = stem <> "last-day"

arrivalKey :: String -> String
arrivalKey stem = stem <> "arrival-day"

-- | The answer that the day is not known.
unknown :: String
unknown = "unknown"

-- | Buttons for the days one mostly wants, and the calendar for the others.
-- | Nothing is chosen in advance.
days :: forall m. Card -> String -> { ask :: String, label :: String } -> Array { value :: String, label :: String } -> Html m
days c key say offers = HH.div [ cls "question" ]
  [ HH.div
      [ cls "choices"
      , HP.attr (HH.AttrName "role") "group"
      , HP.attr (HH.AttrName "aria-label") say.ask
      ]
      (offers <#> \o -> HH.button
          [ HP.type_ HP.ButtonButton
          , HP.attr (HH.AttrName "aria-pressed") (show (chosen == o.value))
          , HE.onClick \_ -> Type key o.value
          ]
          [ HH.text o.label ])
  , HH.label_
      [ HH.span_ [ HH.text say.label ]
      , HH.input
          [ HP.type_ HP.InputDate
          , HP.name key
          , HP.attr (HH.AttrName "min") (dayAfter 0)
          , HP.value (if chosen == unknown then "" else chosen)
          , HE.onValueInput (Type key)
          ]
      ]
  ]
  where
  chosen = typed c.st key

-- | The days offered for the last one, once each is later than the one in force.
lastOffers :: Card -> Maybe Number -> Array { value :: String, label :: String }
lastOffers c now = Array.mapMaybe offer [ 1, 2, 3, 7, 14 ]
  where
  offer n =
    let
      day = dayAfter n
    in
      if maybe false (\t -> maybe true (_ <= t) (overAt day)) now then Nothing
      else Just { value: day, label: c.words.days.within n }

-- | Why what is written cannot be the last day, or the instant it is over.
lastAnswer :: Card -> String -> Maybe Number -> { said :: Maybe Number, why :: Words -> String }
lastAnswer c key now = case overAt (typed c.st key) of
  Nothing -> { said: Nothing, why: _.days.choose }
  Just t
    | not (toCome t) -> { said: Nothing, why: _.days.gone }
    | maybe false (t <= _) now -> { said: Nothing, why: _.days.notLater }
    | otherwise -> { said: Just t, why: _.days.choose }

-- | Opening a purchase: the last day, and on to the next question.
askLast :: forall m. Card -> { stem :: String, orders :: Boolean, next :: Thing } -> Array (Html m)
askLast c x =
  [ HH.p_ [ HH.strong_ [ HH.text ask ] ]
  , explain (if x.orders then w.days.lastWhy else w.days.lastWhyPledges)
  , explain w.days.lastExample
  , days c key { ask, label: w.days.other } (lastOffers c Nothing)
  , row [ strongKeyed [ key ] c.st (maybe (Unwritten answer.why) (const (Open x.next)) answer.said) w.start.next ]
  ]
  where
  w = c.words
  key = lastKey x.stem
  ask = if x.orders then w.days.askLast else w.days.askLastPledges
  answer = lastAnswer c key Nothing

-- | The day of arrival, what was chosen before, and the button that opens the
-- | purchase. `opening` is given the two days, and what to forget afterwards.
askArrival
  :: forall m
   . Card
  -> { stem :: String, orders :: Boolean, open :: String }
  -> ({ closes :: Number, arrives :: Maybe String, keys :: Array String } -> Action)
  -> Array (Html m)
askArrival c x opening =
  arrivalQuestion c key
    <>
      [ slot (map (\t -> note ((if x.orders then w.days.until else w.days.untilPledges) (lastDay w.code t) (wholeDay t))) (Array.fromFoldable last.said))
      , row [ strongKeyed [ key ] c.st act x.open ]
      ]
  where
  w = c.words
  key = arrivalKey x.stem
  last = lastAnswer c (lastKey x.stem) Nothing
  act = case last.said, arrivalAnswer c key of
    Nothing, _ -> Unwritten last.why
    _, Nothing -> Unwritten _.days.chooseArrival
    Just closes, Just a -> opening { closes, arrives: a.day, keys: [ lastKey x.stem, key ] }

-- | The question itself, and what it is for.
arrivalQuestion :: forall m. Card -> String -> Array (Html m)
arrivalQuestion c key =
  [ HH.p_ [ HH.strong_ [ HH.text w.days.askArrival ] ]
  , explain w.days.arrivalWhy
  , explain w.days.arrivalExample
  , days c key { ask: w.days.askArrival, label: w.days.otherArrival } [ { value: unknown, label: w.days.notKnown } ]
  ]
  where
  w = c.words

-- | A day, or that it is not known; nothing while neither is said.
arrivalAnswer :: Card -> String -> Maybe { day :: Maybe String }
arrivalAnswer c key = case typed c.st key of
  said
    | said == unknown -> Just { day: Nothing }
    | isJust (overAt said) -> Just { day: Just said }
    | otherwise -> Nothing

-- | Whether the days said for a purchase about to be opened are all there: what
-- | was typed is gone once the page is read again.
arriving :: (String -> String) -> String -> Boolean
arriving written stem = maybe false toCome (overAt (written (lastKey stem)))

-- | Whether the last day of a purchase is over.
dayPast :: Buy -> Boolean
dayPast b = maybe false (not <<< toCome) b.closes

-- | Why nobody orders any more in an open purchase, if so.
closedWhy :: Card -> Buy -> Maybe String
closedWhy c b =
  if not b.taking && isJust b.offer then Just (closedBy c b)
  else b.closes >>= \t ->
      if toCome t then Nothing
      else Just ((if isJust b.offer then w.days.over else w.days.overPledges) (lastDay w.code t) <> " " <> if b.buyer == c.me then w.days.youMove else w.days.buyerMoves (c.name b.buyer))
  where
  w = c.words

-- | What a purchase says of its days to everybody.
daysOf :: forall m. Card -> Buy -> Array (Html m)
daysOf c b = maybe [] last b.closes <> arrival
  where
  w = c.words
  last t
    -- once the orders are closed there is no day left to order until
    -- but both are said: whoever asks for a later day takes it for open
    | not b.taking && isJust b.offer = (if toCome t then [ note (w.days.dayIfReopened (lastDay w.code t)) ] else []) <> [ note (closedBy c b) ]
    | toCome t = [ note ((if isJust b.offer then w.days.until else w.days.untilPledges) (lastDay w.code t) (wholeDay t)) ]
    | otherwise = Array.fromFoldable (note <$> closedWhy c (b { taking = true }))
  arrival = case b.arrives of
    Just day -> [ note (w.days.arrives (dayNamed w.code day)) ]
    Nothing -> if isJust b.closes then [ note w.days.arrivalUnknown ] else []

-- | The lines that open the two questions again, for whoever opened it.
daysLines :: Card -> Buy -> Array Entry
daysLines c b =
  if c.me /= b.buyer then []
  else
    [ line (purchaseThing b.purchase "until") w.days.lastTitle (if isJust b.closes then "" else w.days.lastMissing) (maybe "" (lastDayShort w.code) b.closes)
    , line (purchaseThing b.purchase "arrives") w.days.arrivalTitle "" (maybe "" (dayShort w.code) b.arrives)
    ]
  where
  w = c.words

-- | Move the last day later, or say one where there was none.
moveLast :: forall m. Card -> Buy -> Array (Html m)
moveLast c b =
  [ HH.p_ [ HH.strong_ [ HH.text ask ] ] ]
    <> maybe [ explain w.days.addWhy ] (\t -> [ note ((if toCome t then w.days.nowLast else w.days.nowOver) (lastDay w.code t)), explain w.days.onlyLater ]) b.closes
    <> (if stopped then [ note w.days.staysClosed ] else [])
    <>
      [ days c key { ask, label: w.days.other } (lastOffers c b.closes)
      , row [ strongKeyed [ key ] c.st act w.days.say ]
      ]
  where
  w = c.words
  key = lastKey (b.purchase <> " ")
  stopped = not b.taking && isJust b.offer
  ask = if isJust b.closes then w.days.askMove else if isJust b.offer then w.days.askLast else w.days.askLastPledges
  answer = lastAnswer c key b.closes
  act = case answer.said of
    Nothing -> Unwritten answer.why
    Just t -> ThenOpen (purchaseThing b.purchase "") $ SignWritten [ key ] (if stopped then _.days.lastSaidClosed else _.days.lastSaid)
      (money (encodeJson { t: "closeOn", purchase: b.purchase, closes: t }))

-- | Say when the goods arrive, or that it is not known after all.
moveArrival :: forall m. Card -> Buy -> Array (Html m)
moveArrival c b =
  arrivalQuestion c key
    <> maybe [] (\day -> [ note (w.days.arrives (dayNamed w.code day)) ]) b.arrives
    <> [ row [ strong c.st act w.days.say ] ]
  where
  w = c.words
  key = arrivalKey (b.purchase <> " ")
  act = case arrivalAnswer c key of
    Nothing -> Unwritten _.days.chooseArrival
    Just a
      | a.day == b.arrives -> Unwritten _.days.sameArrival
      | otherwise -> ThenOpen (purchaseThing b.purchase "") $ SignWritten [ key ] (if isJust a.day then _.days.arrivalSaid else _.days.arrivalTaken)
          (money (bare (encodeJson { t: "arriveOn", purchase: b.purchase, arrives: a.day })))

-- | That whoever takes care of the purchase closed the orders, and how one can
-- | still order.
closedBy :: Card -> Buy -> String
closedBy c b = if b.buyer == c.reader then (if dayPast b then c.words.days.moveFirst else c.words.supply.ordersClosedByYou) else c.words.supply.ordersClosed (c.name b.buyer)
