-- | The producers where members say what they think of them: what the group has
-- | written of each, what members think, changing it by the admins' vote, and
-- | taking one off.
module Reactivegas.Page.Opinions
  ( changeCard
  , decidedSaid
  , knownCard
  , knownList
  , recordCard
  , removeCard
  , stands
  , textKey
  , thoughtOf
  , thoughts
  , titleKey
  , writeCard
  ) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Halogen.HTML as HH
import Reactivegas.Model (Entry, Known, ProducerRecord, View, buyOf, plain, producerCalled)
import Reactivegas.Page.Html (Card, Html, button, card, danger, explain, field, folded, line, lines, listed, longField, note, row, slot, strong, strongKeyed, them, typed)
import Reactivegas.Page.Offers (offerLine, writeOffer)
import Reactivegas.Page.Part (Part(..))
import Reactivegas.Page.State (Action(..), State, money)
import Reactivegas.Page.Statements (statements)
import Reactivegas.Still as Still
import Reactivegas.Supply (bare)
import Reactivegas.Words (Words)

-- | How the admins' latest vote on what is written of a producer ended.
decidedSaid :: View -> { producer :: String, carried :: Boolean, yes :: Int, no :: Int } -> Words -> String
decidedSaid v d w = (if d.carried then w.opinions.changed else w.opinions.notChanged) (producerCalled v d.producer) (show d.yes) (show d.no)

-- | How many would buy from it, and how many would rather not.
thoughtOf :: Words -> Known -> String
thoughtOf w k = case Array.partition _.wouldBuy k.opinions of
  { yes: [], no: [] } -> w.opinions.nobodyYet
  { yes, no } -> String.joinWith ", "
    ((if Array.null yes then [] else [ w.opinions.wouldBuy (Array.length yes) ]) <> (if Array.null no then [] else [ w.opinions.wouldNot (Array.length no) ]))

-- | All the producers known: a line opens one of them.
knownList :: forall m. Card -> Array Known -> Html m
knownList c all = card w.supply.producers
  [ explain w.opinions.explain
  , slot (if Array.null all then [ note w.opinions.none ] else [])
  , lines c.st (map (\k -> line [ "producer", k.producer ] (producerCalled c.view k.producer) (thoughtOf w k) "") all)
  ]
  where
  w = c.words

-- | What is written of it.
record :: forall m. Words -> ProducerRecord -> Array (Html m)
record w r =
  (if r.about == "" && Array.null r.entries then [ note w.opinions.noText ] else [])
    <> (if r.about == "" then [] else [ HH.p_ [ HH.text r.about ] ])
    <> map (\e -> HH.p_ [ HH.strong_ [ HH.text e.title ], HH.text (": " <> e.text) ]) r.entries

-- | One producer, alone: what is written, what members think and what oneself
-- | does, its offers, and what there is to do about it.
knownCard :: forall m. Card -> Known -> Html m
knownCard c k = card (producerCalled v k.producer)
  [ slot (if isJust k.change then [ lines st [ line [ "vote", k.producer ] w.opinions.changing (if mine then w.opinions.youVote else w.opinions.adminsOnly) "" ] ] else [])
  , slot (map (\d -> note (decidedSaid v d w)) (Array.filter (\d -> d.producer == k.producer) v.recordsDecided))
  , slot (record w k.record)
  , slot (opinionsOf c k)
  , slot (if me == "" then [] else if isJust own then [ folded w.opinions.yours (thinking c k own) ] else thinking c k own)
  , slot
      let
        offers = Array.filter (\o -> o.producer == k.producer) v.supply.offers
      in
        if Array.null offers then [] else [ note w.supply.offers, lines st (map (offerLine c) offers) ]
  , slot
      -- where one orders: the offers alone do not say it
      let
        open = Array.filter (\p -> maybe false (\b -> b.producer == k.producer) (buyOf v p.purchase)) v.money.purchases
      in
        if not (Array.null open) then [ note (w.supply.buying (String.joinWith ", " (map _.purchase open))) ]
        else if admin then
          [ note w.supply.notBuyingYet
          , row [ button st (Begin Purchases [ "open" ] [ Tuple "purchase-producer" k.producer ]) w.supply.buyFrom ]
          ]
        else [ note w.supply.notBuying ]
  , slot (if me == "" then [] else [ writeOffer c k.producer ])
  , slot (statements c { t: "producer", name: Just k.producer })
  , slot
      if me == "" then []
      else
        [ lines st
            ( (if isNothing k.change then [ line [ "change", k.producer ] w.opinions.change "" "" ] else [])
                <> (if admin then [ line [ "remove", k.producer ] w.opinions.remove "" "" ] else [])
            )
        ]
  ]
  where
  { st, me, admin } = c
  v = c.view
  w = c.words
  own = Array.find (\o -> o.author == me) k.opinions
  mine = maybe false (Array.elem me <<< _.toVote) (Object.lookup k.producer v.recordVotes)

-- | What each member thinks of it.
opinionsOf :: forall m. Card -> Known -> Array (Html m)
opinionsOf c k
  | Array.null k.opinions = [ note w.opinions.nobodyYet ]
      where
      w = c.words
  | otherwise = [ note w.opinions.opinions ] <> map one k.opinions
      where
      w = c.words
      own o = o.author == c.me
      one o = HH.p_
        [ HH.strong_ [ HH.text (if own o then said w.opinions.youYes w.opinions.youNo o else c.name o.author) ]
        , HH.text
            ( (if own o then "" else ": " <> said w.opinions.isYes w.opinions.isNo o)
                <> (if o.why == "" then "" else ". " <> o.why)
                <> (if o.edition < k.edition then " (" <> w.opinions.before <> ")" else "")
            )
        ]
      said yes no o = if o.wouldBuy then yes else no

-- | The same beside a purchase from it, for the admins who vote on that: it
-- | forbids nothing.
thoughts :: forall m. Card -> String -> Array (Html m)
thoughts c producer = case Array.find (\k -> k.producer == producer) (fromMaybe [] c.view.supply.written) of
  Just k | not (Array.null k.opinions) ->
    [ folded (c.words.opinions.opinions <> ": " <> thoughtOf c.words k) (Array.drop 1 (opinionsOf c k)) ]
  _ -> []

-- | The two things one can say, with why.
thinking :: forall m r. Card -> Known -> Maybe { wouldBuy :: Boolean, why :: String | r } -> Array (Html m)
thinking c k own =
  [ note w.opinions.think
  , explain w.opinions.thinkWhy
  , longField shown key w.opinions.why
  , row
      ( [ button st (says true) w.opinions.yes, button st (says false) w.opinions.no ]
          <> (if isJust own then [ button st (Sign _.opinions.unsaid (bare' Nothing Nothing)) w.opinions.unsay ] else [])
      )
  ]
  where
  { st } = c
  w = c.words
  key = "think " <> k.producer
  -- what one had said is there to be changed
  shown = st { inputs = Object.insert key why st.inputs }
  why = fromMaybe (maybe "" _.why own) (Object.lookup key st.inputs)
  says yes = SignWritten [ key ] (\x -> x.opinions.thought yes) (bare' (Just yes) (Just (String.trim why)))
  bare' wouldBuy reason = money (bare (encodeJson { t: "think", producer: k.producer, wouldBuy, why: reason }))

-- | The change proposed, which the admins vote on.
changeCard :: forall m. Card -> Known -> Html m
changeCard c k = card (producerCalled v k.producer) $ maybe []
  ( \change ->
      [ note (w.opinions.changeOf (them c change.proposer))
      , HH.p_ [ HH.text w.opinions.adminsVote ]
      , slot (if change.record.name == k.record.name then [] else [ HH.p_ [ HH.strong_ [ HH.text (w.opinions.calledSo change.record.name) ] ] ])
      , slot (record w change.record)
      , folded w.opinions.toRead (record w k.record)
      , note (w.vote.tally (listed c change.yes) (listed c change.no))
      , slot $ maybe []
          ( \lacks ->
              (if lacks.missing > 0 then [ note (w.supply.missing lacks.missing) ] else [])
                <> (if Array.null lacks.toVote then [] else [ note (w.supply.toVote (listed c lacks.toVote)) ])
          )
          votes
      , slot (if admin then [] else [ note w.opinions.adminsOnly ])
      , slot (if voted change then [ note w.supply.changeMind ] else [])
      , slot
          [ row
              ( ( if not admin then []
                  else (if Array.elem me change.yes then [] else [ (if voted change then button else strong) st (ballot "yes") w.supply.yes ])
                    <> (if Array.elem me change.no then [] else [ button st (ballot "no") w.supply.no ])
                )
                  <> (if change.proposer == me then [ button st (Sign _.supply.withdrawn (event "withdrawRecord")) w.supply.withdraw ] else [])
              )
          ]
      ]
  )
  k.change
  where
  { st, me, admin } = c
  v = c.view
  w = c.words
  votes = Object.lookup k.producer v.recordVotes
  voted change = Array.elem me (change.yes <> change.no)
  event t = money (encodeJson { t, producer: k.producer })
  ballot b = ThenTell k.producer
    ( SignShown (Still.record k.producer (map _.opened votes)) _.supply.voted
        (money (encodeJson { t: "voteRecord", producer: k.producer, ballot: b }))
    )

-- | Write a producer down.
writeCard :: forall m. Card -> Html m
writeCard c = card w.opinions.write
  [ explain w.opinions.writeWhy
  , explain w.opinions.writeExample
  , slot (Array.take 1 fields)
  -- where one is writing, or on a phone it is not seen
  , slot (if Array.null there then [] else [ note w.opinions.alreadyThere, lines st (map (\k -> line [ "producer", k.producer ] (producerCalled c.view k.producer) (thoughtOf w k) "") there) ])
  , slot (Array.drop 1 fields)
  , row
      [ strongKeyed [ stem <> "name" ] st
          ( case written st stem nothing of
              Nothing -> Unwritten _.opinions.problem.half
              Just r
                | r.name == "" -> Unwritten _.supply.problem.name
                | otherwise -> ThenOpen [ "producer", show number ]
                    (SignWritten (recordKeys st stem nothing) _.opinions.written (money (encodeJson { t: "introduce", number, record: r })))
          )
          w.opinions.writeIt
      ]
  ]
  where
  { st } = c
  w = c.words
  stem = "producer-"
  fields = recordFields c stem nothing
  number = fromMaybe 1 c.view.supply.nextProducer
  -- two may have one name: it is said, and forbids nothing
  there = case plain (typed st (stem <> "name")) of
    "" -> []
    name -> Array.filter (\k -> plain (producerCalled c.view k.producer) == name) (fromMaybe [] c.view.supply.written)
  nothing = { name: "", about: "", entries: [] }

-- | Propose how it should read instead.
recordCard :: forall m. Card -> Known -> Html m
recordCard c k = card w.opinions.change
  [ explain w.opinions.changeWhy
  , slot (recordFields c stem k.record)
  , row
      [ strongKeyed [ stem <> "name" ] st
          ( case written st stem k.record of
              Nothing -> Unwritten _.opinions.problem.half
              Just r
                | r.name == "" -> Unwritten _.supply.problem.name
                | r == k.record -> Unwritten _.opinions.problem.same
                | otherwise -> ThenOpen [ "vote", k.producer ]
                    (SignWritten (recordKeys st stem k.record) _.opinions.proposed (money (encodeJson { t: "proposeRecord", producer: k.producer, record: r })))
          )
          w.opinions.propose
      ]
  ]
  where
  { st } = c
  w = c.words
  stem = "record " <> k.producer <> " "

-- | An admin takes it off, once told what goes with it.
removeCard :: forall m. Card -> Known -> Html m
removeCard c k = card (producerCalled c.view k.producer)
  [ explain w.opinions.removeWhy
  , HH.p_ [ HH.text w.opinions.removeThink ]
  , slot
      if stands c.view k then [ note w.opinions.inUse ]
      else [ row [ danger c.st (ThenOpen [] (Sign _.opinions.removed (money (encodeJson { t: "takeOff", producer: k.producer })))) w.opinions.removeIt ] ]
  ]
  where
  w = c.words

-- | Whether a purchase from it is open.
stands :: View -> Known -> Boolean
stands v k = Array.any (\b -> b.producer == k.producer) v.supply.buys

-- --------------------------------------------------------
-- The fields of a record
-- --------------------------------------------------------

recordFields :: forall m. Card -> String -> ProducerRecord -> Array (Html m)
recordFields c stem r =
  [ field shown (stem <> "name") w.supply.producerName
  , longField shown (stem <> "about") w.opinions.about
  , note w.opinions.lines
  , explain w.opinions.linesWhy
  , slot
      ( rows c.st stem r >>= \n ->
          [ field shown (titleKey stem n) w.opinions.heading
          , field shown (textKey stem n) w.opinions.under
          ]
      )
  ]
  where
  w = c.words
  -- what is written now is there to be changed
  shown = c.st
    { inputs = Array.foldl (\inputs key -> Object.insert key (inField c.st stem r key) inputs) c.st.inputs (recordKeys c.st stem r) }

titleKey :: String -> Int -> String
titleKey stem n = stem <> "title " <> show n

textKey :: String -> Int -> String
textKey stem n = stem <> "text " <> show n

-- | What is in a field: what one wrote, or else what is in the record.
inField :: State -> String -> ProducerRecord -> String -> String
inField st stem r key = fromMaybe (fromMaybe "" (Object.lookup key there)) (Object.lookup key st.inputs)
  where
  there = Object.fromHomogeneous { }
    # Object.insert (stem <> "name") r.name
    # Object.insert (stem <> "about") r.about
    # \o -> Array.foldl (\o' (n) -> maybe o' (\e -> Object.insert (titleKey stem n) e.title (Object.insert (textKey stem n) e.text o')) (Array.index r.entries n)) o (Array.range 0 (Array.length r.entries))

-- | The lines of the record, those added, and an empty one after them.
rows :: State -> String -> ProducerRecord -> Array Int
rows st stem r = Array.range 0 (upTo (Array.length r.entries))
  where
  upTo n
    | n >= 19 = 19
    | blank n = n
    -- another pair comes once the one before is whole
    | half n && Array.all blank (Array.range (n + 1) 19) = n
    | otherwise = upTo (n + 1)
  half n = (typed st (titleKey stem n) == "") /= (typed st (textKey stem n) == "")
  blank n = typed st (titleKey stem n) == "" && typed st (textKey stem n) == ""

recordKeys :: State -> String -> ProducerRecord -> Array String
recordKeys st stem r = [ stem <> "name", stem <> "about" ] <> (rows st stem r >>= \n -> [ titleKey stem n, textKey stem n ])

-- | The record as the fields say; nothing when a line is half written.
written :: State -> String -> ProducerRecord -> Maybe ProducerRecord
written st stem r =
  if Array.any (\e -> (e.title == "") /= (e.text == "")) entries then Nothing
  else Just { name: at (stem <> "name"), about: at (stem <> "about"), entries: Array.filter (\e -> e.title /= "") entries }
  where
  at = String.trim <<< inField st stem r
  entries = map (\n -> { title: at (titleKey stem n), text: at (textKey stem n) }) (rows st stem r) :: Array Entry
