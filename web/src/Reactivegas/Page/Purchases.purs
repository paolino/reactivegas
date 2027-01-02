-- | A purchase: its pledges, its vote, paying it, and opening one.
module Reactivegas.Page.Purchases
  ( askVote
  , asksDays
  , bareAmount
  , hasScreen
  , newPurchase
  , openAgain
  , partsFrom
  , pay
  , payable
  , purchaseCard
  , purchaseLine
  , voting
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Foldable (for_, sum, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object (Object)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Reactivegas.May (Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Good, Purchase, Settled, Target, View, boughtTime, buyOf, called, closing, costOf, decided, isAdmin, offerOf, onTheList, ordered, pledgedByOrder, producerCalled, mostPaid, questionsOn, readAmount, seenBy, settled, uneven, wishKey)
import Reactivegas.Days (dayShort, lastDayShort, toCome)
import Reactivegas.Page.Days (arriving, askArrival, askLast, closedWhy, dayPast, daysLines, daysOf, moveArrival, moveLast)
import Reactivegas.Page.Html (Card, Html, Entry, button, card, cls, danger, explain, field, folded, inOrder, instead, line, lines, listed, note, offered, only, pick, quiet, row, shownAmountButton, slot, strong, them, typed, voters, keyed, strongKeyed)
import Reactivegas.Page.Opinions (thoughts)
import Reactivegas.Page.Orders (about, against, beforeAccepting, beforePaying, changedSince, goneSaid, notReached, orders, takeOut, takenAway, takesNow, yourOrder)
import Reactivegas.Page.Part (Part(..), purchaseThing)
import Reactivegas.Page.Parts (reasons)
import Reactivegas.Page.Requests (latestOffer, offersOf, openFrom, opens)
import Reactivegas.Page.Talk (talk, talkLine)
import Reactivegas.Page.State (Action(..), Handler, State, complain, fresh, inView, money, partKey, priceKey, signUnless)
import Reactivegas.Past as Past
import Reactivegas.Rules (ask)
import Reactivegas.Server (Loaded)

import Reactivegas.Still (Still)
import Reactivegas.Still as Still
import Reactivegas.Tell as Tell
import Reactivegas.Supply (bare, netPrice, portion, price)
import Reactivegas.Talk (decoded)
import Reactivegas.Words (Words)


-- | The line of an open purchase: why it waits for the reader, or how it stands
-- | with them.
purchaseLine :: Card -> Purchase -> Entry
purchaseLine c p = line (purchaseThing p.purchase "") p.purchase (from <> arriving <> refused <> said) till
  where
  { me, words: w, view: v } = c
  till
    | maybe false (\b -> not b.taking && isJust b.offer) buy = w.days.closed
    | otherwise = maybe "" (\t -> if toCome t then w.days.untilShort (lastDayShort w.code t) else w.days.dayOver) (buy >>= _.closes)
  mine = has me p
  buy = buyOf v p.purchase
  target = closing p.purchase
  refused = if decided v target == Just "no" && not p.permitted && Array.null (questionsOn v target) then w.purchase.votedNo <> " " else ""
  -- two purchases can have much the same name, or the same one after the other
  arriving = maybe "" (\day -> w.days.arrivesShort (dayShort w.code day) <> " ") (buy >>= _.arrives)
  from = maybe "" (\b -> w.supply.from (producerCalled v b.producer) <> " ") buy
  said = case reasons v c.st.talk.read me p of
    [] -> w.why.openedBy (them c p.referente) <> if me == "" then "" else " " <> standing
    some -> String.joinWith " " (map (_ $ w) some)
  standing
    | mine /= 0.0 = (if maybe false pledgedByOrder buy then w.why.ordered else w.why.pledged) (w.amount mine)
    -- of what costs nothing, or not pledged yet
    | maybe false (\b -> not (Array.null (ordered b me))) buy = w.why.haveOrdered
    | Just gone <- buy >>= takenAway v me = goneSaid c gone
    | isJust (buy >>= _.offer) = w.why.notOrdered
    | otherwise = w.why.notPledged

-- | What a member has in a purchase, accepted or not yet.
has :: String -> Purchase -> Number
has me p = fromMaybe 0.0 (Object.lookup me p.pending) + fromMaybe 0.0 (Object.lookup me p.accepted)

-- | Whether a purchase has this screen for who reads it: their order or pledge,
-- | everybody's, and stopping it.
hasScreen :: View -> String -> Purchase -> String -> Boolean
hasScreen v me p = case _ of
  "order" -> me /= "" && (isJust offer || pledging /= NotYours || has me p /= 0.0 || isJust (Object.lookup me p.accepted))
  "all" -> isJust offer || not (Object.isEmpty p.accepted && Object.isEmpty p.pending)
  "close" -> May.pay v me p == Offered && mostPaid v.rules.config
  "stop" -> May.close v me p == Offered || May.cancel v me p /= NotYours
  "until" -> asked
  "arrives" -> asked
  "talk" -> true
  _ -> false
  where
  buy = buyOf v p.purchase
  asked = me /= "" && May.owner v me p && isJust buy
  offer = buy >>= _.offer >>= offerOf v
  -- where an order pledges, there is no pledging beside it; and without a list
  -- to order from, the last day is that of the pledges
  pledging = if maybe false pledgedByOrder buy || pledgesOver v p then NotYours else May.pledge v me p

-- | Whether the last day of a purchase is over: then nobody pledges, and nobody
-- | changes what they have there themselves.
pledgesOver :: View -> Purchase -> Boolean
pledgesOver v p = maybe false dayPast (buyOf v p.purchase)

-- | One open purchase: where it stands, what waits for the reader in it, and
-- | the lines that open the rest, each alone on the screen: one's order, all of
-- | them, and stopping it.
purchaseCard :: forall m. Card -> Purchase -> Html m
purchaseCard c p =
  let
    target = closing p.purchase
    isOwner = May.owner v me p
    most = mostPaid v.rules.config
    -- where an order pledges, there is no pledging beside it
    together = maybe false pledgedByOrder buy
    pledging = if together || pledgesOver v p then NotYours else May.pledge v me p
    accepting = May.accept v me p
    paying = May.pay v me p
    closingIt = May.close v me p
    cancelling = if closingIt == Offered then NotYours else May.cancel v me p
    total = accepted p
    outcome = decided v target
    buy = buyOf v p.purchase
    offer = buy >>= _.offer >>= offerOf v
    questions = questionsOn v target
    -- what is said once a pledge is answered: how much, and whose
    theirs own other u x w' = if u == reader then own (w'.amount x) else other (w'.amount x) (name u)
    event t = money (encodeJson { t, purchase: p.purchase })
    regarding t u = money (encodeJson { t, member: u, purchase: p.purchase })
    at' = purchaseThing p.purchase
    time = boughtTime v p.purchase
    -- what was asked for stops waiting once it is opened, and is still said here
    unopened = Object.delete (wishKey p.purchase time) st.talk.read
    part which = only st (at' which)
    -- what the reader has in it, accepted or not yet
    mine = has me p
    over = isJust (buy >>= closedWhy c)
    refusedHere = outcome == Just "no" && not p.permitted && Array.null questions && hasScreen v me p "stop"
    -- each order or pledge its owner has not answered, with the buttons
    unanswered = map
        ( \(Tuple u a) -> row $
            [ HH.span_ [ HH.text (w.purchase.waiting (name u) (w.amount a)) ] ]
              <> beforeAccepting c p u a
              <> offered accepting [ strong st (SignShown (Still.waiting who p.purchase u a (maybe [] (\b -> ordered b u) buy)) (\w' -> theirs w'.done.yoursAccepted w'.done.pledgeAccepted u a w') (regarding "acceptPledge" u)) w.purchase.accept ]
              <>
                if isOwner && not (u == me && pledgesOver v p) then [ button st (SignShown (Still.waiting who p.purchase u a (maybe [] (\b -> ordered b u) buy)) (\w' -> theirs w'.done.yoursRefused w'.done.pledgeRefused u a w') (regarding "refusePledge" u)) w.purchase.refuse ]
                else []
        )
        (pairs p.pending)
    everybody = Array.length (Array.nub (map _.member (maybe [] _.orders buy) <> Object.keys p.pending <> Object.keys (Object.filter (_ /= 0.0) p.accepted)))
    corrected u x = money (encodeJson { t: "correctPledge", member: u, purchase: p.purchase, amount: x })
  in
    card p.purchase
      [ only st (at' "") $
      [ slot (map (\why -> HH.p [ cls "why" ] [ HH.text (why w) ]) (reasons v unopened me p))
      , slot (maybe [] (about c) buy)
      , slot (maybe [] (daysOf c) buy)
      , slot $
          [ note
              ( w.purchase.openedBy (them c p.referente) (w.amount total) <> " "
                  <>
                    if p.permitted || outcome == Just "yes" then w.purchase.votedYes
                    else if not (Array.null questions) then w.purchase.voting
                    else if outcome == Just "no" then w.supply.votedNo
                    else if over then ""
                    else w.purchase.collecting
              )
          ]
            <> (if isJust outcome && Array.null questions then maybe [] (ballots c) (Object.lookup p.purchase v.voted) else [])
            -- an admin who was asked to vote looks for the buttons
            <> (if isJust outcome && not over && Array.null questions && isAdmin v reader && maybe false (\x -> not (Array.elem reader (x.yes <> x.no))) (Object.lookup p.purchase v.voted) then [ note w.vote.decidedAlready ] else [])
            <> map (note <<< without)
              (Array.fromFoldable (Object.lookup p.purchase v.votedWithout))
            -- whoever was about to vote is told where the buttons went
            <> map (\x -> note (if x == reader then w.purchase.voteTakenYou else w.purchase.voteTaken (name x)))
              (if p.permitted || isJust outcome || over || not (Array.null questions) then [] else Array.fromFoldable (Object.lookup p.purchase v.takenBack))
            <> map
              ( \x -> note
                  if x.refused then w.purchase.refusedYours (name x.by) (w.amount x.from)
                  else if x.by == reader then w.purchase.changedOwn (w.amount x.from) (w.amount x.to)
                  else w.purchase.changedYours (name x.by) (w.amount x.from) (w.amount x.to)
              )
              -- an order refused or taken out is said beside where one orders again
              (Array.filter (\x -> x.purchase == p.purchase && not (together && x.to == 0.0)) v.pledgesChanged)
      , slot unanswered
      , slot (changedSince c p)
      , slot (fromMaybe [] (notReached c <$> buy <*> offer))
      , slot (if c.admin && (not (Array.null questions) || May.askVote v me p == May.Offered) then [ note (w.purchase.whatVoted <> (if pledgesOver v p || over || outcome == Just "no" && Array.null questions then "" else " " <> w.purchase.meanwhile)) ] else [])
      , slot $
          Array.concatMap
              ( \q -> voting c q.proposer (Still.voting q.question)
                  (Just p.referente)
                  q.question
                  q.yes
                  q.no
              )
              questions
            -- after a no what is left to do is to give everything back; asking again comes after
            <> (if refusedHere then [ row [ strong st (Open (at' "stop")) w.why.stop ] ] else [])
            <> offered (May.askVote v me p) [ row [ (if Object.isEmpty p.pending && not refusedHere then strong else button) st (AskVote (Still.asking who p) ("purchase-" <> p.purchase) target) w.purchase.ask ] ]
            <> offered paying (beforePaying c p)
            <> offered paying
              [ if most then row [ strong st (Open (at' "close")) w.purchase.toClose ]
                else if not (Array.null (uneven v p)) then note w.supply.settleFirst
                else row [ strong st (Pay p (settled v p)) (w.purchase.pay (w.amount total)) ]
              ]
            <> instead w [ accepting, paying ]
            <> (if c.admin && not isOwner && closingIt /= Offered then [ note (w.purchase.onlyOpener (them c p.referente)) ] else [])
      , lines st
          ( ( if not (hasScreen v me p "order") then []
              else [ line (at' "order") (if isJust offer then w.supply.yourOrder else w.why.yourPledge) (if isJust offer && over then w.days.closed else "") (if mine == 0.0 then "" else w.amount mine) ]
            )
              <> (if not (hasScreen v me p "all") then [] else [ line (at' "all") (if isJust offer then w.supply.overview else w.why.pledgesTitle) (w.why.people everybody <> if isOwner && isJust offer then ": " <> (if over then w.supply.overviewClosed else w.supply.overviewWhy) else "") (w.amount (total + sum (Object.values p.pending))) ])
              <> [ talkLine c (at' "talk") p.purchase time ]
              <> (if hasScreen v me p "until" then maybe [] (daysLines c) buy else [])
              <> (if hasScreen v me p "stop" && not refusedHere then [ line (at' "stop") w.why.stop "" "" ] else [])
          )
      ]
      , part "all" $
      [ HH.p_ [ HH.strong_ [ HH.text (if isJust offer then w.supply.overview else w.why.pledgesTitle) ] ]
      , slot (fromMaybe [] (against c p <$> buy <*> offer))
      -- answered here too, before the orders are closed and sent
      , slot (if isOwner then unanswered else [])
      , slot (Array.fromFoldable (orders c p <$> buy <*> offer))
      , HK.div_ $ map
          ( \(Tuple u a) -> Tuple u
              if isOwner && u == me && pledgesOver v p || most && not together then HH.p_ [ HH.text (name u <> ": " <> w.amount a) ]
              else if most then HH.text ""
              else if isOwner && together then
                if a == 0.0 then HH.text "" else folded (name u <> ": " <> w.amount a) [ takeOut c p u a ]
              else if isOwner then
                folded (name u <> ": " <> w.amount a)
                  [ row
                      [ field st ("accepted-" <> p.purchase <> "-" <> u) w.purchase.newAmount
                      , keyed [ "accepted-" <> p.purchase <> "-" <> u ] st
                          ( SignAmountShown (Still.accepted who p.purchase u a (maybe 0.0 (\b -> costOf b u) buy))
                              (\x w' -> theirs w'.done.yoursChanged w'.done.pledgeChanged u x w')
                              (corrected u)
                              ("accepted-" <> p.purchase <> "-" <> u)
                          )
                          w.purchase.changeThis
                      ]
                  ]
              -- the orders say it already
              else if together then HH.text ""
              else HH.p_ [ HH.text (name u <> ": " <> w.amount a) ]
          )
          (pairs p.accepted)
      ]
      , part "order" $
      [ slot (if isJust offer then [] else [ HH.p_ [ HH.strong_ [ HH.text w.why.yourPledge ] ] ])
      , slot (if fromMaybe false (takesNow <$> buy) then fromMaybe [] (notReached c <$> buy <*> offer) else [])
      , slot (fromMaybe [] (yourOrder c p <$> buy <*> offer))
      -- with a list to choose from, writing an amount is the exception
      , slot $ offered pledging
          let
            byAmount = shownAmountButton st (Still.open who p.purchase) ("pledge-" <> p.purchase) w.purchase.pledge (\x w' -> w'.done.pledged (w'.amount x)) \a -> money (encodeJson { t: "pledge", member: me, purchase: p.purchase, amount: a })
          in
            (if isJust offer then [ folded w.supply.otherAmount [ byAmount ] ] else [ byAmount ])
              <> if most then [ explain w.purchase.mostYouPay ] else []
      , slot $ if isNothing offer && pledgesOver v p then
          maybe [] (\own -> [ HH.p_ [ HH.text (w.purchase.waiting (name me) (w.amount own)) ] ]) (Object.lookup me p.pending)
            <> map note (Array.fromFoldable (buy >>= closedWhy c))
        else []
      , slot $ if together || pledgesOver v p then [] else maybe []
          ( \own -> [ shownAmountButton st (Still.mine who p.purchase me own) ("change-" <> p.purchase) w.purchase.changeMine (\x w' -> w'.done.yoursChanged (w'.amount x)) (corrected me) ]
          )
          (Object.lookup me p.pending)
      , slot case Object.lookup me p.accepted of
          Just amount
            -- where a pledge is the most one pays, only its member changes it
            | most && not together ->
                if pledgesOver v p then [ HH.p_ [ HH.text (name me <> ": " <> w.amount amount) ] ] <> map note (Array.fromFoldable (buy >>= closedWhy c))
                else
                  [ note (if amount == 0.0 || isOwner then w.purchase.mostYouPay else w.purchase.acceptedAgain (them c p.referente))
                  , shownAmountButton st (Still.accepted who p.purchase me amount (maybe 0.0 (\b -> costOf b me) buy)) ("change-" <> p.purchase) w.purchase.changeMine (\x w' -> w'.done.yoursChanged (w'.amount x)) (corrected me)
                  ]
            | isOwner || together -> []
            | amount /= 0.0 -> [ note (w.purchase.onlyBuyer (them c p.referente)) ]
            -- given back: said here, or beside the order in the offer
            | maybe true (\b -> Array.null (ordered b me)) buy -> [ note (w.purchase.gaveBack (them c p.referente)) ]
          _ -> []
      , slot (instead w [ pledging ])
      ]
      , part "close" (if hasScreen v me p "close" then closingScreen c p else [])
      , part "talk" (talk c { name: p.purchase, time, buyer: p.referente })
      , part "until" (if hasScreen v me p "until" then maybe [] (moveLast c) buy else [])
      , part "arrives" (if hasScreen v me p "arrives" then maybe [] (moveArrival c) buy else [])
      , part "stop" $
          [ HH.p_ [ HH.strong_ [ HH.text w.why.stop ] ] ]
            <> (if closingIt == Offered || cancelling == Offered then [ note w.purchase.stopping ] else [])
            <> offered closingIt [ row [ danger st (SignShown (Still.closing who p.purchase) _.done.cancelled (event "denyPermission")) w.purchase.close ] ]
            <> offered cancelling [ row [ danger st (SignShown (Still.open who p.purchase) _.done.cancelled (event "failPurchase")) w.purchase.cancel ] ]
            <> instead w [ cancelling ]
      ]
  where
  { st, me, name, reader } = c
  who = { name, reader }
  without silent
    | Array.elem reader silent =
        let
          others = Array.delete reader silent
        in
          st.words.purchase.votedWithoutYou (if Array.null others then "" else voters c others)
    | otherwise = st.words.purchase.votedWithout (voters c silent)
  v = c.view
  w = c.words

-- | Paying where a pledge is the most a member pays: what each part came to, one
-- | field for each member. Nothing is written in them at first; one button writes
-- | the whole pledges, for when everything came as it was pledged for.
closingScreen :: forall m. Card -> Purchase -> Array (Html m)
closingScreen c p =
  [ HH.p_ [ HH.strong_ [ HH.text w.purchase.toClose ] ]
  , explain w.purchase.closeWhy
  , note w.purchase.billInHand
  , note (w.purchase.fromYourCash (w.amount (fromMaybe 0.0 (Object.lookup c.reader c.view.money.cashBoxes))))
  ]
    -- what the producer asks for is read where the money goes out too
    <> fromMaybe [] (notReached c <$> buy <*> (buy >>= _.offer >>= offerOf c.view))
    <> beforePaying c p
    <> [ row [ button st (Fill (map (\(Tuple u a) -> Tuple (partKey p.purchase u) (bareAmount w a)) asked)) w.purchase.allAsPledged ] ]
    <> [ slot (if Array.null goods then [] else [ folded w.purchase.otherPrices realPrices ]) ]
    <> Array.concatMap
      ( \(Tuple u a) ->
          [ row [ field st (partKey p.purchase u) (w.purchase.part (c.name u) (w.amount a)) ] ]
            <> map (\l -> HH.p [ cls "note took" ] [ HH.text (portion w goods l) ]) (maybe [] (\b -> ordered b u) buy)
      )
      asked
    <>
      [ slot case figures st p of
          Right each -> let spent = sum (map _.amount each) in [ note (w.purchase.spentSoFar (w.amount spent) (w.amount (accepted p - spent))) ]
          Left _ | not (Array.null above) -> [ note (String.joinWith ", " (map c.name above) <> ": " <> if Array.null goods then w.refusals.moreThanPledged else w.supply.dearer) ]
          Left _ -> []
      , row [ strongKeyed (map (\(Tuple u _) -> partKey p.purchase u) asked) st (Pay p (settled c.view p)) w.purchase.closeNow ]
      ]
  where
  { st, words: w } = c
  asked = Array.sortWith (\(Tuple u _) -> Array.elemIndex u names) (parts p)
  -- whose part came to more than they pledged
  above = Array.mapMaybe (\(Tuple u a) -> if maybe false (_ > a) (readAmount (typed st (partKey p.purchase u))) then Just u else Nothing) asked
  names = inOrder c (map (\(Tuple u _) -> u) (parts p))
  buy = buyOf c.view p.purchase
  goods = goodsOf c.view p
  realPrices = [ note w.purchase.realPrices ]
    <> map (\g -> row [ field st (priceKey p.purchase g.code) (g.title <> ": " <> price w (g { box = Nothing })) ]) goods
    <> [ row [ keyed (map (\g -> priceKey p.purchase g.code) goods) st (PartsFrom p) w.purchase.workOut ] ]

-- | The goods of its offer that somebody ordered in a purchase.
goodsOf :: View -> Purchase -> Array Good
goodsOf v p = fromMaybe [] do
  b <- buyOf v p.purchase
  offer <- b.offer >>= offerOf v
  pure (Array.filter (\g -> Array.any (Array.any (\l -> l.code == g.code) <<< _.lines) b.orders) offer.goods)

-- | Write in the fields what each part comes to at the prices written here, a
-- | good without one being at the price of the offer. The rules reckon it, as
-- | they do an order; whoever pays reads the figures, and can change them.
partsFrom :: forall o m. MonadAff m => Purchase -> Handler o m
partsFrom p = do
  st <- H.get
  for_ st.loaded \l -> do
    let
      goods = goodsOf l.view p
      really g = case String.trim (typed st (priceKey p.purchase g.code)) of
        "" -> Right g
        text -> case readAmount text >>= \cents -> netPrice true g.measure cents g.tax of
          Just x -> Right (g { price = x.price, per = x.per })
          Nothing -> Left g.title
      linesOf u = maybe [] (\b -> ordered b u) (buyOf l.view p.purchase)
    case traverse really goods of
      Left title -> complain \w -> title <> ": " <> w.supply.problem.price
      Right now -> do
        each <- for (Array.filter (not <<< Array.null <<< linesOf) (map (\(Tuple u _) -> u) (parts p))) \u ->
          liftAff (ask (encodeJson { ask: "cost", goods: map bare (map encodeJson now), lines: linesOf u })) <#> \r ->
            hush r >>= decoded >>> hush <#> Tuple u
        H.modify_ \s -> s
          { trouble = Nothing
          , inputs = Array.foldl (\kept (Tuple u (cents :: Number)) -> Object.insert (partKey p.purchase u) (bareAmount s.words cents) kept) s.inputs (Array.catMaybes each)
          }

-- | Whose part is asked for: a pledge brought to nothing before the group had
-- | these rules comes to nothing.
parts :: Purchase -> Array (Tuple String Number)
parts p = Array.filter (\(Tuple _ a) -> a > 0.0) (pairs p.accepted)


-- | An amount as one writes it, without the sign of the money.
bareAmount :: Words -> Number -> String
bareAmount w a = let whole = w.amount a in fromMaybe whole (String.stripSuffix (String.Pattern "\x00a0€") whole)

-- | What each part came to, as it is signed, or the first member whose figure is
-- | missing or above the pledge.
figures :: State -> Purchase -> Either { who :: String, tooMuch :: Boolean } (Array { member :: String, amount :: Number })
figures st p = traverse figure (pairs p.accepted)
  where
  figure (Tuple u a)
    | a == 0.0 = Right { member: u, amount: 0.0 }
    | otherwise = case readAmount (typed st (partKey p.purchase u)) of
        Nothing -> Left { who: u, tooMuch: false }
        Just x | x > a -> Left { who: u, tooMuch: true }
        Just x -> Right { member: u, amount: x }

-- | Who said yes and who said no. An answer stays when whoever gave it is an
-- | admin no more: who reads the count is told.
ballots :: forall m. Card -> { yes :: Array String, no :: Array String } -> Array (Html m)
ballots c { yes, no } =
  [ note (c.words.vote.tally (listed c yes) (listed c no)) ]
    <> if Array.null former then [] else [ note (c.words.vote.noMoreAdmin (listed c former)) ]
  where
  former = Array.filter (not <<< isAdmin c.view) (yes <> no)

-- | How a question stands, and an admin's two answers; whoever asked it can take
-- | it back. A purchase has a buyer, a share from the common fund has none.
voting :: forall m. Card -> String -> Still -> Maybe String -> String -> Array String -> Array String -> Array (Html m)
voting c asker shown buyer question yes no =
  ballots c { yes, no }
    <> given (admin && voted yes) [ note w.done.votedYes ]
    <> given (admin && voted no) [ note w.done.votedNo ]
    <> Array.concatMap still (Array.fromFoldable (Object.lookup question v.lacking))
    <> given admin
      [ row
          -- an answer already given is not offered again
          ( (if voted yes then [] else [ (if voted no then button else strong) st (SignShown shown _.done.votedYes (ballot "yes")) w.vote.yes ])
              <> (if voted no then [] else [ button st (SignShown shown _.done.votedNo (ballot "no")) w.vote.no ])
          )
      ]
    <> given (admin && asker == me)
      [ row [ button st (SignShown (Still.voting question) _.done.voteTakenBack (money (encodeJson { t: "renounce", question }))) w.vote.takeBack ]
      , note w.vote.whatTakingBack
      ]
  where
  { st, me, admin, name, reader } = c
  v = c.view
  w = c.words
  given holds what = if holds then what else []
  -- one that does not count, or no more, can be given again
  voted given' = Array.elem me given'
    && not (maybe false (\lacks -> Array.elem me lacks.toVote || Array.elem me lacks.uncounted) (Object.lookup question v.lacking))
  ballot b = money (encodeJson { t: "vote", question, ballot: b })
  -- where a no holds it, how many yes are missing asks for what cannot come
  held lacks = not (Array.null lacks.noHolds)
  still lacks = map note
    ( (if held lacks then [ w.vote.onlyIfChanged (listed c lacks.noHolds) ] <> quietNoes lacks <> cancels else map w.vote.missing (Array.fromFoldable lacks.missing))
        <> (if Array.null lacks.toVote then [] else [ w.vote.stillToVote (listed c lacks.toVote) ])
        <> quiet c w.vote.quiet lacks.toVote
        <> (if Array.null lacks.silentCounted then [] else [ w.vote.countedSilent (listed c lacks.silentCounted) ])
        <> (if Array.null lacks.uncounted then [] else [ w.vote.notCounted (listed c lacks.uncounted) ])
        <> (if Array.null lacks.silentCanReturn then [] else [ w.vote.silentCanReturn (listed c lacks.silentCanReturn) ])
    )

  -- the silent admins whose no holds the vote: it goes with their role
  quietNoes lacks =
    let
      quiet = Array.filter (_ `Array.elem` lacks.silentCounted) lacks.noHolds
    in
      if Array.null quiet then [] else [ w.vote.removeSilent (listed c quiet) ]

  cancels = case buyer of
    Just who
      | who == reader -> [ w.vote.youCanCancel ]
      | otherwise -> [ w.vote.buyerCanCancel (name who) ]
    Nothing -> []

-- | Open once more a purchase that is over, paid or cancelled: the questions of a new
-- | one, with the name, the producer and their latest offer written already. What is
-- | signed is an opening as any other.
openAgain :: forall m. Card -> Past.Over -> Array (Html m)
openAgain c o = case o.of of
  Just was | c.admin, Array.any (\p -> p.producer == was.producer) (onTheList v), not (Array.any (\p -> p.purchase == o.purchase) v.money.purchases) ->
    [ row
        [ button c.st
            ( ThenOpen [ "open" ] $ Fill
                [ Tuple "purchase" o.purchase
                , Tuple "purchase-producer" was.producer
                , Tuple "purchase-offer" (fromMaybe "" (latestOffer v was.producer))
                ]
            )
            c.words.supply.openAgain
        ]
    ]
  _ -> []
  where
  v = c.view

-- | Open a purchase from a producer on the list, by an offer if there is one:
-- | what it is of, then until when one orders, then when the goods arrive.
newPurchase :: forall m. Card -> Html m
newPurchase c = card w.purchase.openTitle
  if Array.null (onTheList c.view) then
    [ note (if opinions then w.opinions.needed else w.supply.needsProducer)
    , row [ button st (if opinions then Begin Producers [ "propose" ] [] else GoTo Producers) (if opinions then w.opinions.goWrite else w.supply.goPropose) ]
    ]
  else
    [ only st [ "open" ]
        [ field st "purchase" w.purchase.name
        , pick st "purchase-producer" w.supply.fromWhom w.supply.choose (map (\p -> { value: p.producer, label: producerCalled c.view p.producer }) (onTheList c.view))
        , slot (thoughts c producer)
        -- two purchases from one producer at once are seldom meant
        , slot (if Array.null others then [] else [ note (w.supply.alreadyFrom (String.joinWith ", " others)) ])
        , slot (offersOf c "purchase-offer" producer)
        , row [ strongKeyed [ "purchase" ] st next w.start.next ]
        ]
    , only st [ "open", "until" ] (askLast c { stem, orders, next: [ "open", "until", "arrives" ] })
    , only st [ "open", "until", "arrives" ] (askArrival c { stem, orders, open: w.purchase.open } opening)
    ]
  where
  { st } = c
  opinions = isJust c.view.supply.written
  stem = "purchase-"
  orders = isJust offer
  w = c.words
  itsName = String.trim (typed st "purchase")
  producer = typed st "purchase-producer"
  others = openFrom c.view producer
  offer = offerOf c.view (typed st "purchase-offer") >>= \o -> if o.producer == producer then Just o.offer else Nothing
  next
    | itsName == "" = Unwritten _.problem.purchaseName
    | producer == "" = Unwritten _.supply.problem.producer
    | otherwise = Open [ "open", "until" ]
  opening x = ThenOpen (purchaseThing itsName "") $ SignWrittenIf (Still.opening { name: c.name, reader: c.reader } producer others) ([ "purchase", "purchase-producer", "purchase-offer" ] <> x.keys) _.done.opened
    (money (opens { purchase: itsName, producer, offer, request: Nothing, closes: x.closes, arrives: x.arrives }))

-- | Whether the questions after the first can be on the screen: what was
-- | written is gone once the page is read again.
asksDays :: (String -> String) -> Array String -> Boolean
asksDays written = case _ of
  [ "until" ] -> begun
  [ "until", "arrives" ] -> begun && arriving written "purchase-"
  _ -> false
  where
  begun = String.trim (written "purchase") /= "" && written "purchase-producer" /= ""

askVote :: forall o m. MonadAff m => Still -> String -> Target -> Handler o m
askVote still stem target = fresh \l -> do
  let
    used = map _.question l.view.money.questions <> map _.question l.view.money.decisions <> maybe [] _.taken l.view.sharing
    free n = let q = stem <> "-" <> show n in if Array.elem q used then free (n + 1) else q
  signUnless (still <<< _.view) (if target.t == "sharing" then _.done.canVoteToo else _.done.canVote)
    ( money
        if target.t == "sharing" then encodeJson { t: "askSharing", question: free 1 }
        else encodeJson { t: "askMoney", question: free 1, target: targetJson target }
    )

pay :: forall o m. MonadAff m => Purchase -> Settled -> Handler o m
pay p read = fresh \l -> do
  -- Two actions: what both need is looked up on the group before the first
  -- is sent, and again on every group either of them is about to be signed on
  st <- H.get
  inView >>= traverse_ \entry -> do
    let
      who = { name: called (seenBy entry.identity st.names), reader: entry.identity }
      shown = Still.agreed [ Still.open who p.purchase, Still.total who p.purchase (accepted p) ]
    case shown l.view <|> payable entry.identity p read _.problem.nothingSent l of
      Just why -> complain why
      Nothing | mostPaid l.view.rules.config, Left missing <- figures st p ->
        complain \w -> if missing.tooMuch then w.problem.nothingSent (if Array.null (goodsOf l.view p) then w.refusals.moreThanPledged else w.supply.dearer) else w.problem.figureMissing (who.name missing.who)
      Nothing -> do
        unless (Array.any (\x -> x.purchase == p.purchase && x.permitted) l.view.money.purchases) $
          signUnless (payable entry.identity p read _.problem.nothingSent) (const "")
            (money (encodeJson { t: "grantPermission", purchase: p.purchase }))
        after <- H.get
        let
          held = maybe [] _.view.money.purchases after.loaded
          total = accepted (fromMaybe p (Array.find (\x -> x.purchase == p.purchase) held))
        when (isNothing after.trouble) case figures st p of
          Right spent | mostPaid l.view.rules.config -> do
            let paid = sum (map _.amount spent)
            signUnless (payable entry.identity p read _.problem.notPaid) (\w -> w.done.closed (w.amount paid) (w.amount (total - paid)))
              (money (encodeJson { t: "settle", purchase: p.purchase, spent }))
            done <- H.get
            when (isNothing done.trouble) $
              H.modify_ \s -> s { inputs = Array.foldl (flip Object.delete) s.inputs (map (\(Tuple u _) -> partKey p.purchase u) (pairs p.accepted)) }
          _ ->
            signUnless (payable entry.identity p read _.problem.notPaid) (\w -> w.done.paid (w.amount total))
              (money (encodeJson { t: "closePurchase", purchase: p.purchase }))

-- | What the accepted pledges of a purchase come to.
accepted :: Purchase -> Number
accepted p = Array.foldl (+) 0.0 (Object.values p.accepted)

-- | Why this purchase cannot be paid by this person on this group, if it
-- | cannot, or the pledges and orders are no longer those that were read.
payable :: String -> Purchase -> Settled -> (Words -> String -> String) -> Loaded -> Maybe (Words -> String)
payable me p read told l =
  map (\why w -> told w (why w)) case Array.find (\x -> x.purchase == p.purchase) l.view.money.purchases of
    Nothing -> Just _.problem.purchaseClosed
    Just now -> case May.pay l.view me now of
      Offered
        | settled l.view now /= read -> Just _.problem.ordersChanged
        | not (Array.null read.uneven) -> Just _.supply.settleFirst
        | otherwise -> Nothing
      Lacking m -> Just \w -> Tell.lacking w m
      NotYours -> Just _.problem.cannotPay

targetJson :: Target -> Json
targetJson target = case target of
  { t: "purchase", purchase: Just p } -> encodeJson { t: "purchase", purchase: p }
  _ -> encodeJson { t: "share", amount: fromMaybe 0.0 target.amount }

pairs :: Object Number -> Array (Tuple String Number)
pairs = Object.toUnfoldable
