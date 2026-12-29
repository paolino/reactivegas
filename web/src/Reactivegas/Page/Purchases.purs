-- | A purchase: its pledges, its vote, paying it, and opening one.
module Reactivegas.Page.Purchases
  ( askVote
  , asksDays
  , hasScreen
  , newPurchase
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
import Data.Foldable (sum, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff)
import Foreign.Object (Object)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Reactivegas.May (Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (Purchase, Settled, Target, View, boughtTime, buyOf, called, closing, costOf, decided, offerOf, onTheList, ordered, pledgedByOrder, questionsOn, seenBy, settled, uneven)
import Reactivegas.Days (lastDayShort, toCome)
import Reactivegas.Page.Days (arriving, askArrival, askLast, closedWhy, dayPast, daysLines, daysOf, moveArrival, moveLast)
import Reactivegas.Page.Html (Card, Html, Entry, button, card, cls, danger, field, folded, instead, lacking, line, lines, listed, note, offered, only, pick, row, shownAmountButton, slot, strong, them, typed, voters, keyed, strongKeyed)
import Reactivegas.Page.Orders (about, against, beforeAccepting, beforePaying, changedSince, orders, takeOut, yourOrder)
import Reactivegas.Page.Part (Part(..), purchaseThing)
import Reactivegas.Page.Parts (reasons)
import Reactivegas.Page.Requests (offersOf, opens)
import Reactivegas.Page.Talk (talk, talkLine)
import Reactivegas.Page.State (Action(..), Handler, complain, fresh, inView, money, signUnless)
import Reactivegas.Server (Loaded)

import Reactivegas.Still (Still)
import Reactivegas.Still as Still
import Reactivegas.Words (Words)


-- | The line of an open purchase: why it waits for the reader, or how it stands
-- | with them.
purchaseLine :: Card -> Purchase -> Entry
purchaseLine c p = line (purchaseThing p.purchase "") p.purchase said till
  where
  { me, words: w, view: v } = c
  till = maybe "" (\t -> if toCome t then w.days.untilShort (lastDayShort w.code t) else w.days.closed) (buy >>= _.closes)
  mine = has me p
  buy = buyOf v p.purchase
  said = case reasons v c.st.talk.read me p of
    [] -> w.why.openedBy (them c p.referente) <> if me == "" then "" else " " <> standing
    some -> String.joinWith " " (map (_ $ w) some)
  standing
    | mine /= 0.0 = (if maybe false pledgedByOrder buy then w.why.ordered else w.why.pledged) (w.amount mine)
    -- of what costs nothing, or not pledged yet
    | maybe false (\b -> not (Array.null (ordered b me))) buy = w.why.haveOrdered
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
    part which = only st (at' which)
    -- what the reader has in it, accepted or not yet
    mine = has me p
    over = isJust (buy >>= closedWhy c)
    everybody = Array.length (Array.nub (map _.member (maybe [] _.orders buy) <> Object.keys p.pending <> Object.keys (Object.filter (_ /= 0.0) p.accepted)))
    corrected u x = money (encodeJson { t: "correctPledge", member: u, purchase: p.purchase, amount: x })
  in
    card p.purchase
      [ only st (at' "") $
      [ slot (map (\why -> HH.p [ cls "why" ] [ HH.text (why w) ]) (reasons v st.talk.read me p))
      , slot (maybe [] (about c) buy)
      , slot (maybe [] (daysOf c) buy)
      , slot $
          [ note
              ( w.purchase.openedBy (them c p.referente) (w.amount total) <> " "
                  <>
                    if p.permitted || outcome == Just "yes" then w.purchase.votedYes
                    else if not (Array.null questions) then w.purchase.voting
                    else if outcome == Just "no" then w.purchase.votedNo
                    else if over then ""
                    else w.purchase.collecting
              )
          ]
            <> Array.mapMaybe
              ( \voted ->
                  if voted == total then Nothing
                  else Just (note (w.purchase.votedOn (w.amount voted) (w.amount total)))
              )
              (Array.fromFoldable (Object.lookup p.purchase v.votedTotals))
            <> map (note <<< without)
              (Array.fromFoldable (Object.lookup p.purchase v.votedWithout))
            <> map
              ( \x -> note
                  if x.refused then w.purchase.refusedYours (name x.by) (w.amount x.from)
                  else if x.by == reader then w.purchase.changedOwn (w.amount x.from) (w.amount x.to)
                  else w.purchase.changedYours (name x.by) (w.amount x.from) (w.amount x.to)
              )
              -- an order refused or taken out is said beside where one orders again
              (Array.filter (\x -> x.purchase == p.purchase && not (together && x.to == 0.0)) v.pledgesChanged)
      , slot $ map
          ( \(Tuple u a) -> row $
              [ HH.span_ [ HH.text (w.purchase.waiting (name u) (w.amount a)) ] ]
                <> beforeAccepting c p u a
                <> offered accepting [ strong st (SignShown (Still.waiting who p.purchase u a (maybe [] (\b -> ordered b u) buy)) (\w' -> theirs w'.done.yoursAccepted w'.done.pledgeAccepted u a w') (regarding "acceptPledge" u)) w.purchase.accept ]
                <>
                  if isOwner && not (u == me && pledgesOver v p) then [ button st (SignShown (Still.waiting who p.purchase u a (maybe [] (\b -> ordered b u) buy)) (\w' -> theirs w'.done.yoursRefused w'.done.pledgeRefused u a w') (regarding "refusePledge" u)) w.purchase.refuse ]
                  else []
          )
          (pairs p.pending)
      , slot (changedSince c p)
      , slot $
          Array.concatMap
              ( \q -> voting c q.proposer (Still.agreed [ Still.voting q.question, Still.total who p.purchase total ])
                  (Just p.referente)
                  q.question
                  q.yes
                  q.no
              )
              questions
            <> offered (May.askVote v me p) [ row [ (if total > 0.0 && Object.isEmpty p.pending && Array.null (uneven v p) then strong else button) st (AskVote (Still.asking who p) ("purchase-" <> p.purchase) target) w.purchase.ask ] ]
            <> offered paying (beforePaying c p)
            <> offered paying [ if not (Array.null (uneven v p)) then note w.supply.settleFirst else row [ strong st (Pay p (settled v p)) (w.purchase.pay (w.amount total)) ] ]
            <> instead w [ accepting, paying ]
      , lines st
          ( ( if not (hasScreen v me p "order") then []
              else [ line (at' "order") (if isJust offer then w.supply.yourOrder else w.why.yourPledge) (if isJust offer && over then w.days.closed else "") (if mine == 0.0 then "" else w.amount mine) ]
            )
              <> (if not (hasScreen v me p "all") then [] else [ line (at' "all") (if isJust offer then w.supply.overview else w.why.pledgesTitle) (w.why.people everybody) (w.amount (total + sum (Object.values p.pending))) ])
              <> [ talkLine c (at' "talk") p.purchase time ]
              <> (if hasScreen v me p "until" then maybe [] (daysLines c) buy else [])
              <> (if hasScreen v me p "stop" then [ line (at' "stop") w.why.stop "" "" ] else [])
          )
      ]
      , part "all" $
      [ HH.p_ [ HH.strong_ [ HH.text (if isJust offer then w.supply.overview else w.why.pledgesTitle) ] ]
      , slot (fromMaybe [] (against c p <$> buy <*> offer))
      , slot (Array.fromFoldable (orders c p <$> buy <*> offer))
      , HK.div_ $ map
          ( \(Tuple u a) -> Tuple u
              if isOwner && u == me && pledgesOver v p then HH.p_ [ HH.text (name u <> ": " <> w.amount a) ]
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
      , slot (fromMaybe [] (yourOrder c p <$> buy <*> offer))
      -- with a list to choose from, writing an amount is the exception
      , slot $ offered pledging
          let
            byAmount = shownAmountButton st (Still.open who p.purchase) ("pledge-" <> p.purchase) w.purchase.pledge (\x w' -> w'.done.pledged (w'.amount x)) \a -> money (encodeJson { t: "pledge", member: me, purchase: p.purchase, amount: a })
          in
            if isJust offer then [ folded w.supply.otherAmount [ byAmount ] ] else [ byAmount ]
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
            | isOwner || together -> []
            | amount /= 0.0 -> [ note (w.purchase.onlyBuyer (them c p.referente)) ]
            -- given back: said here, or beside the order in the offer
            | maybe true (\b -> Array.null (ordered b me)) buy -> [ note (w.purchase.gaveBack (them c p.referente)) ]
          _ -> []
      , slot (instead w [ pledging ])
      ]
      , part "talk" (talk c { name: p.purchase, time, buyer: p.referente })
      , part "until" (if hasScreen v me p "until" then maybe [] (moveLast c) buy else [])
      , part "arrives" (if hasScreen v me p "arrives" then maybe [] (moveArrival c) buy else [])
      , part "stop" $
          [ HH.p_ [ HH.strong_ [ HH.text w.why.stop ] ] ]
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

-- | How a question stands, and an admin's two answers; whoever asked it can take
-- | it back. A purchase has a buyer, a share from the common fund has none.
voting :: forall m. Card -> String -> Still -> Maybe String -> String -> Array String -> Array String -> Array (Html m)
voting c asker shown buyer question yes no =
  [ note (w.vote.tally (listed c yes) (listed c no)) ]
    <> Array.concatMap still (Array.fromFoldable (Object.lookup question v.lacking))
    <>
      if admin then
        [ row
            [ strong st (SignShown shown _.done.votedYes (ballot "yes")) w.vote.yes
            , button st (SignShown shown _.done.votedNo (ballot "no")) w.vote.no
            ]
        ]
      else []
    <>
      if admin && asker == me then
        [ row [ button st (SignShown (Still.voting question) _.done.voteTakenBack (money (encodeJson { t: "renounce", question }))) w.vote.takeBack ]
        , note w.vote.whatTakingBack
        ]
      else []
  where
  { st, me, admin, name, reader } = c
  v = c.view
  w = c.words
  ballot b = money (encodeJson { t: "vote", question, ballot: b })
  still lacks = map note
    ( map w.vote.missing (Array.fromFoldable lacks.missing)
        <> (if Array.null lacks.toVote then [] else [ w.vote.stillToVote (listed c lacks.toVote) ])
        <> (if Array.null lacks.silentCounted then [] else [ w.vote.countedSilent (listed c lacks.silentCounted) ])
        <> (if Array.null lacks.uncounted then [] else [ w.vote.notCounted (listed c lacks.uncounted) ])
        <> (if Array.null lacks.silentCanReturn then [] else [ w.vote.silentCanReturn (listed c lacks.silentCanReturn) ])
        <>
          ( if Array.null lacks.noHolds then []
            else [ w.vote.onlyIfChanged (listed c lacks.noHolds) ] <> quietNoes lacks <> cancels
          )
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

-- | Open a purchase from a producer on the list, by an offer if there is one:
-- | what it is of, then until when one orders, then when the goods arrive.
newPurchase :: forall m. Card -> Html m
newPurchase c = card w.purchase.openTitle
  if Array.null (onTheList c.view) then
    [ note w.supply.needsProducer
    , row [ button st (GoTo Producers) w.supply.goPropose ]
    ]
  else
    [ only st [ "open" ]
        [ field st "purchase" w.purchase.name
        , pick st "purchase-producer" w.supply.fromWhom w.supply.choose (map (\p -> { value: p.producer, label: p.producer }) (onTheList c.view))
        , slot (offersOf c "purchase-offer" producer)
        , row [ strongKeyed [ "purchase" ] st next w.start.next ]
        ]
    , only st [ "open", "until" ] (askLast c { stem, orders, next: [ "open", "until", "arrives" ] })
    , only st [ "open", "until", "arrives" ] (askArrival c { stem, orders, open: w.purchase.open } opening)
    ]
  where
  { st } = c
  stem = "purchase-"
  orders = isJust offer
  w = c.words
  itsName = String.trim (typed st "purchase")
  producer = typed st "purchase-producer"
  offer = offerOf c.view (typed st "purchase-offer") >>= \o -> if o.producer == producer then Just o.offer else Nothing
  next
    | itsName == "" = Unwritten _.problem.purchaseName
    | producer == "" = Unwritten _.supply.problem.producer
    | otherwise = Open [ "open", "until" ]
  opening x = ThenOpen (purchaseThing itsName "") $ SignWritten ([ "purchase", "purchase-producer", "purchase-offer" ] <> x.keys) _.done.opened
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
    used = map _.question l.view.money.questions <> map _.question l.view.money.decisions
    free n = let q = stem <> "-" <> show n in if Array.elem q used then free (n + 1) else q
  signUnless (still <<< _.view) _.done.canVote
    (money (encodeJson { t: "askMoney", question: free 1, target: targetJson target }))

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
      Nothing -> do
        unless (Array.any (\x -> x.purchase == p.purchase && x.permitted) l.view.money.purchases) $
          signUnless (payable entry.identity p read _.problem.nothingSent) (const "")
            (money (encodeJson { t: "grantPermission", purchase: p.purchase }))
        after <- H.get
        let
          held = maybe [] _.view.money.purchases after.loaded
          total = accepted (fromMaybe p (Array.find (\x -> x.purchase == p.purchase) held))
        when (isNothing after.trouble) $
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
      Lacking m -> Just \w -> lacking w m
      NotYours -> Just _.problem.cannotPay

targetJson :: Target -> Json
targetJson target = case target of
  { t: "purchase", purchase: Just p } -> encodeJson { t: "purchase", purchase: p }
  _ -> encodeJson { t: "share", amount: fromMaybe 0.0 target.amount }

pairs :: Object Number -> Array (Tuple String Number)
pairs = Object.toUnfoldable
