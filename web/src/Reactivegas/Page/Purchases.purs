-- | A purchase: its pledges, its vote, paying it, and opening one.
module Reactivegas.Page.Purchases
  ( askVote
  , newPurchase
  , openPurchase
  , pay
  , purchaseCard
  , voting
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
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
import Reactivegas.Model (Purchase, Target, called, closing, decided, questionsOn, seenBy)
import Reactivegas.Page.Html (Card, Html, button, card, danger, field, folded, instead, lacking, listed, note, offered, row, shownAmountButton, slot, strong, them, typed, voters)
import Reactivegas.Page.State (Action(..), Handler, complain, fresh, inView, money, sign, signUnless)
import Reactivegas.Server (Loaded)
import Reactivegas.Still (Still)
import Reactivegas.Still as Still
import Reactivegas.Words (Words)

-- | One open purchase: where it stands, its pledges, its vote and what can be
-- | done with it.
purchaseCard :: forall m. Card -> Purchase -> Html m
purchaseCard c p =
  let
    target = closing p.purchase
    isOwner = May.owner v me p
    pledging = May.pledge v me p
    accepting = May.accept v me p
    paying = May.pay v me p
    closingIt = May.close v me p
    cancelling = if closingIt == Offered then NotYours else May.cancel v me p
    total = accepted p
    outcome = decided v target
    questions = questionsOn v target
    event t = money (encodeJson { t, purchase: p.purchase })
    about t u = money (encodeJson { t, member: u, purchase: p.purchase })
    corrected u x = money (encodeJson { t: "correctPledge", member: u, purchase: p.purchase, amount: x })
  in
    card p.purchase
      [ slot $
          [ note
              ( w.purchase.openedBy (them c p.referente) (w.amount total) <> " "
                  <>
                    if p.permitted || outcome == Just "yes" then w.purchase.votedYes
                    else if not (Array.null questions) then w.purchase.voting
                    else if outcome == Just "no" then w.purchase.votedNo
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
                  if x.by == reader then w.purchase.changedOwn (w.amount x.from) (w.amount x.to)
                  else w.purchase.changedYours (name x.by) (w.amount x.from) (w.amount x.to)
              )
              (Array.filter (\x -> x.purchase == p.purchase) v.pledgesChanged)
      , HK.div_ $ map
          ( \(Tuple u a) -> Tuple u
              if isOwner then
                folded (name u <> ": " <> w.amount a)
                  [ row
                      [ field st ("accepted-" <> p.purchase <> "-" <> u) w.purchase.newAmount
                  , button st
                      ( SignAmountShown (Still.accepted who p.purchase u a) _.done.pledgeChanged (corrected u)
                          ("accepted-" <> p.purchase <> "-" <> u)
                      )
                      w.purchase.changeThis
                      ]
                  ]
              else HH.p_ [ HH.text (name u <> ": " <> w.amount a) ]
          )
          (pairs p.accepted)
      , slot $ map
          ( \(Tuple u a) -> row $
              [ HH.span_ [ HH.text (w.purchase.waiting (name u) (w.amount a)) ] ]
                <> offered accepting [ strong st (SignShown (Still.waiting who p.purchase u a) _.done.pledgeAccepted (about "acceptPledge" u)) w.purchase.accept ]
                <>
                  if isOwner then [ button st (SignShown (Still.waiting who p.purchase u a) _.done.pledgeRefused (about "refusePledge" u)) w.purchase.refuse ]
                  else []
          )
          (pairs p.pending)
      , slot $ offered pledging [ shownAmountButton st (Still.open who p.purchase) ("pledge-" <> p.purchase) w.purchase.pledge _.done.pledged \a -> money (encodeJson { t: "pledge", member: me, purchase: p.purchase, amount: a }) ]
      , slot $ maybe []
          ( \own -> [ shownAmountButton st (Still.mine who p.purchase me own) ("change-" <> p.purchase) w.purchase.changeMine _.done.pledgeChanged (corrected me) ]
          )
          (Object.lookup me p.pending)
      , slot $
          (if Object.member me p.accepted && not isOwner then [ note (w.purchase.onlyBuyer (them c p.referente)) ] else [])
            <> Array.concatMap
              ( \q -> voting c (Still.agreed [ Still.voting q.question, Still.total who p.purchase total ])
                  (Just p.referente)
                  q.question
                  q.yes
                  q.no
              )
              questions
            <> offered (May.askVote v me p) [ row [ (if total > 0.0 && Object.isEmpty p.pending then strong else button) st (AskVote (Still.asking who p) ("purchase-" <> p.purchase) target) w.purchase.ask ] ]
            <> offered paying [ row [ strong st (Pay p) (w.purchase.pay (w.amount total)) ] ]
            <> offered closingIt [ row [ danger st (SignShown (Still.closing who p.purchase) _.done.cancelled (event "denyPermission")) w.purchase.close ] ]
            <> offered cancelling [ row [ danger st (SignShown (Still.open who p.purchase) _.done.cancelled (event "failPurchase")) w.purchase.cancel ] ]
            <> instead w [ if May.empty pledging then NotYours else pledging, accepting, paying, cancelling ]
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

-- | How a question stands, and an admin's two answers. A purchase has a buyer,
-- | a share from the common fund has none.
voting :: forall m. Card -> Still -> Maybe String -> String -> Array String -> Array String -> Array (Html m)
voting c shown buyer question yes no =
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
  where
  { st, admin, name, reader } = c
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

-- | Open a purchase.
newPurchase :: forall m. Card -> Html m
newPurchase c = card w.purchase.openTitle
  [ field st "purchase" w.purchase.name
  , row
      [ strong st
          (if itsName == "" then Unwritten _.problem.purchaseName else OpenPurchase itsName)
          w.purchase.open
      ]
  ]
  where
  { st } = c
  w = c.words
  itsName = String.trim (typed st "purchase")

-- | Its card then says the name, so the box is emptied for the next one. A name
-- | that is refused stays, to be changed, and so does one typed meanwhile.
openPurchase :: forall o m. MonadAff m => String -> Handler o m
openPurchase purchase = do
  sign _.done.opened (money (encodeJson { t: "openPurchase", purchase }))
  after <- H.get
  when (isNothing after.trouble && String.trim (typed after "purchase") == purchase) $
    H.modify_ \s -> s { inputs = Object.delete "purchase" s.inputs }

askVote :: forall o m. MonadAff m => Still -> String -> Target -> Handler o m
askVote still stem target = fresh \l -> do
  let
    used = map _.question l.view.money.questions <> map _.question l.view.money.decisions
    free n = let q = stem <> "-" <> show n in if Array.elem q used then free (n + 1) else q
  signUnless (still <<< _.view) _.done.canVote
    (money (encodeJson { t: "askMoney", question: free 1, target: targetJson target }))

pay :: forall o m. MonadAff m => Purchase -> Handler o m
pay p = fresh \l -> do
  -- Two actions: what both need is looked up on the group before the first
  -- is sent, and again on every group either of them is about to be signed on
  st <- H.get
  inView >>= traverse_ \entry -> do
    let
      who = { name: called (seenBy entry.identity st.names), reader: entry.identity }
      shown = Still.agreed [ Still.open who p.purchase, Still.total who p.purchase (accepted p) ]
    case shown l.view <|> payable entry.identity p _.problem.nothingSent l of
      Just why -> complain why
      Nothing -> do
        unless (Array.any (\x -> x.purchase == p.purchase && x.permitted) l.view.money.purchases) $
          signUnless (payable entry.identity p _.problem.nothingSent) (const "")
            (money (encodeJson { t: "grantPermission", purchase: p.purchase }))
        after <- H.get
        let
          held = maybe [] _.view.money.purchases after.loaded
          total = accepted (fromMaybe p (Array.find (\x -> x.purchase == p.purchase) held))
        when (isNothing after.trouble) $
          signUnless (payable entry.identity p _.problem.notPaid) (\w -> w.done.paid (w.amount total))
            (money (encodeJson { t: "closePurchase", purchase: p.purchase }))

-- | What the accepted pledges of a purchase come to.
accepted :: Purchase -> Number
accepted p = Array.foldl (+) 0.0 (Object.values p.accepted)

-- | Why this purchase cannot be paid by this person on this group, if it
-- | cannot.
payable :: String -> Purchase -> (Words -> String -> String) -> Loaded -> Maybe (Words -> String)
payable me p told l =
  map (\why w -> told w (why w)) case Array.find (\x -> x.purchase == p.purchase) l.view.money.purchases of
    Nothing -> Just _.problem.purchaseClosed
    Just now -> case May.pay l.view me now of
      Offered -> Nothing
      Lacking m -> Just \w -> lacking w m
      NotYours -> Just _.problem.cannotPay

targetJson :: Target -> Json
targetJson target = case target of
  { t: "purchase", purchase: Just p } -> encodeJson { t: "purchase", purchase: p }
  _ -> encodeJson { t: "share", amount: fromMaybe 0.0 target.amount }

pairs :: Object Number -> Array (Tuple String Number)
pairs = Object.toUnfoldable
