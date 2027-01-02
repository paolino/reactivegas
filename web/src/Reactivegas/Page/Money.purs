-- | The money of a group: one's account, the cash the admins hold, and the
-- | common fund with its shares.
module Reactivegas.Page.Money
  ( betweenCard
  , cashCard
  , collect
  , collectAnyway
  , fundCard
  , myAccount
  , notCollect
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Foldable (sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Effect.Aff.Class (class MonadAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Reactivegas.May (Offer(..))
import Reactivegas.May as May
import Reactivegas.Model (aside, at, called, commonFund, isAdmin, membersChoose, readAmount, share, sharingOut, showAmount, seenBy)
import Reactivegas.Page.Html (Card, Html, explain, amountButton, button, card, cls, folded, field, inOrder, instead, listed, movedRows, note, offered, row, slot, strong, typed, keyed)
import Reactivegas.Page.Purchases (voting)
import Reactivegas.Page.State (Action(..), Handler, Overdrawn, complain, fresh, input, money, signShown, inView)
import Reactivegas.Past as Past
import Reactivegas.Still as Still
import Reactivegas.Words (Words)

-- | What one has, and what an admin holds.
myAccount :: forall m. Card -> Html m
myAccount c = card w.account.title $
  [ HH.p [ cls "big" ] [ HH.text (w.amount (at reader v.money.accounts)) ]
  , if aside v reader > 0.0 then note (w.account.setAside (w.amount (aside v reader))) else HH.text ""
  , if isAdmin v reader then note (inHand w (at reader v.money.cashBoxes)) else HH.text ""
  , if membersChoose v me then note w.account.chooseAdmin
    else HH.text ""
  ] <> howMoneyGetsThere c
    -- one admin let them in, and too few have confirmed what they see
    <> case v.countersigned of
      Just s | not s.enough ->
        [ folded (w.unproven.confirmed (Array.length s.signed) (Array.length s.signed + Array.length s.missing))
            [ note (w.unproven.confirming (c.name s.by) (map c.name s.missing)) ]
        ]
      _ -> []
  where
  { me, reader } = c
  v = c.view
  w = c.words

-- Below nothing there is no cash in hand: the admin put in their own
inHand :: Words -> Number -> String
inHand w held =
  if held < 0.0 then w.account.youOwed (w.amount (negate held))
  else w.account.youHold (w.amount held)

-- On an empty account with nothing open, or the purchase says it; and to who has
-- some already, how to add to it or have it back
howMoneyGetsThere :: forall m. Card -> Array (Html m)
howMoneyGetsThere c@{ me, admin, view: v, words: w }
  | me /= "" && not admin && at me v.money.accounts > 0.0 = Array.cons (explain w.account.moreOrBack) (recorders c)
  | me == "" || at me v.money.accounts > 0.0 || not (Array.null v.money.purchases) = []
  | not admin = Array.cons (explain w.account.putMoney) (recorders c)
  | v.admins == [ me ] = [ note w.account.anotherRecords, note w.account.secondAdmin ]
  | otherwise = [ note w.account.anotherRecords ]

-- | Who can record it now: not who has been silent for too long.
recorders :: forall m. Card -> Array (Html m)
recorders c = case Array.filter (_ /= c.me) c.view.presentAdmins of
  [] -> []
  some -> [ note (c.words.account.recordedBy (listed c some)) ]

-- | Where an admin records the cash that passes through their hands.
cashCard :: forall m. Card -> Html m
cashCard c = card w.cash.title $
  [ slot (if Array.null (howMoneyGetsThere c) then [ note w.account.anotherRecords ] else []) ]
    <>
      [ HH.label_
          [ HH.span_ [ HH.text w.cash.member ]
          , HH.select [ HP.name "cash-member", HE.onValueChange (Type "cash-member") ]
              ( Array.cons (HH.option [ HP.value "" ] [ HH.text w.choose ])
                  (map (\i -> HH.option [ HP.value i, HP.selected (typed st "cash-member" == i) ] [ HH.text (name i) ]) (Array.filter (_ /= me) (inOrder c v.members)))
              )
          ]
      , field st "cash" w.purchase.amount
      , row
          [ if May.deposit v me == Offered then
              button st (SignAmount (moved _.done.deposited c) (cash c "deposit") "cash") w.cash.deposit
            else HH.text ""
          , if May.giveBack v me == Offered then
              button st (SignAmount (moved _.done.withdrawn c) (cash c "withdraw") "cash") w.cash.withdraw
            else HH.text ""
          ]
      -- an admin has an account too, and holds the group's cash besides
      , slot
          ( if isAdmin v (typed st "cash-member") then [ note (w.cash.theirOwn (name (typed st "cash-member")) w.between.title) ]
            else []
          )
      ]
    <> instead w [ May.deposit v me, May.giveBack v me ]
    <> (if May.deposit v me == Offered then [ folded w.cash.mistaken [ note w.cash.putRight ] ] else [])
  where
  { st, me, name } = c
  v = c.view
  w = c.words

-- | The group's cash, admin by admin, and how it passes from one to another:
-- | the one who receives it records it.
betweenCard :: forall m. Card -> Html m
betweenCard c = card w.between.title $
  [ explain w.between.what
  , HH.ul_ (map holding v.admins)
  , note (w.between.madeOf { all: w.amount (accounts + pledged + v.money.commonFund), accounts: w.amount accounts, aside: w.amount pledged, fund: w.amount v.money.commonFund })
  , slot (if Array.null others then [] else [ note w.between.gave ])
  ]
    <>
      if Array.null others then [ note w.between.onlyYou ]
      else
        [ HH.label_
            [ HH.span_ [ HH.text w.between.from ]
            , HH.select [ HP.name "between-from", HE.onValueChange (Type "between-from") ]
                ( Array.cons (HH.option [ HP.value "" ] [ HH.text w.choose ])
                    (map (\i -> HH.option [ HP.value i, HP.selected (from == i) ] [ HH.text (name i) ]) (inOrder c others))
                )
            ]
        , field st "between-cash" w.purchase.amount
        , row
            [ if from == "" then HH.button [ HP.disabled true ] [ HH.text w.cash.collect ]
              else button st (Collect from (at from v.money.cashBoxes)) w.cash.collect
            ]
        ]
          <> maybe []
            ( \over ->
                if over.from /= from then []
                else
                  [ HH.div [ cls "proposal" ]
                      [ HH.p [ cls "trouble" ] [ HH.text (w.cash.over (name over.from) (w.amount over.held) (w.amount over.amount)) ]
                      , row [ button st (CollectAnyway over) w.cash.anyway, button st NotCollect w.adding.notNow ]
                      ]
                  ]
            )
            st.overdrawn
  where
  { st, me, name, reader } = c
  v = c.view
  w = c.words
  total = Array.foldl (+) 0.0
  accounts = total (Object.values v.money.accounts)
  pledged = total (v.money.purchases >>= \p -> Object.values p.pending <> Object.values p.accepted)
  others = Array.filter (_ /= me) v.admins
  -- who was chosen may be no admin any more
  from = if Array.elem (typed st "between-from") others then typed st "between-from" else ""
  holding i = HH.li_
    [ HH.text
        ( if i == reader then inHand w (at i v.money.cashBoxes)
          else name i <> ": " <> standing (at i v.money.cashBoxes)
        )
    ]
  -- below nothing they put in their own
  standing held =
    if held < 0.0 then w.between.pocket (w.amount (negate held))
    else w.amount held

cash :: Card -> String -> Number -> Json
cash c t a = money (encodeJson { t, member: typed c.st "cash-member", amount: a })

-- | What is said once cash is recorded: how much, and whose.
moved :: (Words -> String -> String -> String) -> Card -> Number -> Words -> String
moved said c amount w = said w (w.amount amount) (c.name (typed c.st "cash-member"))

-- | The common fund, and its shares among the members.
fundCard :: forall m. Card -> Html m
fundCard c = card w.fund.title $
  [ HH.p [ cls "big" ] [ HH.text (w.amount v.money.commonFund) ]
  , explain w.fund.whose
  ]
    <>
      ( if May.give v me == Offered then
          [ amountButton st "donate" w.fund.donate (\given said -> said.done.donated (said.amount given)) \a -> money (encodeJson { t: "donate", from: "account", amount: a })
          , note (w.fund.fromYours (w.amount (at me v.money.accounts)))
          ]
        else []
      )
    <> instead w [ May.give v me ]
    <> maybe [] sharing v.sharing
    <>
      ( if admin && isNothing v.sharing then
          [ row [ field st "share" w.fund.each, shareButton c ]
          ] <> tooMuch c
        else []
      )
    <> Array.concatMap
      ( \q -> case q.target of
          Just { t: "share", amount: Just a } ->
            [ HH.p_ [ HH.text (w.fund.voteOn (w.amount a)) ] ] <> voting c q.proposer (Still.voting q.question) Nothing q.question q.yes q.no
          _ -> []
      )
      v.money.questions
    <> Array.concatMap
      ( \a -> case a.target of
          { t: "share", amount: Just x } | a.result == "yes" && admin ->
            [ row $
                [ HH.span_ [ HH.text (w.fund.saidYes (w.amount x)) ] ]
                  <> offered (May.returnShare v me x) [ button st (SignShown (Still.returning a.question) _.done.returned (money (encodeJson { t: "shareOut", amount: x }))) w.fund.returnIt ]
            ]
              <> instead w [ May.returnShare v me x ]
          _ -> []
      )
      v.money.authorizations
    <> [ movedRows c _.fund commonFund Past.fundMovements ]
  where
  { st, me, admin } = c
  v = c.view
  w = c.words
  -- the whole of it, by what each member spent since the last time
  sharing s =
    [ explain w.fund.bySpending ]
      <> (if Array.null asked && Array.all short standing then now s else [])
      <> Array.concatMap
        ( \q -> [ HH.p_ [ HH.text w.fund.voteSharing ], parts s (at' q.question) ]
            <> stays s (at' q.question)
            <> voting c q.proposer (Still.voting q.question) Nothing q.question q.yes q.no
        )
        asked
      <> Array.concatMap
        ( \a ->
            let
              rows = at' a.question
              may = May.fromFund v me (all rows)
            in
              [ HH.p_ [ HH.text w.fund.saidYesSharing ], parts s rows ]
                <> offered may [ strong st (SignShown (Still.returning a.question) _.done.shared (money (encodeJson { t: "paySharing", question: a.question }))) w.fund.shareOut ]
                <> instead w [ may ]
        )
        standing
    where
    -- one that would pay nobody any more, for they left, is worth nothing
    standing = Array.filter (\a -> all (at' a.question) > 0.0) agreed
    at' q = fromMaybe [] (Object.lookup q s.asked)
    all = Array.foldl (\n r -> n + r.amount) 0.0
    -- the fund went down since they said yes: they can be asked again
    short a = all (at' a.question) > v.money.commonFund
  asked = Array.filter (\q -> map _.t q.target == Just "sharing") v.money.questions
  agreed = Array.filter (\a -> a.target.t == "sharing" && a.result == "yes") v.money.authorizations
  now s
    | Array.null s.parts && v.money.commonFund > 0.0 && Array.any (\r -> r.amount > 0.0) s.spent = [ note (w.fund.tooLittle (w.amount v.money.commonFund)) ]
    | Array.null s.parts && v.money.commonFund > 0.0 = [ note (w.fund.nothingBought (w.amount v.money.commonFund)) ]
    | v.money.commonFund < 0.0 = [ note w.fund.belowZero ]
    | Array.null s.parts = [ note w.fund.nothingToShare ]
    | otherwise =
        [ HH.p_ [ HH.text w.fund.sharedNow ]
        , parts s s.parts
        ]
          -- who has just given and is not in the list would look for the reason
          <> (if c.me == "" || Array.any (\r -> r.member == c.me) s.parts then [] else [ note w.fund.youNotIn ])
          <> stays s s.parts
          <>
            if admin then [ row [ button st (AskVote (Still.sharing s.parts) "share" sharingOut) w.fund.askSharing ] ]
            else [ note w.fund.adminsAsk ]
  spentBy s who = maybe 0.0 _.amount (Array.find (\r -> r.member == who) s.spent)
  -- what each spent is said for as long as it is what the amounts come from
  parts s rows = HH.ul_ $ rows <#> \r -> HH.li_
    [ HH.text if rows == s.parts then w.fund.partOf (c.name r.member) (w.amount r.amount) (w.amount (spentBy s r.member)) else w.fund.partFor (c.name r.member) (w.amount r.amount) ]
  stays s rows =
    let
      left = v.money.commonFund - sum (map _.amount rows)
    in
      if rows == s.parts && left > 0.0 then [ note (w.fund.stays (w.amount left)) ] else []

-- said before the admins are asked; they may still be asked, for the
-- donation that is on its way
tooMuch :: forall m. Card -> Array (Html m)
tooMuch c = case readAmount (typed st "share") of
  Just a
    | total <- a * Int.toNumber (Array.length v.members)
    , total > v.money.commonFund -> [ note (w.fund.tooMuch (w.amount total) (w.amount v.money.commonFund)) ]
  _ -> []
  where
  { st } = c
  v = c.view
  w = c.words

shareButton :: forall m. Card -> Html m
shareButton c = case readAmount (typed st "share") of
  Just a -> keyed [ "share" ] st (AskVote (const Nothing) ("share-" <> showAmount a) (share a)) w.purchase.ask
  Nothing -> HH.button [ HP.disabled true ] [ HH.text w.purchase.ask ]
  where
  { st } = c
  w = c.words

-- | Cash past what an admin holds has a meaning, so it is not refused: it is
-- | said, with both figures, and asked again.
collect :: forall o m. MonadAff m => String -> Number -> Handler o m
collect from shown = do
  H.modify_ _ { overdrawn = Nothing }
  text <- input "between-cash"
  case readAmount text of
    Nothing -> complain _.problem.amount
    Just v -> do
      st <- H.get
      reader <- inView <#> maybe "" _.identity
      let still = Still.holds (called (seenBy reader st.names)) from shown
      if v > shown then fresh \l -> case still l.view of
        Just why -> complain why
        Nothing -> H.modify_ _ { overdrawn = Just { from, amount: v, held: shown } }
      else do
        H.modify_ \s -> s { inputs = Object.delete "between-from" (Object.delete "between-cash" s.inputs) }
        signShown still (\w -> w.done.collected (w.amount v) (called (seenBy reader st.names) from)) (handedOver from v)

collectAnyway :: forall o m. MonadAff m => Overdrawn -> Handler o m
collectAnyway over = do
  reader <- inView <#> maybe "" _.identity
  names <- H.gets (seenBy reader <<< _.names)
  H.modify_ \s -> s { overdrawn = Nothing, inputs = Object.delete "between-from" (Object.delete "between-cash" s.inputs) }
  signShown (Still.holds (called names) over.from over.held) (\w -> w.done.collected (w.amount over.amount) (called names over.from)) (handedOver over.from over.amount)

-- | The cash that would have been recorded past what is held is not.
notCollect :: forall o m. MonadAff m => Handler o m
notCollect = H.modify_ _ { overdrawn = Nothing }

-- | Cash an admin hands to the one who records it.
handedOver :: String -> Number -> Json
handedOver from amount = money (encodeJson { t: "transferCash", from, amount })
