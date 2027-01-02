-- | Whether the group still says what a button showed. A button is drawn on a
-- | group that others go on changing: before anything is signed the group is
-- | read again and asked this. The answer is nothing, or what changed and, where
-- | it is known, who did it.
module Reactivegas.Still
  ( Still
  , Who
  , accepted
  , agreed
  , ballot
  , asking
  , closing
  , holds
  , mine
  , open
  , opening
  , ordering
  , returning
  , sharing
  , record
  , rules
  , total
  , voting
  , waiting
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Model (Line, Purchase, Settings, View, at, buyOf, costOf, decided, ordered, questionsOn)
import Reactivegas.Model as Model
import Reactivegas.Tell (them)
import Reactivegas.Words (Words)

type Still = View -> Maybe (Words -> String)

-- | How an identifier is called by this reader, and who they are.
type Who = { name :: String -> String, reader :: String }

-- | The vote on a producer is still the one the button showed: the action that
-- | opened it tells it from another just like it.
ballot :: String -> Maybe String -> Still
ballot producer shown v
  | shown == map _.opened (Object.lookup producer v.producerVotes) = Nothing
  | otherwise = Just _.supply.voteGone

-- | The same of the admins' vote on what is written of a producer.
record :: String -> Maybe String -> Still
record producer shown v
  | shown == map _.opened (Object.lookup producer v.recordVotes) = Nothing
  | otherwise = Just _.supply.voteGone

-- | The purchase is open.
open :: Who -> String -> Still
open who p v = if Array.any (eq p <<< _.purchase) v.money.purchases then Nothing else Just ended
  where
  ended = case Array.find (eq p <<< _.purchase) (Array.reverse v.over) of
    Just o
      | isNothing o.why -> \w -> w.changed.paidBy p (them w who.name who.reader o.buyer)
      | Just by <- o.by -> \w -> w.changed.closedBy p (them w who.name who.reader by)
    _ -> _.changed.gone

-- | No purchase from this producer is open but those one saw when opening another:
-- | two people can answer the same wish at once, and the group would buy it twice.
opening :: Who -> String -> Array String -> Still
opening who producer seen v = map said (Array.find new v.supply.buys)
  where
  new b = b.producer == producer && not (Array.elem b.purchase seen) && Array.any (eq b.purchase <<< _.purchase) v.money.purchases
  said b w
    | b.buyer == who.reader = w.changed.openedMeanwhileYou b.purchase
    | otherwise = w.changed.openedMeanwhile b.purchase (them w who.name who.reader b.buyer)

-- | This pledge is waiting, and is the amount the buyer read, for the goods
-- | they read if it is an order.
waiting :: Who -> String -> String -> Number -> Array Line -> Still
waiting who p user was goods v = opened who p v \now -> case Object.lookup user now.pending of
  Just amount
    | amount /= was -> Just (changed who user was amount)
    | maybe false (\b -> ordered b user /= goods) (buyOf v p) -> Just \w ->
        if user == who.reader then w.changed.yourOrderNow else w.changed.orderNow (who.name user)
    | otherwise -> Nothing
  Nothing -> Just case Object.lookup user now.accepted of
    Just amount -> \w ->
      if user == who.reader then w.changed.yoursAccepted (w.amount amount)
      else w.changed.accepted (who.name user) (w.amount amount)
    Nothing -> notWaiting who user

-- | This pledge is accepted, at the amount the buyer read, for an order that
-- | comes to what it did.
accepted :: Who -> String -> String -> Number -> Number -> Still
accepted who p user was cost v = opened who p v \now -> case Object.lookup user now.accepted of
  Just amount
    | amount /= was -> Just (changed who user was amount)
    | Just b <- buyOf v p, comesTo <- costOf b user, comesTo /= cost -> Just \w ->
        if user == who.reader then w.changed.yourOrder (w.amount cost) (w.amount comesTo)
        else w.changed.order (who.name user) (w.amount cost) (w.amount comesTo)
    | otherwise -> Nothing
  Nothing -> Just (notWaiting who user)

-- | One's own order is the one that was there.
ordering :: Who -> String -> Array Line -> Still
ordering who p standing v = opened who p v \_ ->
  if maybe false (\b -> ordered b who.reader == standing) (buyOf v p) then Nothing else Just _.changed.yourOrderNow

-- | What is said of somebody's pledge that is another amount now.
changed :: Who -> String -> Number -> Number -> Words -> String
changed who user was amount w =
  if user == who.reader then w.changed.yours (w.amount was) (w.amount amount)
  else w.changed.pledge (who.name user) (w.amount was) (w.amount amount)

-- | What is said of somebody's pledge that waits no more.
notWaiting :: Who -> String -> Words -> String
notWaiting who user w =
  if user == who.reader then w.changed.yoursGone else w.changed.notWaiting (who.name user)

-- | One's own pledge is still waiting, at the amount one read.
mine :: Who -> String -> String -> Number -> Still
mine who p me was v = opened who p v \now -> case Object.lookup me now.pending of
  Just amount
    | amount == was -> Nothing
    | otherwise -> Just \w -> w.changed.yours (w.amount was) (w.amount amount)
  Nothing -> Just case Object.lookup me now.accepted of
    Just amount -> \w ->
      if now.referente == who.reader then
        if amount == 0.0 then w.purchase.gaveBackOwn else w.changed.acceptedOwn (w.amount amount)
      else if amount == 0.0 then w.purchase.gaveBack (who.name now.referente)
      else (if Model.mostPaid v.rules.config then w.changed.acceptedMeanwhile else w.changed.acceptedYours) (who.name now.referente) (w.amount amount)
    Nothing -> _.changed.yoursGone

-- | The accepted pledges come to what one read.
total :: Who -> String -> Number -> Still
total who p was v = opened who p v \now ->
  let
    amount = sum now.accepted
  in
    if amount == was then Nothing else Just \w -> w.changed.total (w.amount amount) (w.amount was)

-- | The question is still open.
voting :: String -> Still
voting q v =
  if Array.any (eq q <<< _.question) v.money.questions then Nothing
  else Just case Array.find (eq q <<< _.question) v.money.decisions of
    Just d
      | d.reason == "renounced" || d.reason == "proposerLeft" -> _.changed.voteTakenBack
      | otherwise -> \w -> w.changed.voteOver (d.result == "yes")
    Nothing -> _.changed.gone

-- | Nobody has asked for the vote yet.
asking :: Who -> Purchase -> Still
asking who p v = opened who p.purchase v \_ ->
  if not (Array.null (questionsOn v target)) then Just _.changed.voting
  else if decided v target == Just "yes" then Just \w -> w.changed.voteOver true
  else Nothing
  where
  target = Model.closing p.purchase

-- | The vote said no, and nobody has asked again.
closing :: Who -> String -> Still
closing who p v = opened who p v \_ ->
  if Array.null (questionsOn v (Model.closing p)) then Nothing else Just _.changed.voting

-- | The admin holds what one read.
holds :: (String -> String) -> String -> Number -> Still
holds name admin was v =
  let
    amount = at admin v.money.cashBoxes
  in
    if amount == was then Nothing
    else Just \w -> w.changed.holds (name admin) (w.amount was) (w.amount amount)

-- | The parts of the common fund are the ones on show, and no vote is open on
-- | them.
sharing :: Array Model.Part -> Still
sharing shown v
  | not (Array.null (questionsOn v Model.sharingOut)) = Just _.changed.voting
  | map _.parts v.sharing /= Just shown = Just _.changed.partsNow
  | otherwise = Nothing

-- | The share that was voted has not been returned.
returning :: String -> Still
returning q v =
  if Array.any (eq q <<< _.question) v.money.authorizations then Nothing
  else Just _.changed.returned

-- | The group has the rules one read.
rules :: Settings -> Still
rules was v = if v.rules.config == was then Nothing else Just _.changed.rules

-- | Several of these, the first that says something.
agreed :: Array Still -> Still
agreed stills v = Array.head (Array.mapMaybe (_ $ v) stills)

opened :: Who -> String -> View -> (Purchase -> Maybe (Words -> String)) -> Maybe (Words -> String)
opened who p v ask = case Array.find (eq p <<< _.purchase) v.money.purchases of
  Just now -> ask now
  Nothing -> open who p v

sum :: Object Number -> Number
sum = Array.foldl (\all (Tuple _ a) -> all + a) 0.0 <<< Object.toUnfoldable
