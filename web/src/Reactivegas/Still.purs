-- | Whether the group still says what a button showed. A button is drawn on a
-- | group that others go on changing: before anything is signed the group is
-- | read again and asked this. The answer is nothing, or what changed and, where
-- | it is known, who did it.
module Reactivegas.Still
  ( Still
  , accepted
  , agreed
  , asking
  , closing
  , holds
  , mine
  , open
  , returning
  , rules
  , total
  , voting
  , waiting
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), isNothing)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Reactivegas.Model (Purchase, Settings, View, at, decided, questionsOn)
import Reactivegas.Model as Model
import Reactivegas.Words (Words)

type Still = View -> Maybe (Words -> String)

-- | How an identifier is called by this reader.
type Name = String -> String

-- | The purchase is open.
open :: Name -> String -> Still
open name p v = if Array.any (eq p <<< _.purchase) v.money.purchases then Nothing else Just ended
  where
  ended = case Array.find (eq p <<< _.purchase) (Array.reverse v.over) of
    Just o
      | isNothing o.why -> \w -> w.changed.paidBy p (name o.buyer)
      | Just who <- o.by -> \w -> w.changed.closedBy p (name who)
    _ -> _.changed.gone

-- | This pledge is waiting, and is the amount the buyer read.
waiting :: Name -> String -> String -> Number -> Still
waiting name p user was v = opened name p v \now -> case Object.lookup user now.pending of
  Just amount
    | amount == was -> Nothing
    | otherwise -> Just \w -> w.changed.pledge (name user) (w.amount was) (w.amount amount)
  Nothing -> Just case Object.lookup user now.accepted of
    Just amount -> \w -> w.changed.accepted (name user) (w.amount amount)
    Nothing -> \w -> w.changed.notWaiting (name user)

-- | This pledge is accepted, at the amount the buyer read.
accepted :: Name -> String -> String -> Number -> Still
accepted name p user was v = opened name p v \now -> case Object.lookup user now.accepted of
  Just amount
    | amount == was -> Nothing
    | otherwise -> Just \w -> w.changed.pledge (name user) (w.amount was) (w.amount amount)
  Nothing -> Just \w -> w.changed.notWaiting (name user)

-- | One's own pledge is still waiting, at the amount one read.
mine :: Name -> String -> String -> Number -> Still
mine name p me was v = opened name p v \now -> case Object.lookup me now.pending of
  Just amount
    | amount == was -> Nothing
    | otherwise -> Just \w -> w.changed.yours (w.amount was) (w.amount amount)
  Nothing -> Just case Object.lookup me now.accepted of
    Just amount -> \w -> w.changed.acceptedYours (name now.referente) (w.amount amount)
    Nothing -> _.changed.yoursGone

-- | The accepted pledges come to what one read.
total :: Name -> String -> Number -> Still
total name p was v = opened name p v \now ->
  let
    amount = sum now.accepted
  in
    if amount == was then Nothing else Just \w -> w.changed.total (w.amount amount) (w.amount was)

-- | The question is still open.
voting :: String -> Still
voting q v =
  if Array.any (eq q <<< _.question) v.money.questions then Nothing
  else Just case Array.find (eq q <<< _.question) v.money.decisions of
    Just d -> \w -> w.changed.voteOver (d.result == "yes")
    Nothing -> _.changed.gone

-- | Nobody has asked for the vote yet.
asking :: Name -> Purchase -> Still
asking name p v = opened name p.purchase v \_ ->
  if not (Array.null (questionsOn v target)) then Just _.changed.voting
  else if decided v target == Just "yes" then Just \w -> w.changed.voteOver true
  else Nothing
  where
  target = Model.closing p.purchase

-- | The vote said no, and nobody has asked again.
closing :: Name -> String -> Still
closing name p v = opened name p v \_ ->
  if Array.null (questionsOn v (Model.closing p)) then Nothing else Just _.changed.voting

-- | The admin holds what one read.
holds :: Name -> String -> Number -> Still
holds name admin was v =
  let
    amount = at admin v.money.cashBoxes
  in
    if amount == was then Nothing
    else Just \w -> w.changed.holds (name admin) (w.amount was) (w.amount amount)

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

opened :: Name -> String -> View -> (Purchase -> Maybe (Words -> String)) -> Maybe (Words -> String)
opened name p v ask = case Array.find (eq p <<< _.purchase) v.money.purchases of
  Just now -> ask now
  Nothing -> open name p v

sum :: Object Number -> Number
sum = Array.foldl (\all (Tuple _ a) -> all + a) 0.0 <<< Object.toUnfoldable
