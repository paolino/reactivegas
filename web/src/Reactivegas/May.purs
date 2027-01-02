-- | What a person may do now: what the rules would accept from them if they
-- | signed it on the group as it is read. A button is there when this says so.
-- | Signing makes the signer present, so every question about who else is
-- | there counts them in.
module Reactivegas.May
  ( Offer(..)
  , Missing(..)
  , missing
  , owner
  , pledge
  , accept
  , empty
  , pay
  , cancel
  , close
  , askVote
  , greeted
  , deposit
  , giveBack
  , returnShare
  , fromFund
  , give
  , leave
  , elect
  ) where

import Prelude

import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), isJust)
import Foreign.Object as Object
import Reactivegas.Model (Purchase, View, at, closing, decided, isAdmin, questionsOn)

-- | The button is there; or this is not for this person to do; or it would be,
-- | and the page says what is missing in its place.
data Offer
  = Offered
  | NotYours
  | Lacking Missing

data Missing
  = PledgesWaiting
  | CancelWaiting
  | FundNegative
  | FundShort Number
  | LastAdmin
  | EmptyAccount
  | EmptyAccountAdmin
  | EmptyAccountOnlyAdmin
  | NobodyElse
  | NothingHeld

derive instance Eq Offer
derive instance Eq Missing

-- | What a card has to say in place of the buttons it does not show.
missing :: Array Offer -> Array Missing
missing = Array.nubEq <<< Array.mapMaybe case _ of
  Lacking m -> Just m
  _ -> Nothing

-- | The admin who opened the purchase.
owner :: View -> String -> Purchase -> Boolean
owner v me p = p.referente == me && isAdmin v me

pledge :: View -> String -> Purchase -> Offer
pledge v me p
  | not (Array.elem me v.members) || Object.member me p.accepted || Object.member me p.pending = NotYours
  | v.money.stalled = Lacking FundNegative
  | at me v.money.accounts <= 0.0 = Lacking (emptied v me)
  | otherwise = Offered

-- | A member gives to the common fund, out of their own account, also while it
-- | is negative.
give :: View -> String -> Offer
give v me
  | not (Array.elem me v.members) = NotYours
  | at me v.money.accounts <= 0.0 = Lacking (emptied v me)
  | otherwise = Offered

-- | Nobody records their own cash: what an empty account needs depends on who
-- | has it.
emptied :: View -> String -> Missing
emptied v me
  | not (isAdmin v me) = EmptyAccount
  | v.admins == [ me ] = EmptyAccountOnlyAdmin
  | otherwise = EmptyAccountAdmin

-- | Whether all that is missing is money on one's own account.
empty :: Offer -> Boolean
empty = case _ of
  Lacking EmptyAccount -> true
  Lacking EmptyAccountAdmin -> true
  Lacking EmptyAccountOnlyAdmin -> true
  _ -> false

accept :: View -> String -> Purchase -> Offer
accept v me p
  | not (owner v me p) || Object.isEmpty p.pending = NotYours
  | v.money.stalled = Lacking FundNegative
  | otherwise = Offered

-- | Paying is two actions, the permission and the payment: what either needs
-- | is asked before the first is sent.
pay :: View -> String -> Purchase -> Offer
pay v me p
  | not (owner v me p && (p.permitted || decided v (closing p.purchase) == Just "yes")) = NotYours
  | not (Object.isEmpty p.pending) = Lacking PledgesWaiting
  | v.money.stalled = Lacking FundNegative
  | otherwise = Offered

cancel :: View -> String -> Purchase -> Offer
cancel v me p
  | not (owner v me p) = NotYours
  | not (Object.isEmpty p.pending) = Lacking CancelWaiting
  | otherwise = Offered

-- | After a no, any admin returns every pledge, the waiting ones too: not while
-- | the admins are voting on it again. Until then who opened it can cancel it.
close :: View -> String -> Purchase -> Offer
close v me p =
  if isAdmin v me && decided v target == Just "no" && Array.null (questionsOn v target) then Offered else NotYours
  where
  target = closing p.purchase

-- | One question at a time on a purchase, and none once it may be paid.
askVote :: View -> String -> Purchase -> Offer
askVote v me p =
  if isAdmin v me && Array.null (questionsOn v target) && decided v target /= Just "yes" && not p.permitted then Offered
  else NotYours
  where
  target = closing p.purchase

-- | Who is told first where they are: who has nothing recorded for them yet.
-- | An admin is too, unless they founded the group: nobody let them in.
greeted :: View -> String -> Boolean
greeted v me =
  Array.elem me v.members
    && not v.moved
    && (not (isAdmin v me) || isJust v.countersigned)

-- | The members an admin can record cash with: all but themselves.
others :: View -> String -> Array String
others v me = Array.delete me v.members

-- | Cash taken from a member.
deposit :: View -> String -> Offer
deposit v me
  | not (isAdmin v me) = NotYours
  | Array.null (others v me) = Lacking NobodyElse
  | otherwise = Offered

-- | Cash back to a member.
giveBack :: View -> String -> Offer
giveBack v me
  | not (isAdmin v me) = NotYours
  | Array.null (others v me) = Lacking NobodyElse
  | v.money.stalled = Lacking FundNegative
  | not (Array.any (\u -> at u v.money.accounts > 0.0) (others v me)) = Lacking NothingHeld
  | otherwise = Offered

-- | The same amount to every member, the silent ones too.
returnShare :: View -> String -> Number -> Offer
returnShare v me each = fromFund v me (each * toNumber (Array.length v.members))

-- | An admin pays this much out of the common fund, when it is there.
fromFund :: View -> String -> Number -> Offer
fromFund v me total
  | not (isAdmin v me) = NotYours
  | v.money.commonFund < total = Lacking (FundShort total)
  | otherwise = Offered

-- | A group with members keeps an admin.
leave :: View -> String -> Offer
leave v me
  | not (Array.elem me v.members) = NotYours
  | v.admins == [ me ] && v.members /= [ me ] = Lacking LastAdmin
  | otherwise = Offered

-- | The admins who count once this person has signed.
presentAdmins :: View -> String -> Array String
presentAdmins v me =
  if isAdmin v me then Array.nub (Array.snoc v.presentAdmins me) else v.presentAdmins

-- | When no admin is there, a member proposes one who is.
elect :: View -> String -> String -> Boolean
elect v me candidate =
  Array.elem me v.members
    && Array.elem candidate v.members
    && not (isAdmin v candidate)
    && (candidate == me || not (Array.elem candidate v.silent))
    && Array.null (presentAdmins v me)
