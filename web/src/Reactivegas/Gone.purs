-- | What goes with a member who is removed, or with an admin's role, in words: the
-- | account, the cash, the purchases, the votes and what they have pledged.
module Reactivegas.Gone
  ( Seen
  , withRemoval
  , withRole
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Data.String as String
import Reactivegas.Model (View, departure)
import Reactivegas.Words (Words)

-- | The group, who reads, and what they call the others.
type Seen r = { view :: View, words :: Words, reader :: String, name :: String -> String | r }

-- | What a removal does to what they have.
withRemoval :: forall r. Seen r -> String -> Array String
withRemoval c x = accountOf c x <> cashOf c x w.proposals.removing w.proposals.removingYou <> notesOf c x <> purchasesOf c x <> pledgesOf c x <> votesOf c x
  where
  w = c.words

-- | What ending their role does: the account and the pledges stay theirs.
withRole :: forall r. Seen r -> String -> Array String
withRole c x = (_ <> votesOf c x) case cashOf c x w.proposals.revoking w.proposals.revokingYou <> notesOf c x <> purchasesOf c x of
  [] -> [ if x == c.reader then w.proposals.nothingHeldYou else w.proposals.nothingHeld (c.name x) ]
  some -> some
  where
  w = c.words

-- | What happens to their account.
accountOf :: forall r. Seen r -> String -> Array String
accountOf c x =
  let
    gone = departure v x
  in
    [ if gone.account > 0.0 then
        if x == reader then w.proposals.removingYou.account (w.amount gone.account)
        else w.proposals.removing.account (name x) (w.amount gone.account)
      else if x == reader then w.proposals.removingYou.nothing
      else w.proposals.removing.nothing (name x)
    ]
  where
  { reader, name } = c
  v = c.view
  w = c.words

-- | What happens to the cash they hold.
cashOf
  :: forall q r s
   . Seen q
  -> String
  -> { cash :: String -> String -> String, owed :: String -> String -> String | r }
  -> { cash :: String -> String, owed :: String -> String | s }
  -> Array String
cashOf c x they you =
  let
    gone = departure v x
  in
    (if gone.cash > 0.0 then [ if x == reader then you.cash (w.amount gone.cash) else they.cash (name x) (w.amount gone.cash) ] else [])
      <> (if gone.cash < 0.0 then [ if x == reader then you.owed (w.amount (negate gone.cash)) else they.owed (name x) (w.amount (negate gone.cash)) ] else [])
  where
  { reader, name } = c
  v = c.view
  w = c.words

-- | How their cash is made up for, when they hold some.
notesOf :: forall r. Seen r -> String -> Array String
notesOf c x = if (departure v x).cash > 0.0 then [ w.proposals.byDonation ] else []
  where
  v = c.view
  w = c.words

-- | The purchases they are the buyer of.
purchasesOf :: forall r. Seen r -> String -> Array String
purchasesOf c x =
  let
    gone = departure v x
    names = String.joinWith ", " gone.purchases
  in
    if Array.null gone.purchases then []
    else [ if x == reader then w.proposals.removingYou.purchases names else w.proposals.removing.purchases (name x) names ]
  where
  { reader, name } = c
  v = c.view
  w = c.words

-- | The votes still open they have answered: a silent admin's answer goes with
-- | them, any other stays, and the vote can end there and then.
votesOf :: forall r. Seen r -> String -> Array String
votesOf c x =
  if Array.null about || not (Array.elem x v.presentAdmins) then []
  else [ if x == c.reader then w.proposals.ballotsStayYou (String.joinWith ", " about) else w.proposals.ballotsStay (c.name x) (String.joinWith ", " about) ]
  where
  v = c.view
  w = c.words
  about = map (\q -> fromMaybe w.fund.title (q.target >>= _.purchase))
    (Array.filter (\q -> Array.elem x (q.yes <> q.no)) v.money.questions)

-- | What they have pledged.
pledgesOf :: forall r. Seen r -> String -> Array String
pledgesOf c x =
  let
    gone = departure v x
    pledged = String.joinWith ", " (map (\pledge -> pledge.purchase <> " " <> w.amount pledge.amount) gone.pledged)
  in
    if Array.null gone.pledged then []
    else [ if x == reader then w.proposals.removingYou.pledged pledged else w.proposals.removing.pledged (name x) pledged ]
  where
  { reader, name } = c
  v = c.view
  w = c.words
