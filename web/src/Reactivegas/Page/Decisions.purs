-- | What the admins decide: the proposals waiting for them, and the actions
-- | the rules did not count. Nobody signs in a group that has moved, and `me` is
-- | then nobody: what is said of somebody asks `reader`, who reads the page.
module Reactivegas.Page.Decisions
  ( decisionsCard
  , ifRemoved
  , ifRevoked
  , notCountedCard
  , proposalsOf
  ) where

import Prelude

import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Halogen.HTML as HH
import Reactivegas.Days (instant)
import Reactivegas.Model (Change, departure, isAdmin)
import Reactivegas.Page.Html (Card, Html, button, card, cls, note, quiet, rest, row, slot, strong, them, voters)
import Reactivegas.Page.Part (Part(..))
import Reactivegas.Page.Parts as Parts
import Reactivegas.Page.State (Action(..))
import Reactivegas.Tell as Tell

-- | What waits for the admins' approval, and what became of what did.
decisionsCard :: forall m. Card -> Html m
decisionsCard c = card w.proposals.title $
  -- who finds nothing to press here is told why: not who has just approved, nor
  -- while every admin is silent and the members choose
  ( if me == "" || isAdmin v me || Array.null v.proposals || Array.null v.presentAdmins || Array.any (\p -> p.mayApprove || Array.elem me p.approvals) v.proposals then [] else [ note w.proposals.adminsDecide ] ) <>
  ( if Array.null v.proposals then [ note w.proposals.none ]
    else map
      ( \p ->
          let
            -- nobody signs any more in a group that has moved
            -- one that would change nothing is approved too: it is how the others take it away
            may = p.mayApprove && me /= ""
          in
            HH.div [ cls "proposal" ] $
              [ HH.p_ [ HH.text (Tell.changeFrom (Tell.changesText w v.rules.config) w st.names reader p.change) ]
              , note
                  ( w.proposals.by (them c p.proposer) (voters c p.approvals)
                      <> maybe "" (\d -> if gone p then "" else " " <> w.proposals.takesEffect (instant w.code d)) p.due
                  )
              ]
                <> (if p.othersDecide then [ note w.proposals.aboutYou ] else [])
                <> map (note <<< Tell.moot w st.names reader) (Array.fromFoldable p.moot)
                <> (if overtaken p then [ note (if p.proposer == me then w.proposals.overtakenYours else w.proposals.overtaken) ] else [])
                <> (if gone p then [] else consequences c p)
                -- who approves these periods reads what whoever proposed them read
                <> (if p.noElection then [ note w.settings.electionNever ] <> map (\r -> note (w.settings.bothPeriods (Tell.duration w r.silence) (Tell.duration w r.wait))) (Array.fromFoldable (p.change.mutation >>= _.config)) else [])
                <> (if gone p then [] else map (\time -> note (w.settings.electionTime (String.joinWith w.and (Tell.spans w time)))) (Array.fromFoldable p.electionTime))
                <>
                  [ if may && p.proposer == me then note w.proposals.yoursCounts else HH.text ""
                  -- a wait that stands still until somebody signs is moved by a press
                  , slot (if me == "" || Array.elem me v.silent then [] else stuck p)
                  -- theirs counts only while no other admin is there: one who came
                  -- back can undo it
                  , slot
                      if not (gone p) && p.needs > 0 && Array.elem p.proposer p.approvals && Array.any (_ /= p.proposer) v.presentAdmins then
                        [ note (if p.proposer == reader then w.proposals.yoursNotCounted else w.proposals.proposerNotCounted (name p.proposer)) ]
                      else []
                  -- what takes effect with time waits for nobody
                  , if me == "" || gone p || isJust p.due || Array.null p.awaited then HH.text "" else note (w.proposals.waitsFor p.needs (voters c p.awaited))
                  -- why the yes of who proposed it is not among those still to come
                  , slot
                      if me /= "" && not (gone p) && isNothing p.due && p.needs > 0 && Array.elem p.proposer v.admins && not (Array.elem p.proposer p.awaited) && not (Array.elem p.proposer p.approvals) then [ note w.proposals.proposerApart ]
                      else []
                  , slot (if me == "" || gone p || isJust p.due then [] else map note (quiet c (\who day -> w.proposals.quiet who day (Tell.whole w v.rules.config.wait)) p.awaited))
                  , slot if may && p.proposer /= me then [ note w.proposals.sayingNo ] else []
                  -- what was about to pass may need another yes again
                  , slot if not (gone p) && more p && Array.any (\x -> x.proposal /= p.proposal && isNothing x.moot) v.proposals then [ note w.proposals.oneMore ] else []
                  , if me == "" || not (may || p.proposer == me) then HH.text ""
                    else row
                      ( (if may then [ strong st (Sign _.done.approved (encodeJson { t: "approve", proposal: p.proposal })) w.proposals.approve ] else [])
                          -- a proposal nobody answers is ended by whoever made it
                          <> if p.proposer == me then [ button st (Sign _.supply.withdrawn (encodeJson { t: "withdraw", proposal: p.proposal })) w.supply.withdraw ] else []
                      )
                  ]
      )
      v.proposals
  ) <> (if Array.null others then [] else [ note w.proposals.elsewhere, row (map (\p -> button st (GoTo p) (Parts.heading w p)) others) ])
    <> map (note <<< Tell.stopped (Tell.changesText w v.rules.config) w st.names reader) v.stopped
    <> map (\x -> note (if x == reader then w.proposals.chosenYou else w.proposals.chosen (name x))) v.chosen
  where
  { st, me, name, reader } = c
  gone p = isJust p.moot
  -- the same answers with newer rules, proposed beside these
  overtaken p = not (gone p) && case p.change.mutation >>= _.config of
    Nothing -> false
    Just these -> Array.any (\q -> maybe false (newerThan these) (q.change.mutation >>= _.config)) v.proposals
  newerThan these those = those.rules > these.rules && those { rules = these.rules } == these
  stuck p =
    if gone p || isJust p.due || p.needs > 0 then []
    else
      [ note (w.proposals.waitToStart (Tell.whole w v.rules.config.wait))
      , row [ button st (Sign _.done.waitStarted (encodeJson { t: "present" })) w.proposals.startWait ]
      ]
  more p = maybe false (\m -> m.t == "grant" || m.t == "elect") p.change.mutation
  others = Array.filter (Parts.voting c.view) [ Purchases, Producers, Money ]
  v = c.view
  w = c.words

-- What approving a removal, or the end of an admin's role, does to the money
-- of whoever it is about. With the role go the cash and the purchases; the
-- account and the pledges stay theirs. It is said as to oneself to whoever it
-- is about, also where nobody signs any more, in a group that has moved.
consequences :: forall m r. Card -> { change :: Change | r } -> Array (Html m)
consequences c p = case p.change.mutation of
  Just { t: "remove", member: Just x } | Array.elem x v.members ->
    ifRemoved c x
  Just { t: "revoke", member: Just x } | isAdmin v x ->
    ifRevoked c x
  Just { t: "move" } -> [ note w.proposals.compareKey ]
  -- with both, one admin who says nothing holds every purchase up
  Just { config: Just new } | new.threshold.t /= "moreThan", new.threshold.num == new.threshold.den, Array.length v.admins > 1 ->
    [ note (w.settings.silentStops (Tell.whole w new.silence)) ]
  _ -> []
  where
  v = c.view
  w = c.words

-- | What becomes of somebody's money, cash and purchases once they are removed.
ifRemoved :: forall m. Card -> String -> Array (Html m)
ifRemoved c x = map note (accountOf c x <> cashOf c x w.proposals.removing w.proposals.removingYou <> notesOf c x <> purchasesOf c x <> pledgesOf c x <> votesOf c x <> proposalsOf c x)
  where
  w = c.words

-- | What ending their role does: the account and the pledges stay theirs.
ifRevoked :: forall m. Card -> String -> Array (Html m)
ifRevoked c x = map note $ (_ <> votesOf c x <> proposalsOf c x) case cashOf c x w.proposals.revoking w.proposals.revokingYou <> notesOf c x <> purchasesOf c x of
  [] -> [ if x == c.reader then w.proposals.nothingHeldYou else w.proposals.nothingHeld (c.name x) ]
  some -> some
  where
  w = c.words

-- | What happens to their account.
accountOf :: Card -> String -> Array String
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
  :: forall r s
   . Card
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
notesOf :: Card -> String -> Array String
notesOf c x = if (departure v x).cash > 0.0 then [ w.proposals.byDonation ] else []
  where
  v = c.view
  w = c.words

-- | The purchases they are the buyer of.
purchasesOf :: Card -> String -> Array String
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
votesOf :: Card -> String -> Array String
votesOf c x =
  if Array.null about || not (Array.elem x v.presentAdmins) then []
  else [ if x == c.reader then w.proposals.ballotsStayYou (String.joinWith ", " about) else w.proposals.ballotsStay (c.name x) (String.joinWith ", " about) ]
  where
  v = c.view
  w = c.words
  about = map (\q -> fromMaybe w.fund.title (q.target >>= _.purchase))
    (Array.filter (\q -> Array.elem x (q.yes <> q.no)) v.money.questions)

-- | What they have proposed and is still open: it ends with them. Not what is
-- | about themselves, which is what makes them go.
proposalsOf :: Card -> String -> Array String
proposalsOf c x = if Array.null theirs then [] else [ (if x == c.reader then w.proposals.endWithYou else w.proposals.endWith (c.name x)) (String.joinWith "; " theirs) ]
  where
  v = c.view
  w = c.words
  theirs = Array.filter (\p -> p.proposer == x && isNothing p.moot && not (aboutThem p.change.mutation)) v.proposals <#> \p ->
    Tell.changeFrom (Tell.changesText w v.rules.config) w c.st.names c.reader p.change
  aboutThem = case _ of
    Just { t, member: Just who } -> who == x && (t == "remove" || t == "revoke")
    _ -> false

-- | What they have pledged.
pledgesOf :: Card -> String -> Array String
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

-- | The actions the group's rules did not count, with who signed them and why.
notCountedCard :: forall m. Card -> Int -> Html m
notCountedCard c older = card w.unproven.title $
  [ note (if Array.all (\n -> n.by == reader) v.notCounted then w.unproven.explainYou else w.unproven.explain) ]
    <> map
      ( \n ->
          let
            ago = Tell.duration w (v.time - n.time)
            why = case n.why of
              "sawOther" -> if n.by == reader then w.unproven.sawOtherYou else w.unproven.sawOther
              "notReadable" -> w.unproven.notReadable
              _ -> w.unproven.againstTheRules
          in
            HH.p_ [ HH.text (if n.by == reader then w.unproven.signedYou ago why else w.unproven.signed (name n.by) ago why) ]
      )
      v.notCounted
    <> (if older == 0 then [] else [ let more = rest c older in more.button (w.past.evenEarlier more.many) ])
  where
  { name, reader } = c
  v = c.view
  w = c.words
