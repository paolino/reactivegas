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
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.String as String
import Halogen.HTML as HH
import Reactivegas.Days (instant)
import Reactivegas.Gone as Gone
import Reactivegas.Model (Change, isAdmin)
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
                  -- where only who proposed it is left, it is not the end: they will do
                  , slot
                      if p.proposer == me && isNothing p.due && not (gone p) && p.needs > 0 && Array.elem me v.admins && not (Array.null p.awaited) && Array.all (\who -> who == me || Array.elem who p.awaited && not (Array.null (quiet c const [ who ]))) v.presentAdmins then [ note (w.proposals.thenYours (voters c p.awaited)) ]
                      else []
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
ifRemoved c = map note <<< Gone.withRemoval (seen c)

-- | What ending their role does: the account and the pledges stay theirs.
ifRevoked :: forall m. Card -> String -> Array (Html m)
ifRevoked c = map note <<< Gone.withRole (seen c)

-- | What they have proposed, which ends with them.
proposalsOf :: Card -> String -> Array String
proposalsOf = Gone.proposalsOf <<< seen

seen :: Card -> Gone.Seen
seen c = { view: c.view, words: c.words, reader: c.reader, name: c.name, names: c.st.names }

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
