import Reactivegas.Step
import KelGroups.Sovereign.Example

/-!
# The membership contract, executed

One scenario per rule, through the production step as a writer takes it,
`Reactivegas.written`. Every state is reached from the empty chain by production
steps: a genesis, then the actions kelgroups' rules admit and the money rules
count. Nothing is written into a state by hand.

The cryptographic assumptions are kelgroups' own concrete witness.
-/

namespace Reactivegas.ContractTests

open KelGroups
open KelGroups.Sovereign (Action Config Ident Mutation Payload concrete)

/-! ## Who, and how they act -/

def alice : Ident := 1
def bob : Ident := 2
def carol : Ident := 3
def dora : Ident := 4
/-- An identity whose log nobody hosts. -/
def stranger : Ident := 9

def names : Ident → Key
  | 1 => "alice"
  | 2 => "bob"
  | 3 => "carol"
  | 4 => "dora"
  | _ => "stranger"

def hosted (x : Ident) : Bool := x != stranger

/-- The clock skew the server allows. -/
def skew : Nat := 5

/-- Silent after 1000 seconds, a wait of 100, questions decided by half the
present admins rounded up. -/
def config : Config := ⟨1000, 100, .atLeast 1 2, 1⟩

def act (signer : Ident) (payload : Payload) (time : Nat) : Action :=
  { signer, gid := 0, p := 0, payload, prev := none, time, sig := signer }

/-- The genesis of the group: the group is named by its founder. -/
def genesis (signer : Ident) (settings : Config) : Action :=
  { act signer (.genesis settings 100) 0 with
    gid := signer }

def app (event : AppEvent) : Payload := .app (encodeEvent event)

abbrev World := Option (GroupState State)

def integrationOf (naming : Ident → Key) :
    Integration State AppEvent StepError :=
  integration naming probeAuth concrete skew

def group (gs : GroupState State) : Sovereign.Group :=
  groupOf (integrationOf names) gs.chain

/-- The time of the last recorded action. -/
def now (gs : World) : Nat := (gs.map fun gs => (group gs).last).getD 0

/-- One production step under a naming; `none` when it is refused. The server's
clock reads the action's own time. -/
def stepAs (naming : Ident → Key) (gs : World) (action : Action) :
    Option (GroupState State × Outcome StepError) :=
  gs.bind fun gs =>
    Reactivegas.written naming probeAuth concrete skew hosted action.time gs action

/-- An action signed at `time`. -/
def at' (gs : World) (time : Nat) (signer : Ident) (payload : Payload) : World :=
  (stepAs names gs (act signer payload time)).map Prod.fst

/-- An action signed one second after the last recorded one. -/
def run (gs : World) (signer : Ident) (payload : Payload) : World :=
  at' gs (now gs + 1) signer payload

def refused (gs : World) (signer : Ident) (payload : Payload) : Bool :=
  gs.isSome && (run gs signer payload).isNone

/-- The actions in order; the world is lost if one is refused. -/
def runAll (gs : World) (actions : List (Ident × Payload)) : World :=
  actions.foldl (fun gs signed => run gs signed.1 signed.2) gs

/-- Approve the newest open proposal. -/
def approve (gs : World) (signer : Ident) : World :=
  run gs signer (.approve
    ((gs.bind fun gs => (group gs).proposals.getLast?.map (·.id)).getD 0))

/-- Propose a change and have the named admins approve it. -/
def vote (gs : World) (proposer : Ident) (change : Mutation)
    (approvers : List Ident) : World :=
  approvers.foldl approve (run gs proposer (.propose change))

def empty : World := some { chain := [], appFold := State.empty }

def foundedWith (settings : Config) : World :=
  (stepAs names empty (genesis alice settings)).map Prod.fst

def founded : World := foundedWith config

/-! ## What is read back -/

def view (gs : GroupState State) : GroupView :=
  groupView (integrationOf names) gs

/-- The roster, who is present, and every name's money whether or not it is a
member's. -/
structure Observed where
  members : List Key
  admins : List Key
  present : List Key
  /-- The accounts of alice, bob, carol and dora. -/
  accounts : List Int
  fund : Int
  /-- Their cash boxes. -/
  boxes : List Int
  /-- The open collections with their pledges. -/
  collections : List Collection
deriving DecidableEq, Repr

def everyone : List Key := ["alice", "bob", "carol", "dora"]

def observe (gs : GroupState State) : Observed :=
  { members := everyone.filter (GroupView.isMember · (view gs))
    admins := everyone.filter (GroupView.hasAdmin · (view gs))
    present := everyone.filter (GroupView.isAdmin · (view gs))
    accounts := everyone.map (bal gs.appFold.conti)
    fund := comuneBal gs.appFold
    boxes := everyone.map (bal gs.appFold.casse)
    collections := gs.appFold.collections }

def seen (gs : World) : Option Observed := gs.map observe

def openQuestions (gs : World) : Option (List (String × List Key)) :=
  gs.map fun gs => gs.appFold.votes.openQuestions.map fun e => (e.1, e.2.assents)

def decisions (gs : World) :
    Option (List (String × Vote.Verdict × Vote.ClosureCause)) :=
  gs.map fun gs =>
    gs.appFold.votes.closed.map fun r => (r.questionId, r.verdict, r.cause)

/-- No member's account is negative. -/
def noMemberNegative (gs : World) : Bool :=
  (gs.map fun gs => (view gs).members.all fun key =>
    decide (0 ≤ bal gs.appFold.conti key)) == some true

/-! ## The groups the scenarios start from -/

/-- alice and bob are admins, carol is a member. -/
def twoAdmins : World :=
  runAll (vote (run founded alice (.add bob)) alice (.grant bob) [alice])
    [(bob, .add carol)]

/-- alice, bob and carol are admins, dora is a member. -/
def threeAdmins : World :=
  run (vote twoAdmins alice (.grant carol) [bob]) alice (.add dora)

/-- alice is the sole admin, carol a member. -/
def oneAdmin : World := run founded alice (.add carol)

#guard seen founded == some ⟨["alice"], ["alice"], ["alice"],
  [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩
#guard seen twoAdmins == some ⟨["alice", "bob", "carol"], ["alice", "bob"],
  ["alice", "bob"], [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩
#guard seen threeAdmins == some ⟨["alice", "bob", "carol", "dora"],
  ["alice", "bob", "carol"], ["alice", "bob", "carol"],
  [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩

/-! ## A removal is a vote, and the balance moves to the fund -/

/-- carol holds 10 of credit. -/
def carolCredit : World := run twoAdmins alice (app (.deposit "carol" 10))

-- One admin of two proposing it changes nothing: the other one has to approve.
#guard seen (run carolCredit alice (.propose (.remove carol))) == seen carolCredit
#guard seen (vote carolCredit alice (.remove carol) [bob]) ==
  some ⟨["alice", "bob"], ["alice", "bob"], ["alice", "bob"],
    [0, 0, 0, 0], 10, [10, 0, 0, 0], []⟩

/-! ## Every happening reaches the money, then the event is judged

dora holds 10. bob goes silent; alice proposes to remove dora and carol, one of
the two admins still present, approves: the removal waits. The next action comes
after the wait. -/

def removalWaiting : World :=
  let gs := run threeAdmins alice (app (.deposit "dora" 10))
  -- alice and carol keep signing, bob does not
  let gs := at' (at' gs 600 alice .present) 600 carol .present
  let gs := at' (at' gs 1100 alice .present) 1100 carol .present
  vote gs alice (.remove dora) [carol]

#guard seen removalWaiting == some ⟨["alice", "bob", "carol", "dora"],
  ["alice", "bob", "carol"], ["alice", "carol"],
  [0, 0, 0, 10], 0, [10, 0, 0, 0], []⟩

-- After the wait, the removal takes effect before the event is judged: a
-- deposit to dora meets a group dora has left, and is not recorded.
#guard (at' removalWaiting 1300 alice (app (.deposit "dora" 5))).isNone
-- Cash of somebody who stays, recorded by the same admin at the same time, is
-- recorded, after dora's account went to the fund.
#guard seen (at' removalWaiting 1300 alice (app (.deposit "carol" 5))) ==
  some ⟨["alice", "bob", "carol"], ["alice", "bob", "carol"], ["alice", "carol"],
    [0, 0, 5, 0], 10, [15, 0, 0, 0], []⟩

/-! ## Who gives to the common fund, and out of what

A member gives out of their own account, no admin having a part in it, and no
more than it holds. An admin gives as every member does. -/

/-- carol, who is no admin, has 5 on their account; alice has the cash. -/
def carolHasFive : World := run twoAdmins alice (app (.deposit "carol" 5))

#guard seen (run carolHasFive carol (app (.donate 3))) ==
  some ⟨["alice", "bob", "carol"], ["alice", "bob"], ["alice", "bob"],
    [0, 0, 2, 0], 3, [5, 0, 0, 0], []⟩
#guard (run carolHasFive carol (app (.donate 6))).isNone
#guard (run carolHasFive alice (app (.donate 1))).isNone

/-! ## A silent admin does not act, and keeps what they hold -/

/-- bob took 5 into their cash box and then went silent. -/
def bobSilent : World :=
  at' (run twoAdmins bob (app (.deposit "carol" 5))) 2000 alice .present

#guard seen bobSilent == some ⟨["alice", "bob", "carol"], ["alice", "bob"],
  ["alice"], [0, 0, 5, 0], 0, [0, 5, 0, 0], []⟩
-- Cash is collected from a silent admin.
#guard seen (run bobSilent alice (app (.transferCassa "bob" 5))) ==
  some ⟨["alice", "bob", "carol"], ["alice", "bob"], ["alice"],
    [0, 0, 5, 0], 0, [5, 0, 0, 0], []⟩
-- Cash is not collected from a member who is no admin.
#guard refused bobSilent alice (app (.transferCassa "carol" 5))

/-! ## Silence judges the open questions at once -/

/-- Three admins, one assent of alice: one short of two. -/
def oneAssent : World :=
  runAll threeAdmins
    [(alice, app (.openQuestion "q" .collective)),
     (alice, app (.cast "q" .assent))]

#guard openQuestions oneAssent == some [("q", ["alice"])]
-- bob and carol go silent: alice alone is the franchise, and the question
-- closes although nobody voted.
#guard decisions (at' oneAssent 2000 alice .present) ==
  some [("q", .positive, .tally)]

/-! ## A ballot that stopped counting does not come back with a lost role

Four admins: two assents are needed. bob assents, goes silent, loses the role
while silent and is made admin again. -/

def fourAdmins : World :=
  vote threeAdmins alice (.grant dora) [bob, carol]

def bobAssented : World :=
  runAll fourAdmins
    [(alice, app (.openQuestion "q" .collective)),
     (bob, app (.cast "q" .assent))]

/-- Everyone but bob keeps signing past the silence period. -/
def bobGone : World :=
  let gs := at' (at' (at' bobAssented 600 alice .present) 600 carol .present)
    600 dora .present
  at' (at' (at' gs 1100 alice .present) 1100 carol .present) 1100 dora .present

#guard openQuestions bobGone == some [("q", ["bob"])]
-- bob back: the assent counts again.
#guard openQuestions (run bobGone bob .present) == some [("q", ["bob"])]
-- bob revoked while silent: the assent is gone, and stays gone once bob is an
-- admin again.
#guard openQuestions (vote bobGone alice (.revoke bob) [carol, dora]) ==
  some [("q", [])]
#guard openQuestions
  (vote (vote bobGone alice (.revoke bob) [carol, dora]) alice (.grant bob)
    [carol, dora]) == some [("q", [])]
-- bob removed while silent: the assent goes too, and stays gone once bob is
-- added and made admin again.
#guard openQuestions (vote bobGone alice (.remove bob) [carol, dora]) ==
  some [("q", [])]
#guard openQuestions
  (vote (run (vote bobGone alice (.remove bob) [carol, dora]) alice (.add bob))
    alice (.grant bob) [carol, dora]) == some [("q", [])]

/-! ## With nobody present, no question is decided -/

/-- A question nobody has answered. -/
def noAnswer : World :=
  run threeAdmins alice (app (.openQuestion "q" .collective))

-- Every admin goes silent and a member signs: nobody is present to decide, and
-- a count of zero passes nothing.
#guard decisions (at' noAnswer 5000 dora .present) == some []
#guard openQuestions (at' noAnswer 5000 dora .present) == some [("q", [])]

/-! ## The threshold is the group's own, and changing it judges again -/

/-- Questions need every present admin. -/
def unanimity : World :=
  let gs := foundedWith ⟨1000, 100, .atLeast 1 1, 1⟩
  runAll (vote (run gs alice (.add bob)) alice (.grant bob) [alice])
    [(alice, app (.openQuestion "q" .collective)),
     (alice, app (.cast "q" .assent))]

#guard openQuestions unanimity == some [("q", ["alice"])]
-- A change to the members judges it under the group's own threshold.
#guard openQuestions (run unanimity alice (.add dora)) == some [("q", ["alice"])]
#guard decisions (vote unanimity alice (.configure config) [bob]) ==
  some [("q", .positive, .tally)]

/-! ## An event the money rules refuse is not recorded -/

#guard refused oneAdmin alice (app (.withdraw "carol" 1))
-- Data no event was written as is not recorded either.
#guard refused oneAdmin alice (.app 1)
#guard !refused oneAdmin alice (app (.deposit "carol" 1))

/-! ## Amounts are not negative, and money is asked of the admins together -/

-- alice may withdraw from carol; a negative amount is refused.
#guard !refused (run oneAdmin alice (app (.deposit "carol" 5))) alice
  (app (.withdraw "carol" 1))
#guard refused (run oneAdmin alice (app (.deposit "carol" 5))) alice
  (app (.withdraw "carol" (-1)))
#guard refused oneAdmin alice (app (.deposit "carol" (-1)))
-- An amount of zero moves nothing and is not recorded.
#guard refused oneAdmin alice (app (.deposit "carol" 0))
#guard refused (run oneAdmin alice (app (.deposit "carol" 5))) alice
  (app (.withdraw "carol" 0))
-- A question bound to money cannot be addressed to one person.
#guard refused twoAdmins alice
  (app (.openBound "share" (.permission "alice") (.backdonation 1)))
#guard !refused twoAdmins alice
  (app (.openBound "share" .collective (.backdonation 1)))

/-! ## Losing the admin status winds the admin up -/

/-- bob holds 5 in the cash box and has an open collection. -/
def bobBusy : World :=
  runAll twoAdmins
    [(bob, app (.deposit "carol" 5)), (bob, app (.openPurchase 1))]

#guard seen (vote bobBusy alice (.revoke bob) [bob]) ==
  some ⟨["alice", "bob", "carol"], ["alice"], ["alice"],
    [0, 0, 5, 0], -5, [0, 0, 0, 0], []⟩

/-! ## A negative common fund holds nobody -/

/-- alice takes 30 from bob and 10 from carol into the cash box and then loses
admin: the fund pays for that box and is at −40. -/
def fundNegative : World :=
  vote (runAll twoAdmins
    [(alice, app (.deposit "bob" 30)), (alice, app (.deposit "carol" 10))])
    bob (.revoke alice) [alice]

#guard seen fundNegative == some ⟨["alice", "bob", "carol"], ["bob"], ["bob"],
  [0, 30, 10, 0], -40, [0, 0, 0, 0], []⟩
#guard seen (run fundNegative carol .leave) == some
  ⟨["alice", "bob"], ["bob"], ["bob"], [0, 30, 0, 0], -30, [0, 0, 0, 0], []⟩
#guard noMemberNegative (run fundNegative carol .leave)

/-! ## What kelgroups still refuses -/

#guard refused oneAdmin alice .leave
#guard refused oneAdmin carol (.add dora)
#guard refused oneAdmin alice (.add stranger)
#guard refused twoAdmins carol (.propose (.remove bob))
#guard !refused founded alice .leave

/-! ## Why the naming hypothesis is there

`ComuneNotAnIdentity` is a premise of the theorems about accounts. Name one
identity with the fund's key and a member ends with a negative account, by
production steps. -/

def namesWithFund : Ident → Key
  | 3 => comuneId
  | x => names x

/-- alice takes 10 from bob and then loses admin, under that naming. -/
def fundNamedMember : World :=
  let step (gs : World) (signer : Ident) (payload : Payload) : World :=
    (stepAs namesWithFund gs (act signer payload (now gs + 1))).map Prod.fst
  let newest (gs : World) : Sovereign.Payload :=
    .approve ((gs.bind fun gs =>
      (groupOf (integrationOf namesWithFund) gs.chain).proposals.getLast?.map
        (·.id)).getD 0)
  let gs := (stepAs namesWithFund empty (genesis alice config)).map Prod.fst
  let gs := step (step gs alice (.add bob)) alice (.propose (.grant bob))
  let gs := step (step gs alice (newest gs)) bob (.add carol)
  let gs := step (step gs alice (app (.deposit "bob" 10))) bob
    (.propose (.revoke alice))
  step gs alice (newest gs)

#guard (fundNamedMember.map fun gs =>
  GroupView.isMember comuneId (groupView (integrationOf namesWithFund) gs)
    && decide (bal gs.appFold.conti comuneId < 0)) == some true

end Reactivegas.ContractTests
