import Reactivegas.Step
import KelGroups.Sovereign.Example

/-!
# The membership contract, executed

One scenario per changed rule, through the production step `Reactivegas.apply`.
Every state is reached from the empty chain by production steps: a genesis, then
the actions kelgroups' rules admit. Nothing is written into a state by hand.

The cryptographic assumptions are kelgroups' own concrete witness; the
production step reads only the identifier of a genesis from them.
-/

namespace Reactivegas.ContractTests

open KelGroups
open KelGroups.Sovereign (Action Ident Payload concrete)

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

def act (signer : Ident) (payload : Payload) : Action :=
  { signer, gid := 0, p := 0, payload, prev := none, sig := signer }

/-- The genesis of the group: its identifier is that of the action itself. -/
def genesis (signer : Ident) : Action :=
  { act signer .genesis with gid := concrete.said (act signer .genesis) }

def app (event : AppEvent) : Payload := .app (encodeEvent event)

abbrev World := Option (GroupState State)

/-- One production step under a naming; `none` when kelgroups refuses it. -/
def stepAs (naming : Ident → Key) (gs : World) (action : Action) :
    Option (GroupState State × Outcome StepError) :=
  gs.bind fun gs =>
    Reactivegas.apply naming Vote.legacyThreshold probeAuth concrete hosted gs action

def run (gs : World) (signer : Ident) (payload : Payload) : World :=
  (stepAs names gs (act signer payload)).map Prod.fst

def outcome (gs : World) (signer : Ident) (payload : Payload) :
    Option (Outcome StepError) :=
  (stepAs names gs (act signer payload)).map Prod.snd

/-- The actions in order; the world is lost if one is refused, by kelgroups or
by the application. -/
def runAll (gs : World) : List (Ident × Payload) → World
  | [] => gs
  | (signer, payload) :: rest =>
      match outcome gs signer payload with
      | some (.changed _) | some .applied => runAll (run gs signer payload) rest
      | _ => none

def empty : World := some { chain := [], appFold := State.empty }

def founded : World := (stepAs names empty (genesis alice)).map Prod.fst

/-! ## What is read back -/

def view (gs : GroupState State) : GroupView :=
  groupView (integration names Vote.legacyThreshold probeAuth) gs

def member (gs : World) (key : Key) : Option Bool :=
  gs.map fun gs => GroupView.isMember key (view gs)

def admin (gs : World) (key : Key) : Option Bool :=
  gs.map fun gs => GroupView.isAdmin key (view gs)

def account (gs : World) (key : Key) : Option Int := gs.map fun gs => bal gs.appFold.conti key

def cashBox (gs : World) (key : Key) : Option Int := gs.map fun gs => bal gs.appFold.casse key

def fund (gs : World) : Option Int := gs.map fun gs => comuneBal gs.appFold

def collectionIds (gs : World) : Option (List CollId) :=
  gs.map fun gs => gs.appFold.collections.map Collection.id

def chainLength (gs : World) : Option Nat := gs.map fun gs => gs.chain.length

def payloadOf (gs : World) : Option State := gs.map GroupState.appFold

/-! ## The whole result of one step -/

/-- What a scenario observes: the roster, and every name's money whether or not
it is a member's. -/
structure Observed where
  members : List Key
  admins : List Key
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
  { members := (view gs).members
    admins := (view gs).adminKeys
    accounts := everyone.map (bal gs.appFold.conti)
    fund := comuneBal gs.appFold
    boxes := everyone.map (bal gs.appFold.casse)
    collections := gs.appFold.collections }

def seen (gs : World) : Option Observed := gs.map observe

/-- The outcome of one step and everything it left. -/
def result (gs : World) (signer : Ident) (payload : Payload) :
    Option (Outcome StepError × Observed) :=
  (stepAs names gs (act signer payload)).map fun (next, out) => (out, observe next)

/-- No member's account is negative. -/
def noMemberNegative (gs : World) : Option Bool :=
  gs.map fun gs => (view gs).members.all fun key => decide (0 ≤ bal gs.appFold.conti key)

/-! ## The groups the scenarios start from -/

/-- alice and bob are admins, carol is a member. -/
def twoAdmins : World :=
  runAll founded [(alice, .add bob), (alice, .grant bob), (bob, .add carol)]

/-- alice is the sole admin, carol a member. -/
def oneAdmin : World := runAll founded [(alice, .add carol)]

-- The creator is the first member and an admin.
#guard seen founded == some ⟨["alice"], ["alice"], [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩
#guard seen twoAdmins ==
  some ⟨["carol", "bob", "alice"], ["bob", "alice"], [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩
#guard chainLength twoAdmins == some 4
#guard seen oneAdmin ==
  some ⟨["carol", "alice"], ["alice"], [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩

/-! ## One admin removes a member and the balance moves to the fund -/

/-- carol holds 10 of credit. -/
def carolCredit : World := runAll twoAdmins [(alice, app (.deposit "carol" 10))]

#guard seen carolCredit ==
  some ⟨["carol", "bob", "alice"], ["bob", "alice"], [0, 0, 10, 0], 0, [10, 0, 0, 0], []⟩
#guard result carolCredit alice (.remove carol) ==
  some (.changed (.memberRemoved "carol"),
    ⟨["bob", "alice"], ["bob", "alice"], [0, 0, 0, 0], 10, [10, 0, 0, 0], []⟩)
#guard noMemberNegative (run carolCredit alice (.remove carol)) == some true

/-! ## One admin grants, one admin revokes, and the revoked admin is wound up -/

#guard result twoAdmins alice (.grant carol) ==
  some (.changed (.adminGranted "carol"),
    ⟨["carol", "bob", "alice"], ["carol", "bob", "alice"], [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩)

/-- bob holds 5 in the cash box and has an open collection. -/
def bobBusy : World :=
  runAll twoAdmins [(bob, app (.deposit "carol" 5)), (bob, app (.openPurchase 1))]

#guard seen bobBusy ==
  some ⟨["carol", "bob", "alice"], ["bob", "alice"], [0, 0, 5, 0], 0, [0, 5, 0, 0],
    [⟨1, "bob", false, [], []⟩]⟩
#guard result bobBusy alice (.revoke bob) ==
  some (.changed (.adminRevoked "bob"),
    ⟨["carol", "bob", "alice"], ["alice"], [0, 0, 5, 0], -5, [0, 0, 0, 0], []⟩)
#guard noMemberNegative (run bobBusy alice (.revoke bob)) == some true

/-! ## A member leaves on their own signature -/

#guard result carolCredit carol .leave ==
  some (.changed (.memberRemoved "carol"),
    ⟨["bob", "alice"], ["bob", "alice"], [0, 0, 0, 0], 10, [10, 0, 0, 0], []⟩)
#guard noMemberNegative (run carolCredit carol .leave) == some true

/-! ## The last admin stays while there are other members -/

#guard (run oneAdmin alice .leave).isNone
#guard (run oneAdmin alice (.remove alice)).isNone
#guard (run oneAdmin alice (.revoke alice)).isNone
-- With nobody else left, leaving is admitted: the group is empty.
#guard result founded alice .leave ==
  some (.changed (.memberRemoved "alice"), ⟨[], [], [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩)

/-! ## Adding: one admin, a new identity whose log is hosted -/

#guard result oneAdmin alice (.add dora) ==
  some (.changed (.memberAdded "dora"),
    ⟨["dora", "carol", "alice"], ["alice"], [0, 0, 0, 0], 0, [0, 0, 0, 0], []⟩)
#guard (run oneAdmin carol (.add dora)).isNone
#guard (run oneAdmin alice (.add carol)).isNone
#guard (run oneAdmin alice (.add stranger)).isNone

/-! ## What else kelgroups refuses -/

-- Only an admin removes, grants or revokes.
#guard (run twoAdmins carol (.remove bob)).isNone
#guard (run twoAdmins carol (.grant carol)).isNone
#guard (run twoAdmins carol (.revoke bob)).isNone
-- Only a member can be removed or granted; a grant and a revocation must change
-- something.
#guard (run twoAdmins alice (.remove dora)).isNone
#guard (run twoAdmins alice (.grant dora)).isNone
#guard (run twoAdmins alice (.grant bob)).isNone
#guard (run twoAdmins alice (.revoke carol)).isNone
-- A group is founded once.
#guard (stepAs names founded (genesis bob)).isNone

/-! ## A refused application event stays in the log -/

def overdraw : Payload := app (.withdraw "carol" 1)

/-- The step is taken with `out` and leaves everything observed as it was. -/
def leaves (gs : World) (signer : Ident) (payload : Payload) (out : Outcome StepError) :
    Bool :=
  result gs signer payload == (seen gs).map (out, ·)
    && payloadOf (run gs signer payload) == payloadOf gs
    && chainLength (run gs signer payload) == (chainLength gs).map (· + 1)

#guard leaves oneAdmin alice overdraw (.refused .rejected)
-- Data no event was written as stays too.
#guard leaves oneAdmin alice (.app 1) .unreadable
-- What kelgroups refuses enters no log: a stranger's action is not admitted.
#guard (run oneAdmin dora overdraw).isNone

/-! ## A backdonation pays every member one share -/

/-- The fund holds 30 and the admins have voted a share of 1. -/
def shareVoted : World :=
  runAll twoAdmins
    [(bob, app (.donate 30)),
     (bob, app (.openBound "share" .collective (.backdonation 1))),
     (alice, app (.cast "share" .assent))]

/-- The same step with the caller's backdonation veto lifted. -/
def resultAllowing (gs : World) (signer : Ident) (payload : Payload) :
    Option (Outcome StepError × Observed) :=
  (gs.bind fun gs =>
    Reactivegas.apply names Vote.legacyThreshold (fun _ _ => true) concrete hosted gs
      (act signer payload)).map fun (next, out) => (out, observe next)

#guard resultAllowing shareVoted alice (app (.backdonate 1)) ==
  some (.applied,
    ⟨["carol", "bob", "alice"], ["bob", "alice"], [1, 1, 1, 0], 27, [0, 30, 0, 0], []⟩)
-- The veto of the other scenarios refuses the same vote.
#guard leaves shareVoted alice (app (.backdonate 1)) (.refused .rejected)

/-! ## A negative common fund holds nobody -/

/-- alice takes 30 from bob and 10 from carol into the cash box and then loses
admin: the fund pays for that box and is at −40. -/
def fundNegative : World :=
  runAll twoAdmins
    [(alice, app (.deposit "bob" 30)), (alice, app (.deposit "carol" 10)),
     (bob, .revoke alice)]

#guard seen fundNegative ==
  some ⟨["carol", "bob", "alice"], ["bob"], [0, 30, 10, 0], -40, [0, 0, 0, 0], []⟩

-- Departure: the leaver is out and the fund absorbs the balance.
#guard result fundNegative carol .leave ==
  some (.changed (.memberRemoved "carol"),
    ⟨["bob", "alice"], ["bob"], [0, 30, 0, 0], -30, [0, 0, 0, 0], []⟩)
#guard noMemberNegative (run fundNegative carol .leave) == some true

-- Removal: the same, signed by an admin.
#guard result fundNegative bob (.remove carol) ==
  some (.changed (.memberRemoved "carol"),
    ⟨["bob", "alice"], ["bob"], [0, 30, 0, 0], -30, [0, 0, 0, 0], []⟩)
#guard noMemberNegative (run fundNegative bob (.remove carol)) == some true

/-- carol becomes admin while the fund is negative, takes a donation of 5 into the
cash box and opens two collections. -/
def carolBusy : World :=
  runAll fundNegative
    [(bob, .grant carol), (carol, app (.donate 5)), (carol, app (.openPurchase 2)),
     (carol, app (.openPurchase 3))]

-- Loss of admin: collections cancelled, box charged to the fund, fund lower.
#guard seen carolBusy ==
  some ⟨["carol", "bob", "alice"], ["carol", "bob"], [0, 30, 10, 0], -35, [0, 0, 5, 0],
    [⟨3, "carol", false, [], []⟩, ⟨2, "carol", false, [], []⟩]⟩
#guard result carolBusy bob (.revoke carol) ==
  some (.changed (.adminRevoked "carol"),
    ⟨["carol", "bob", "alice"], ["bob"], [0, 30, 10, 0], -40, [0, 0, 0, 0], []⟩)
#guard noMemberNegative (run carolBusy bob (.revoke carol)) == some true

/-! ## Loss of admin refunds the pledges its collections held -/

/-- carol, an admin, holds cash and a collection bob pledged into, when the
fund is already negative. -/
def pledgedToCarol : World :=
  runAll twoAdmins
    [(bob, .grant carol), (alice, app (.deposit "bob" 30)),
     (carol, app (.openPurchase 2)), (carol, app (.donate 5)),
     (bob, app (.pledge "bob" 2 12)), (bob, .revoke alice)]

#guard seen pledgedToCarol ==
  some ⟨["carol", "bob", "alice"], ["carol", "bob"], [0, 18, 0, 0], -25, [0, 0, 5, 0],
    [⟨2, "carol", false, [], [⟨"bob", 12⟩]⟩]⟩
#guard result pledgedToCarol bob (.revoke carol) ==
  some (.changed (.adminRevoked "carol"),
    ⟨["carol", "bob", "alice"], ["bob"], [0, 30, 0, 0], -30, [0, 0, 0, 0], []⟩)
#guard noMemberNegative (run pledgedToCarol bob (.revoke carol)) == some true

/-! ## The other refusals under a negative fund stay -/

/-- Before the fund turns negative: bob's collection 1 holds a pending pledge
of carol's, and collection 2 has its closure permission. alice then loses admin
with 200 in the cash box. -/
def held : World :=
  runAll twoAdmins
    [(alice, app (.deposit "bob" 100)), (alice, app (.deposit "carol" 100)),
     (bob, app (.openPurchase 1)), (carol, app (.pledge "carol" 1 10)),
     (bob, app (.openPurchase 2)),
     (bob, app (.openBound "permit-2" .collective (.permission 2))),
     (alice, app (.cast "permit-2" .assent)),
     (bob, app (.grantPermission 2)),
     (bob, .revoke alice)]

def withdrawal : Payload := app (.withdraw "carol" 1)
def pledging : Payload := app (.pledge "bob" 1 5)
def acceptance : Payload := app (.acceptPledge "carol" 1)
def closure : Payload := app (.closePurchase 2)

#guard fund held == some (-200)
#guard leaves held bob withdrawal (.refused .rejected)
#guard leaves held bob pledging (.refused .rejected)
#guard leaves held bob acceptance (.refused .rejected)
#guard leaves held bob closure (.refused .rejected)

/-- A donation cures the fund. -/
def cured : World := runAll held [(bob, app (.donate 500))]

#guard fund cured == some 300
#guard outcome cured bob withdrawal == some .applied
#guard outcome cured bob pledging == some .applied
#guard outcome cured bob acceptance == some .applied
#guard outcome cured bob closure == some .applied

/-! ## Why the naming hypothesis is there

`ComuneNotAnIdentity` is a premise of the theorems about accounts. Name one
identity with the fund's key and a member ends with a negative account, by
production steps. -/

def namesWithFund : Ident → Key
  | 3 => comuneId
  | x => names x

def fundNamedMember : World :=
  [(alice, Payload.add bob), (alice, .grant bob), (bob, .add carol),
    (alice, app (.deposit "bob" 10)), (bob, .revoke alice)].foldl
    (fun gs action => (stepAs namesWithFund gs (act action.1 action.2)).map Prod.fst)
    ((stepAs namesWithFund empty (genesis alice)).map Prod.fst)

-- No member of the group under that naming has a negative account: false. -/
def fundNamedMembersSolvent : Option Bool :=
  fundNamedMember.map fun gs =>
    (groupView (integration namesWithFund Vote.legacyThreshold probeAuth) gs).members.all
      fun key => decide (0 ≤ bal gs.appFold.conti key)

#guard fundNamedMembersSolvent == some false

#guard (fundNamedMember.map fun gs =>
  GroupView.isMember comuneId
      (groupView (integration namesWithFund Vote.legacyThreshold probeAuth) gs)
    && decide (bal gs.appFold.conti comuneId < 0)) == some true

end Reactivegas.ContractTests
