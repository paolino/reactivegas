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

/-! ## The groups the scenarios start from -/

/-- alice and bob are admins, carol is a member. -/
def twoAdmins : World :=
  runAll founded [(alice, .add bob), (alice, .grant bob), (bob, .add carol)]

/-- alice is the sole admin, carol a member. -/
def oneAdmin : World := runAll founded [(alice, .add carol)]

#guard member twoAdmins "carol" == some true
#guard admin twoAdmins "bob" == some true
#guard chainLength twoAdmins == some 4
#guard admin oneAdmin "alice" == some true && admin oneAdmin "carol" == some false

/-! ## One admin removes a member and the balance moves to the fund -/

/-- carol holds 10 of credit. -/
def carolCredit : World := runAll twoAdmins [(alice, app (.deposit "carol" 10))]

def carolRemoved : World := run carolCredit alice (.remove carol)

#guard account carolCredit "carol" == some 10 && fund carolCredit == some 0
#guard outcome carolCredit alice (.remove carol) == some (.changed (.memberRemoved "carol"))
#guard member carolRemoved "carol" == some false
#guard account carolRemoved "carol" == some 0
#guard fund carolRemoved == some 10

/-! ## One admin grants, one admin revokes, and the revoked admin is wound up -/

#guard outcome twoAdmins alice (.grant carol) == some (.changed (.adminGranted "carol"))
#guard admin (run twoAdmins alice (.grant carol)) "carol" == some true

/-- bob holds 5 in his cash box and has an open collection. -/
def bobBusy : World :=
  runAll twoAdmins [(bob, app (.deposit "carol" 5)), (bob, app (.openPurchase 1))]

def bobRevoked : World := run bobBusy alice (.revoke bob)

#guard cashBox bobBusy "bob" == some 5 && collectionIds bobBusy == some [1]
#guard outcome bobBusy alice (.revoke bob) == some (.changed (.adminRevoked "bob"))
#guard admin bobRevoked "bob" == some false && member bobRevoked "bob" == some true
#guard cashBox bobRevoked "bob" == some 0
#guard collectionIds bobRevoked == some []
#guard fund bobRevoked == some (-5)

/-! ## A member leaves on their own signature -/

#guard outcome carolCredit carol .leave == some (.changed (.memberRemoved "carol"))
#guard member (run carolCredit carol .leave) "carol" == some false
#guard fund (run carolCredit carol .leave) == some 10

/-! ## The last admin stays while there are other members -/

#guard (run oneAdmin alice .leave).isNone
#guard (run oneAdmin alice (.remove alice)).isNone
#guard (run oneAdmin alice (.revoke alice)).isNone
-- With nobody else left, leaving is admitted: the group is empty.
#guard member (run founded alice .leave) "alice" == some false

/-! ## Adding: one admin, a new identity whose log is hosted -/

#guard member (run oneAdmin alice (.add dora)) "dora" == some true
#guard (run oneAdmin carol (.add dora)).isNone
#guard (run oneAdmin alice (.add carol)).isNone
#guard (run oneAdmin alice (.add stranger)).isNone

/-! ## A refused application event stays in the log -/

def overdraw : Payload := app (.withdraw "carol" 1)

#guard outcome oneAdmin alice overdraw == some (.refused .rejected)
#guard chainLength (run oneAdmin alice overdraw) == (chainLength oneAdmin).map (· + 1)
#guard payloadOf (run oneAdmin alice overdraw) == payloadOf oneAdmin
-- Data no event was written as stays too.
#guard outcome oneAdmin alice (.app 1) == some .unreadable
#guard payloadOf (run oneAdmin alice (.app 1)) == payloadOf oneAdmin
-- What kelgroups refuses enters no log: a stranger's action is not admitted.
#guard (run oneAdmin dora overdraw).isNone

/-! ## A negative common fund holds nobody -/

/-- alice takes 30 from bob and 10 from carol into her box and then loses
admin: the fund pays for her box and is at −40. -/
def fundNegative : World :=
  runAll twoAdmins
    [(alice, app (.deposit "bob" 30)), (alice, app (.deposit "carol" 10)),
     (bob, .revoke alice)]

#guard fund fundNegative == some (-40)
#guard account fundNegative "carol" == some 10

-- Departure: the leaver is out and the fund absorbs the balance.
#guard outcome fundNegative carol .leave == some (.changed (.memberRemoved "carol"))
#guard member (run fundNegative carol .leave) "carol" == some false
#guard account (run fundNegative carol .leave) "carol" == some 0
#guard fund (run fundNegative carol .leave) == some (-30)

-- Removal: the same, signed by an admin.
#guard outcome fundNegative bob (.remove carol) == some (.changed (.memberRemoved "carol"))
#guard fund (run fundNegative bob (.remove carol)) == some (-30)

/-- carol becomes admin while the fund is negative, takes 5 into her box, opens
a collection and bob pledges 3 into it. -/
def carolBusy : World :=
  runAll fundNegative
    [(bob, .grant carol), (carol, app (.donate 5)), (carol, app (.openPurchase 2)),
     (carol, app (.openPurchase 3))]

-- Loss of admin: collections cancelled, box charged to the fund, fund lower.
#guard cashBox carolBusy "carol" == some 5 && fund carolBusy == some (-35)
#guard collectionIds carolBusy == some [3, 2]
#guard outcome carolBusy bob (.revoke carol) == some (.changed (.adminRevoked "carol"))
#guard cashBox (run carolBusy bob (.revoke carol)) "carol" == some 0
#guard collectionIds (run carolBusy bob (.revoke carol)) == some []
#guard fund (run carolBusy bob (.revoke carol)) == some (-40)
#guard account (run carolBusy bob (.revoke carol)) "carol" == some 10
#guard account (run carolBusy bob (.revoke carol)) "bob" == some 30

/-! ## Loss of admin refunds the pledges its collections held -/

/-- carol, an admin, holds cash and a collection bob pledged into, when the
fund is already negative. -/
def pledgedToCarol : World :=
  runAll twoAdmins
    [(bob, .grant carol), (alice, app (.deposit "bob" 30)),
     (carol, app (.openPurchase 2)), (carol, app (.donate 5)),
     (bob, app (.pledge "bob" 2 12)), (bob, .revoke alice)]

#guard fund pledgedToCarol == some (-25) && account pledgedToCarol "bob" == some 18
#guard cashBox pledgedToCarol "carol" == some 5
#guard outcome pledgedToCarol bob (.revoke carol) == some (.changed (.adminRevoked "carol"))
#guard account (run pledgedToCarol bob (.revoke carol)) "bob" == some 30
#guard collectionIds (run pledgedToCarol bob (.revoke carol)) == some []
#guard fund (run pledgedToCarol bob (.revoke carol)) == some (-30)

/-! ## The other refusals under a negative fund stay -/

/-- Before the fund turns negative: bob's collection 1 holds a pending pledge
of carol's, and collection 2 has its closure permission. alice then loses admin
with 200 in her box. -/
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
#guard outcome held bob withdrawal == some (.refused .rejected)
#guard outcome held bob pledging == some (.refused .rejected)
#guard outcome held bob acceptance == some (.refused .rejected)
#guard outcome held bob closure == some (.refused .rejected)
#guard payloadOf (run held bob closure) == payloadOf held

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

#guard (fundNamedMember.map fun gs =>
  GroupView.isMember comuneId
      (groupView (integration namesWithFund Vote.legacyThreshold probeAuth) gs)
    && decide (bal gs.appFold.conti comuneId < 0)) == some true

end Reactivegas.ContractTests
