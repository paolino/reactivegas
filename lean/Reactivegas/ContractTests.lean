import Reactivegas.Step

/-!
# The changed rules, asked of the single-group engine

Each changed rule of the membership contract, asked of the production step as
it stands before the contract changes. Every `#guard` below asserts that the
step does **not** have the behaviour yet, so the build records, as executed
facts, what is missing. The membership contract replaces this module with the
same scenarios through the new production step, each asserting the opposite.
-/

namespace Reactivegas.ContractTests

open KelGroups

def admin : List Role := [.adminRole .publicAdmin]

def member (key : Key) (roles : List Role) : Key × Member :=
  (key, { key, email := key ++ "@example", roles })

/-- The genesis: alice and bob are admins, carol is a member. -/
def twoAdmins : Option (GroupState State) :=
  boot [member "alice" admin, member "bob" admin, member "carol" []] State.empty

def oneAdmin : Option (GroupState State) :=
  boot [member "alice" admin, member "carol" []] State.empty

/-- One production step; `none` when it is refused. -/
def run (gs : Option (GroupState State)) (signer : Key)
    (event : IntegratedEvent _root_.Proposal AppEvent) : Option (GroupState State) :=
  gs.bind fun gs =>
    match apply Vote.legacyThreshold probeAuth gs signer event with
    | .ok result => some result.state
    | .error _ => none

def isMemberAfter (gs : Option (GroupState State)) (key : Key) : Option Bool :=
  gs.map fun gs => GroupView.isMember key (groupView gs)

def isAdminAfter (gs : Option (GroupState State)) (key : Key) : Option Bool :=
  gs.map fun gs => GroupView.isAdmin key (groupView gs)

/-- A proposal approved by each of the listed admins: the old engine's route to
every membership change. Above one admin the proposer may not approve. -/
def voted (gs : Option (GroupState State)) (proposer : Key) (proposal : _root_.Proposal)
    (id : String) (approvers : List Key) : Option (GroupState State) :=
  approvers.foldl (fun gs key => run gs key (.approve id))
    (run gs proposer (.propose proposal))

/-- The common fund driven negative: alice takes 10 from carol into her box and
is then voted out, so the fund pays for her box. -/
def stalledFund : Option (GroupState State) :=
  let held := run twoAdmins "alice" (.app (.deposit "carol" 10))
  voted held "bob" (.changeRoles "alice" []) "roles:alice" ["alice"]

/-- alice leaves the fund negative and bob stays the admin. -/
def stalledReached : Bool :=
  (stalledFund.map fun gs => decide (stalled gs.appFold)) == some true

-- The prerequisite of the negative-fund rows is reached by the old step.
#guard stalledReached

/-! ## One admin signs a membership change -/

def removeByOneAdmin : Bool :=
  isMemberAfter (run twoAdmins "alice" (.propose (.departure "carol"))) "carol" == some false

def grantByOneAdmin : Bool :=
  isAdminAfter (run twoAdmins "alice" (.propose (.changeRoles "carol" admin))) "carol"
    == some true

def revokeByOneAdmin : Bool :=
  isAdminAfter (run twoAdmins "alice" (.propose (.changeRoles "bob" []))) "bob" == some false

def leaveByOwnSignature : Bool :=
  isMemberAfter (run twoAdmins "carol" (.propose (.departure "carol"))) "carol" == some false

/-- The last admin, with another member present, cannot take themselves out. -/
def lastAdminStays : Bool :=
  oneAdmin.isSome && (voted oneAdmin "alice" (.departure "alice") "depart:alice" ["alice"]).isNone

/-- Nobody who is not a hosted identity can be added: there is no hosting. -/
def unhostedRefused : Bool :=
  (run oneAdmin "alice" (.direct (.admitMember "nobody" "nobody@example" []))).isNone

/-! ## The log keeps a refused application event -/

/-- A withdrawal the money rules refuse leaves a trace of having been signed.
The old aggregate has nowhere to put it: the step returns no successor. -/
def refusedEventKept : Bool :=
  (run oneAdmin "alice" (.app (.withdraw "carol" 1))).isSome

/-! ## A negative fund holds nobody -/

def departureWithNegativeFund : Bool :=
  isMemberAfter (voted stalledFund "bob" (.departure "carol") "depart:carol" ["bob"]) "carol"
    == some false

def lossOfAdminWithNegativeFund : Bool :=
  let granted := voted stalledFund "bob" (.changeRoles "carol" admin) "roles:carol" ["bob"]
  isAdminAfter (voted granted "bob" (.changeRoles "carol" []) "roles:carol" ["carol"]) "carol"
    == some false

#guard !removeByOneAdmin
#guard !grantByOneAdmin
#guard !revokeByOneAdmin
#guard !leaveByOwnSignature
#guard !lastAdminStays
#guard !unhostedRefused
#guard !refusedEventKept
#guard !departureWithNegativeFund
#guard !lossOfAdminWithNegativeFund

#eval IO.println s!"removeByOneAdmin={removeByOneAdmin} grantByOneAdmin={grantByOneAdmin} \
revokeByOneAdmin={revokeByOneAdmin} leaveByOwnSignature={leaveByOwnSignature} \
lastAdminStays={lastAdminStays} unhostedRefused={unhostedRefused} \
refusedEventKept={refusedEventKept} departureWithNegativeFund={departureWithNegativeFund} \
lossOfAdminWithNegativeFund={lossOfAdminWithNegativeFund}"

end Reactivegas.ContractTests
