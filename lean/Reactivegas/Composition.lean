import Reactivegas.Types
import GroupContract.Vote.Fold

/-!
# Per-producer composition (issue #54, Slice 2 — NOTE-031 option D)

Classifies each of the fourteen surviving `Reactivegas.Event` constructors
by the producer that actually decides it:

* `direct` — the economic machine alone (eleven events);
* `appDecided` — the required vote machine closes a question and the
  recorded verdict carries it (three events); evidence is bound to a
  production `KelGroups.Vote.ClosureRecord`.

No economic event is decided by a membership change: membership belongs to
kelgroups, and its consequences are not economic events.

Status (R-35): enforced: PROVED-IN-MODEL. Everything here is a statement
about the Lean model, not about the running Haskell machine; the later
port must repeat the routing decision at the Haskell boundary, and
nothing in this repository consumes `route` at runtime today.
-/

namespace Reactivegas.Composition

/-! ## Route classification (R-31, R-32) -/

/-- Closed classification of the event producers. -/
inductive Route where
  | direct
  | appDecided
deriving DecidableEq, Repr

/-- Total wildcard-free classifier over the fourteen surviving economic event
constructors. Exact inventory: 11 `direct`, 3 `appDecided`.
An added constructor fails to compile here. -/
def route : Event → Route
  | .openPurchase _ _ => .direct
  | .grantPermission _ _ => .appDecided
  | .denyPermission _ _ => .appDecided
  | .deposit _ _ _ => .direct
  | .withdraw _ _ _ => .direct
  | .transferCassa _ _ _ => .direct
  | .donate _ _ => .direct
  | .backdonate _ _ => .appDecided
  | .pledge _ _ _ _ => .direct
  | .acceptPledge _ _ _ => .direct
  | .refusePledge _ _ _ => .direct
  | .correctPledge _ _ _ _ => .direct
  | .closePurchase _ _ => .direct
  | .failPurchase _ _ => .direct

/-- Independently total wildcard-free classifier: true exactly for the three
surviving app-decided events. `donate` is not vote-derived;
`backdonate` is, so the accepted #48 addition cannot be omitted. -/
def voteDerived : Event → Bool
  | .openPurchase _ _ => false
  | .grantPermission _ _ => true
  | .denyPermission _ _ => true
  | .deposit _ _ _ => false
  | .withdraw _ _ _ => false
  | .transferCassa _ _ _ => false
  | .donate _ _ => false
  | .backdonate _ _ => true
  | .pledge _ _ _ _ => false
  | .acceptPledge _ _ _ => false
  | .refusePledge _ _ _ => false
  | .correctPledge _ _ _ _ => false
  | .closePurchase _ _ => false
  | .failPurchase _ _ => false

/-- `voteDerived` is true exactly when the event is not `direct`. -/
theorem voteDerived_iff_not_direct (e : Event) :
    voteDerived e = true ↔ route e ≠ .direct := by
  cases e <;> simp [route, voteDerived]

/-! ## App-decided evidence (R-34) -/

/-- App-decided evidence: inspects a production closure record's verdict
over the closed three-way vocabulary. `open` derives no economic event
(the record is refused), so a recorded closure can carry an event only
from `positive` or `negative`. The faithful threshold theorem is not
used on this route. -/
def appVerdictAllows (record : KelGroups.Vote.ClosureRecord) : Bool :=
  match record.verdict with
  | .positive => true
  | .negative => true
  | .open => false

/-- The verdict elimination is exhaustive and honest: the evidence allows
an event exactly when the production record closed `positive` or
`negative`, never `open`. -/
theorem appDecided_verdict_exhaustive (e : Event)
    (record : KelGroups.Vote.ClosureRecord)
    (hroute : route e = .appDecided) :
    appVerdictAllows record = true ↔
      record.verdict = .positive ∨ record.verdict = .negative := by
  simp only [appVerdictAllows]
  cases record.verdict <;> simp

/-! ## Executed provenance witnesses (R-37) -/

/-- Reaches a real production closure: `foldVote` over admitted events
produces one closure record, the app evidence accepts it, and its
recorded verdict is `positive`. -/
def productionVerdictWitness : Bool :=
  let view : KelGroups.GroupView := { members := ["admin"], adminKeys := ["admin"], presentKeys := ["admin"] }
  let events : List (KelGroups.Key × KelGroups.Vote.VoteEvent) :=
    [("admin", .openQuestion "question" .collective)]
  match (KelGroups.Vote.foldVote KelGroups.Vote.zeroThreshold view events).closed with
  | [record] => appVerdictAllows record && record.verdict == .positive
  | _ => false

/-! ## Exact inventory point checks (R-31, R-32) -/

example : route (.openPurchase "1" 2) = .direct := by rfl
example : route (.grantPermission "1" 2) = .appDecided := by rfl
example : route (.denyPermission "1" 2) = .appDecided := by rfl
example : route (.deposit "1" "2" 3) = .direct := by rfl
example : route (.withdraw "1" "2" 3) = .direct := by rfl
example : route (.transferCassa "1" "2" 3) = .direct := by rfl
example : route (.donate "1" 2) = .direct := by rfl
example : route (.backdonate "1" 2) = .appDecided := by rfl
example : route (.pledge "1" "2" 3 4) = .direct := by rfl
example : route (.acceptPledge "1" "2" 3) = .direct := by rfl
example : route (.refusePledge "1" "2" 3) = .direct := by rfl
example : route (.correctPledge "1" "2" 3 4) = .direct := by rfl
example : route (.closePurchase "1" 2) = .direct := by rfl
example : route (.failPurchase "1" 2) = .direct := by rfl
example : voteDerived (.donate "1" 2) = false := by rfl
example : voteDerived (.backdonate "1" 2) = true := by rfl

#guard productionVerdictWitness

#print axioms voteDerived_iff_not_direct
#print axioms appDecided_verdict_exhaustive

end Reactivegas.Composition
