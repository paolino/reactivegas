import Reactivegas.Types

/-!
# Application events as log data

A member's log carries application data as one natural number; kelgroups does
not read it. This module is how Reactivegas writes its events into that number
and reads them back. A number no event was written as may read as some event or
as none: the rules that judge the signer do not depend on it.

The number belongs to the model. It exists so that the reading in the production
step is total and its round trip proved. It is not a wire format: it binds
neither the coordinator nor a client.

An event is a list of natural-number fields. The list is packed in base three,
lowest digit first: the binary digits of a field, then a `2`.
-/

namespace Reactivegas

open KelGroups.Vote (Ballot QuestionKind)

/-! ## Packing a list of fields -/

/-- One field in front of the packed `rest`: its binary digits, lowest first,
then the terminator `2`. `fuel` only has to be at least the field. -/
def packField : Nat → Nat → Nat → Nat
  | 0, _, rest => rest * 3 + 2
  | fuel + 1, field, rest =>
      if field = 0 then rest * 3 + 2
      else packField fuel (field / 2) rest * 3 + field % 2

def packFields : List Nat → Nat
  | [] => 0
  | field :: fields => packField field field (packFields fields)

/-- Read the fields back; `weight` and `field` hold the field being read. -/
def unpackFields : Nat → Nat → Nat → Nat → List Nat
  | 0, _, _, _ => []
  | fuel + 1, code, weight, field =>
      if code = 0 then []
      else if code % 3 = 2 then field :: unpackFields fuel (code / 3) 1 0
      else unpackFields fuel (code / 3) (weight * 2) (field + weight * (code % 3))

theorem unpackFields_fuel (fuel code weight field : Nat) (h : code ≤ fuel) :
    unpackFields fuel code weight field = unpackFields code code weight field := by
  induction code using Nat.strongRecOn generalizing fuel weight field with
  | ind code ih =>
    cases code with
    | zero =>
      cases fuel with
      | zero => rfl
      | succ fuel => simp [unpackFields]
    | succ code =>
      cases fuel with
      | zero => omega
      | succ fuel =>
        have hlt : (code + 1) / 3 < code + 1 := by omega
        have hfuel : (code + 1) / 3 ≤ fuel := by omega
        have hcode : (code + 1) / 3 ≤ code := by omega
        simp only [unpackFields]
        split
        · rfl
        · split
          · rw [ih _ hlt fuel 1 0 hfuel, ih _ hlt code 1 0 hcode]
          · rw [ih _ hlt fuel _ _ hfuel, ih _ hlt code _ _ hcode]

theorem lt_packField (fuel field rest : Nat) : rest < packField fuel field rest := by
  induction fuel generalizing field with
  | zero => simp only [packField]; omega
  | succ fuel ih =>
    simp only [packField]
    split
    · omega
    · have := ih (field / 2)
      omega

theorem unpackFields_packField (fuel field rest weight acc : Nat) (h : field ≤ fuel) :
    unpackFields (packField fuel field rest) (packField fuel field rest) weight acc
      = (acc + weight * field) :: unpackFields rest rest 1 0 := by
  have step : ∀ code weight acc : Nat, code ≠ 0 →
      unpackFields code code weight acc =
        if code % 3 = 2 then acc :: unpackFields (code / 3) (code / 3) 1 0
        else unpackFields (code / 3) (code / 3) (weight * 2) (acc + weight * (code % 3)) := by
    intro code weight acc hne
    cases code with
    | zero => exact absurd rfl hne
    | succ code =>
      have hfuel : (code + 1) / 3 ≤ code := by omega
      simp only [unpackFields, Nat.succ_ne_zero, if_false]
      rw [unpackFields_fuel code _ 1 0 hfuel, unpackFields_fuel code _ _ _ hfuel]
  have terminator : ∀ weight acc : Nat,
      unpackFields (rest * 3 + 2) (rest * 3 + 2) weight acc
        = acc :: unpackFields rest rest 1 0 := by
    intro weight acc
    have hmod : (rest * 3 + 2) % 3 = 2 := by omega
    have hdiv : (rest * 3 + 2) / 3 = rest := by omega
    rw [step _ _ _ (by omega), if_pos hmod, hdiv]
  induction fuel generalizing field weight acc with
  | zero =>
    have hzero : field = 0 := by omega
    subst hzero
    simp only [packField, Nat.mul_zero, Nat.add_zero]
    exact terminator weight acc
  | succ fuel ih =>
    simp only [packField]
    split
    · next hzero =>
      subst hzero
      simp only [Nat.mul_zero, Nat.add_zero]
      exact terminator weight acc
    · next hne =>
      have hhalf : field / 2 ≤ fuel := by omega
      have hpos := lt_packField fuel (field / 2) rest
      generalize hx : packField fuel (field / 2) rest = x at hpos ⊢
      have hmod : (x * 3 + field % 2) % 3 = field % 2 := by omega
      have hdiv : (x * 3 + field % 2) / 3 = x := by omega
      have hnot : field % 2 ≠ 2 := by omega
      rw [step _ _ _ (by omega), hmod, hdiv, if_neg hnot, ← hx,
        ih (field / 2) (weight * 2) _ hhalf]
      have hsum : weight * (field % 2) + weight * 2 * (field / 2) = weight * field := by
        rw [Nat.mul_assoc, ← Nat.mul_add, Nat.mod_add_div]
      rw [Nat.add_assoc, hsum]

theorem unpackFields_packFields (fields : List Nat) :
    unpackFields (packFields fields) (packFields fields) 1 0 = fields := by
  induction fields with
  | nil => rfl
  | cons field fields ih =>
    simp only [packFields]
    rw [unpackFields_packField field field _ 1 0 (Nat.le_refl _), ih]
    simp

/-! ## The fields of an event -/

def textFields (s : String) : List Nat := s.data.length :: s.data.map Char.toNat

def intFields (i : Int) : List Nat := [if i < 0 then 1 else 0, i.natAbs]

def kindFields : QuestionKind → List Nat
  | .collective => [0]
  | .permission designee => 1 :: textFields designee

def ballotFields : Ballot → List Nat
  | .assent => [0]
  | .dissent => [1]

def rowFields (rows : List (KelGroups.Key × Nat)) : List Nat :=
  rows.flatMap fun x => textFields x.1 ++ [x.2]

def targetFields : EconomicTarget → List Nat
  | .permission c => [0, c]
  | .backdonation w => 1 :: intFields w
  | .sharing s => 2 :: s.round :: s.fund :: s.left :: s.spent.length :: rowFields s.spent

def eventFields : AppEvent → List Nat
  | .openPurchase c => [0, c]
  | .grantPermission c => [1, c]
  | .denyPermission c => [2, c]
  | .deposit user v => 3 :: (textFields user ++ intFields v)
  | .withdraw user v => 4 :: (textFields user ++ intFields v)
  | .transferCassa from_ v => 5 :: (textFields from_ ++ intFields v)
  | .donate v => 6 :: intFields v
  | .backdonate w => 7 :: intFields w
  | .pledge user c v => 8 :: (textFields user ++ c :: intFields v)
  | .acceptPledge user c => 9 :: (textFields user ++ [c])
  | .refusePledge user c => 10 :: (textFields user ++ [c])
  | .correctPledge user c v => 11 :: (textFields user ++ c :: intFields v)
  | .closePurchase c => [12, c]
  | .failPurchase c => [13, c]
  | .openQuestion q kind => 14 :: (textFields q ++ kindFields kind)
  | .cast q ballot => 15 :: (textFields q ++ ballotFields ballot)
  | .renounce q => 16 :: textFields q
  | .openBound q kind target =>
      17 :: (textFields q ++ (kindFields kind ++ targetFields target))

/-! ## Reading fields -/

/-- Read one value and give back the fields that follow it. -/
abbrev Reader (α : Type) := List Nat → Option (α × List Nat)

def readNat : Reader Nat
  | n :: rest => some (n, rest)
  | [] => none

def readText : Reader String
  | n :: rest =>
      if n ≤ rest.length then
        some (((rest.take n).map Char.ofNat).asString, rest.drop n)
      else none
  | [] => none

def readInt : Reader Int
  | sign :: n :: rest => some (if sign = 1 then -(n : Int) else (n : Int), rest)
  | _ => none

def readKind : Reader QuestionKind
  | 0 :: rest => some (.collective, rest)
  | 1 :: rest => (readText rest).map fun (d, rest) => (.permission d, rest)
  | _ => none

def readBallot : Reader Ballot
  | 0 :: rest => some (.assent, rest)
  | 1 :: rest => some (.dissent, rest)
  | _ => none

def readRows : Nat → Reader (List (KelGroups.Key × Nat))
  | 0, rest => some ([], rest)
  | n + 1, rest => do
      let (key, rest) ← readText rest
      let (v, rest) ← readNat rest
      let (rows, rest) ← readRows n rest
      pure ((key, v) :: rows, rest)

def readTarget : Reader EconomicTarget
  | 0 :: c :: rest => some (.permission c, rest)
  | 1 :: rest => (readInt rest).map fun (w, rest) => (.backdonation w, rest)
  | 2 :: round :: fund :: left :: n :: rest =>
      (readRows n rest).map fun (spent, rest) => (.sharing ⟨round, fund, spent, left⟩, rest)
  | _ => none

def readEvent : Reader AppEvent
  | 0 :: c :: rest => some (.openPurchase c, rest)
  | 1 :: c :: rest => some (.grantPermission c, rest)
  | 2 :: c :: rest => some (.denyPermission c, rest)
  | 3 :: rest => do
      let (user, rest) ← readText rest
      let (v, rest) ← readInt rest
      pure (.deposit user v, rest)
  | 4 :: rest => do
      let (user, rest) ← readText rest
      let (v, rest) ← readInt rest
      pure (.withdraw user v, rest)
  | 5 :: rest => do
      let (from_, rest) ← readText rest
      let (v, rest) ← readInt rest
      pure (.transferCassa from_ v, rest)
  | 6 :: rest => (readInt rest).map fun (v, rest) => (.donate v, rest)
  | 7 :: rest => (readInt rest).map fun (w, rest) => (.backdonate w, rest)
  | 8 :: rest => do
      let (user, rest) ← readText rest
      let (c, rest) ← readNat rest
      let (v, rest) ← readInt rest
      pure (.pledge user c v, rest)
  | 9 :: rest => do
      let (user, rest) ← readText rest
      let (c, rest) ← readNat rest
      pure (.acceptPledge user c, rest)
  | 10 :: rest => do
      let (user, rest) ← readText rest
      let (c, rest) ← readNat rest
      pure (.refusePledge user c, rest)
  | 11 :: rest => do
      let (user, rest) ← readText rest
      let (c, rest) ← readNat rest
      let (v, rest) ← readInt rest
      pure (.correctPledge user c v, rest)
  | 12 :: c :: rest => some (.closePurchase c, rest)
  | 13 :: c :: rest => some (.failPurchase c, rest)
  | 14 :: rest => do
      let (q, rest) ← readText rest
      let (kind, rest) ← readKind rest
      pure (.openQuestion q kind, rest)
  | 15 :: rest => do
      let (q, rest) ← readText rest
      let (ballot, rest) ← readBallot rest
      pure (.cast q ballot, rest)
  | 16 :: rest => (readText rest).map fun (q, rest) => (.renounce q, rest)
  | 17 :: rest => do
      let (q, rest) ← readText rest
      let (kind, rest) ← readKind rest
      let (target, rest) ← readTarget rest
      pure (.openBound q kind target, rest)
  | _ => none

/-- The log data of an event. -/
def encodeEvent (event : AppEvent) : Nat := packFields (eventFields event)

/-- The event a log's data spells, or none. -/
def decodeEvent (data : Nat) : Option AppEvent :=
  match readEvent (unpackFields data data 1 0) with
  | some (event, []) => some event
  | _ => none

/-! ## Every event written is read back -/

theorem readText_textFields (s : String) (rest : List Nat) :
    readText (textFields s ++ rest) = some (s, rest) := by
  have hchars : (s.data.map Char.toNat).map Char.ofNat = s.data := by
    simp [List.map_map, Function.comp_def, Char.ofNat_toNat]
  have hlen : (s.data.map Char.toNat).length = s.data.length := List.length_map ..
  simp only [textFields, List.cons_append, readText]
  rw [if_pos (by simp [List.length_append]), ← hlen, List.take_left, List.drop_left,
    hchars, String.asString_data]

theorem readInt_intFields (i : Int) (rest : List Nat) :
    readInt (intFields i ++ rest) = some (i, rest) := by
  simp only [intFields, List.cons_append, List.nil_append, readInt]
  by_cases h : i < 0
  · have : -(i.natAbs : Int) = i := by omega
    simp [h, this]
  · have : (i.natAbs : Int) = i := by omega
    simp [h, this]

theorem readKind_kindFields (kind : QuestionKind) (rest : List Nat) :
    readKind (kindFields kind ++ rest) = some (kind, rest) := by
  cases kind <;> simp [kindFields, readKind, readText_textFields]

theorem readBallot_ballotFields (ballot : Ballot) (rest : List Nat) :
    readBallot (ballotFields ballot ++ rest) = some (ballot, rest) := by
  cases ballot <;> rfl

theorem readRows_rowFields (rows : List (KelGroups.Key × Nat)) (rest : List Nat) :
    readRows rows.length (rowFields rows ++ rest) = some (rows, rest) := by
  induction rows with
  | nil => rfl
  | cons x t ih =>
    simp only [rowFields, List.flatMap_cons, List.append_assoc, List.length_cons] at ih ⊢
    simp [readRows, readText_textFields, readNat, ih]

theorem readTarget_targetFields (target : EconomicTarget) (rest : List Nat) :
    readTarget (targetFields target ++ rest) = some (target, rest) := by
  cases target <;> simp [targetFields, readTarget, readInt_intFields, readRows_rowFields]

theorem readEvent_eventFields (event : AppEvent) :
    readEvent (eventFields event) = some (event, []) := by
  have text := readText_textFields
  have textEnd : ∀ s, readText (textFields s) = some (s, []) := fun s => by
    simpa using text s []
  have int := readInt_intFields
  have intEnd : ∀ i, readInt (intFields i) = some (i, []) := fun i => by
    simpa using int i []
  have kindEnd : ∀ k, readKind (kindFields k) = some (k, []) := fun k => by
    simpa using readKind_kindFields k []
  have ballotEnd : ∀ b, readBallot (ballotFields b) = some (b, []) := fun b => by
    simpa using readBallot_ballotFields b []
  have targetEnd : ∀ t, readTarget (targetFields t) = some (t, []) := fun t => by
    simpa using readTarget_targetFields t []
  cases event <;>
    simp [eventFields, readEvent, readNat, text, textEnd, intEnd,
      readKind_kindFields, kindEnd, ballotEnd, targetEnd]

theorem decodeEvent_encodeEvent (event : AppEvent) :
    decodeEvent (encodeEvent event) = some event := by
  simp [decodeEvent, encodeEvent, unpackFields_packFields, readEvent_eventFields]

end Reactivegas
