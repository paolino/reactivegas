import GroupContract.NeverBack

/-!
# Who can sign, and who is ready for newer rules

A program signs in a group only what it can judge: it shows the state of the
history and has the version in force where it signs. One that has not the version
signs nothing (`without_the_rules_nothing_is_signed`), and what an older program
signs while it has the version counts alike for the newer ones
(`signed_by_the_older_counts_for_the_newer`).

Before the admins vote for newer rules they want to know whose program has them.
A member's program says it with an entry of its own, a word, that is no event of
any version: it moves no account in any program, older ones included
(`word_moves_nothing`). It is information. No rule reads it, and a wrong word is
wrong only about who wrote it (`word_is_about_its_writer`).
-/

namespace KelGroups

open KelGroups.Sovereign (Action Ident Payload)

variable {AppState AppEvent AppError : Type}

namespace Versions

variable {V W : Versions AppState AppEvent AppError}

/-! ## Signing -/

/-- What a member's program does before it signs: it shows the state of the
history, and tries the action by the rules in force where it goes. Only what
counts is signed. -/
def signs (V : Versions AppState AppEvent AppError)
    (r : RulesOfVersion AppState AppEvent AppError) (hosted : Ident → Bool) (now : Nat)
    (gs : GroupState AppState) (action : Action) : Bool :=
  (V.shows r gs.chain).isSome &&
    match V.admit hosted now gs action with
    | some (_, .applied) | some (_, .changed) => true
    | _ => false

/-- **Who has not the rules in force signs nothing**, whatever the action. -/
theorem without_the_rules_nothing_is_signed
    (r : RulesOfVersion AppState AppEvent AppError) (hosted : Ident → Bool) (now : Nat)
    (gs : GroupState AppState) (action : Action)
    (h : V.rules (V.at_ gs.chain action) = none) :
    V.signs r hosted now gs action = false := by
  simp [signs, admit, h]

/-- **What an older program signs counts alike for the newer ones.** -/
theorem signed_by_the_older_counts_for_the_newer (hW : W.Extends V)
    (r : RulesOfVersion AppState AppEvent AppError) (hosted : Ident → Bool) (now : Nat)
    (gs : GroupState AppState) (action : Action)
    (h : V.signs r hosted now gs action = true) :
    ∃ result, V.admit hosted now gs action = some result
      ∧ W.admit hosted now gs action = some result := by
  simp only [signs, Bool.and_eq_true] at h
  cases ha : V.admit hosted now gs action with
  | none => simp [ha] at h
  | some result => exact ⟨result, rfl, older_step_is_the_same hW ha⟩

/-! ## Who is ready -/

/-- A way to write a word: up to which version a program has the rules. No version
of the rules takes it for an event. -/
structure Words (V : Versions AppState AppEvent AppError) where
  read : Nat → Option Nat
  noEvent : ∀ v r, V.rules v = some r → ∀ data n, read data = some n → r.decode data = none

/-- What the last word of `who` says. -/
def upTo (words : V.Words) (who : Ident) (chain : List Action) : Option Nat :=
  chain.foldl (fun last action =>
    match action.payload with
    | .app data => if action.signer = who then (words.read data).or last else last
    | _ => last) none

/-- The members whose program, as far as they said, has not the version `v`. -/
def notReady (words : V.Words) (v : Nat) (gs : GroupState AppState) : List Ident :=
  (Sovereign.replay V.idOf V.skew gs.chain).members.filter fun who =>
    !(upTo words who gs.chain).any (v ≤ ·)

/-- Who said it has the version, in its last word, is not among those who are not
ready, and a member who never said anything is. -/
theorem not_ready_is_who_did_not_say (words : V.Words) (v : Nat) (gs : GroupState AppState)
    (who : Ident) :
    who ∈ notReady words v gs ↔
      who ∈ (Sovereign.replay V.idOf V.skew gs.chain).members
        ∧ ∀ n, upTo words who gs.chain = some n → n < v := by
  simp only [notReady, List.mem_filter, Bool.not_eq_true']
  refine and_congr_right fun _ => ?_
  cases upTo words who gs.chain <;> simp

/-- **A word moves nothing**: the state after it is the one after a mere sign of
presence at the same moment, by the rules of any version. -/
theorem word_moves_nothing (words : V.Words) {v : Nat}
    {r : RulesOfVersion AppState AppEvent AppError} (hr : V.rules v = some r)
    (gs : GroupState AppState) (action : Action) {data n : Nat}
    (hword : words.read data = some n) :
    (interpret (V.under r) gs { action with payload := .app data }).1.appFold
      = (interpret (V.under r) gs { action with payload := .present }).1.appFold := by
  have hnone : (V.under r).decode data = none := words.noEvent v r hr data n hword
  unfold interpret
  simp only [hnone]
  rfl

/-- **A word is about its writer alone.** -/
theorem word_is_about_its_writer (words : V.Words) (who : Ident) (chain : List Action)
    (action : Action) (h : action.signer ≠ who) :
    upTo words who (chain ++ [action]) = upTo words who chain := by
  simp only [upTo, List.foldl_append, List.foldl_cons, List.foldl_nil]
  split
  · simp [h]
  · rfl

/-- The last word stands until the next one of the same member. -/
theorem last_word_stands (words : V.Words) (who : Ident) (chain : List Action)
    (action : Action) {data n : Nat} (hsigner : action.signer = who)
    (hpayload : action.payload = .app data) (hword : words.read data = some n) :
    upTo words who (chain ++ [action]) = some n := by
  simp [upTo, List.foldl_append, hpayload, hsigner, hword]

end Versions

end KelGroups
