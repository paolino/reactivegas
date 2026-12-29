import GroupContract.Reading

/-!
# The rules of an application, by version

A group's settings hold the version of its application's rules, and its admins
change it by a vote like any other setting. An application is therefore not one
set of rules but one for each version. The names, the ids, the clock's tolerance,
the state and what it starts from are shared: a new version changes how the state
is read and moved, never what kind of thing it is.

Each action is met by the rules of the version in force when it is made: after
what the time that passed has brought, before what the action itself changes. An
action that brings newer rules is itself still met by the older ones.

A history in a version that a family has not is no history of that family: a
program with those rules alone stops there and shows nothing.

Every step of a history is a step of one version's rules (`step_is_of_one_version`),
so what each version keeps, a history keeps through any number of changes
(`kept_through_every_version`).
-/

namespace KelGroups

open KelGroups.Sovereign (Action Happening Ident replay)
open KelGroups.Sovereign.Reading (Agree Program next read)
open KERI.Crypto (Digest)

/-- One version of an application's rules. -/
structure RulesOfVersion (AppState AppEvent AppError : Type) where
  /-- Reading of an action's data: a version may know events the older has not. -/
  decode : Nat → Option AppEvent
  appFold : IntegratedAppFold AppState AppEvent AppError
  baseHook : BaseHook AppState

/-- An application: what every version shares, and the rules of each version. -/
structure Versions (AppState AppEvent AppError : Type) where
  name : Ident → Key
  idOf : Action → Digest
  skew : Nat
  initial : AppState
  rules : Nat → Option (RulesOfVersion AppState AppEvent AppError)

variable {AppState AppEvent AppError : Type}

namespace Versions

/-- The application as it would be with one version's rules for ever. -/
def under (V : Versions AppState AppEvent AppError)
    (r : RulesOfVersion AppState AppEvent AppError) :
    Integration AppState AppEvent AppError where
  name := V.name
  idOf := V.idOf
  skew := V.skew
  decode := r.decode
  initial := V.initial
  appFold := r.appFold
  baseHook := r.baseHook

/-- The version of the rules an action is met with, after the actions `before`. The
word that brings a group to a server moves no time, so neither does it here: a wait
that would have ended meanwhile is dropped when the group arrives. -/
def at_ (V : Versions AppState AppEvent AppError) (before : List Action)
    (action : Action) : Nat :=
  match action.payload with
  | .genesis settings _ => settings.rules
  | _ => ((replay V.idOf V.skew before).judgedOn action).config.rules

theorem at_eq (V : Versions AppState AppEvent AppError)
    (r : RulesOfVersion AppState AppEvent AppError) (before : List Action)
    (action : Action) : versionAt (V.under r) before action = V.at_ before action :=
  rfl

/-- Whether the application has the rules a change asks for. -/
def has (V : Versions AppState AppEvent AppError) : Sovereign.Mutation → Bool
  | .configure c => (V.rules c.rules).isSome
  | _ => true

/-- Whether the application has the rules an action asks for, by proposing them or by
approving who did: a version that nobody has would leave the group with accounts
that nobody can read. -/
def offers (V : Versions AppState AppEvent AppError) (before : List Action)
    (action : Action) : Bool :=
  match action.payload with
  | .propose m => V.has m
  | .approve i =>
    (replay V.idOf V.skew before).proposals.all fun p => p.id != i || V.has p.mutation
  | _ => true

/-- One action admitted, by the rules in force: `none` when kelgroups refuses it,
when the application has not the version in force, and when it asks for a version
that the application has not. -/
def admit (V : Versions AppState AppEvent AppError) (hosted : Ident → Bool)
    (now : Nat) (gs : GroupState AppState) (action : Action) :
    Option (GroupState AppState × Outcome AppError) :=
  if V.offers gs.chain action then
    (V.rules (V.at_ gs.chain action)).bind fun r =>
      admitAction (V.under r) hosted now gs action
  else none

/-- The state of the empty chain. -/
def nothing (V : Versions AppState AppEvent AppError) : GroupState AppState :=
  { chain := [], appFold := V.initial }

/-- What admitted histories reach, through whatever versions the admins chose. -/
inductive Reached (V : Versions AppState AppEvent AppError) :
    GroupState AppState → Prop where
  | empty : Reached V V.nothing
  | admit {gs next : GroupState AppState} {out : Outcome AppError}
      (prior : Reached V gs) (hosted : Ident → Bool) (now : Nat) (action : Action)
      (h : V.admit hosted now gs action = some (next, out)) : Reached V next

variable {V W : Versions AppState AppEvent AppError}

/-! ## Every step is of one version -/

/-- What is admitted asks for no version that the application has not. -/
theorem admitted_is_offered {hosted : Ident → Bool} {now : Nat}
    {gs : GroupState AppState} {action : Action}
    {result : GroupState AppState × Outcome AppError}
    (h : V.admit hosted now gs action = some result) :
    V.offers gs.chain action = true := by
  unfold admit at h
  split at h
  · assumption
  · exact absurd h (by simp)

/-- **Each action is judged by one version's rules, those in force at its place.** -/
theorem step_is_of_one_version {hosted : Ident → Bool} {now : Nat}
    {gs : GroupState AppState} {action : Action}
    {result : GroupState AppState × Outcome AppError}
    (h : V.admit hosted now gs action = some result) :
    ∃ r, V.rules (V.at_ gs.chain action) = some r ∧
      admitAction (V.under r) hosted now gs action = some result := by
  rw [admit, if_pos (admitted_is_offered h)] at h
  exact Option.bind_eq_some_iff.mp h

/-- **What every version keeps is kept through every change of version.** A rule
to come owes this one step, whatever came before it. -/
theorem kept_through_every_version {P : GroupState AppState → Prop}
    (start : P V.nothing)
    (step : ∀ v r, V.rules v = some r → ∀ (hosted : Ident → Bool) (now : Nat)
      (gs next : GroupState AppState) (action : Action) (out : Outcome AppError),
      P gs → admitAction (V.under r) hosted now gs action = some (next, out) → P next)
    {gs : GroupState AppState} (h : V.Reached gs) : P gs := by
  induction h with
  | empty => exact start
  | admit _ hosted now action h ih =>
    obtain ⟨r, hr, h⟩ := step_is_of_one_version h
    exact step _ r hr hosted now _ _ action _ ih h

/-! ## The past does not move -/

/-- The newer application has every version of the older one, unchanged. -/
structure Extends (W V : Versions AppState AppEvent AppError) : Prop where
  name : W.name = V.name
  idOf : W.idOf = V.idOf
  skew : W.skew = V.skew
  initial : W.initial = V.initial
  rules : ∀ v r, V.rules v = some r → W.rules v = some r

theorem Extends.under (h : W.Extends V) (r : RulesOfVersion AppState AppEvent AppError) :
    W.under r = V.under r := by
  simp [Versions.under, h.name, h.idOf, h.skew, h.initial]

theorem Extends.at_ (h : W.Extends V) (before : List Action) (action : Action) :
    W.at_ before action = V.at_ before action := by
  simp [Versions.at_, h.idOf, h.skew]

theorem Extends.has (h : W.Extends V) {m : Sovereign.Mutation} (old : V.has m = true) :
    W.has m = true := by
  cases m with
  | configure c =>
    obtain ⟨r, hr⟩ := Option.isSome_iff_exists.mp old
    simp [Versions.has, h.rules _ _ hr]
  | _ => rfl

/-- What an older application offers, a newer one does. -/
theorem Extends.offers (h : W.Extends V) {before : List Action} {action : Action}
    (offered : V.offers before action = true) : W.offers before action = true := by
  unfold Versions.offers at *
  rw [h.idOf, h.skew]
  split
  · next m hp => simp only [hp] at offered; exact h.has offered
  · next i hp =>
    simp only [hp, List.all_eq_true, Bool.or_eq_true] at offered ⊢
    exact fun p hq => (offered p hq).imp id h.has
  · rfl

/-- **A step by an older version is the same step in a program that has a newer
one beside it**: same state, same answer. -/
theorem older_step_is_the_same (hW : W.Extends V) {hosted : Ident → Bool} {now : Nat}
    {gs : GroupState AppState} {action : Action}
    {result : GroupState AppState × Outcome AppError}
    (h : V.admit hosted now gs action = some result) :
    W.admit hosted now gs action = some result := by
  have offered := hW.offers (admitted_is_offered h)
  obtain ⟨r, hr, h⟩ := step_is_of_one_version h
  simp only [Versions.admit, offered, if_true, hW.at_, hW.rules _ _ hr, Option.bind_some,
    hW.under, h]

/-- **The past does not move**: a history of the older application is one of the
newer, with the same accounts. -/
theorem past_does_not_move (hW : W.Extends V) {gs : GroupState AppState}
    (h : V.Reached gs) : W.Reached gs := by
  induction h with
  | empty =>
    have : W.nothing = V.nothing := by simp [nothing, hW.initial]
    exact this ▸ .empty
  | admit _ hosted now action h ih =>
    exact .admit ih hosted now action (older_step_is_the_same hW h)

/-! ## One history, one state -/

theorem Reached.appended {hosted : Ident → Bool} {now : Nat}
    {gs next : GroupState AppState} {action : Action} {out : Outcome AppError}
    (h : V.admit hosted now gs action = some (next, out)) :
    next.chain = gs.chain ++ [action] := by
  obtain ⟨r, _, h⟩ := step_is_of_one_version h
  obtain ⟨_, hresult⟩ := admitAction_eq_some.mp h
  have := congrArg (fun x => x.1.chain) hresult
  simpa [interpret_chain] using this

/-- **The change is one precise action, the same for everybody**: the same
actions give the same state, whenever each was taken and by whichever server. -/
theorem same_actions_same_state {gs gs' : GroupState AppState}
    (h : V.Reached gs) (h' : V.Reached gs') (hchain : gs.chain = gs'.chain) :
    gs = gs' := by
  induction h generalizing gs' with
  | empty =>
    cases h' with
    | empty => rfl
    | admit _ _ _ _ h' =>
      rw [Reached.appended h'] at hchain
      simp [nothing] at hchain
  | admit _ hosted now action h ih =>
    cases h' with
    | empty =>
      rw [Reached.appended h] at hchain
      simp [nothing] at hchain
    | admit prior' hosted' now' action' h' =>
      rw [Reached.appended h, Reached.appended h'] at hchain
      obtain ⟨hbefore, haction⟩ := List.append_inj' hchain rfl
      obtain rfl : action = action' := by simpa using haction
      obtain rfl := ih prior' hbefore
      obtain ⟨r, hr, h⟩ := step_is_of_one_version h
      obtain ⟨r', hr', h'⟩ := step_is_of_one_version h'
      obtain rfl : r = r' := Option.some.inj (hr.symm.trans hr')
      exact congrArg Prod.fst
        ((admitAction_eq_some.mp h).2.trans (admitAction_eq_some.mp h').2.symm)

/-! ## An application that never changed its rules -/

/-- **With one version alone, a history is what it always was**, so all that is
proved of the histories of those rules holds of the application. -/
theorem only_one_version {r : RulesOfVersion AppState AppEvent AppError}
    (hone : ∀ v r', V.rules v = some r' → r' = r) {gs : GroupState AppState}
    (h : V.Reached gs) : History (V.under r) gs := by
  induction h with
  | empty => exact .empty
  | admit _ hosted now action h ih =>
    obtain ⟨r', hr', h⟩ := step_is_of_one_version h
    obtain rfl := hone _ _ hr'
    exact .admit ih hosted now action h

/-! ## What a member's program shows -/

/-- The program with these versions, in the library's form. -/
def program (V : Versions AppState AppEvent AppError) :
    Program AppState (List Happening) Asked :=
  fun v => (V.rules v).map fun r => rulesOf (V.under r)

/-- What a program with these versions makes of a chain; none when it meets one it
has not. What is locked and what is asked do not depend on the version, so any one
set of rules can name them. -/
def shows (V : Versions AppState AppEvent AppError)
    (r : RulesOfVersion AppState AppEvent AppError) (chain : List Action) :
    Option AppState :=
  reading (V.under r) V.program chain

theorem stepsFrom_is_shared (r r' : RulesOfVersion AppState AppEvent AppError) :
    ∀ (rest before : List Action),
      stepsFrom (V.under r) before rest = stepsFrom (V.under r') before rest
  | [], _ => rfl
  | action :: rest, before => by
    simp only [stepsFrom, stepsFrom_is_shared r r' rest]
    rfl

/-- A history that goes on was a history before. -/
theorem Reached.before {gs : GroupState AppState} (h : V.Reached gs) :
    ∀ (before rest : List Action), gs.chain = before ++ rest →
      ∃ b, V.Reached b ∧ b.chain = before := by
  induction h with
  | empty =>
    intro before rest hc
    have : before = [] := by
      have := congrArg List.length hc
      simp [nothing] at this
      exact List.eq_nil_of_length_eq_zero (by omega)
    exact ⟨_, .empty, by simp [nothing, this]⟩
  | admit prior hosted now action h ih =>
    intro before rest hc
    rcases List.eq_nil_or_concat rest with rfl | ⟨rest', last, rfl⟩
    · exact ⟨_, .admit prior hosted now action h, by simpa using hc⟩
    · rw [Reached.appended h, List.concat_eq_append, ← List.append_assoc] at hc
      exact ih before rest' (List.append_inj' hc rfl).1

/-- The step a history took after a given history. -/
theorem Reached.stepped {b next : GroupState AppState} {action : Action}
    (hb : V.Reached b) (hnext : V.Reached next)
    (hc : next.chain = b.chain ++ [action]) :
    ∃ r, V.rules (V.at_ b.chain action) = some r ∧
      next = (interpret (V.under r) b action).1 := by
  cases hnext with
  | empty => simp [nothing] at hc
  | admit prior hosted now action' h =>
    rw [Reached.appended h] at hc
    obtain ⟨hbefore, haction⟩ := List.append_inj' hc rfl
    obtain rfl : action' = action := by simpa using haction
    obtain rfl := same_actions_same_state prior hb hbefore
    obtain ⟨r, hr, h⟩ := step_is_of_one_version h
    exact ⟨r, hr, congrArg Prod.fst (admitAction_eq_some.mp h).2⟩

/-- **A member sees the history's state, or is told that their program has not the
rules**: what a program shows of a history is its state, whatever versions the
history went through. -/
theorem shown_is_the_history {gs : GroupState AppState} (h : V.Reached gs)
    (r : RulesOfVersion AppState AppEvent AppError) {state : AppState}
    (hshows : V.shows r gs.chain = some state) : state = gs.appFold := by
  have go : ∀ (rest : List Action) (b : GroupState AppState), V.Reached b →
      gs.chain = b.chain ++ rest →
      read (opened (V.under r) gs.chain) (fun _ => 0) V.program b.appFold
        (stepsFrom (V.under r) b.chain rest) = some state →
      state = gs.appFold := by
    intro rest
    induction rest with
    | nil =>
      intro b hb hc hread
      obtain rfl := same_actions_same_state h hb (by simpa using hc)
      simpa [stepsFrom, Sovereign.Reading.read] using hread.symm
    | cons action rest ih =>
      intro b hb hc hread
      obtain ⟨next, hnext, hnc⟩ := h.before (b.chain ++ [action]) rest (by simp [hc])
      obtain ⟨r', hr', hstep⟩ := hb.stepped hnext hnc
      refine ih next hnext (by simp [hnc, hc]) ?_
      have hone := read_one_step (integration := V.under r') b rest action
        (stepsFrom (V.under r) (b.chain ++ [action]) rest) (program := V.program)
        (state := state) (by
          intro rules hrules
          have : V.program (V.at_ b.chain action) = some rules := hrules
          simp only [program, hr', Option.map_some, Option.some.injEq] at this
          exact this.symm)
      rw [hstep] at hnc ⊢
      rw [hnc]
      rw [hc] at hread ⊢
      exact hone hread
  exact go gs.chain V.nothing .empty (by simp [nothing]) hshows

/-- **Who has every version the group went through is shown its accounts.** -/
theorem who_has_the_rules_is_shown {chain : List Action}
    (r : RulesOfVersion AppState AppEvent AppError)
    (h : ∀ step ∈ stepsFrom (V.under r) [] chain, (V.rules step.2.version).isSome) :
    (V.shows r chain).isSome :=
  reading_never_stops fun step hs => by simpa [program] using h step hs

/-- **Two programs show the same, or one says it is too old.** -/
theorem nobody_is_shown_otherwise (hW : W.Extends V)
    (r : RulesOfVersion AppState AppEvent AppError) {chain : List Action}
    {a b : AppState} (ha : V.shows r chain = some a) (hb : W.shows r chain = some b) :
    a = b := by
  have hagree : Agree V.program W.program := by
    intro v x y hx hy
    obtain ⟨rv, hrv, rfl⟩ := Option.map_eq_some_iff.mp hx
    obtain ⟨rw', hrw, rfl⟩ := Option.map_eq_some_iff.mp hy
    obtain rfl : rv = rw' := Option.some.inj ((hW.rules _ _ hrv).symm.trans hrw)
    rw [hW.under]
  simp only [shows, hW.under] at hb
  exact readers_agree hagree ha hb

end Versions

end KelGroups
