import GroupContract.Invariants
import KelGroups.Sovereign.Reading

/-!
# What a member's program makes of a group's chain

The library's reading model (`KelGroups.Sovereign.Reading`) says what a program
makes of a history it has opened: it has the rules by their version, and an
action that breaks them counts for nothing. Here the contract's rules are put in
that form.

One action of the chain is two steps for the library: what passed before it, then
its data and what it caused. What is locked is named by the action's place in the
chain: opening it gives the data with what the group replay says of it. The
encryption and the signer's view of the state are left out.
-/

namespace KelGroups

open KelGroups.Sovereign (Action Happening ThresholdRule)
open KelGroups.Sovereign.Reading (Act Agree Body Program Rules next read)

/-- What the rules are asked about an action's data. -/
structure Asked where
  time : Nat
  threshold : ThresholdRule
  signer : Key
  view : GroupView
  data : Nat

/-- A step of a program: a key in force, and the action as it meets it. -/
abbrev Met := Option Sovereign.Locked.Key × Act (List Happening)

variable {AppState AppEvent AppError : Type}
  {integration : Integration AppState AppEvent AppError}

/-- The application's rules in the library's form. -/
def rulesOf (integration : Integration AppState AppEvent AppError) :
    Rules AppState (List Happening) Asked where
  start := integration.initial
  «public» := fun state happenings => told integration happenings state
  judge := fun state asked =>
    (integration.decode asked.data).bind fun event =>
      (integration.appFold asked.time asked.threshold asked.signer asked.view state
        event).toOption

/-- What is asked about the action in place `i` of a chain. -/
def askedAt (integration : Integration AppState AppEvent AppError)
    (chain : List Action) (i : Nat) : Option Asked :=
  (chain[i]?).bind fun action =>
    match action.payload with
    | .app data =>
        let s := stepped integration (chain.take i) action
        some ⟨action.time, s.threshold, integration.name action.signer,
          keyedView integration.name s.view, data⟩
    | _ => none

/-- Opening what is locked in a chain. -/
def opened (integration : Integration AppState AppEvent AppError)
    (chain : List Action) :
    Sovereign.Locked.Key → Nat → Option (Body Asked) :=
  fun _ i => (askedAt integration chain i).map fun asked => ⟨asked, 0⟩

/-- The version of the rules an action is met with: the group's after the time that
passed, or as it was for the word that brings it to a server, which moves no time. -/
def versionAt (integration : Integration AppState AppEvent AppError)
    (before : List Action) (action : Action) : Nat :=
  match action.payload with
  | .genesis settings _ => settings.rules
  | _ => ((groupOf integration before).judgedOn action).config.rules

/-- The two steps an action is for a program, after the actions `before`. -/
def stepsOf (integration : Integration AppState AppEvent AppError)
    (before : List Action) (action : Action) : List Met :=
  let s := stepped integration before action
  let version := versionAt integration before action
  [ (some 0, ⟨s.passed, version, none⟩),
    (some 0, ⟨s.caused, version,
      match action.payload with
      | .app _ => some before.length
      | _ => none⟩) ]

/-- The steps of the actions that follow `before`. -/
def stepsFrom (integration : Integration AppState AppEvent AppError) :
    List Action → List Action → List Met
  | _, [] => []
  | before, action :: rest =>
    stepsOf integration before action
      ++ stepsFrom integration (before ++ [action]) rest

/-- What a program that has these rules makes of a chain; none when it meets a
version it has not. -/
def reading (integration : Integration AppState AppEvent AppError)
    (program : Program AppState (List Happening) Asked) (chain : List Action) :
    Option AppState :=
  read (opened integration chain) (fun _ => 0) program integration.initial
    (stepsFrom integration [] chain)

theorem interpretChain_chain (chain : List Action) :
    (interpretChain integration chain).chain = chain := by
  suffices h : ∀ (rest : List Action) (gs : GroupState AppState),
      (rest.foldl (fun gs action => (interpret integration gs action).1) gs).chain
        = gs.chain ++ rest by
    simpa [interpretChain, emptyState] using h chain (emptyState integration)
  intro rest
  induction rest with
  | nil => simp
  | cons action rest ih =>
    intro gs
    rw [List.foldl_cons, ih, interpret_chain]
    simp

theorem interpretChain_append (before : List Action) (action : Action) :
    interpretChain integration (before ++ [action])
      = (interpret integration (interpretChain integration before) action).1 := by
  simp [interpretChain, List.foldl_append]

/-- The library's two steps do what the contract does with one action, by the rules
of the version in force there, from whatever state the actions before gave. -/
theorem read_one_step
    {program : Program AppState (List Happening) Asked}
    (gs : GroupState AppState) (rest : List Action) (action : Action)
    (tail : List Met)
    (hrules : ∀ rules, program (versionAt integration gs.chain action) = some rules →
      rules = rulesOf integration)
    {state : AppState}
    (h : read (opened integration (gs.chain ++ action :: rest)) (fun _ => 0)
      program gs.appFold
      (stepsOf integration gs.chain action ++ tail) = some state) :
    read (opened integration (gs.chain ++ action :: rest)) (fun _ => 0) program
      (interpret integration gs action).1.appFold tail
        = some state := by
  simp only [stepsOf, List.cons_append, List.nil_append, Sovereign.Reading.read,
    Sovereign.Reading.next] at h
  cases hp : program (versionAt integration gs.chain action) with
  | none => simp [hp] at h
  | some rules =>
    obtain rfl := hrules _ hp
    simp only [hp, Option.map_some, Option.bind_some] at h
    have hasked : askedAt integration (gs.chain ++ action :: rest) gs.chain.length
        = match action.payload with
          | .app data =>
              some ⟨action.time, (stepped integration gs.chain action).threshold,
                integration.name action.signer,
                keyedView integration.name
                  (stepped integration gs.chain action).view, data⟩
          | _ => none := by
      simp only [askedAt, List.getElem?_append_right (Nat.le_refl _),
        Nat.sub_self, List.getElem?_cons_zero, Option.bind_some,
        List.take_left']
    have hstep : (rulesOf integration).public
        (Sovereign.Reading.content (opened integration
            (gs.chain ++ action :: rest)) (fun _ => 0) (rulesOf integration)
          ((rulesOf integration).public
            (Sovereign.Reading.content (opened integration
                (gs.chain ++ action :: rest)) (fun _ => 0) (rulesOf integration)
              gs.appFold (some 0) none).1
            (stepped integration gs.chain action).passed)
          (some 0)
          (match action.payload with
            | .app _ => some gs.chain.length
            | _ => none)).1
        (stepped integration gs.chain action).caused
        = (interpret integration gs
            action).1.appFold := by
      unfold interpret
      dsimp only
      cases hpayload : action.payload with
      | app data =>
        rw [hpayload] at hasked
        simp only [Sovereign.Reading.content, rulesOf, opened, hasked,
          Option.bind_some, Option.map_some]
        cases hdecode : integration.decode data with
        | none => rfl
        | some event =>
          dsimp only
          cases hoffer : offer integration gs
              action event with
          | ok next =>
            simp only [offer] at hoffer
            simp [hoffer, Except.toOption]
          | error err =>
            simp only [offer] at hoffer
            simp [hoffer, Except.toOption]
      | _ => simp [Sovereign.Reading.content, rulesOf]
    rw [← hstep]
    exact h

/-- The same along the interpretation of a chain by one set of rules. -/
theorem read_one_action
    {program : Program AppState (List Happening) Asked}
    (hrules : ∀ v rules, program v = some rules → rules = rulesOf integration)
    (before rest : List Action) (action : Action) (tail : List Met)
    {state : AppState}
    (h : read (opened integration (before ++ action :: rest)) (fun _ => 0)
      program (interpretChain integration before).appFold
      (stepsOf integration before action ++ tail) = some state) :
    read (opened integration (before ++ action :: rest)) (fun _ => 0) program
      (interpretChain integration (before ++ [action])).appFold tail
        = some state := by
  have hone := read_one_step (interpretChain integration before) rest action tail
    (program := program) (state := state) (fun rules => hrules _ rules)
  rw [interpretChain_chain] at hone
  rw [interpretChain_append]
  exact hone h

/-- **A program with the application's rules shows the history's state**, so
what is proved of the histories is true of what its member sees. -/
theorem reader_with_the_rules
    {program : Program AppState (List Happening) Asked}
    (hrules : ∀ v rules, program v = some rules → rules = rulesOf integration)
    {gs : GroupState AppState} (hhistory : History integration gs)
    {state : AppState}
    (h : reading integration program gs.chain = some state) :
    state = gs.appFold := by
  have hfrom : ∀ (rest before : List Action),
      read (opened integration (before ++ rest)) (fun _ => 0) program
        (interpretChain integration before).appFold
        (stepsFrom integration before rest) = some state →
      state = (interpretChain integration (before ++ rest)).appFold := by
    intro rest
    induction rest with
    | nil =>
      intro before h
      simp only [stepsFrom, Sovereign.Reading.read, Option.some.injEq] at h
      simp [h]
    | cons action rest ih =>
      intro before h
      have hone := read_one_action hrules before rest action _ h
      have := ih (before ++ [action]) (by simpa using hone)
      simpa using this
  have := hfrom gs.chain [] h
  rw [history_eq_interpretChain hhistory]
  simpa [interpretChain_chain] using this

/-- **Two programs that agree on the rules they share come to the same state.** -/
theorem readers_agree
    {p q : Program AppState (List Happening) Asked} (h : Agree p q)
    {chain : List Action} {a b : AppState}
    (ha : reading integration p chain = some a)
    (hb : reading integration q chain = some b) : a = b :=
  Sovereign.Reading.same_state _ _ h _ _ ha hb

/-- **And they count the same actions**: from the same state, one step is shown
the same way by both. -/
theorem readers_count_the_same
    {p q : Program AppState (List Happening) Asked} (h : Agree p q)
    {chain : List Action} {state : AppState} {step : Met}
    {a b : AppState × Sovereign.Reading.Shown}
    (ha : next (opened integration chain) (fun _ => 0) p state step = some a)
    (hb : next (opened integration chain) (fun _ => 0) q state step = some b) :
    a = b := by
  obtain ⟨r, hr, rfl⟩ := Option.map_eq_some_iff.mp ha
  obtain ⟨r', hr', rfl⟩ := Option.map_eq_some_iff.mp hb
  cases h _ _ _ hr hr'
  rfl

/-- **Nothing anybody writes stops a program that has every version the chain
puts in force.** -/
theorem reading_never_stops
    {program : Program AppState (List Happening) Asked} {chain : List Action}
    (h : ∀ step ∈ stepsFrom integration [] chain,
      (program step.2.version).isSome) :
    (reading integration program chain).isSome :=
  Sovereign.Reading.nobody_stops_it _ _ _ _ h


/-- **A member's program shows as counted what the history counts, and nothing
else**: asked about an action with data, after what passed before it. -/
theorem shown_counted_iff_accepted (before rest : List Action) (action : Action)
    {data : Nat} (happ : action.payload = .app data) :
    (Sovereign.Reading.content
        (opened integration (before ++ action :: rest)) (fun _ => 0)
        (rulesOf integration)
        (told integration (stepped integration before action).passed
          (interpretChain integration before).appFold)
        (some 0) (some before.length)).2 = .counted
      ↔ (interpret integration (interpretChain integration before)
          action).2 = .applied := by
  have hasked : askedAt integration (before ++ action :: rest) before.length
      = some ⟨action.time, (stepped integration before action).threshold,
          integration.name action.signer,
          keyedView integration.name (stepped integration before action).view,
          data⟩ := by
    simp only [askedAt, List.getElem?_append_right (Nat.le_refl _),
      Nat.sub_self, List.getElem?_cons_zero, Option.bind_some,
      List.take_left', happ]
  simp only [Sovereign.Reading.content, rulesOf, opened, hasked,
    Option.bind_some, Option.map_some]
  unfold interpret
  dsimp only
  rw [interpretChain_chain]
  simp only [happ]
  cases hdecode : integration.decode data with
  | none => simp
  | some event =>
    cases hoffer : offer integration (interpretChain integration before)
        action event with
    | ok next =>
      have h := hoffer
      simp only [offer, interpretChain_chain] at h
      simp [h, hoffer, Except.toOption]
    | error err =>
      have h := hoffer
      simp only [offer, interpretChain_chain] at h
      simp [h, hoffer, Except.toOption]

end KelGroups
