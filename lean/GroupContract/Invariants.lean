import GroupContract.Integration
import KelGroups.Sovereign.Invariants
import KelGroups.Sovereign.Majority
import KelGroups.Sovereign.Place
import KelGroups.Sovereign.Theorems

/-!
# What the contract owes to kelgroups' admission

The contract admits an action exactly as kelgroups' server does, given the
checks of the server it does not repeat: signature, the signer's log tip and
the group head. An application event its rules refuse is recorded and counts for
nothing, and one that counts was accepted by them; the application is told every
happening; and every admitted chain replays to a group that lists each member
once and keeps an admin.
-/

namespace KelGroups

open KelGroups.Sovereign (Action Assumptions GroupId Ident Op Sound appOk
  groupOk)

variable {AppState AppEvent AppError : Type}
  {integration : Integration AppState AppEvent AppError}

/-! ## One step -/

theorem interpret_chain (gs : GroupState AppState) (action : Action) :
    (interpret integration gs action).1.chain = gs.chain ++ [action] := by
  unfold interpret
  dsimp only
  split
  all_goals try rfl
  split
  · rfl
  · split <;> rfl

theorem groupOf_append (chain : List Action) (action : Action) :
    groupOf integration (chain ++ [action])
      = (stepped integration chain action).group := by
  simp [groupOf, stepped, Sovereign.replay, List.foldl_append]

theorem admitAction_eq_some {hosted : Ident → Bool} {now : Nat}
    {gs : GroupState AppState} {action : Action}
    {result : GroupState AppState × Outcome AppError} :
    admitAction integration hosted now gs action = some result ↔
      Admits integration hosted now gs.chain action ∧
        result = interpret integration gs action := by
  unfold admitAction
  split
  · next h => simp [h, eq_comm]
  · next h => simp [h]

theorem admitAction_eq_none {hosted : Ident → Bool} {now : Nat}
    {gs : GroupState AppState} {action : Action} :
    admitAction integration hosted now gs action = none ↔
      ¬ Admits integration hosted now gs.chain action := by
  unfold admitAction
  split
  · next h => simp [h]
  · next h => simp [h]

/-! ## Every happening reaches the application -/

/-- **Consequences run in the same step.** For an action that carries no
application data, the state that follows is the application told everything that
passed and everything the action caused, in order. None can be refused: a
consequence is a state. -/
theorem action_runs_hooks (gs : GroupState AppState) (action : Action)
    (hother : ∀ data, action.payload ≠ .app data) :
    interpret integration gs action
      = ({ chain := gs.chain ++ [action]
           appFold := told integration
             ((stepped integration gs.chain action).passed
               ++ (stepped integration gs.chain action).caused) gs.appFold },
          .changed) := by
  unfold interpret
  dsimp only
  split
  · next data h => exact absurd h (hother data)
  · simp [told, List.foldl_append]

/-! ## A recorded application event applied -/

/-- A history is the interpretation of its own chain. -/
theorem history_eq_interpretChain {gs : GroupState AppState}
    (hhistory : History integration gs) :
    gs = interpretChain integration gs.chain := by
  induction hhistory with
  | empty => rfl
  | admit _ hosted now action h ih =>
    obtain ⟨_, hresult⟩ := admitAction_eq_some.mp h
    have hnext := congrArg Prod.fst hresult
    dsimp only at hnext
    rw [hnext, interpret_chain]
    simp only [interpretChain, List.foldl_append, List.foldl_cons, List.foldl_nil]
    exact congrArg (fun g => (interpret integration g action).1) ih

/-- **What counts was accepted**: the rules read it and took it, and the state
is theirs. -/
theorem counted_was_accepted {gs : GroupState AppState} {action : Action}
    (h : (interpret integration gs action).2 = .applied) :
    ∃ data event state, action.payload = .app data ∧
      integration.decode data = some event ∧
      offer integration gs action event = .ok state ∧
      (interpret integration gs action).1.appFold
        = told integration (stepped integration gs.chain action).caused state := by
  unfold interpret at h ⊢
  dsimp only at h ⊢
  cases hpayload : action.payload with
  | app data =>
    simp only [hpayload] at h ⊢
    cases hdecode : integration.decode data with
    | none => simp [hdecode] at h
    | some event =>
      simp only [hdecode] at h ⊢
      cases hoffer : offer integration gs action event with
      | error e => simp [hoffer] at h
      | ok state => exact ⟨data, event, state, rfl, hdecode, hoffer, rfl⟩
  | _ => simp [hpayload] at h

/-- **What is accepted counts.** -/
theorem accepted_is_counted {gs : GroupState AppState} {action : Action}
    {data : Nat} {event : AppEvent} {state : AppState}
    (hpayload : action.payload = .app data)
    (hdecode : integration.decode data = some event)
    (haccepted : offer integration gs action event = .ok state) :
    (interpret integration gs action).2 = .applied ∧
      (interpret integration gs action).1.appFold
        = told integration (stepped integration gs.chain action).caused state := by
  simp [interpret, hpayload, hdecode, haccepted]

/-- **What the rules refuse counts for nothing**: the state is what the group's
happenings alone give. -/
theorem refused_event_counts_nothing {gs : GroupState AppState}
    {action : Action} {data : Nat}
    (hpayload : action.payload = .app data)
    (hrefused : ∀ event state, integration.decode data = some event →
      offer integration gs action event ≠ .ok state) :
    (interpret integration gs action).2 ≠ .applied ∧
      (interpret integration gs action).1.appFold
        = told integration
            ((stepped integration gs.chain action).passed
              ++ (stepped integration gs.chain action).caused) gs.appFold := by
  unfold interpret
  dsimp only
  simp only [hpayload]
  cases hdecode : integration.decode data with
  | none => simp [told, List.foldl_append]
  | some event =>
    cases hoffer : offer integration gs action event with
    | error e => simp [hoffer, told, List.foldl_append]
    | ok state => exact absurd hoffer (hrefused event state hdecode)

/-! ## The replayed group of a history -/

/-- Every admitted chain replays to a sound group: admins are members, a group
with members has an admin, and nobody is listed twice. -/
theorem history_sound {gs : GroupState AppState}
    (hhistory : History integration gs) :
    Sound (groupOf integration gs.chain) := by
  induction hhistory with
  | empty => exact Sovereign.sound_none
  | admit _ hosted now action h ih =>
    obtain ⟨hadmits, hresult⟩ := admitAction_eq_some.mp h
    have hchain := congrArg (fun r => r.1.chain) hresult
    simp only [interpret_chain] at hchain
    rw [hchain, groupOf_append]
    have hok := hadmits.2
    simp only [groupOk, Bool.and_eq_true] at hok
    exact Sovereign.step_sound ih hok.1.2

/-- **A group with members keeps an admin.** -/
theorem history_keeps_an_admin {gs : GroupState AppState}
    (hhistory : History integration gs) :
    (groupOf integration gs.chain).members ≠ [] →
      (groupOf integration gs.chain).admins ≠ [] :=
  (history_sound hhistory).guard

/-- **Each member is listed once** in the view the application reads, when the
naming tells identities apart. -/
theorem history_view_listed_once (hname : Function.Injective integration.name)
    {gs : GroupState AppState} (hhistory : History integration gs) :
    (groupView integration gs).members.Nodup ∧
      (groupView integration gs).adminKeys.Nodup := by
  have sound := history_sound hhistory
  have keep : ∀ a b : Ident, a ≠ b → integration.name a ≠ integration.name b :=
    fun _ _ hne heq => hne (hname heq)
  exact ⟨List.Pairwise.map _ keep sound.members_nodup,
    List.Pairwise.map _ keep sound.admins_nodup⟩

/-! ## Agreement with kelgroups' server -/

variable {C : Assumptions}

/-- Given the signature, log tip and group head checks of the server, and for a
genesis that the group is named by its founder, whose identity was made for it,
the contract's condition is the server's when the contract counts as hosted the
identities made for the group. -/
theorem admits_iff_admissible {s : Sovereign.State} {action : Action} {now : Nat}
    (hid : integration.idOf = Sovereign.idOf C)
    (hsig : C.sigOk action = true)
    (htip : Sovereign.tip C (s.kel action.signer) = some action.p)
    (hhead : Sovereign.head C (s.chain action.gid) = action.prev)
    (hgid : action.payload.isGenesis = true →
      action.gid = action.signer ∧
        Sovereign.home (s.kel action.signer) = some action.gid) :
    Admits integration (Sovereign.madeFor s action.gid) now (s.chain action.gid) action ↔
      Sovereign.Admissible C integration.skew serverJudge now s action := by
  have hgroup : groupOf integration (s.chain action.gid)
      = Sovereign.group C integration.skew (s.chain action.gid) := by
    simp [groupOf, Sovereign.group, hid]
  unfold Admits Sovereign.Admissible
  rw [hgroup]
  constructor
  · rintro ⟨hgenesis, hok⟩
    exact ⟨hsig, htip, hhead, fun h => ⟨hgenesis h, hgid h⟩, hok⟩
  · rintro ⟨_, _, _, hgenesis, hok⟩
    exact ⟨fun h => (hgenesis h).1, hok⟩

/-- What the server admits, the contract admits, with the same chain. -/
theorem admitAction_of_admissible {s : Sovereign.State} {gs : GroupState AppState}
    {action : Action} {now : Nat} (hid : integration.idOf = Sovereign.idOf C)
    (h : Sovereign.Admissible C integration.skew serverJudge now s action)
    (hchain : gs.chain = s.chain action.gid) :
    ∃ next out,
      admitAction integration (Sovereign.madeFor s action.gid) now gs action = some (next, out) ∧
        next.chain = (s.append action).chain action.gid := by
  have hadmits : Admits integration (Sovereign.madeFor s action.gid) now gs.chain action := by
    rw [hchain]
    exact (admits_iff_admissible hid h.1 h.2.1 h.2.2.1
      (fun hg => (h.2.2.2.1 hg).2)).mpr h
  refine ⟨(interpret integration gs action).1, (interpret integration gs action).2,
    admitAction_eq_some.mpr ⟨hadmits, rfl⟩, ?_⟩
  simp [interpret_chain, Sovereign.State.append, Sovereign.upd, hchain]

/-- On a server running this judge nobody is a member in the histories of two
groups. -/
theorem member_of_one_group {s : Sovereign.State}
    (hid : integration.idOf = Sovereign.idOf C)
    (hreach : Sovereign.Reachable C integration.skew serverJudge s)
    {g h : GroupId} {x : Ident}
    (hg : x ∈ (groupOf integration (s.chain g)).members)
    (hh : x ∈ (groupOf integration (s.chain h)).members) : g = h := by
  have hgroup : ∀ chain, groupOf integration chain
      = Sovereign.group C integration.skew chain := by
    intro chain
    simp [groupOf, Sovereign.group, hid]
  rw [hgroup] at hg hh
  exact Sovereign.one_group C s hreach hg hh

/-- Every group chain of a server running this judge is the chain of an admitted
history. -/
theorem history_of_reachable {s : Sovereign.State}
    (hid : integration.idOf = Sovereign.idOf C)
    (hreach : Sovereign.Reachable C integration.skew serverJudge s)
    (g : GroupId) :
    ∃ gs, History integration gs ∧ gs.chain = s.chain g := by
  unfold Sovereign.Reachable at hreach
  generalize hstart : Sovereign.State.empty = start at hreach
  induction hreach generalizing g with
  | refl =>
    subst hstart
    exact ⟨emptyState integration, .empty, rfl⟩
  | @tail t op _ ih =>
    cases op with
    | host inception =>
      have hsame : (Sovereign.step C integration.skew serverJudge t
          (.host inception)).chain = t.chain := by
        simp only [Sovereign.step, Sovereign.host]
        split <;> rfl
      rw [hsame]
      exact ih g
    | rotate rotation =>
      have hsame : (Sovereign.step C integration.skew serverJudge t
          (.rotate rotation)).chain = t.chain := by
        simp only [Sovereign.step, Sovereign.rotate]
        split <;> rfl
      rw [hsame]
      exact ih g
    | admit now action =>
      by_cases h : Sovereign.Admissible C integration.skew serverJudge now t action
      · have hstep : Sovereign.step C integration.skew serverJudge t
            (.admit now action) = t.append action := by
          simp [Sovereign.step, Sovereign.admit, h]
        rw [hstep]
        by_cases hgroup : g = action.gid
        · subst hgroup
          obtain ⟨gs, hhistory, hchain⟩ := ih action.gid
          obtain ⟨next, out, hnext, hnextChain⟩ := admitAction_of_admissible hid h hchain
          exact ⟨next, .admit hhistory _ now action hnext, hnextChain⟩
        · have hsame : (t.append action).chain g = t.chain g := by
            simp [Sovereign.State.append, Sovereign.upd, hgroup]
          rw [hsame]
          exact ih g
      · have hstep : Sovereign.step C integration.skew serverJudge t
            (.admit now action) = t := by
          simp [Sovereign.step, Sovereign.admit, h]
        rw [hstep]
        exact ih g

/-! ## A group that moves -/

/-- A server that neither serves a group nor waits for it does not come to wait
for it by being asked anything but to take a copy of it. -/
private theorem stays_not_waiting {skew : Nat} {judge : Sovereign.Judge}
    {w : Sovereign.Server} {gid : GroupId}
    (moved : w.serves C skew gid = false)
    (notWaiting : w.waits gid = none) (request : Sovereign.Request)
    (notStarted : ∀ now here copy, request ≠ .start now here gid copy)
    (notOver : ∀ now here copy, request ≠ .startOver now here gid copy) :
    (w.step C skew judge request).waits gid = none := by
  cases request with
  | host e => exact notWaiting
  | rotate r =>
    simp only [Sovereign.Server.step]
    split <;> exact notWaiting
  | admit now action =>
    simp only [Sovereign.Server.step]
    split
    · next taken =>
      have other : gid ≠ action.gid := by
        intro same
        subst same
        simp [Sovereign.Server.takes, notWaiting, moved] at taken
      rw [Sovereign.arrived_waits C _ _ other]
      exact notWaiting
    · exact notWaiting
  | start now here started copy =>
    have other : gid ≠ started := by
      rintro rfl
      exact notStarted now here copy rfl
    simp only [Sovereign.Server.step]
    cases given : w.start C skew judge now here started copy with
    | none => exact notWaiting
    | some after =>
      have waits := (Sovereign.start_some C given).2.2.2.2.2.2.1
      simp [Option.getD, waits, Sovereign.upd_other _ _ other, notWaiting]
  | regain now regained copy =>
    simp only [Sovereign.Server.step]
    cases given : w.regain C skew judge now regained copy with
    | none => exact notWaiting
    | some after =>
      rw [Option.getD_some, (Sovereign.regain_some C given).2.2.2.2]
      exact notWaiting
  | startOver now here restarted copy =>
    have other : gid ≠ restarted := by
      rintro rfl
      exact notOver now here copy rfl
    simp only [Sovereign.Server.step]
    cases given : w.startOver C skew judge now here restarted copy with
    | none => exact notWaiting
    | some after =>
      have waits := (Sovereign.startOver_some C given).2.2.2.2.2.2.1
      simp [Option.getD, waits, Sovereign.upd_other _ _ other, notWaiting]

/-- **Once a group has moved, its money stands still** where it was: whatever
a server that is not waiting for it is asked, short of being given a copy of it,
the accounts are those it had, it goes on not serving the group, and it is
still not waiting for it. -/
theorem moved_group_money_stands {w : Sovereign.Server}
    (hw : Sovereign.Lives C integration.skew serverJudge w) {gid : GroupId}
    (moved : w.serves C integration.skew gid = false)
    (notWaiting : w.waits gid = none)
    (request : Sovereign.Request)
    (notStarted : ∀ now here copy, request ≠ .start now here gid copy)
    (notOver : ∀ now here copy, request ≠ .startOver now here gid copy) :
    interpretChain integration
        ((w.step C integration.skew serverJudge request).state.chain gid)
        = interpretChain integration (w.state.chain gid) ∧
      (w.step C integration.skew serverJudge request).serves C integration.skew
        gid = false ∧
      (w.step C integration.skew serverJudge request).waits gid = none := by
  obtain ⟨hchain, _, hserves⟩ :=
    Sovereign.nothing_after_move C hw moved notWaiting request notStarted notOver
  exact ⟨congrArg _ hchain, hserves,
    stays_not_waiting moved notWaiting request notStarted notOver⟩

/-- **The money is the same on the other side**: a server given a copy holding
all that was recorded of the group, and nothing else, has the same accounts,
purchases and questions. -/
theorem moved_money_is_the_same {src w w' : Sovereign.Server} {now : Nat}
    {here : Sovereign.Address} {gid : GroupId} {copy : List Op}
    (hsrc : Sovereign.Lives C integration.skew serverJudge src)
    (hw : Sovereign.Lives C integration.skew serverJudge w)
    (whole : ∀ a, a ∈ src.state.chain gid ↔ ∃ at_, Op.admit at_ a ∈ copy)
    (earlier : ∀ a ∈ w.state.chain gid, a ∈ src.state.chain gid)
    (h : w.start C integration.skew serverJudge now here gid copy = some w') :
    interpretChain integration (w'.state.chain gid)
      = interpretChain integration (src.state.chain gid) :=
  congrArg _ (Sovereign.nothing_lost C hsrc hw whole earlier h).1

end KelGroups
