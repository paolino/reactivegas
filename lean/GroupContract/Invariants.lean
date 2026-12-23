import GroupContract.Integration
import KelGroups.Sovereign.Theorems

/-!
# What the contract owes to kelgroups' admission

The contract admits an action exactly as kelgroups' server does, given the
checks of the server it does not repeat: signature, the signer's log tip and
the group head. A refused application event stays in the chain and changes
nothing else, a membership action runs the application's consequences in the
same step, and every admitted chain lists each member once.
-/

namespace KelGroups

open KelGroups.Sovereign (Action Assumptions GroupId Ident Op Roster applyCore
  membershipOk roster roster_append)

variable {AppState AppEvent AppError : Type}
  {integration : Integration AppState AppEvent AppError} {C : Assumptions}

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

theorem admitAction_eq_some {hosted : Ident → Bool} {gs : GroupState AppState}
    {action : Action} {result : GroupState AppState × Outcome AppError} :
    admitAction integration C hosted gs action = some result ↔
      Admits C hosted gs.chain action ∧ result = interpret integration gs action := by
  unfold admitAction
  split
  · next h => simp [h, eq_comm]
  · next h => simp [h]

theorem admitAction_eq_none {hosted : Ident → Bool} {gs : GroupState AppState}
    {action : Action} :
    admitAction integration C hosted gs action = none ↔
      ¬ Admits C hosted gs.chain action := by
  unfold admitAction
  split
  · next h => simp [h]
  · next h => simp [h]

/-- **A refused application event stays in the log.** The chain grows by it and
the application state is the one before. -/
theorem refused_application_event {hosted : Ident → Bool} {gs : GroupState AppState}
    {action : Action} {data : Nat} {event : AppEvent} {error : AppError}
    (hadmits : Admits C hosted gs.chain action)
    (hpayload : action.payload = .app data)
    (hread : integration.decode data = some event)
    (hrefused : integration.appFold (integration.name action.signer)
      (groupView integration gs)
      (groupView integration { gs with chain := gs.chain ++ [action] })
      gs.appFold event = .error error) :
    admitAction integration C hosted gs action
      = some ({ gs with chain := gs.chain ++ [action] }, .refused error) := by
  rw [admitAction_eq_some]
  refine ⟨hadmits, ?_⟩
  simp only [interpret, hpayload, hread, hrefused]

/-- Data the application cannot read stays in the log and changes nothing
else. -/
theorem unreadable_application_event {hosted : Ident → Bool}
    {gs : GroupState AppState} {action : Action} {data : Nat}
    (hadmits : Admits C hosted gs.chain action)
    (hpayload : action.payload = .app data)
    (hread : integration.decode data = none) :
    admitAction integration C hosted gs action
      = some ({ gs with chain := gs.chain ++ [action] }, .unreadable) := by
  rw [admitAction_eq_some]
  refine ⟨hadmits, ?_⟩
  simp only [interpret, hpayload, hread]

/-- **Consequences run in the same step.** Every admitted action that is not
application data names one change, and the state that follows is the
consequences of that change. They cannot refuse it: their result is a state. -/
theorem membership_action_runs_hook (gs : GroupState AppState) (action : Action)
    (hmembership : ∀ data, action.payload ≠ .app data) :
    ∃ change,
      interpret integration gs action
        = ({ chain := gs.chain ++ [action]
             appFold := integration.baseHook change (groupView integration gs)
               (groupView integration { gs with chain := gs.chain ++ [action] })
               gs.appFold }, .changed change) := by
  unfold interpret
  dsimp only
  split
  all_goals try exact ⟨_, rfl⟩
  next data h => exact absurd h (hmembership data)

/-- Application data changes no roster: membership moves only by the membership
actions. -/
theorem application_event_keeps_roster {action : Action} {data : Nat}
    (hpayload : action.payload = .app data) (chain : List Action) :
    roster (chain ++ [action]) = roster chain := by
  rw [roster_append]
  simp [applyCore, hpayload]

/-! ## Agreement with kelgroups' server -/

/-- Given the signature, log tip and group head checks of the server, the
contract's condition is the server's. -/
theorem admits_iff_admissible {s : Sovereign.State} {action : Action}
    (hsig : C.sigOk action = true)
    (htip : Sovereign.tip C (s.kel action.signer) = some action.p)
    (hhead : Sovereign.head C (s.chain action.gid) = action.prev) :
    Admits C (Sovereign.hosted s) (s.chain action.gid) action ↔
      Sovereign.Admissible C s action := by
  simp [Admits, Sovereign.Admissible, hsig, htip, hhead]

theorem admitAction_isSome_iff_admissible {s : Sovereign.State}
    {gs : GroupState AppState} {action : Action}
    (hchain : gs.chain = s.chain action.gid)
    (hsig : C.sigOk action = true)
    (htip : Sovereign.tip C (s.kel action.signer) = some action.p)
    (hhead : Sovereign.head C (s.chain action.gid) = action.prev) :
    (admitAction integration C (Sovereign.hosted s) gs action).isSome = true ↔
      Sovereign.Admissible C s action := by
  rw [← admits_iff_admissible hsig htip hhead]
  unfold admitAction
  rw [hchain]
  split <;> simp [*]

/-- What the server admits, the contract admits, with the same chain. -/
theorem admitAction_of_admissible {s : Sovereign.State} {gs : GroupState AppState}
    {action : Action} (hadmissible : Sovereign.Admissible C s action)
    (hchain : gs.chain = s.chain action.gid) :
    ∃ next out,
      admitAction integration C (Sovereign.hosted s) gs action = some (next, out) ∧
        next.chain = (s.append action).chain action.gid := by
  have hadmits : Admits C (Sovereign.hosted s) gs.chain action := by
    rw [hchain]
    exact ⟨hadmissible.2.2.2.1, hadmissible.2.2.2.2⟩
  refine ⟨(interpret integration gs action).1, (interpret integration gs action).2,
    admitAction_eq_some.mpr ⟨hadmits, rfl⟩, ?_⟩
  simp [interpret_chain, Sovereign.State.append, Sovereign.upd, hchain]

/-- Every group chain of a reachable server is the chain of an admitted
history. -/
theorem history_of_reachable {s : Sovereign.State}
    (hreach : Sovereign.Reachable C s) (g : GroupId) :
    ∃ gs, History integration C gs ∧ gs.chain = s.chain g := by
  unfold Sovereign.Reachable at hreach
  generalize hstart : Sovereign.State.empty = start at hreach
  induction hreach generalizing g with
  | refl =>
    subst hstart
    exact ⟨emptyState integration, .empty, rfl⟩
  | @tail t op _ ih =>
    cases op with
    | host inception =>
      have hsame : (Sovereign.step C t (.host inception)).chain = t.chain := by
        simp only [Sovereign.step, Sovereign.host]
        split <;> rfl
      rw [hsame]
      exact ih g
    | rotate rotation =>
      have hsame : (Sovereign.step C t (.rotate rotation)).chain = t.chain := by
        simp only [Sovereign.step, Sovereign.rotate]
        split <;> rfl
      rw [hsame]
      exact ih g
    | admit action =>
      by_cases hadmissible : Sovereign.Admissible C t action
      · have hstep : Sovereign.step C t (.admit action) = t.append action := by
          simp [Sovereign.step, Sovereign.admit, hadmissible]
        rw [hstep]
        by_cases hgroup : g = action.gid
        · subst hgroup
          obtain ⟨gs, hhistory, hchain⟩ := ih action.gid
          obtain ⟨next, out, hnext, hnextChain⟩ :=
            admitAction_of_admissible (integration := integration) hadmissible hchain
          exact ⟨next, .admit hhistory _ action hnext, hnextChain⟩
        · have hsame : (t.append action).chain g = t.chain g := by
            simp [Sovereign.State.append, Sovereign.upd, hgroup]
          rw [hsame]
          exact ih g
      · have hstep : Sovereign.step C t (.admit action) = t := by
          simp [Sovereign.step, Sovereign.admit, hadmissible]
        rw [hstep]
        exact ih g

/-! ## Each member is listed once -/

def ListedOnce (r : Roster) : Prop := r.members.Nodup ∧ r.admins.Nodup

theorem listedOnce_applyCore {hosted : Ident → Bool} {chain : List Action}
    {action : Action} (honce : ListedOnce (roster chain))
    (hok : membershipOk C hosted chain action = true) :
    ListedOnce (applyCore (roster chain) action) := by
  obtain ⟨hmembers, hadmins⟩ := honce
  unfold membershipOk at hok
  unfold applyCore
  cases hpayload : action.payload <;>
    simp only [hpayload, Bool.and_eq_true, Bool.not_eq_true'] at hok
  case genesis => exact ⟨by simp, by simp⟩
  case add x =>
    have habsent : x ∉ (roster chain).members := by simpa using hok.2.1.2
    exact ⟨List.nodup_cons.mpr ⟨habsent, hmembers⟩, hadmins⟩
  case remove x =>
    exact ⟨List.Pairwise.filter _ hmembers, List.Pairwise.filter _ hadmins⟩
  case grant x =>
    have habsent : x ∉ (roster chain).admins := by simpa using hok.2.2
    exact ⟨hmembers, List.nodup_cons.mpr ⟨habsent, hadmins⟩⟩
  case revoke x => exact ⟨hmembers, List.Pairwise.filter _ hadmins⟩
  case leave =>
    exact ⟨List.Pairwise.filter _ hmembers, List.Pairwise.filter _ hadmins⟩
  case app => exact ⟨hmembers, hadmins⟩

/-- **Each member is listed once** in every admitted chain, and so is each
admin. -/
theorem history_listed_once {gs : GroupState AppState}
    (hhistory : History integration C gs) : ListedOnce (roster gs.chain) := by
  induction hhistory with
  | empty => exact ⟨List.nodup_nil, List.nodup_nil⟩
  | admit _ hosted action h ih =>
    obtain ⟨hadmits, hresult⟩ := admitAction_eq_some.mp h
    have hchain := congrArg (fun r => r.1.chain) hresult
    simp only [interpret_chain] at hchain
    rw [hchain, roster_append]
    exact listedOnce_applyCore ih hadmits.2

/-- And so it is in the view the application reads, when the naming tells
identities apart. -/
theorem history_view_listed_once (hname : Function.Injective integration.name)
    {gs : GroupState AppState} (hhistory : History integration C gs) :
    (groupView integration gs).members.Nodup ∧
      (groupView integration gs).adminKeys.Nodup := by
  obtain ⟨hmembers, hadmins⟩ := history_listed_once hhistory
  have keep : ∀ a b : Ident, a ≠ b → integration.name a ≠ integration.name b :=
    fun _ _ hne heq => hne (hname heq)
  exact ⟨List.Pairwise.map _ keep hmembers, List.Pairwise.map _ keep hadmins⟩

/-! ## A group with members keeps an admin -/

/-- In every admitted chain, a roster with members has an admin. -/
theorem history_keeps_an_admin {gs : GroupState AppState}
    (hhistory : History integration C gs) :
    (roster gs.chain).members ≠ [] → (roster gs.chain).admins ≠ [] := by
  induction hhistory with
  | empty => intro h; exact absurd rfl h
  | admit _ hosted action h _ =>
    obtain ⟨hadmits, hresult⟩ := admitAction_eq_some.mp h
    have hchain := congrArg (fun r => r.1.chain) hresult
    simp only [interpret_chain] at hchain
    rw [hchain, roster_append]
    have hok := hadmits.2
    unfold membershipOk at hok
    simp only [Bool.and_eq_true] at hok
    exact Sovereign.guardOk_spec hok.1

end KelGroups
