import Reactivegas.Fixtures
import Reactivegas.Invariants

/-!
# What the production step requires of the app-decided events

`Reactivegas.Composition.route` says which producer decides an event; this
module states what the production step `Reactivegas.apply` actually requires of
the vote producer for the three app-decided events. Each applied
`grantPermission`, `denyPermission` and `backdonate` spent an unspent
authorization for its exact target under its exact verdict, so without one the
step refuses; and every unspent authorization of a production history is
backed by a closure record its own vote fold appended. Spending is proved over
arbitrary aggregates; provenance over `ProductionHistory`, because an
aggregate built any other way — carrying a planted authorization, say — is not
a production history.

Status: enforced: PROVED-IN-MODEL, as for the classifier.
-/

namespace Reactivegas.Composition

open Reactivegas
open KelGroups.Sovereign (Action Assumptions Ident Payload concrete)

/-! ### Installing answers -/

theorem mem_of_mem_supersede {l : List LiveAuth} {m : LiveAuth × Bool} {x : LiveAuth}
    (h : x ∈ supersede l m) : x ∈ l ∨ x = m.1 := by
  unfold supersede at h
  split at h
  · rcases List.mem_append.mp h with h | h
    · exact Or.inl (List.mem_filter.mp h).1
    · exact Or.inr (List.mem_singleton.mp h)
  · exact Or.inl h

theorem mem_of_mem_foldl_supersede :
    ∀ {ms : List (LiveAuth × Bool)} {l : List LiveAuth} {x : LiveAuth},
      x ∈ ms.foldl supersede l → x ∈ l ∨ ∃ m ∈ ms, m.1 = x
  | [], _, _, h => Or.inl h
  | m :: ms, l, x, h => by
    rcases mem_of_mem_foldl_supersede (ms := ms) (l := supersede l m) h with h | h
    · rcases mem_of_mem_supersede h with h | h
      · exact Or.inl h
      · exact Or.inr ⟨m, List.mem_cons_self, h.symm⟩
    · obtain ⟨m', hm', h⟩ := h
      exact Or.inr ⟨m', List.mem_cons_of_mem _ hm', h⟩

/-- Installing an answer about another thing leaves what is held about `t`. -/
theorem about_supersede_other {l : List LiveAuth} {m : LiveAuth × Bool}
    {t : EconomicTarget} (hm : m.1.target ≠ t) :
    (supersede l m).filter (fun a => decide (a.target = t))
      = l.filter (fun a => decide (a.target = t)) := by
  unfold supersede
  split
  · rw [List.filter_append, List.filter_filter]
    have hm' : [m.1].filter (fun a => decide (a.target = t)) = [] := by
      simp [hm]
    rw [hm', List.append_nil]
    apply List.filter_congr
    intro a _
    by_cases hat : a.target = t
    · have : t ≠ m.1.target := fun h => hm h.symm
      simp [hat, this]
    · simp [hat]
  · rfl

/-- An answer about `t` that the votes decided, or that finds nothing held about
`t`, is what is held about it afterwards. -/
theorem about_supersede_installs {l : List LiveAuth} {m : LiveAuth × Bool}
    {t : EconomicTarget} (hm : m.1.target = t)
    (h : m.2 = true ∨ l.filter (fun a => decide (a.target = t)) = []) :
    (supersede l m).filter (fun a => decide (a.target = t)) = [m.1] := by
  have hcond : (m.2 || !l.any (fun b => decide (b.target = m.1.target))) = true := by
    rcases h with h | h
    · simp [h]
    · have : l.any (fun b => decide (b.target = m.1.target)) = false := by
        rw [List.any_eq_false]
        intro a ha
        rw [hm]
        exact (List.filter_eq_nil_iff.mp h) a ha
      simp [this]
  have hnone : (l.filter (fun b => decide (b.target ≠ m.1.target))).filter
      (fun a => decide (a.target = t)) = [] := by
    rw [List.filter_eq_nil_iff]
    intro a ha hat
    have hne := of_decide_eq_true (List.mem_filter.mp ha).2
    exact hne (by rw [of_decide_eq_true hat, hm])
  rw [supersede, if_pos hcond, List.filter_append, hnone]
  simp [hm]

/-- An answer nobody voted on leaves what is already held about its thing. -/
theorem supersede_undecided_held {l : List LiveAuth} {m : LiveAuth × Bool}
    {t : EconomicTarget} (hm : m.1.target = t) (hu : m.2 = false)
    (h : l.filter (fun a => decide (a.target = t)) ≠ []) :
    supersede l m = l := by
  have hany : l.any (fun b => decide (b.target = m.1.target)) = true := by
    obtain ⟨a, ha⟩ := List.exists_mem_of_ne_nil _ h
    obtain ⟨ha, hat⟩ := List.mem_filter.mp ha
    exact List.any_eq_true.mpr ⟨a, ha, by rw [hm]; exact hat⟩
  unfold supersede
  rw [hu, hany]
  rfl

/-- What is held about one thing after new answers are installed: the last one
about it that the votes decided; when they decided none, what was held before;
and when nothing was held, the first new one about it. -/
theorem about_foldl_supersede (t : EconomicTarget) :
    ∀ (ms : List (LiveAuth × Bool)) (l : List LiveAuth),
      (ms.foldl supersede l).filter (fun a => decide (a.target = t))
        = match (ms.filter (fun m => decide (m.1.target = t) && m.2)).getLast? with
          | some m => [m.1]
          | none =>
            if l.filter (fun a => decide (a.target = t)) = [] then
              (((ms.filter (fun m => decide (m.1.target = t))).head?).map
                Prod.fst).toList
            else l.filter (fun a => decide (a.target = t))
  | [], l => by
    simp only [List.foldl_nil, List.filter_nil, List.getLast?_nil, List.head?_nil,
      Option.map_none, Option.toList_none]
    split
    · next h => exact h
    · rfl
  | m :: ms, l => by
    rw [List.foldl_cons, about_foldl_supersede t ms]
    by_cases hm : m.1.target = t
    · by_cases hd : m.2 = true
      · rw [about_supersede_installs hm (Or.inl hd),
          List.filter_cons_of_pos (p := fun m : LiveAuth × Bool => decide (m.1.target = t) && m.2)
            (by simp [hm, hd]), List.getLast?_cons]
        cases (ms.filter (fun m => decide (m.1.target = t) && m.2)).getLast? <;> simp
      · have hu : m.2 = false := Bool.eq_false_iff.mpr hd
        rw [List.filter_cons_of_neg (p := fun m : LiveAuth × Bool => decide (m.1.target = t) && m.2)
          (by simp [hu])]
        by_cases hl : l.filter (fun a => decide (a.target = t)) = []
        · rw [about_supersede_installs hm (Or.inr hl),
            List.filter_cons_of_pos (p := fun m : LiveAuth × Bool => decide (m.1.target = t))
              (by simpa using hm)]
          cases (ms.filter (fun m => decide (m.1.target = t) && m.2)).getLast? <;>
            simp [hl]
        · rw [supersede_undecided_held hm hu hl]
          cases (ms.filter (fun m => decide (m.1.target = t) && m.2)).getLast? <;>
            simp [hl]
    · rw [about_supersede_other hm,
        List.filter_cons_of_neg (p := fun m : LiveAuth × Bool => decide (m.1.target = t) && m.2)
          (by simp [hm]),
        List.filter_cons_of_neg (p := fun m : LiveAuth × Bool => decide (m.1.target = t))
          (by simpa using hm)]

/-- **The answer held about a thing is that of the last question the votes
decided.** After a vote step, what is held about a thing is the answer of the
last question about it that the step's votes decided. When they decided none,
what was held stays: a question withdrawn, or left by an asker who goes, takes
nothing back. Only when nothing was held does such a closure leave its own. -/
theorem syncAuth_about (s : State) (votes : KelGroups.Vote.VoteState)
    (t : EconomicTarget) :
    (syncAuth s votes).live.filter (fun a => decide (a.target = t))
      = match ((mintedBy s votes).filter
            (fun m => decide (m.1.target = t) && m.2)).getLast? with
        | some m => [m.1]
        | none =>
          if s.live.filter (fun a => decide (a.target = t)) = [] then
            ((((mintedBy s votes).filter
              (fun m => decide (m.1.target = t))).head?).map Prod.fst).toList
          else s.live.filter (fun a => decide (a.target = t)) :=
  about_foldl_supersede t _ _

/-- One spend: the authorization removed is the one the event names. -/
theorem pullLive_spec {target : EconomicTarget} {verdict : KelGroups.Vote.Verdict} :
    ∀ {l : List LiveAuth} {a : LiveAuth} {rest : List LiveAuth},
      pullLive target verdict l = some (a, rest) →
        a.target = target ∧ a.verdict = verdict ∧ l.Perm (a :: rest)
  | [], _, _, h => by simp [pullLive] at h
  | x :: xs, a, rest, h => by
    unfold pullLive at h
    split at h
    · next hx =>
      simp only [Option.some.injEq, Prod.mk.injEq] at h
      obtain ⟨rfl, rfl⟩ := h
      exact ⟨hx.1, hx.2, List.Perm.refl _⟩
    · split at h
      · next hit rest' hrec =>
        simp only [Option.some.injEq, Prod.mk.injEq] at h
        obtain ⟨rfl, rfl⟩ := h
        obtain ⟨h1, h2, hp⟩ := pullLive_spec hrec
        exact ⟨h1, h2, (hp.cons x).trans (List.Perm.swap hit x rest')⟩
      · cases h

/-- The economic core never writes the authorization or vote payload. -/
theorem step_auth_frame {view : KelGroups.GroupView} {s s' : State}
    {signer : KelGroups.Key} {e : AppEvent} {auth : BackdonateAuth}
    (h : step view s signer e auth = some s') :
    s'.live = s.live ∧ s'.votes = s.votes ∧ s'.bindings = s.bindings := by
  cases e <;> simp only [step] at h
  case openQuestion | cast | renounce | openBound => cases h
  case openPurchase | deposit | withdraw | transferCassa | donate | backdonate =>
    split at h
    · obtain rfl := Option.some.inj h
      exact ⟨rfl, rfl, rfl⟩
    · cases h
  case grantPermission | denyPermission | pledge | closePurchase | failPurchase =>
    obtain ⟨⟨_, _⟩, _, h⟩ := option_bind_inv h
    obtain ⟨_, _, h⟩ := option_bind_inv h
    obtain rfl := Option.some.inj h
    exact ⟨rfl, rfl, rfl⟩
  case acceptPledge | refusePledge =>
    obtain ⟨⟨_, _⟩, _, h⟩ := option_bind_inv h
    obtain ⟨⟨_, _⟩, _, h⟩ := option_bind_inv h
    obtain ⟨_, _, h⟩ := option_bind_inv h
    obtain rfl := Option.some.inj h
    exact ⟨rfl, rfl, rfl⟩
  case correctPledge =>
    obtain ⟨⟨_, _⟩, _, h⟩ := option_bind_inv h
    split at h
    · obtain ⟨_, _, h⟩ := option_bind_inv h
      obtain rfl := Option.some.inj h
      exact ⟨rfl, rfl, rfl⟩
    · obtain ⟨⟨_, _⟩, _, h⟩ := option_bind_inv h
      obtain ⟨_, _, h⟩ := option_bind_inv h
      obtain rfl := Option.some.inj h
      exact ⟨rfl, rfl, rfl⟩

section

variable {name : Ident → KelGroups.Key}
  {auth : BackdonateAuth} {C : Assumptions} {skew now : Nat}
  {hosted : Ident → Bool}
  {gs next : KelGroups.GroupState State} {action : Action}

/-- What an action brings to the group: what fell due before it, the view its
signer acts in, and what it causes. -/
abbrev brought (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (gs : KelGroups.GroupState State)
    (action : Action) : KelGroups.Sovereign.Stepped :=
  KelGroups.stepped (integration name auth C skew) gs.chain action

/-- The state an action's application event meets: the money told everything
that fell due before it. -/
abbrev met (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (gs : KelGroups.GroupState State)
    (action : Action) : State :=
  KelGroups.told (integration name auth C skew)
    (brought name auth C skew gs action).passed gs.appFold

/-- The money told what the action itself causes. -/
abbrev afterCaused (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (gs : KelGroups.GroupState State)
    (action : Action) (applied : State) : State :=
  KelGroups.told (integration name auth C skew)
    (brought name auth C skew gs action).caused applied

/-- An applied application event is the pruned result of the app fold on the
event its data spells, run on the state the action meets; what the action
causes is told afterwards. -/
theorem apply_app_ok {data : Nat}
    (h : apply name auth C skew hosted now gs action = some (next, .applied))
    (hdata : action.payload = .app data) :
    ∃ e s', decodeEvent data = some e
      ∧ appFoldCore auth (brought name auth C skew gs action).threshold
          (name action.signer)
          (KelGroups.keyedView name (brought name auth C skew gs action).view)
          (met name auth C skew gs action) e = .ok s'
      ∧ next.appFold = afterCaused name auth C skew gs action (pruneAuth s') := by
  obtain ⟨-, hr⟩ := KelGroups.admitAction_eq_some.mp h
  unfold KelGroups.interpret at hr
  dsimp only at hr
  simp only [hdata] at hr
  split at hr
  · simp at hr
  · next e hdec =>
    split at hr
    · next state hfold =>
      simp only [KelGroups.offer, integration, appFold] at hfold
      split at hfold
      · next s' hcore =>
        simp only [Except.ok.injEq] at hfold
        subst hfold
        simp only [Prod.mk.injEq, and_true] at hr
        subst hr
        exact ⟨e, s', hdec, hcore, rfl⟩
      · cases hfold
    · simp at hr

theorem pruneAuth_live_sublist (s : State) : (pruneAuth s).live.Sublist s.live :=
  List.filter_sublist

theorem ofOption_ok {o : Option State} {s : State} (h : ofOption o = .ok s) :
    o = some s := by
  cases o with
  | none => cases h
  | some x =>
    simp only [ofOption, Except.ok.injEq] at h
    rw [h]

/-- A spend-then-effect success removed one authorization for exactly that
target and verdict, and the effect ran on the remainder. -/
theorem spendThen_ok {target : EconomicTarget} {verdict : KelGroups.Vote.Verdict}
    {s s' : State} {effect : State → Option State}
    (h : spendThen target verdict s effect = .ok s') :
    ∃ a rest, pullLive target verdict s.live = some (a, rest)
      ∧ effect { s with live := rest } = some s' := by
  unfold spendThen at h
  split at h
  · cases h
  · next a rest hpull =>
    split at h
    · next s'' heff =>
      simp only [Except.ok.injEq] at h
      subst h
      exact ⟨a, rest, hpull, heff⟩
    · cases h

/-- **Permission, positive.** A root success on `grantPermission c` spent an
unspent positive authorization bound to collection `c`; what remains unspent
is drawn from the rest. With none, the root refuses. -/
theorem apply_grant_spends {data : Nat} {c : CollId}
    (h : apply name auth C skew hosted now gs action = some (next, .applied))
    (hdata : action.payload = .app data)
    (hevent : decodeEvent data = some (.grantPermission c)) :
    ∃ a rest applied, pullLive (.permission c) .positive
        (met name auth C skew gs action).live = some (a, rest)
      ∧ applied.live.Sublist rest
      ∧ next.appFold = afterCaused name auth C skew gs action applied := by
  obtain ⟨e, s', hdec, hcore, hr⟩ := apply_app_ok h hdata
  obtain rfl : e = .grantPermission c := Option.some.inj (hdec.symm.trans hevent)
  simp only [appFoldCore] at hcore
  obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok hcore
  refine ⟨a, rest, pruneAuth s', hpull, ?_, hr⟩
  have hframe := (step_auth_frame heff).1
  refine (pruneAuth_live_sublist s').trans ?_
  rw [hframe]
  exact List.Sublist.refl _

/-- **Backdonation.** An applied `backdonate w` spent an unspent positive
authorization bound to the share `w` itself. -/
theorem apply_backdonate_spends {data : Nat} {w : Int}
    (h : apply name auth C skew hosted now gs action = some (next, .applied))
    (hdata : action.payload = .app data)
    (hevent : decodeEvent data = some (.backdonate w)) :
    ∃ a rest applied, pullLive (.backdonation w) .positive
        (met name auth C skew gs action).live = some (a, rest)
      ∧ applied.live.Sublist rest
      ∧ next.appFold = afterCaused name auth C skew gs action applied := by
  obtain ⟨e, s', hdec, hcore, hr⟩ := apply_app_ok h hdata
  obtain rfl : e = .backdonate w := Option.some.inj (hdec.symm.trans hevent)
  simp only [appFoldCore] at hcore
  obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok hcore
  refine ⟨a, rest, pruneAuth s', hpull, ?_, hr⟩
  have hframe := (step_auth_frame heff).1
  refine (pruneAuth_live_sublist s').trans ?_
  rw [hframe]
  exact List.Sublist.refl _

/-- The negative continuation spends a negative authorization for `c` and
refunds every accepted and pending pledge of `c`. -/
theorem denyByClosure_spec {s s' : State} {c : CollId}
    (h : denyByClosure s c = some s') :
    ∃ a rest col cs,
      pullLive (.permission c) .negative s.live = some (a, rest)
        ∧ pullCollection c s.collections = some (col, cs)
        ∧ s' = { s with
            live := rest
            conti := refundAll s.conti (col.accepted ++ col.pending)
            collections := cs } := by
  unfold denyByClosure at h
  split at h
  · cases h
  · next a rest hpull =>
    split at h
    · cases h
    · next col cs hcol =>
      simp only [Option.some.injEq] at h
      exact ⟨a, rest, col, cs, hpull, hcol, h.symm⟩

/-- **Permission, negative.** A root success on `denyPermission c` spent an
unspent negative authorization bound to collection `c`. -/
theorem apply_deny_spends {data : Nat} {c : CollId}
    (h : apply name auth C skew hosted now gs action = some (next, .applied))
    (hdata : action.payload = .app data)
    (hevent : decodeEvent data = some (.denyPermission c)) :
    ∃ a rest applied, pullLive (.permission c) .negative
        (met name auth C skew gs action).live = some (a, rest)
      ∧ applied.live.Sublist rest
      ∧ next.appFold = afterCaused name auth C skew gs action applied := by
  obtain ⟨e, s', hdec, hcore, hr⟩ := apply_app_ok h hdata
  obtain rfl : e = .denyPermission c := Option.some.inj (hdec.symm.trans hevent)
  simp only [appFoldCore] at hcore
  split at hcore
  · obtain ⟨a, rest, col, cs, hpull, _, hs⟩ := denyByClosure_spec (ofOption_ok hcore)
    refine ⟨a, rest, pruneAuth s', hpull, ?_, hr⟩
    rw [hs]
    exact pruneAuth_live_sublist _
  · cases hcore

end

/-! ### Provenance over production histories -/

/-- Every unspent authorization is backed by a closure record with its id and
verdict in the payload's own closure log. -/
def liveBacked (s : State) : Bool :=
  s.live.all (fun a => s.votes.closed.any
    (fun r => decide (r.questionId = a.questionId ∧ r.verdict = a.verdict)))

theorem liveBacked_iff (s : State) :
    liveBacked s = true ↔
      ∀ a ∈ s.live, ∃ r ∈ s.votes.closed,
        r.questionId = a.questionId ∧ r.verdict = a.verdict := by
  simp [liveBacked, List.all_eq_true, List.any_eq_true]

 /-! The `authStep_*` lemmas below share one conclusion, written out in each
statement: a payload step from `s` to `t` that keeps every closure record of
`s`, and whose unspent authorizations are those of `s` or are backed by a
record of `t` with the same question id and verdict. -/

theorem authStep_refl (s : State) : ((∀ r ∈ s.votes.closed, r ∈ s.votes.closed)
      ∧ ∀ a ∈ s.live, a ∈ s.live ∨
        ∃ r ∈ s.votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict) :=
  ⟨fun _ h => h, fun _ h => Or.inl h⟩

theorem authStep_trans {s t u : State} (h1 : ((∀ r ∈ s.votes.closed, r ∈ t.votes.closed)
      ∧ ∀ a ∈ t.live, a ∈ s.live ∨
        ∃ r ∈ t.votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict))
    (h2 : ((∀ r ∈ t.votes.closed, r ∈ u.votes.closed)
      ∧ ∀ a ∈ u.live, a ∈ t.live ∨
        ∃ r ∈ u.votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict)) :
    ((∀ r ∈ s.votes.closed, r ∈ u.votes.closed)
      ∧ ∀ a ∈ u.live, a ∈ s.live ∨
        ∃ r ∈ u.votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict) := by
  refine ⟨fun r hr => h2.1 r (h1.1 r hr), fun a ha => ?_⟩
  rcases h2.2 a ha with hat | hback
  · rcases h1.2 a hat with has | ⟨r, hr, hq, hv⟩
    · exact Or.inl has
    · exact Or.inr ⟨r, h2.1 r hr, hq, hv⟩
  · exact Or.inr hback

theorem liveBacked_of_authStep {s t : State}
    (h : ((∀ r ∈ s.votes.closed, r ∈ t.votes.closed)
      ∧ ∀ a ∈ t.live, a ∈ s.live ∨
        ∃ r ∈ t.votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict))
    (hs : liveBacked s = true) : liveBacked t = true := by
  rw [liveBacked_iff] at hs ⊢
  intro a ha
  rcases h.2 a ha with has | hback
  · obtain ⟨r, hr, hq, hv⟩ := hs a has
    exact ⟨r, h.1 r hr, hq, hv⟩
  · exact hback

/-- Same closure log, unspent authorizations drawn from the old ones. -/
theorem authStep_of_frame {s t : State} (hv : t.votes = s.votes)
    (hl : ∀ a ∈ t.live, a ∈ s.live) : ((∀ r ∈ s.votes.closed, r ∈ t.votes.closed)
      ∧ ∀ a ∈ t.live, a ∈ s.live ∨
        ∃ r ∈ t.votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict) :=
  ⟨fun r hr => hv ▸ hr, fun a ha => Or.inl (hl a ha)⟩

theorem authStep_prune (s : State) : ((∀ r ∈ s.votes.closed, r ∈ (pruneAuth s).votes.closed)
      ∧ ∀ a ∈ (pruneAuth s).live, a ∈ s.live ∨
        ∃ r ∈ (pruneAuth s).votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict) :=
  authStep_of_frame rfl (fun _ ha => (List.mem_filter.mp ha).1)

theorem authStep_step {view : KelGroups.GroupView} {s s' : State}
    {signer : KelGroups.Key} {e : AppEvent} {auth : BackdonateAuth}
    (h : step view s signer e auth = some s') : ((∀ r ∈ s.votes.closed, r ∈ (s').votes.closed)
      ∧ ∀ a ∈ (s').live, a ∈ s.live ∨
        ∃ r ∈ (s').votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict) := by
  obtain ⟨hl, hv, _⟩ := step_auth_frame h
  exact authStep_of_frame hv (fun a ha => hl ▸ ha)

/-- Minting backs every new authorization by a record of the vote step's own
log, provided that log kept every old record. -/
theorem authStep_syncAuth {s : State} {votes : KelGroups.Vote.VoteState}
    (hkeep : ∀ r ∈ s.votes.closed, r ∈ votes.closed) :
    ((∀ r ∈ s.votes.closed, r ∈ (syncAuth s votes).votes.closed)
      ∧ ∀ a ∈ (syncAuth s votes).live, a ∈ s.live ∨
        ∃ r ∈ (syncAuth s votes).votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict) := by
  refine ⟨hkeep, fun a ha => ?_⟩
  rcases mem_of_mem_foldl_supersede ha with hold | ⟨m, hnew, hma⟩
  · exact Or.inl hold
  · right
    simp only [mintedBy] at hnew
    obtain ⟨r, hr, hmap⟩ := List.mem_filterMap.mp hnew
    obtain ⟨target, _, hrec⟩ := Option.map_eq_some_iff.mp hmap
    subst hrec
    subst hma
    exact ⟨r, (List.mem_filter.mp hr).1, rfl, rfl⟩

theorem effectedState_keeps_closed (gs : KelGroups.Vote.VoteState)
    (signer : KelGroups.Key) (ev : KelGroups.Vote.VoteEvent) :
    ∀ r ∈ gs.closed, r ∈ (KelGroups.Vote.effectedState gs signer ev).closed := by
  intro r hr
  cases ev with
  | openQuestion qid kind =>
    simp only [KelGroups.Vote.effectedState]
    split <;> exact hr
  | cast qid ballot =>
    simp only [KelGroups.Vote.effectedState]
    split <;> exact hr
  | renounce qid =>
    simp only [KelGroups.Vote.effectedState]
    split
    · exact List.mem_append_left _ hr
    · exact hr

theorem sweepClosures_keeps_closed (θ : KelGroups.Vote.Threshold)
    (view : KelGroups.GroupView) (gs : KelGroups.Vote.VoteState) :
    ∀ r ∈ gs.closed, r ∈ (KelGroups.Vote.sweepClosures θ view gs).closed :=
  fun _ hr => List.mem_append_left _ hr

theorem closeProposerQuestions_keeps_closed (key : KelGroups.Key)
    (gs : KelGroups.Vote.VoteState) :
    ∀ r ∈ gs.closed, r ∈ (KelGroups.Vote.closeProposerQuestions key gs).closed :=
  fun _ hr => List.mem_append_left _ hr

theorem departedVotes_keeps_closed (change : KelGroups.BaseChange)
    (pre : KelGroups.GroupView) (gs : KelGroups.Vote.VoteState) :
    ∀ r ∈ gs.closed, r ∈ (departedVotes change pre gs).closed := by
  have hquiet : ∀ key, ∀ r ∈ gs.closed, r ∈ (quietVotes key pre gs).closed := by
    intro key r hr
    unfold quietVotes
    split <;> exact hr
  intro r hr
  cases change <;> simp only [departedVotes]
  case memberRemoved key =>
    exact closeProposerQuestions_keeps_closed key _ r (hquiet key r hr)
  case adminRevoked key => exact hquiet key r hr
  all_goals exact hr

theorem authStep_voteApply {θ : KelGroups.Vote.Threshold} {view : KelGroups.GroupView}
    {s s' : State} {signer : KelGroups.Key} {ev : KelGroups.Vote.VoteEvent}
    (h : voteApply θ view s signer ev = .ok s') : ((∀ r ∈ s.votes.closed, r ∈ (s').votes.closed)
      ∧ ∀ a ∈ (s').live, a ∈ s.live ∨
        ∃ r ∈ (s').votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict) := by
  unfold voteApply at h
  split at h
  · cases h
  · next votes hvotes =>
    simp only [Except.ok.injEq] at h
    subst h
    apply authStep_syncAuth
    unfold KelGroups.Vote.applyVoteEventChecked at hvotes
    split at hvotes
    · exact Except.noConfusion hvotes
    · simp only [Except.ok.injEq] at hvotes
      subst hvotes
      exact fun r hr => sweepClosures_keeps_closed _ _ _ r
        (effectedState_keeps_closed _ _ _ r hr)

theorem authStep_appFoldCore {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State}
    {e : AppEvent} (h : appFoldCore auth threshold signer view s e = .ok s') :
    ((∀ r ∈ s.votes.closed, r ∈ (s').votes.closed)
      ∧ ∀ a ∈ (s').live, a ∈ s.live ∨
        ∃ r ∈ (s').votes.closed, r.questionId = a.questionId ∧ r.verdict = a.verdict) := by
  cases e with
  | openQuestion qid kind => exact authStep_voteApply h
  | cast qid ballot => exact authStep_voteApply h
  | renounce qid => exact authStep_voteApply h
  | openBound qid kind target =>
    simp only [appFoldCore] at h
    split at h
    · refine authStep_trans ?_ (authStep_voteApply h)
      exact authStep_of_frame rfl (fun _ ha => ha)
    · cases h
  | grantPermission c =>
    simp only [appFoldCore] at h
    obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok h
    refine authStep_trans ?_ (authStep_step heff)
    exact authStep_of_frame rfl (fun x hx => (pullLive_spec hpull).2.2.mem_iff.mpr
      (List.mem_cons_of_mem _ hx))
  | backdonate w =>
    simp only [appFoldCore] at h
    obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok h
    refine authStep_trans ?_ (authStep_step heff)
    exact authStep_of_frame rfl (fun x hx => (pullLive_spec hpull).2.2.mem_iff.mpr
      (List.mem_cons_of_mem _ hx))
  | denyPermission c =>
    simp only [appFoldCore] at h
    split at h
    · obtain ⟨a, rest, col, cs, hpull, _, hs⟩ := denyByClosure_spec (ofOption_ok h)
      subst hs
      exact authStep_of_frame rfl (fun x hx => ((pullLive_spec hpull).2.2.mem_iff.mpr
        (List.mem_cons_of_mem _ hx)))
    · cases h
  | openPurchase _ | deposit _ _ | withdraw _ _ | transferCassa _ _ | donate _
  | pledge _ _ _ | acceptPledge _ _ | refusePledge _ _ | correctPledge _ _ _
  | closePurchase _ | failPurchase _ =>
    simp only [appFoldCore] at h
    exact authStep_step (ofOption_ok h)

theorem economicCleanup_frame (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView) (s : State) :
    (economicCleanup change pre post s).live = s.live
      ∧ (economicCleanup change pre post s).votes = s.votes := by
  cases change <;> simp only [economicCleanup]
  case memberRemoved => split <;> exact ⟨rfl, rfl⟩
  case adminRevoked => split <;> exact ⟨rfl, rfl⟩
  all_goals exact ⟨trivial, trivial⟩

theorem authStep_baseHook (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView) (threshold : KelGroups.Sovereign.ThresholdRule)
    (s : State) :
    ((∀ r ∈ s.votes.closed,
        r ∈ (baseHook change pre post threshold s).votes.closed)
      ∧ ∀ a ∈ (baseHook change pre post threshold s).live, a ∈ s.live ∨
        ∃ r ∈ (baseHook change pre post threshold s).votes.closed,
          r.questionId = a.questionId ∧ r.verdict = a.verdict) := by
  obtain ⟨hl, hv⟩ := economicCleanup_frame change pre post s
  unfold baseHook
  refine authStep_trans (authStep_of_frame hv (fun a ha => hl ▸ ha))
    (authStep_trans (authStep_syncAuth ?_) (authStep_prune _))
  intro r hr
  rw [hv] at hr
  apply sweepClosures_keeps_closed
  exact departedVotes_keeps_closed change pre _ r hr

theorem authStep_told (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (happenings : List KelGroups.Sovereign.Happening)
    (s : State) :
    ((∀ r ∈ s.votes.closed, r ∈ (KelGroups.told
        (integration name auth C skew) happenings s).votes.closed)
      ∧ ∀ a ∈ (KelGroups.told (integration name auth C skew) happenings s).live,
        a ∈ s.live ∨ ∃ r ∈ (KelGroups.told
          (integration name auth C skew) happenings s).votes.closed,
          r.questionId = a.questionId ∧ r.verdict = a.verdict) := by
  induction happenings generalizing s with
  | nil => exact authStep_refl s
  | cons happening rest ih =>
    exact authStep_trans (authStep_baseHook _ _ _ _ s) (ih _)

/-- The production step changes the app state only through the money consequences
of what happened and, for a recorded event, the app fold between them. -/
theorem apply_payload_cases {name : Ident → KelGroups.Key}
    {auth : BackdonateAuth} {C : Assumptions} {skew now : Nat}
    {hosted : Ident → Bool} {gs next : KelGroups.GroupState State}
    {action : Action} {out : KelGroups.Outcome StepError}
    (h : apply name auth C skew hosted now gs action = some (next, out)) :
    next.appFold = afterCaused name auth C skew gs action
        (met name auth C skew gs action)
      ∨ (∃ signer threshold view e applied,
          appFold auth threshold signer view (met name auth C skew gs action) e
            = .ok applied
          ∧ next.appFold = afterCaused name auth C skew gs action applied) := by
  obtain ⟨-, hr⟩ := KelGroups.admitAction_eq_some.mp h
  by_cases hdata : ∃ data, action.payload = .app data
  · obtain ⟨data, hdata⟩ := hdata
    unfold KelGroups.interpret at hr
    dsimp only at hr
    simp only [hdata] at hr
    split at hr
    · simp only [Prod.mk.injEq] at hr
      exact Or.inl (by rw [hr.1])
    · next e hdec =>
      split at hr
      · next state hfold =>
        simp only [Prod.mk.injEq] at hr
        exact Or.inr ⟨_, _, _, _, state, hfold, by rw [hr.1]⟩
      · simp only [Prod.mk.injEq] at hr
        exact Or.inl (by rw [hr.1])
  · rw [KelGroups.action_runs_hooks (integration := integration name auth C skew) gs action
      (fun data hd => hdata ⟨data, hd⟩)] at hr
    simp only [Prod.mk.injEq] at hr
    refine Or.inl ?_
    rw [hr.1]
    simp [afterCaused, met, brought, KelGroups.told, List.foldl_append]

theorem authStep_apply {name : Ident → KelGroups.Key}
    {auth : BackdonateAuth} {C : Assumptions} {skew now : Nat}
    {hosted : Ident → Bool} {gs next : KelGroups.GroupState State}
    {action : Action} {out : KelGroups.Outcome StepError}
    (h : apply name auth C skew hosted now gs action = some (next, out)) :
    ((∀ r ∈ gs.appFold.votes.closed, r ∈ next.appFold.votes.closed)
      ∧ ∀ a ∈ next.appFold.live, a ∈ gs.appFold.live ∨
        ∃ r ∈ next.appFold.votes.closed,
          r.questionId = a.questionId ∧ r.verdict = a.verdict) := by
  have hmet := authStep_told name auth C skew
    (brought name auth C skew gs action).passed gs.appFold
  rcases apply_payload_cases h with heq | ⟨signer, threshold, view, e, applied,
    hfold, heq⟩
  · rw [heq]
    exact authStep_trans hmet (authStep_told _ _ _ _ _ _)
  · simp only [appFold] at hfold
    split at hfold
    · next s' hcore =>
      simp only [Except.ok.injEq] at hfold
      rw [heq, ← hfold]
      exact authStep_trans hmet (authStep_trans
        (authStep_trans (authStep_appFoldCore hcore) (authStep_prune s'))
        (authStep_told _ _ _ _ _ _))
    · cases hfold

/-- **Provenance.** In every production history each unspent authorization is
backed by a closure record, with its question id and verdict, that the history's
own vote fold appended: the empty chain's state holds no closure record, binding
or authorization, and only the vote step and the consequences append records. -/
theorem liveBacked_of_history {name : Ident → KelGroups.Key}
    {auth : BackdonateAuth} {C : Assumptions} {skew : Nat}
    {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) :
    liveBacked gs.appFold = true := by
  induction h with
  | empty => rfl
  | admit _ hosted now action happ ih =>
    exact liveBacked_of_authStep (authStep_apply happ) ih

/-! ### One unused answer per thing, the one closed last

A thing is what a question was opened about: the permission of one purchase, or
an equal share of one amount. `syncAuth` is the only place an answer is
installed. -/

/-- At most one unused answer is held about each thing. -/
local macro "OneAnswer " s:term:max : term =>
  `(∀ t, ((($s).live).filter (fun a => decide (a.target = t))).length ≤ 1)

theorem oneAnswer_of_sublist {s t : State} (hl : t.live.Sublist s.live)
    (hs : OneAnswer s) : OneAnswer t :=
  fun target => Nat.le_trans (hl.filter _).length_le (hs target)

theorem oneAnswer_syncAuth {s : State} (votes : KelGroups.Vote.VoteState)
    (hs : OneAnswer s) : OneAnswer (syncAuth s votes) := by
  intro t
  rw [syncAuth_about]
  split
  · exact Nat.le_refl 1
  · split
    · cases ((mintedBy s votes).filter (fun m => decide (m.1.target = t))).head?
        <;> simp
    · exact hs t

theorem oneAnswer_spend {s : State} {target : EconomicTarget}
    {verdict : KelGroups.Vote.Verdict} {hit : LiveAuth} {rest : List LiveAuth}
    (h : pullLive target verdict s.live = some (hit, rest)) (hs : OneAnswer s) :
    OneAnswer ({ s with live := rest } : State) := by
  intro t
  have hlen := ((pullLive_spec h).2.2.filter
    (fun a => decide (a.target = t))).length_eq
  have := hs t
  rw [hlen, List.filter_cons] at this
  show (rest.filter _).length ≤ 1
  split at this
  · exact Nat.le_of_succ_le this
  · exact this

theorem oneAnswer_appFoldCore {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State} {e : AppEvent}
    (h : appFoldCore auth threshold signer view s e = .ok s')
    (hs : OneAnswer s) : OneAnswer s' := by
  have hvote : ∀ {s₀ : State} {ev : KelGroups.Vote.VoteEvent},
      voteApply threshold.count view s₀ signer ev = .ok s' → OneAnswer s₀ →
        OneAnswer s' := by
    intro s₀ ev hv h₀
    unfold voteApply at hv
    split at hv
    · cases hv
    · simp only [Except.ok.injEq] at hv
      subst hv
      exact oneAnswer_syncAuth _ h₀
  have hframe : ∀ {s₀ s₁ : State} {signer : KelGroups.Key} {e : AppEvent}
      {auth : BackdonateAuth}, step view s₀ signer e auth = some s₁ →
      OneAnswer s₀ → OneAnswer s₁ := by
    intro s₀ s₁ signer' e' auth' hstep h₀
    rw [(step_auth_frame hstep).1]
    exact h₀
  cases e with
  | openQuestion qid kind => exact hvote h hs
  | cast qid ballot => exact hvote h hs
  | renounce qid => exact hvote h hs
  | openBound qid kind target =>
    simp only [appFoldCore] at h
    split at h
    · exact hvote h hs
    · cases h
  | grantPermission c =>
    simp only [appFoldCore] at h
    obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok h
    exact hframe heff (oneAnswer_spend hpull hs)
  | backdonate w =>
    simp only [appFoldCore] at h
    obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok h
    exact hframe heff (oneAnswer_spend hpull hs)
  | denyPermission c =>
    simp only [appFoldCore] at h
    split at h
    · obtain ⟨a, rest, col, cs, hpull, _, hsd⟩ := denyByClosure_spec (ofOption_ok h)
      subst hsd
      exact oneAnswer_spend hpull hs
    · cases h
  | openPurchase _ | deposit _ _ | withdraw _ _ | transferCassa _ _ | donate _
  | pledge _ _ _ | acceptPledge _ _ | refusePledge _ _ | correctPledge _ _ _
  | closePurchase _ | failPurchase _ =>
    simp only [appFoldCore] at h
    exact hframe (ofOption_ok h) hs

theorem oneAnswer_prune (s : State) (hs : OneAnswer s) : OneAnswer (pruneAuth s) :=
  oneAnswer_of_sublist (pruneAuth_live_sublist s) hs

theorem oneAnswer_told (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (happenings : List KelGroups.Sovereign.Happening)
    (s : State) (hs : OneAnswer s) :
    OneAnswer (KelGroups.told (integration name auth C skew) happenings s) := by
  induction happenings generalizing s with
  | nil => exact hs
  | cons happening rest ih =>
    refine ih _ (oneAnswer_prune _ (oneAnswer_syncAuth _ ?_))
    rw [(economicCleanup_frame _ _ _ _).1]
    exact hs

/-- **At most one unused answer about a thing.** In every production history,
whatever was asked and in whatever order the questions closed, at most one
unused answer is held about each permission and about each share. -/
theorem oneAnswerPerThing_of_history {name : Ident → KelGroups.Key}
    {auth : BackdonateAuth} {C : Assumptions} {skew : Nat}
    {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) : OneAnswer gs.appFold := by
  induction h with
  | empty => intro t; simp [KelGroups.emptyState, integration, State.empty]
  | @admit before after out prior hosted now action happ ih =>
    have hmet := oneAnswer_told name auth C skew
      (brought name auth C skew before action).passed _ ih
    rcases apply_payload_cases happ with heq | ⟨signer, threshold, view, e,
      applied, hfold, heq⟩
    · rw [heq]
      exact oneAnswer_told name auth C skew _ _ hmet
    · rw [heq]
      simp only [appFold] at hfold
      split at hfold
      · next s' hcore =>
        simp only [Except.ok.injEq] at hfold
        rw [← hfold]
        exact oneAnswer_told name auth C skew _ _
          (oneAnswer_prune _ (oneAnswer_appFoldCore hcore hmet))
      · cases hfold

/-! ### Authority follows its collection -/

/-- After `pruneAuth` every unspent authorization and every binding names a
target that is there. -/
theorem pruneAuth_present (s : State) :
    (∀ a ∈ (pruneAuth s).live, targetPresent (pruneAuth s) a.target = true)
      ∧ ∀ b ∈ (pruneAuth s).bindings, targetPresent (pruneAuth s) b.2 = true := by
  have hsame : targetPresent (pruneAuth s) = targetPresent s := rfl
  rw [hsame]
  exact ⟨fun _ ha => (List.mem_filter.mp ha).2, fun _ hb => (List.mem_filter.mp hb).2⟩

theorem appFold_pruned {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State} {e : AppEvent}
    (h : appFold auth threshold signer view s e = .ok s') :
    ∃ x, s' = pruneAuth x := by
  simp only [appFold] at h
  split at h
  · next x _ =>
    simp only [Except.ok.injEq] at h
    exact ⟨x, h.symm⟩
  · cases h

/- Every unspent authorization and every binding names a target that is
there. A notation, not a definition: it names no predicate. -/
local macro "TargetsPresent " s:term:max : term =>
  `((∀ a ∈ ($s).live, targetPresent $s a.target = true)
    ∧ ∀ b ∈ ($s).bindings, targetPresent $s b.2 = true)

theorem told_targetsPresent (name : Ident → KelGroups.Key)
    (auth : BackdonateAuth) (C : Assumptions) (skew : Nat)
    (happenings : List KelGroups.Sovereign.Happening) (s : State)
    (hs : TargetsPresent s) :
    TargetsPresent (KelGroups.told (integration name auth C skew)
      happenings s) := by
  induction happenings generalizing s with
  | nil => exact hs
  | cons happening rest ih =>
    exact ih _ (pruneAuth_present _)

/-- **A collection takes its authority with it.** In every production history,
every unspent authorization and every binding of a permission names a
collection that is present. Every route that removes a collection —
`closePurchase`, `failPurchase`, `denyPermission`, and the admin wind-up of a
departure or role loss — ends in `pruneAuth`, so a collection id reused later
names a new collection that inherits nothing. -/
theorem authTargetsPresent_of_history {name : Ident → KelGroups.Key}
    {auth : BackdonateAuth} {C : Assumptions} {skew : Nat}
    {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) :
    (∀ a ∈ gs.appFold.live, targetPresent gs.appFold a.target = true)
      ∧ ∀ b ∈ gs.appFold.bindings, targetPresent gs.appFold b.2 = true := by
  show TargetsPresent gs.appFold
  induction h with
  | empty => simp [KelGroups.emptyState, integration, State.empty]
  | @admit before after out prior hosted now action happ ih =>
    have hmet := told_targetsPresent name auth C skew
      (brought name auth C skew before action).passed _ ih
    rcases apply_payload_cases happ with heq | ⟨signer, threshold, view, e,
      applied, hfold, heq⟩
    · rw [heq]
      exact told_targetsPresent name auth C skew _ _ hmet
    · rw [heq]
      obtain ⟨x, hx⟩ := appFold_pruned hfold
      rw [hx]
      exact told_targetsPresent name auth C skew _ _ (pruneAuth_present x)

/-! ### The provenance antecedent is reachable -/

/-- Extend a production history by production steps; `none` as soon as one is
refused. -/
def extendHistory {name : Ident → KelGroups.Key} {auth : BackdonateAuth} :
    (gs : KelGroups.GroupState State) →
      ProductionHistory name auth concrete Fixtures.skew gs →
      List (Ident × Payload) →
        Option (Σ' g, ProductionHistory name auth concrete Fixtures.skew g)
  | gs, h, [] => some ⟨gs, h⟩
  | gs, h, (signer, payload) :: rest =>
      match happ : apply name auth concrete Fixtures.skew Fixtures.hosted
          (Fixtures.actionOf name gs signer payload).time gs
          (Fixtures.actionOf name gs signer payload) with
      | some (next, .changed) => extendHistory next (.admit h _ _ _ happ) rest
      | some (next, .applied) => extendHistory next (.admit h _ _ _ happ) rest
      | _ => none

/-- A real history: found a group, open a purchase, open a question bound to it,
and close it positively. It holds one unspent authorization. -/
def boundHistory :
    Option (Σ' g, ProductionHistory (Fixtures.names ["alice", "bob"])
      probeAuth concrete Fixtures.skew g) :=
  extendHistory Fixtures.empty KelGroups.History.empty
    (Fixtures.founding 1 [] [2] ++
      [ (1, Fixtures.app (.openPurchase 1))
      , (1, Fixtures.app (.openBound "q" .collective (.permission 1)))
      , (1, Fixtures.app (.cast "q" .assent)) ])

set_option maxRecDepth 100000 in
/-- `liveBacked_of_history` is not vacuous: a reachable history holds an
unspent authorization, and it is backed. -/
theorem boundHistory_holds_backed_authorization :
    boundHistory.map (fun p => (p.1.appFold.live.length, liveBacked p.1.appFold))
      = some (1, true) := by
  decide

#print axioms syncAuth_about
#print axioms oneAnswerPerThing_of_history
#print axioms apply_grant_spends
#print axioms apply_deny_spends
#print axioms apply_backdonate_spends
#print axioms denyByClosure_spec
#print axioms liveBacked_of_history
#print axioms authTargetsPresent_of_history
#print axioms boundHistory_holds_backed_authorization

end Reactivegas.Composition
