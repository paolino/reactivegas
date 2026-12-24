import Reactivegas.CompositionRoot

/-!
# No negative authorization for a permission is stranded

The closures a proposer's renounce or departure forces are negative closures
like any other, so they mint a negative authorization when their question was
bound to a collection's permission, and a responsabile's `denyPermission` spends
it, refunding every pledge to its owner. This module states and proves that for
the production step `Reactivegas.apply`, on top of the provenance machinery of
`Reactivegas.CompositionRoot`; it changes no production definition.

Status: enforced: PROVED-IN-MODEL.
-/

namespace Reactivegas.Composition

open Reactivegas
open KelGroups.Sovereign (Action Assumptions Ident Payload concrete)

/-! ### No stranding

Every negative closure of a question bound to collection `c` mints a negative
authorization for `c` (`syncAuth`), and nothing but spending it — an applied
`denyPermission c` — or the departure of `c` takes it away. Spending it refunds
every pledge of `c` to its owner. The statements below are about the production
step; none changes a production definition.

The binding is not kept after the closure, so the statement is about a step and
its continuation: `closesNegativeBound` names the closing step, `runHolding` the
steps after it that keep `c` and do not spend. -/

/-- The application event an action carries, if it carries one the rules read. -/
def eventOf (action : Action) : Option AppEvent :=
  match action.payload with
  | .app data => decodeEvent data
  | _ => none

/-- The bindings the vote step sees when the production step handles `event` from
payload `s`: an `openBound` adds its own binding before the vote step runs. -/
def bindingsAt (s : State) : Option AppEvent →
    List (KelGroups.Vote.QuestionId × EconomicTarget)
  | some (.openBound q _ target) => (q, target) :: s.bindings
  | _ => s.bindings

/-- A step from payload `pre` to payload `post` closed question `qid` negatively
while it was bound to the permission of collection `c`, and `c` is still present
afterwards. The question id is new to the closure log. -/
def closesNegativeBound (pre post : State) (event : Option AppEvent) (c : CollId)
    (qid : KelGroups.Vote.QuestionId) : Bool :=
  decide (∃ r ∈ post.votes.closed, r.questionId = qid ∧ r.verdict = .negative)
    && decide (∀ p ∈ pre.votes.closed, p.questionId ≠ qid)
    && decide (List.lookup qid (bindingsAt pre event) = some (.permission c))
    && targetPresent post (.permission c)

/-- Replay actions through the production step while each is admitted, none is
an applied `denyPermission c` (the spend), and collection `c` is there both when
the action meets the state and afterwards; `none` at the first step that fails
any of these. -/
def runHolding (name : Ident → KelGroups.Key) (auth : BackdonateAuth)
    (C : Assumptions) (skew : Nat) (c : CollId) :
    KelGroups.GroupState State → List ((Ident → Bool) × Nat × Action) →
      Option (KelGroups.GroupState State)
  | gs, [] => some gs
  | gs, (hosted, now, action) :: rest =>
      match apply name auth C skew hosted now gs action with
      | some (next, out) =>
          if out = .applied ∧ eventOf action = some (.denyPermission c) then none
          else if targetPresent (met name auth C skew gs action) (.permission c)
              && targetPresent next.appFold (.permission c) then
            runHolding name auth C skew c next rest
          else none
      | none => none

/-- What one owner is owed back from a collection: the sum of their accepted and
pending pledges. -/
def pledgedBy (col : Collection) (u : KelGroups.Key) : Int :=
  sumPledges ((col.accepted ++ col.pending).filter (fun p => p.user == u))

/-! #### Minting -/

theorem targetPresent_pruneAuth (s : State) (t : EconomicTarget) :
    targetPresent (pruneAuth s) t = targetPresent s t := by
  cases t <;> rfl

/-- A closure record new to the log, whose question was bound, puts its
authorization among the unspent ones. -/
theorem syncAuth_mints {s : State} {votes : KelGroups.Vote.VoteState}
    {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (hr : r ∈ votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId s.bindings = some t) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ (syncAuth s votes).live := by
  simp only [syncAuth, List.mem_append]
  right
  refine List.mem_filterMap.mpr ⟨r, List.mem_filter.mpr ⟨hr, ?_⟩, ?_⟩
  · have hno : (s.votes.closed.any fun p => p.questionId == r.questionId) = false := by
      rw [Bool.eq_false_iff]
      intro h
      obtain ⟨p, hp, hpq⟩ := List.any_eq_true.mp h
      exact hfresh p hp (beq_iff_eq.mp hpq)
    simp [hno]
  · simp [hb]

theorem pruneSync_mints {s : State} {votes : KelGroups.Vote.VoteState}
    {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (hr : r ∈ votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId s.bindings = some t)
    (hp : targetPresent (pruneAuth (syncAuth s votes)) t = true) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ (pruneAuth (syncAuth s votes)).live := by
  rw [targetPresent_pruneAuth] at hp
  exact List.mem_filter.mpr ⟨syncAuth_mints hr hfresh hb, hp⟩

theorem pruneSync_keeps {s : State} {votes : KelGroups.Vote.VoteState} {a : LiveAuth}
    (ha : a ∈ s.live)
    (hp : targetPresent (pruneAuth (syncAuth s votes)) a.target = true) :
    a ∈ (pruneAuth (syncAuth s votes)).live := by
  rw [targetPresent_pruneAuth] at hp
  exact List.mem_filter.mpr ⟨List.mem_append_left _ ha, hp⟩

theorem voteApply_mints {θ : KelGroups.Vote.Threshold} {view : KelGroups.GroupView}
    {s s' : State} {signer : KelGroups.Key} {ev : KelGroups.Vote.VoteEvent}
    {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (h : voteApply θ view s signer ev = .ok s') (hr : r ∈ s'.votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId s.bindings = some t) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ s'.live := by
  unfold voteApply at h
  split at h
  · cases h
  · next votes hvotes =>
    simp only [Except.ok.injEq] at h
    subst h
    exact syncAuth_mints hr hfresh hb

theorem voteApply_keeps_live {θ : KelGroups.Vote.Threshold} {view : KelGroups.GroupView}
    {s s' : State} {signer : KelGroups.Key} {ev : KelGroups.Vote.VoteEvent} {a : LiveAuth}
    (h : voteApply θ view s signer ev = .ok s') (ha : a ∈ s.live) : a ∈ s'.live := by
  unfold voteApply at h
  split at h
  · cases h
  · simp only [Except.ok.injEq] at h
    subst h
    exact List.mem_append_left _ ha

/-- An app event that is not a vote step leaves the vote payload as it was. -/
theorem appFoldCore_nonvote_votes {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State}
    {e : AppEvent} (h : appFoldCore auth threshold signer view s e = .ok s')
    (hq : ∀ qid kind, e ≠ .openQuestion qid kind) (hc : ∀ qid b, e ≠ .cast qid b)
    (hr : ∀ qid, e ≠ .renounce qid) (hb : ∀ qid kind t, e ≠ .openBound qid kind t) :
    s'.votes = s.votes := by
  cases e with
  | openQuestion qid kind => exact absurd rfl (hq qid kind)
  | cast qid b => exact absurd rfl (hc qid b)
  | renounce qid => exact absurd rfl (hr qid)
  | openBound qid kind t => exact absurd rfl (hb qid kind t)
  | grantPermission c =>
    simp only [appFoldCore] at h
    obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok h
    exact (step_auth_frame heff).2.1
  | backdonate w =>
    simp only [appFoldCore] at h
    obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok h
    exact (step_auth_frame heff).2.1
  | denyPermission c =>
    simp only [appFoldCore] at h
    split at h
    · obtain ⟨a, rest, col, cs, hpull, _, hs⟩ := denyByClosure_spec (ofOption_ok h)
      subst hs
      rfl
    · cases h
  | openPurchase _ | deposit _ _ | withdraw _ _ | transferCassa _ _ | donate _
  | pledge _ _ _ | acceptPledge _ _ | refusePledge _ _ | correctPledge _ _ _
  | closePurchase _ | failPurchase _ =>
    simp only [appFoldCore] at h
    exact (step_auth_frame (ofOption_ok h)).2.1

/-- The app fold mints the authorization of a bound question it closes. -/
theorem appFoldCore_mints {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State}
    {e : AppEvent} {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (h : appFoldCore auth threshold signer view s e = .ok s')
    (hr : r ∈ s'.votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId (bindingsAt s (some e)) = some t) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ s'.live := by
  by_cases hv : (∃ qid kind, e = .openQuestion qid kind) ∨ (∃ qid b, e = .cast qid b)
      ∨ (∃ qid, e = .renounce qid) ∨ (∃ qid kind t, e = .openBound qid kind t)
  · rcases hv with ⟨qid, kind, rfl⟩ | ⟨qid, b, rfl⟩ | ⟨qid, rfl⟩ | ⟨qid, kind, t', rfl⟩
    · simp only [appFoldCore] at h
      exact voteApply_mints h hr hfresh hb
    · simp only [appFoldCore] at h
      exact voteApply_mints h hr hfresh hb
    · simp only [appFoldCore] at h
      exact voteApply_mints h hr hfresh hb
    · simp only [appFoldCore] at h
      split at h
      · exact voteApply_mints h hr hfresh hb
      · cases h
  · simp only [not_or, not_exists] at hv
    obtain ⟨hq, hc, hrn, hbd⟩ := hv
    have hsame := appFoldCore_nonvote_votes h
      (fun qid kind hh => hq qid kind hh) (fun qid b hh => hc qid b hh)
      (fun qid hh => hrn qid hh) (fun qid kind t' hh => hbd qid kind t' hh)
    rw [hsame] at hr
    exact absurd rfl (hfresh r hr)

theorem economicCleanup_bindings (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView) (s : State) :
    (economicCleanup change pre post s).bindings = s.bindings := by
  cases change <;> simp only [economicCleanup]
  case memberRemoved => split <;> rfl
  case adminRevoked => split <;> rfl

theorem baseHook_mints {change : KelGroups.BaseChange}
    {pre post : KelGroups.GroupView}
    {threshold : KelGroups.Sovereign.ThresholdRule} {s : State}
    {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (hr : r ∈ (baseHook change pre post threshold s).votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId s.bindings = some t)
    (hp : targetPresent (baseHook change pre post threshold s) t = true) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ (baseHook change pre post threshold s).live := by
  obtain ⟨_, hv⟩ := economicCleanup_frame change pre post s
  have hbd := economicCleanup_bindings change pre post s
  exact pruneSync_mints hr (by rw [hv]; exact hfresh) (by rw [hbd]; exact hb) hp

theorem baseHook_keeps_live {change : KelGroups.BaseChange}
    {pre post : KelGroups.GroupView}
    {threshold : KelGroups.Sovereign.ThresholdRule} {s : State} {a : LiveAuth}
    (ha : a ∈ s.live)
    (hp : targetPresent (baseHook change pre post threshold s) a.target = true) :
    a ∈ (baseHook change pre post threshold s).live := by
  obtain ⟨hl, _⟩ := economicCleanup_frame change pre post s
  exact pruneSync_keeps (by rw [hl]; exact ha) hp

theorem stripCollections_subset (key : KelGroups.Key) (cols : List Collection) :
    ∀ col ∈ (stripCollections key cols).1, col ∈ cols := by
  induction cols with
  | nil => intro col h; cases h
  | cons head tail ih =>
    intro col h
    simp only [stripCollections] at h
    split at h
    · exact List.mem_cons_of_mem _ (ih col h)
    · rcases List.mem_cons.mp h with rfl | h
      · exact List.mem_cons_self
      · exact List.mem_cons_of_mem _ (ih col h)

/-- The consequences of a happening never bring a collection back. -/
theorem baseHook_present {change : KelGroups.BaseChange}
    {pre post : KelGroups.GroupView}
    {threshold : KelGroups.Sovereign.ThresholdRule} {s : State} {c : CollId}
    (h : targetPresent (baseHook change pre post threshold s) (.permission c)
      = true) :
    targetPresent s (.permission c) = true := by
  have hsub : ∀ col ∈ (economicCleanup change pre post s).collections,
      col ∈ s.collections := by
    have hwind : ∀ key, ∀ col ∈ (windUpAdmin s key).collections,
        col ∈ s.collections :=
      fun key col hc => stripCollections_subset key s.collections col hc
    intro col hc
    cases change <;> simp only [economicCleanup] at hc
    case memberRemoved key =>
      split at hc
      · exact hwind key col hc
      · exact hc
    case adminRevoked key =>
      split at hc
      · exact hwind key col hc
      · exact hc
    all_goals exact hc
  simp only [targetPresent, List.any_eq_true] at h ⊢
  obtain ⟨col, hc, hid⟩ := h
  exact ⟨col, hsub col hc, hid⟩

section

variable (name : Ident → KelGroups.Key) (auth : BackdonateAuth) (C : Assumptions)
  (skew : Nat)

theorem told_present (happenings : List KelGroups.Sovereign.Happening)
    (s : State) (c : CollId)
    (h : targetPresent (KelGroups.told (integration name auth C skew)
      happenings s) (.permission c) = true) :
    targetPresent s (.permission c) = true := by
  induction happenings generalizing s with
  | nil => exact h
  | cons happening rest ih => exact baseHook_present (ih _ h)

/-- An unspent authorization outlives every happening that leaves its
collection. -/
theorem told_keeps_live (happenings : List KelGroups.Sovereign.Happening)
    (s : State) (c : CollId) (a : LiveAuth) (ht : a.target = .permission c)
    (ha : a ∈ s.live)
    (hp : targetPresent (KelGroups.told (integration name auth C skew)
      happenings s) (.permission c) = true) :
    a ∈ (KelGroups.told (integration name auth C skew) happenings s).live := by
  induction happenings generalizing s with
  | nil => exact ha
  | cons happening rest ih =>
    refine ih _ (baseHook_keeps_live ha ?_) hp
    rw [ht]
    exact told_present name auth C skew rest _ c hp

/-- **A happening that closes a bound question negatively leaves the
authorization**, however many happenings follow that keep the collection. -/
theorem told_mints_negative
    (before after : List KelGroups.Sovereign.Happening)
    (happening : KelGroups.Sovereign.Happening) (s : State) (c : CollId)
    (qid : KelGroups.Vote.QuestionId)
    (h : closesNegativeBound
      (KelGroups.told (integration name auth C skew) before s)
      (KelGroups.tell (integration name auth C skew)
        (KelGroups.told (integration name auth C skew) before s) happening)
      none c qid = true)
    (hp : targetPresent (KelGroups.told (integration name auth C skew)
      (before ++ happening :: after) s) (.permission c) = true) :
    ∃ a ∈ (KelGroups.told (integration name auth C skew)
        (before ++ happening :: after) s).live,
      a.questionId = qid ∧ a.target = .permission c ∧ a.verdict = .negative := by
  simp only [closesNegativeBound, Bool.and_eq_true, decide_eq_true_eq] at h
  obtain ⟨⟨⟨⟨r, hr, hrq, hrv⟩, hfresh⟩, hbind⟩, hpres⟩ := h
  subst hrq
  have hsplit : KelGroups.told (integration name auth C skew)
      (before ++ happening :: after) s
      = KelGroups.told (integration name auth C skew) after
          (KelGroups.tell (integration name auth C skew)
            (KelGroups.told (integration name auth C skew) before s) happening)
      := by
    simp [KelGroups.told, List.foldl_append]
  rw [hsplit] at hp ⊢
  refine ⟨{ questionId := r.questionId, target := .permission c,
            verdict := r.verdict }, ?_, rfl, rfl, hrv⟩
  exact told_keeps_live name auth C skew after _ c _ rfl
    (baseHook_mints hr hfresh hbind hpres) hp

end

/-! #### Persistence until spent -/

theorem mem_rest_of_pullLive {target : EconomicTarget} {verdict : KelGroups.Vote.Verdict}
    {l : List LiveAuth} {hit : LiveAuth} {rest : List LiveAuth} {a : LiveAuth}
    (hp : pullLive target verdict l = some (hit, rest)) (ha : a ∈ l) (hne : a ≠ hit) :
    a ∈ rest := by
  obtain ⟨_, _, hperm⟩ := pullLive_spec hp
  rcases List.mem_cons.mp (hperm.mem_iff.mp ha) with h | h
  · exact absurd h hne
  · exact h

theorem appFoldCore_keeps_negative {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State}
    {e : AppEvent} {c : CollId} {a : LiveAuth}
    (h : appFoldCore auth threshold signer view s e = .ok s')
    (ha : a ∈ s.live) (hv : a.verdict = .negative) (ht : a.target = .permission c)
    (hd : e ≠ .denyPermission c) : a ∈ s'.live := by
  cases e with
  | openQuestion qid kind =>
    simp only [appFoldCore] at h
    exact voteApply_keeps_live h ha
  | cast qid b =>
    simp only [appFoldCore] at h
    exact voteApply_keeps_live h ha
  | renounce qid =>
    simp only [appFoldCore] at h
    exact voteApply_keeps_live h ha
  | openBound qid kind t =>
    simp only [appFoldCore] at h
    split at h
    · exact voteApply_keeps_live h ha
    · cases h
  | grantPermission c' =>
    simp only [appFoldCore] at h
    obtain ⟨hit, rest, hpull, heff⟩ := spendThen_ok h
    have hne : a ≠ hit := by
      intro heq
      have := (pullLive_spec hpull).2.1
      rw [← heq, hv] at this
      exact absurd this (by decide)
    have hrest := mem_rest_of_pullLive hpull ha hne
    rw [(step_auth_frame heff).1]
    exact hrest
  | backdonate w =>
    simp only [appFoldCore] at h
    obtain ⟨hit, rest, hpull, heff⟩ := spendThen_ok h
    have hne : a ≠ hit := by
      intro heq
      have := (pullLive_spec hpull).2.1
      rw [← heq, hv] at this
      exact absurd this (by decide)
    have hrest := mem_rest_of_pullLive hpull ha hne
    rw [(step_auth_frame heff).1]
    exact hrest
  | denyPermission c' =>
    simp only [appFoldCore] at h
    split at h
    · obtain ⟨hit, rest, col, cs, hpull, _, hs⟩ := denyByClosure_spec (ofOption_ok h)
      subst hs
      have hne : a ≠ hit := by
        intro heq
        have h1 := (pullLive_spec hpull).1
        rw [← heq, ht] at h1
        exact hd (by cases h1; rfl)
      exact mem_rest_of_pullLive hpull ha hne
    · cases h
  | openPurchase _ | deposit _ _ | withdraw _ _ | transferCassa _ _ | donate _
  | pledge _ _ _ | acceptPledge _ _ | refusePledge _ _ | correctPledge _ _ _
  | closePurchase _ | failPurchase _ =>
    simp only [appFoldCore] at h
    rw [(step_auth_frame (ofOption_ok h)).1]
    exact ha

section

variable {name : Ident → KelGroups.Key}
  {auth : BackdonateAuth} {C : Assumptions} {skew now : Nat}
  {hosted : Ident → Bool} {gs next : KelGroups.GroupState State}
  {action : Action} {out : KelGroups.Outcome StepError}

/-- The two things one admitted action can do to the money: apply its event
between what fell due and what it causes, or only tell what happened. -/
theorem apply_cases
    (h : apply name auth C skew hosted now gs action = some (next, out)) :
    (out = .applied ∧ ∃ e s',
        eventOf action = some e
          ∧ appFoldCore auth (brought name auth C skew gs action).threshold
              (name action.signer)
              (KelGroups.keyedView name (brought name auth C skew gs action).view)
              (met name auth C skew gs action) e = .ok s'
          ∧ next.appFold
              = afterCaused name auth C skew gs action (pruneAuth s'))
      ∨ (out ≠ .applied ∧ next.appFold
          = afterCaused name auth C skew gs action
              (met name auth C skew gs action)) := by
  by_cases hout : out = .applied
  · subst hout
    refine Or.inl ⟨rfl, ?_⟩
    have hdata : ∃ data, action.payload = .app data := by
      obtain ⟨-, hr⟩ := KelGroups.admitAction_eq_some.mp h
      apply Classical.byContradiction
      intro hno
      rw [KelGroups.action_runs_hooks (integration := integration name auth C skew)
        gs action (fun data hd => hno ⟨data, hd⟩)] at hr
      simp at hr
    obtain ⟨data, hdata⟩ := hdata
    obtain ⟨e, s', hdec, hcore, hres⟩ := apply_app_ok h hdata
    exact ⟨e, s', by simp [eventOf, hdata, hdec], hcore, hres⟩
  · refine Or.inr ⟨hout, ?_⟩
    rcases apply_payload_cases h with heq | ⟨signer, threshold, view, e, applied,
      hfold, heq⟩
    · exact heq
    · obtain ⟨-, hr⟩ := KelGroups.admitAction_eq_some.mp h
      by_cases hdata : ∃ data, action.payload = .app data
      · obtain ⟨data, hdata⟩ := hdata
        unfold KelGroups.interpret at hr
        dsimp only at hr
        simp only [hdata] at hr
        split at hr
        · simp only [Prod.mk.injEq] at hr
          rw [hr.1]
        · split at hr
          · simp only [Prod.mk.injEq] at hr
            exact absurd hr.2 hout
          · simp only [Prod.mk.injEq] at hr
            rw [hr.1]
      · rw [KelGroups.action_runs_hooks (integration := integration name auth C skew)
          gs action (fun data hd => hdata ⟨data, hd⟩)] at hr
        simp only [Prod.mk.injEq] at hr
        rw [hr.1]
        simp [afterCaused, met, brought, KelGroups.told, List.foldl_append]

/-- **Minting.** An applied event that closes a question negatively while it was
bound to the permission of collection `c`, with `c` still there once what it
causes has happened, leaves a negative authorization for `c`. -/
theorem apply_mints_negative {c : CollId} {qid : KelGroups.Vote.QuestionId}
    {data : Nat} {e : AppEvent} {s' : State}
    (happly : apply name auth C skew hosted now gs action = some (next, .applied))
    (hdata : action.payload = .app data) (hdec : decodeEvent data = some e)
    (hcore : appFoldCore auth (brought name auth C skew gs action).threshold
      (name action.signer)
      (KelGroups.keyedView name (brought name auth C skew gs action).view)
      (met name auth C skew gs action) e = .ok s')
    (h : closesNegativeBound (met name auth C skew gs action) s' (some e) c qid
      = true)
    (hp : targetPresent next.appFold (.permission c) = true) :
    ∃ a ∈ next.appFold.live,
      a.questionId = qid ∧ a.target = .permission c ∧ a.verdict = .negative := by
  simp only [closesNegativeBound, Bool.and_eq_true, decide_eq_true_eq] at h
  obtain ⟨⟨⟨⟨r, hr, hrq, hrv⟩, hfresh⟩, hbind⟩, hpres⟩ := h
  subst hrq
  obtain ⟨e', s'', hdec', hcore', hres⟩ := apply_app_ok happly hdata
  obtain rfl : e' = e := Option.some.inj (hdec'.symm.trans hdec)
  obtain rfl : s'' = s' := Except.ok.inj (hcore'.symm.trans hcore)
  rw [hres] at hp ⊢
  have hmint := appFoldCore_mints hcore hr hfresh hbind
  refine ⟨{ questionId := r.questionId, target := .permission c,
            verdict := r.verdict }, ?_, rfl, rfl, hrv⟩
  refine told_keeps_live name auth C skew _ _ c _ rfl ?_ hp
  exact List.mem_filter.mpr ⟨hmint, hpres⟩

/-- **Persistence.** A negative authorization for collection `c` survives every
action that keeps `c` and is not an applied `denyPermission c`. -/
theorem apply_keeps_negative {c : CollId} {a : LiveAuth}
    (happly : apply name auth C skew hosted now gs action = some (next, out))
    (ha : a ∈ gs.appFold.live) (hv : a.verdict = .negative)
    (ht : a.target = .permission c)
    (hd : ¬(out = .applied ∧ eventOf action = some (.denyPermission c)))
    (hmet : targetPresent (met name auth C skew gs action) (.permission c) = true)
    (hpres : targetPresent next.appFold (.permission c) = true) :
    a ∈ next.appFold.live := by
  have hpassed := told_keeps_live name auth C skew
    (brought name auth C skew gs action).passed gs.appFold c a ht ha hmet
  rcases apply_cases happly with ⟨hout, e, s', hevent, hcore, hres⟩ | ⟨-, heq⟩
  · rw [hres] at hpres ⊢
    have hkeep := appFoldCore_keeps_negative hcore hpassed hv ht
      (fun hh => hd ⟨hout, by rw [hevent, hh]⟩)
    refine told_keeps_live name auth C skew _ _ c a ht ?_ hpres
    refine List.mem_filter.mpr ⟨hkeep, ?_⟩
    have := told_present name auth C skew _ _ c hpres
    rw [targetPresent_pruneAuth] at this
    rw [ht]
    exact this
  · rw [heq] at hpres ⊢
    exact told_keeps_live name auth C skew _ _ c a ht hpassed hpres

/-- **The continuation holds.** Replaying actions that keep `c` and never spend
leaves the authorization unspent, `c` present, and the aggregate a production
history. -/
theorem runHolding_keeps_negative {c : CollId} {a : LiveAuth}
    (hv : a.verdict = .negative) (ht : a.target = .permission c) :
    ∀ (steps : List ((Ident → Bool) × Nat × Action))
      (gs gsN : KelGroups.GroupState State),
      ProductionHistory name auth C skew gs → a ∈ gs.appFold.live →
      targetPresent gs.appFold (.permission c) = true →
      runHolding name auth C skew c gs steps = some gsN →
        ProductionHistory name auth C skew gsN ∧ a ∈ gsN.appFold.live
          ∧ targetPresent gsN.appFold (.permission c) = true
  | [], gs, gsN, hist, ha, hp, hrun => by
    simp only [runHolding, Option.some.injEq] at hrun
    subst hrun
    exact ⟨hist, ha, hp⟩
  | (hosted, now, action) :: rest, gs, gsN, hist, ha, hp, hrun => by
    simp only [runHolding] at hrun
    split at hrun
    · next next out happly =>
      split at hrun
      · cases hrun
      · next hne =>
        split at hrun
        · next hpres =>
          rw [Bool.and_eq_true] at hpres
          exact runHolding_keeps_negative hv ht rest next gsN
            (.admit hist hosted now action happly)
            (apply_keeps_negative happly ha hv ht hne hpres.1 hpres.2)
            hpres.2 hrun
        · cases hrun
    · cases hrun

/-- **No stranding.** In a production history, once a negative authorization
for the permission of collection `c` is unspent, every continuation that keeps
`c` and does not spend it is again a production history in which `c` is present
and the authorization is unspent. The unspent authorization is what
`denyPermission c` spends; see `spend_refunds`. It is minted by the part of an
action that closes the bound question: `told_mints_negative` for a happening,
`apply_mints_negative` for the signer's event. -/
theorem noStranding_of_history {c : CollId} {a : LiveAuth}
    {gs : KelGroups.GroupState State}
    (hist : ProductionHistory name auth C skew gs) (ha : a ∈ gs.appFold.live)
    (hv : a.verdict = .negative) (ht : a.target = .permission c)
    (hpres : targetPresent gs.appFold (.permission c) = true)
    {steps : List ((Ident → Bool) × Nat × Action)}
    {gsN : KelGroups.GroupState State}
    (hrun : runHolding name auth C skew c gs steps = some gsN) :
    ProductionHistory name auth C skew gsN
      ∧ targetPresent gsN.appFold (.permission c) = true
      ∧ a ∈ gsN.appFold.live := by
  obtain ⟨hh, ha', hp'⟩ :=
    runHolding_keeps_negative hv ht steps gs gsN hist ha hpres hrun
  exact ⟨hh, hp', ha'⟩

end

/-- The decidable form of the conclusion of `noStranding_of_history`: the payload
holds an unspent negative authorization for the permission of collection `c`
that carries question `qid`'s id. -/
def holdsNegativeAuth (s : State) (c : CollId) (qid : KelGroups.Vote.QuestionId) : Bool :=
  s.live.any (fun a => decide (a.questionId = qid ∧ a.target = .permission c
    ∧ a.verdict = .negative))

theorem holdsNegativeAuth_iff {s : State} {c : CollId} {qid : KelGroups.Vote.QuestionId} :
    holdsNegativeAuth s c qid = true ↔
      ∃ a ∈ s.live, a.questionId = qid ∧ a.target = .permission c ∧ a.verdict = .negative := by
  simp [holdsNegativeAuth, List.any_eq_true]

/-! #### Spending refunds every pledge to its owner -/

theorem bal_refundAll (l : List Pledge) :
    ∀ (m : List (KelGroups.Key × Int)) (u : KelGroups.Key),
      bal (refundAll m l) u = bal m u + sumPledges (l.filter (fun p => p.user == u)) := by
  induction l with
  | nil => intro m u; simp [refundAll, sumPledges]
  | cons p t ih =>
    intro m u
    have h1 : refundAll m (p :: t) = refundAll (bump m p.user p.amount) t := rfl
    rw [h1, ih]
    by_cases hu : p.user = u
    · subst hu
      rw [bal_bump]
      simp [sumPledges] <;> omega
    · rw [bal_bump_ne (Ne.symm hu)]
      simp [hu]

/-- **Spending refunds.** The negative continuation hands each pledger of `c`
exactly the sum of their pledges, and conserves money: what leaves escrow
arrives in the accounts. -/
theorem denyByClosure_refunds {s s' : State} {c : CollId}
    (h : denyByClosure s c = some s') :
    ∃ col, pullCollection c s.collections = some (col, s'.collections)
      ∧ (∀ u, bal s'.conti u = bal s.conti u + pledgedBy col u)
      ∧ sumBal s'.conti + escrowSum s'.collections
        = sumBal s.conti + escrowSum s.collections := by
  obtain ⟨a, rest, col, cs, _, hcol, hs⟩ := denyByClosure_spec h
  subst hs
  refine ⟨col, hcol, fun u => bal_refundAll (col.accepted ++ col.pending) s.conti u, ?_⟩
  have hsum := pullCollection_sum hcol
  show sumBal (refundAll s.conti (col.accepted ++ col.pending)) + escrowSum cs
    = sumBal s.conti + escrowSum s.collections
  rw [refundAll_sum, sumPledges_append, hsum]
  simp only [escrowOf]
  omega

/-- An applied `denyPermission c` refunds exactly, whoever the signer: from the
state the action meets to the state before what it causes. -/
theorem apply_deny_refunds {name : Ident → KelGroups.Key}
    {auth : BackdonateAuth} {C : Assumptions} {skew now : Nat}
    {hosted : Ident → Bool} {gs next : KelGroups.GroupState State}
    {action : Action} {data : Nat} {c : CollId}
    (h : apply name auth C skew hosted now gs action = some (next, .applied))
    (hdata : action.payload = .app data)
    (hevent : decodeEvent data = some (.denyPermission c)) :
    ∃ col applied,
      pullCollection c (met name auth C skew gs action).collections
        = some (col, applied.collections)
      ∧ next.appFold = afterCaused name auth C skew gs action applied
      ∧ ∀ u, bal applied.conti u
          = bal (met name auth C skew gs action).conti u + pledgedBy col u := by
  obtain ⟨e, s', hdec, hcore, hr⟩ := apply_app_ok h hdata
  obtain rfl : e = .denyPermission c := Option.some.inj (hdec.symm.trans hevent)
  simp only [appFoldCore] at hcore
  split at hcore
  · obtain ⟨col, hcol, hbal, _⟩ := denyByClosure_refunds (ofOption_ok hcore)
    exact ⟨col, pruneAuth s', hcol, hr, hbal⟩
  · cases hcore

theorem pullLive_of_mem {target : EconomicTarget} {verdict : KelGroups.Vote.Verdict} :
    ∀ {l : List LiveAuth} {a : LiveAuth}, a ∈ l → a.target = target → a.verdict = verdict →
      ∃ hit rest, pullLive target verdict l = some (hit, rest)
  | [], _, h, _, _ => by cases h
  | x :: xs, a, h, ht, hv => by
    unfold pullLive
    by_cases hx : x.target = target ∧ x.verdict = verdict
    · rw [if_pos hx]
      exact ⟨x, xs, rfl⟩
    · rw [if_neg hx]
      rcases List.mem_cons.mp h with rfl | hxs
      · exact absurd ⟨ht, hv⟩ hx
      · obtain ⟨hit, rest, hh⟩ := pullLive_of_mem hxs ht hv
        rw [hh]
        exact ⟨hit, x :: rest, rfl⟩

theorem pullCollection_of_present {c : CollId} :
    ∀ {cols : List Collection}, cols.any (fun col => col.id == c) = true →
      ∃ col rest, pullCollection c cols = some (col, rest)
  | [], h => by simp at h
  | x :: xs, h => by
    unfold pullCollection
    by_cases hx : x.id = c
    · rw [if_pos hx]
      exact ⟨x, xs, rfl⟩
    · rw [if_neg hx]
      have hxs : xs.any (fun col => col.id == c) = true := by
        simp only [List.any_cons, Bool.or_eq_true] at h
        rcases h with h | h
        · exact absurd (beq_iff_eq.mp h) hx
        · exact h
      obtain ⟨col, rest, hh⟩ := pullCollection_of_present hxs
      rw [hh]
      exact ⟨col, x :: rest, rfl⟩

/-- **Spending an unspent negative authorization for a present collection
succeeds and refunds every pledger exactly.** -/
theorem spend_refunds {s : State} {c : CollId} {a : LiveAuth}
    (ha : a ∈ s.live) (hv : a.verdict = .negative) (ht : a.target = .permission c)
    (hp : targetPresent s (.permission c) = true) :
    ∃ s' col, denyByClosure s c = some s'
      ∧ pullCollection c s.collections = some (col, s'.collections)
      ∧ (∀ u, bal s'.conti u = bal s.conti u + pledgedBy col u)
      ∧ sumBal s'.conti + escrowSum s'.collections
        = sumBal s.conti + escrowSum s.collections := by
  obtain ⟨hit, rest, hpull⟩ := pullLive_of_mem ha ht hv
  obtain ⟨col, cs, hcol⟩ := pullCollection_of_present hp
  have hden : denyByClosure s c = some { s with
      live := rest, conti := refundAll s.conti (col.accepted ++ col.pending),
      collections := cs } := by
    simp [denyByClosure, hpull, hcol]
  obtain ⟨col', hcol', hbal, hsum⟩ := denyByClosure_refunds hden
  exact ⟨_, col', hden, hcol', hbal, hsum⟩

#print axioms apply_mints_negative
#print axioms apply_keeps_negative
#print axioms told_mints_negative
#print axioms noStranding_of_history
#print axioms holdsNegativeAuth_iff
#print axioms spend_refunds
#print axioms apply_deny_refunds

end Reactivegas.Composition
