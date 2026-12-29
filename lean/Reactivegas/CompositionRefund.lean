import Reactivegas.Departed
import Reactivegas.CompositionRoot

/-!
# A negative authorization for a permission is held until spent or replaced

A question about a collection that the votes refuse mints a negative
authorization for its permission, and a responsabile's `denyPermission` spends
it, refunding every pledge to its owner. The closures a proposer's renounce or
departure forces are negative too. When nothing is held about the collection
they leave a negative authorization, which nobody can spend (`deny_needs_votes`):
the collection stands, its referente can cancel it, and it can be asked about
again. A held negative authorization is replaced only by the answer of a later
question about the same collection that the votes decided.
This module states and proves that for the production step `Reactivegas.apply`,
on top of the provenance machinery of `Reactivegas.CompositionRoot`; it changes
no production definition.

Status: enforced: PROVED-IN-MODEL.
-/

namespace Reactivegas.Composition

open Reactivegas
open KelGroups.Sovereign (Action Assumptions Ident Payload concrete)

/-! ### No stranding until replaced

A negative closure of a question bound to collection `c` mints a negative
authorization for `c` (`syncAuth`) when the votes decided it or nothing is held
about `c`. Three things take it away: spending it (an applied
`denyPermission c`), the departure of `c`, and another question about `c` that
the votes decide, whose answer replaces it. A question withdrawn, or closed
because its asker went, takes nothing away and cannot be spent. Spending an
answer of the votes refunds every pledge of `c` to its owner. The statements
below are about the production step; none changes a production definition.

The binding is not kept after the closure, so the statement is about a step and
its continuation: `closesNegativeBound` names the closing step, `runHolding` the
steps after it that keep `c`, do not spend and decide nothing else about it. -/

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

/-- The votes decided a question about `t` in the step from payload `pre` to
payload `post`: one whose id is new to the closure log and which was bound to
`t`. -/
def decidesAbout (pre post : State) (event : Option AppEvent)
    (t : EconomicTarget) : Bool :=
  post.votes.closed.any (fun r =>
    !(pre.votes.closed.any (fun p => p.questionId == r.questionId))
      && votesDecided r.cause
      && (bindingsAt pre event).any (fun b => decide (b = (r.questionId, t))))

/- Nothing the votes decided between `pre` and `post` was bound to `t` in
`bindings`. A notation, not a definition: it names no predicate; `decidesAbout`
is the executable form. -/
local macro "NothingDecidedAbout " t:term:max ppSpace bindings:term:max ppSpace
    pre:term:max ppSpace post:term:max : term =>
  `(∀ r ∈ ($post).closed, (∀ p ∈ ($pre).closed, p.questionId ≠ r.questionId) →
      votesDecided r.cause = true → (r.questionId, $t) ∉ $bindings)

theorem decidesAbout_false_iff (pre post : State) (event : Option AppEvent)
    (t : EconomicTarget) :
    decidesAbout pre post event t = false ↔
      NothingDecidedAbout t (bindingsAt pre event) pre.votes post.votes := by
  unfold decidesAbout
  rw [List.any_eq_false]
  constructor
  · intro h r hr hfresh hd hmem
    apply h r hr
    rw [Bool.and_eq_true, Bool.and_eq_true]
    refine ⟨⟨?_, hd⟩, List.any_eq_true.mpr ⟨_, hmem, by simp⟩⟩
    rw [Bool.not_eq_true', Bool.eq_false_iff]
    intro hany
    obtain ⟨p, hp, hpq⟩ := List.any_eq_true.mp hany
    exact hfresh p hp (beq_iff_eq.mp hpq)
  · intro h r hr hboth
    rw [Bool.and_eq_true] at hboth
    rw [Bool.and_eq_true] at hboth
    obtain ⟨⟨hnew, hd⟩, hany⟩ := hboth
    obtain ⟨b, hb, hbt⟩ := List.any_eq_true.mp hany
    rw [of_decide_eq_true hbt] at hb
    refine h r hr (fun p hp hpq => ?_) hd hb
    have hold : (pre.votes.closed.any
        fun p => p.questionId == r.questionId) = true :=
      List.any_eq_true.mpr ⟨p, hp, beq_iff_eq.mpr hpq⟩
    rw [hold] at hnew
    exact Bool.noConfusion hnew

/-- A part of a step in which the votes decided nothing about `t` decided nothing
about it either. -/
theorem nothingDecidedAbout_part {t : EconomicTarget}
    {all part : List (KelGroups.Vote.QuestionId × EconomicTarget)}
    {v0 v1 v2 v3 : KelGroups.Vote.VoteState}
    (h : NothingDecidedAbout t all v0 v3) (hb : ∀ b ∈ part, b ∈ all)
    (h0 : ∀ r ∈ v0.closed, r ∈ v1.closed) (h3 : ∀ r ∈ v2.closed, r ∈ v3.closed) :
    NothingDecidedAbout t part v1 v2 :=
  fun r hr hfresh hd hmem =>
    h r (h3 r hr) (fun p hp => hfresh p (h0 p hp)) hd (hb _ hmem)

/-- A step from payload `pre` to payload `post` closed question `qid` negatively
while it was bound to the permission of collection `c`, closed no other question
about `c`, and `c` is still present afterwards. The question id is new to the
closure log. The votes decided it, or nothing was held about `c` before the
step: otherwise the earlier answer stays and the closure leaves none. -/
def closesNegativeBound (pre post : State) (event : Option AppEvent) (c : CollId)
    (qid : KelGroups.Vote.QuestionId) : Bool :=
  decide (∃ r ∈ post.votes.closed, r.questionId = qid ∧ r.verdict = .negative
      ∧ (votesDecided r.cause = true ∨ ∀ a ∈ pre.live, a.target ≠ .permission c))
    && decide (∀ p ∈ pre.votes.closed, p.questionId ≠ qid)
    && decide (List.lookup qid (bindingsAt pre event) = some (.permission c))
    && targetPresent post (.permission c)
    && decide (∀ r ∈ post.votes.closed,
        (∀ p ∈ pre.votes.closed, p.questionId ≠ r.questionId) →
          ∀ b ∈ bindingsAt pre event, b = (r.questionId, EconomicTarget.permission c) →
            r.questionId = qid ∧ r.verdict = .negative)

/-- Replay actions through the production step while each is admitted, none is
an applied `denyPermission c` (the spend), the votes decide no question about `c`
in any (a replacement), and collection `c` is there both when the action meets the state
and afterwards; `none` at the first step that fails any of these. -/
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
              && targetPresent next.appFold (.permission c)
              && !decidesAbout gs.appFold next.appFold (eventOf action)
                (.permission c) then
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

theorem mem_of_lookup {k : KelGroups.Vote.QuestionId} {v : EconomicTarget} :
    ∀ {l : List (KelGroups.Vote.QuestionId × EconomicTarget)},
      List.lookup k l = some v → (k, v) ∈ l
  | [], h => by simp at h
  | (k', v') :: rest, h => by
    rw [List.lookup_cons] at h
    split at h
    · next hk =>
      simp only [Option.some.injEq] at h
      rw [beq_iff_eq.mp hk, h]
      exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (mem_of_lookup h)

theorem mem_mintedBy {s : State} {votes : KelGroups.Vote.VoteState}
    {m : LiveAuth × Bool} (h : m ∈ mintedBy s votes) :
    ∃ r ∈ votes.closed, (∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
      ∧ List.lookup r.questionId s.bindings = some m.1.target
      ∧ m.1.questionId = r.questionId ∧ m.1.verdict = r.verdict
      ∧ m.2 = votesDecided r.cause := by
  simp only [mintedBy] at h
  obtain ⟨r, hr, hmap⟩ := List.mem_filterMap.mp h
  obtain ⟨target, hlook, hrec⟩ := Option.map_eq_some_iff.mp hmap
  obtain ⟨hr, hno⟩ := List.mem_filter.mp hr
  subst hrec
  refine ⟨r, hr, fun p hp hpq => ?_, hlook, rfl, rfl, rfl⟩
  have hany : (s.votes.closed.any fun p => p.questionId == r.questionId) = true :=
    List.any_eq_true.mpr ⟨p, hp, beq_iff_eq.mpr hpq⟩
  rw [hany] at hno
  exact Bool.noConfusion hno

theorem mintedBy_of_record {s : State} {votes : KelGroups.Vote.VoteState}
    {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (hr : r ∈ votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId s.bindings = some t) :
    (({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth),
        votesDecided r.cause) ∈ mintedBy s votes := by
  simp only [mintedBy]
  refine List.mem_filterMap.mpr ⟨r, List.mem_filter.mpr ⟨hr, ?_⟩, ?_⟩
  · have hno : (s.votes.closed.any fun p => p.questionId == r.questionId) = false := by
      rw [Bool.eq_false_iff]
      intro h
      obtain ⟨p, hp, hpq⟩ := List.any_eq_true.mp h
      exact hfresh p hp (beq_iff_eq.mp hpq)
    simp [hno]
  · simp [hb]

/-- A closure record new to the log, whose question was bound, puts its
authorization among the unspent ones, when the step closed no other question
about the same thing with another answer, and the votes decided it or nothing
was held about the thing. -/
theorem syncAuth_mints {s : State} {votes : KelGroups.Vote.VoteState}
    {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (hr : r ∈ votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId s.bindings = some t)
    (honly : ∀ r' ∈ votes.closed,
      (∀ p ∈ s.votes.closed, p.questionId ≠ r'.questionId) →
        (r'.questionId, t) ∈ s.bindings →
          r'.questionId = r.questionId ∧ r'.verdict = r.verdict)
    (hcount : votesDecided r.cause = true ∨ ∀ a ∈ s.live, a.target ≠ t) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ (syncAuth s votes).live := by
  generalize hmk : (LiveAuth.mk r.questionId t r.verdict) = mine
  have hmine : (mine, votesDecided r.cause) ∈ mintedBy s votes :=
    hmk ▸ mintedBy_of_record hr hfresh hb
  have hall : ∀ m ∈ mintedBy s votes, m.1.target = t →
      m.1 = mine := by
    intro m hm hmt
    obtain ⟨r', hr', hf', hl', hq, hv, _⟩ := mem_mintedBy hm
    rw [hmt] at hl'
    obtain ⟨hsq, hsv⟩ := honly r' hr' hf' (mem_of_lookup hl')
    obtain ⟨⟨q, target, verdict⟩, decided⟩ := m
    change q = r'.questionId at hq
    change verdict = r'.verdict at hv
    change target = t at hmt
    change ({ questionId := q, target, verdict } : LiveAuth) = _
    rw [← hmk, hq, hv, hmt, hsq, hsv]
  have hheld : (mine) ∈ (syncAuth s votes).live.filter
        (fun a => decide (a.target = t)) := by
    rw [syncAuth_about]
    split
    · next x hx =>
      obtain ⟨hx, hxt⟩ := List.mem_filter.mp (List.mem_of_getLast? hx)
      rw [Bool.and_eq_true] at hxt
      rw [hall x hx (of_decide_eq_true hxt.1)]
      exact List.mem_singleton_self _
    · next hnone =>
      have hempty : s.live.filter (fun a => decide (a.target = t)) = [] := by
        rcases hcount with hd | hfree
        · have hin : (mine, votesDecided r.cause)
              ∈ (mintedBy s votes).filter
                (fun m => decide (m.1.target = t) && m.2) :=
            List.mem_filter.mpr ⟨hmine, by simp [hd, ← hmk]⟩
          rw [List.getLast?_eq_none_iff.mp hnone] at hin
          cases hin
        · rw [List.filter_eq_nil_iff]
          intro a ha hat
          exact hfree a ha (of_decide_eq_true hat)
      have hin : (mine, votesDecided r.cause)
          ∈ (mintedBy s votes).filter (fun m => decide (m.1.target = t)) :=
        List.mem_filter.mpr ⟨hmine, by simp [← hmk]⟩
      rw [if_pos hempty]
      cases hh : ((mintedBy s votes).filter
          (fun m => decide (m.1.target = t))).head? with
      | none =>
        rw [List.head?_eq_none_iff.mp hh] at hin
        cases hin
      | some x =>
        obtain ⟨hx, hxt⟩ := List.mem_filter.mp (List.mem_of_head? hh)
        rw [Option.map_some, hall x hx (of_decide_eq_true hxt)]
        exact List.mem_singleton_self _
  exact hmk ▸ (List.mem_filter.mp hheld).1

/-- **A held answer stays** when the votes decided no question about its thing:
a question withdrawn, or closed because its asker went, takes nothing back. -/
theorem syncAuth_keeps {s : State} {votes : KelGroups.Vote.VoteState} {a : LiveAuth}
    (ha : a ∈ s.live)
    (hquiet : NothingDecidedAbout a.target s.bindings s.votes votes) :
    a ∈ (syncAuth s votes).live := by
  have hnone : (mintedBy s votes).filter
      (fun m => decide (m.1.target = a.target) && m.2) = [] := by
    rw [List.filter_eq_nil_iff]
    intro m hm hmt
    rw [Bool.and_eq_true] at hmt
    obtain ⟨r, hr, hf, hl, _, _, hd⟩ := mem_mintedBy hm
    rw [of_decide_eq_true hmt.1] at hl
    exact hquiet r hr hf (hd ▸ hmt.2) (mem_of_lookup hl)
  have hin : a ∈ s.live.filter (fun b => decide (b.target = a.target)) :=
    List.mem_filter.mpr ⟨ha, by simp⟩
  have hheld : a ∈ (syncAuth s votes).live.filter
      (fun b => decide (b.target = a.target)) := by
    rw [syncAuth_about, hnone]
    simp only [List.getLast?_nil]
    rw [if_neg (List.ne_nil_of_mem hin)]
    exact hin
  exact (List.mem_filter.mp hheld).1

/-- **A withdrawn question, or one whose asker goes, takes nothing back.** If
every question about a held answer's thing that closes in a step is closed by
withdrawal or by its asker's departure, the answer is still held. -/
theorem syncAuth_keeps_unvoted {s : State} {votes : KelGroups.Vote.VoteState}
    {a : LiveAuth} (ha : a ∈ s.live)
    (hcause : ∀ r ∈ votes.closed,
      (∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId) →
        (r.questionId, a.target) ∈ s.bindings →
          r.cause = .renounced ∨ r.cause = .proposerDeparted) :
    a ∈ (syncAuth s votes).live := by
  refine syncAuth_keeps ha (fun r hr hfresh hd hmem => ?_)
  rcases hcause r hr hfresh hmem with h | h <;> rw [h] at hd <;> cases hd

theorem pruneSync_mints {s : State} {votes : KelGroups.Vote.VoteState}
    {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (hr : r ∈ votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId s.bindings = some t)
    (honly : ∀ r' ∈ votes.closed,
      (∀ p ∈ s.votes.closed, p.questionId ≠ r'.questionId) →
        (r'.questionId, t) ∈ s.bindings →
          r'.questionId = r.questionId ∧ r'.verdict = r.verdict)
    (hcount : votesDecided r.cause = true ∨ ∀ a ∈ s.live, a.target ≠ t)
    (hp : targetPresent (pruneAuth (syncAuth s votes)) t = true) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ (pruneAuth (syncAuth s votes)).live := by
  rw [targetPresent_pruneAuth] at hp
  exact List.mem_filter.mpr ⟨syncAuth_mints hr hfresh hb honly hcount, hp⟩

theorem pruneSync_keeps {s : State} {votes : KelGroups.Vote.VoteState} {a : LiveAuth}
    (ha : a ∈ s.live)
    (hquiet : NothingDecidedAbout a.target s.bindings s.votes votes)
    (hp : targetPresent (pruneAuth (syncAuth s votes)) a.target = true) :
    a ∈ (pruneAuth (syncAuth s votes)).live := by
  rw [targetPresent_pruneAuth] at hp
  exact List.mem_filter.mpr ⟨syncAuth_keeps ha hquiet, hp⟩

theorem voteApply_mints {θ : KelGroups.Vote.Threshold} {view : KelGroups.GroupView}
    {s s' : State} {signer : KelGroups.Key} {ev : KelGroups.Vote.VoteEvent}
    {r : KelGroups.Vote.ClosureRecord} {t : EconomicTarget}
    (h : voteApply θ view s signer ev = .ok s') (hr : r ∈ s'.votes.closed)
    (hfresh : ∀ p ∈ s.votes.closed, p.questionId ≠ r.questionId)
    (hb : List.lookup r.questionId s.bindings = some t)
    (honly : ∀ r' ∈ s'.votes.closed,
      (∀ p ∈ s.votes.closed, p.questionId ≠ r'.questionId) →
        (r'.questionId, t) ∈ s.bindings →
          r'.questionId = r.questionId ∧ r'.verdict = r.verdict)
    (hcount : votesDecided r.cause = true ∨ ∀ a ∈ s.live, a.target ≠ t) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ s'.live := by
  unfold voteApply at h
  split at h
  · cases h
  · next votes hvotes =>
    simp only [Except.ok.injEq] at h
    subst h
    exact syncAuth_mints hr hfresh hb honly hcount

theorem voteApply_keeps_live {θ : KelGroups.Vote.Threshold} {view : KelGroups.GroupView}
    {s s' : State} {signer : KelGroups.Key} {ev : KelGroups.Vote.VoteEvent} {a : LiveAuth}
    (h : voteApply θ view s signer ev = .ok s') (ha : a ∈ s.live)
    (hquiet : NothingDecidedAbout a.target s.bindings s.votes s'.votes) :
    a ∈ s'.live := by
  unfold voteApply at h
  split at h
  · cases h
  · simp only [Except.ok.injEq] at h
    subst h
    exact syncAuth_keeps ha hquiet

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
    (hb : List.lookup r.questionId (bindingsAt s (some e)) = some t)
    (honly : ∀ r' ∈ s'.votes.closed,
      (∀ p ∈ s.votes.closed, p.questionId ≠ r'.questionId) →
        (r'.questionId, t) ∈ bindingsAt s (some e) →
          r'.questionId = r.questionId ∧ r'.verdict = r.verdict)
    (hcount : votesDecided r.cause = true ∨ ∀ a ∈ s.live, a.target ≠ t) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ s'.live := by
  by_cases hv : (∃ qid kind, e = .openQuestion qid kind) ∨ (∃ qid b, e = .cast qid b)
      ∨ (∃ qid, e = .renounce qid) ∨ (∃ qid kind t, e = .openBound qid kind t)
  · rcases hv with ⟨qid, kind, rfl⟩ | ⟨qid, b, rfl⟩ | ⟨qid, rfl⟩ | ⟨qid, kind, t', rfl⟩
    · simp only [appFoldCore] at h
      exact voteApply_mints h hr hfresh hb honly hcount
    · simp only [appFoldCore] at h
      exact voteApply_mints h hr hfresh hb honly hcount
    · simp only [appFoldCore] at h
      exact voteApply_mints h hr hfresh hb honly hcount
    · simp only [appFoldCore] at h
      split at h
      · exact voteApply_mints h hr hfresh hb honly hcount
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
    (honly : ∀ r' ∈ (baseHook change pre post threshold s).votes.closed,
      (∀ p ∈ s.votes.closed, p.questionId ≠ r'.questionId) →
        (r'.questionId, t) ∈ s.bindings →
          r'.questionId = r.questionId ∧ r'.verdict = r.verdict)
    (hcount : votesDecided r.cause = true ∨ ∀ a ∈ s.live, a.target ≠ t)
    (hp : targetPresent (baseHook change pre post threshold s) t = true) :
    ({ questionId := r.questionId, target := t, verdict := r.verdict } : LiveAuth)
      ∈ (baseHook change pre post threshold s).live := by
  obtain ⟨hl, hv⟩ := economicCleanup_frame change pre post s
  have hbd := economicCleanup_bindings change pre post s
  exact pruneSync_mints hr (by rw [hv]; exact hfresh) (by rw [hbd]; exact hb)
    (by rw [hv, hbd]; exact honly) (by rw [hl]; exact hcount) hp

theorem baseHook_keeps_live {change : KelGroups.BaseChange}
    {pre post : KelGroups.GroupView}
    {threshold : KelGroups.Sovereign.ThresholdRule} {s : State} {a : LiveAuth}
    (ha : a ∈ s.live)
    (hquiet : NothingDecidedAbout a.target s.bindings s.votes
      (baseHook change pre post threshold s).votes)
    (hp : targetPresent (baseHook change pre post threshold s) a.target = true) :
    a ∈ (baseHook change pre post threshold s).live := by
  obtain ⟨hl, hv⟩ := economicCleanup_frame change pre post s
  have hbd := economicCleanup_bindings change pre post s
  exact pruneSync_keeps (by rw [hl]; exact ha) (by rw [hv, hbd]; exact hquiet) hp

/-! #### Bindings only leave, except the one an `openBound` adds -/

theorem baseHook_bindings_subset (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView)
    (threshold : KelGroups.Sovereign.ThresholdRule) (s : State) :
    ∀ b ∈ (baseHook change pre post threshold s).bindings, b ∈ s.bindings := by
  intro b hb
  have hb := (List.mem_filter.mp (List.mem_filter.mp hb).1).1
  rwa [economicCleanup_bindings] at hb

theorem subset_bindingsAt (s : State) (event : Option AppEvent) :
    ∀ b ∈ s.bindings, b ∈ bindingsAt s event := by
  intro b hb
  unfold bindingsAt
  split
  · exact List.mem_cons_of_mem _ hb
  · exact hb

theorem bindingsAt_mono {s t : State} (h : ∀ b ∈ s.bindings, b ∈ t.bindings)
    (event : Option AppEvent) : ∀ b ∈ bindingsAt s event, b ∈ bindingsAt t event := by
  intro b hb
  unfold bindingsAt at hb ⊢
  split at hb
  · rcases List.mem_cons.mp hb with rfl | hb
    · exact List.mem_cons_self
    · exact List.mem_cons_of_mem _ (h b hb)
  · exact h b hb

theorem voteApply_bindings_subset {θ : KelGroups.Vote.Threshold}
    {view : KelGroups.GroupView} {s s' : State} {signer : KelGroups.Key}
    {ev : KelGroups.Vote.VoteEvent} (h : voteApply θ view s signer ev = .ok s') :
    ∀ b ∈ s'.bindings, b ∈ s.bindings := by
  unfold voteApply at h
  split at h
  · cases h
  · simp only [Except.ok.injEq] at h
    subst h
    exact fun b hb => (List.mem_filter.mp hb).1

theorem appFoldCore_bindings_subset {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State} {e : AppEvent}
    (h : appFoldCore auth threshold signer view s e = .ok s') :
    ∀ b ∈ s'.bindings, b ∈ bindingsAt s (some e) := by
  cases e with
  | openQuestion qid kind => exact voteApply_bindings_subset h
  | cast qid b => exact voteApply_bindings_subset h
  | renounce qid => exact voteApply_bindings_subset h
  | openBound qid kind t =>
    simp only [appFoldCore] at h
    split at h
    · exact voteApply_bindings_subset h
    · cases h
  | grantPermission c =>
    simp only [appFoldCore] at h
    obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok h
    rw [(step_auth_frame heff).2.2]
    exact fun _ hb => hb
  | backdonate w =>
    simp only [appFoldCore] at h
    obtain ⟨a, rest, hpull, heff⟩ := spendThen_ok h
    rw [(step_auth_frame heff).2.2]
    exact fun _ hb => hb
  | denyPermission c =>
    simp only [appFoldCore] at h
    split at h
    · obtain ⟨a, rest, col, cs, hpull, _, hs⟩ := denyByClosure_spec (ofOption_ok h)
      subst hs
      exact fun _ hb => hb
    · cases h
  | openPurchase _ | deposit _ _ | withdraw _ _ | transferCassa _ _ | donate _
  | pledge _ _ _ | acceptPledge _ _ | refusePledge _ _ | correctPledge _ _ _
  | closePurchase _ | failPurchase _ =>
    simp only [appFoldCore] at h
    rw [(step_auth_frame (ofOption_ok h)).2.2]
    exact fun _ hb => hb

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
    have hwind : ∀ key, ∀ col ∈ (windUpAdmin pre s key).collections,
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

theorem told_bindings_subset (happenings : List KelGroups.Sovereign.Happening)
    (s : State) :
    ∀ b ∈ (KelGroups.told (integration name auth C skew) happenings s).bindings,
      b ∈ s.bindings := by
  induction happenings generalizing s with
  | nil => exact fun _ h => h
  | cons happening rest ih =>
    exact fun b hb => baseHook_bindings_subset _ _ _ _ s b (ih _ b hb)

/-- An unspent authorization outlives every happening that leaves its
collection and closes no question about it. -/
theorem told_keeps_live (happenings : List KelGroups.Sovereign.Happening)
    (s : State) (c : CollId) (a : LiveAuth) (ht : a.target = .permission c)
    (ha : a ∈ s.live)
    (hquiet : NothingDecidedAbout (.permission c) s.bindings s.votes
      (KelGroups.told (integration name auth C skew) happenings s).votes)
    (hp : targetPresent (KelGroups.told (integration name auth C skew)
      happenings s) (.permission c) = true) :
    a ∈ (KelGroups.told (integration name auth C skew) happenings s).live := by
  induction happenings generalizing s with
  | nil => exact ha
  | cons happening rest ih =>
    refine ih _ (baseHook_keeps_live ha ?_ ?_) ?_ hp
    · rw [ht]
      exact nothingDecidedAbout_part hquiet (fun _ h => h) (fun _ h => h)
        (authStep_told name auth C skew rest _).1
    · rw [ht]
      exact told_present name auth C skew rest _ c hp
    · exact nothingDecidedAbout_part hquiet (baseHook_bindings_subset _ _ _ _ s)
        (authStep_baseHook _ _ _ _ s).1 (fun _ h => h)

/-- **A happening that closes a bound question negatively leaves the
authorization**, however many happenings follow that keep the collection and
close no other question about it. -/
theorem told_mints_negative
    (before after : List KelGroups.Sovereign.Happening)
    (happening : KelGroups.Sovereign.Happening) (s : State) (c : CollId)
    (qid : KelGroups.Vote.QuestionId)
    (h : closesNegativeBound
      (KelGroups.told (integration name auth C skew) before s)
      (KelGroups.tell (integration name auth C skew)
        (KelGroups.told (integration name auth C skew) before s) happening)
      none c qid = true)
    (hlater : decidesAbout
      (KelGroups.tell (integration name auth C skew)
        (KelGroups.told (integration name auth C skew) before s) happening)
      (KelGroups.told (integration name auth C skew)
        (before ++ happening :: after) s) none (.permission c) = false)
    (hp : targetPresent (KelGroups.told (integration name auth C skew)
      (before ++ happening :: after) s) (.permission c) = true) :
    ∃ a ∈ (KelGroups.told (integration name auth C skew)
        (before ++ happening :: after) s).live,
      a.questionId = qid ∧ a.target = .permission c ∧ a.verdict = .negative := by
  simp only [closesNegativeBound, Bool.and_eq_true, decide_eq_true_eq] at h
  obtain ⟨⟨⟨⟨⟨r, hr, hrq, hrv, hcount⟩, hfresh⟩, hbind⟩, hpres⟩, honly⟩ := h
  subst hrq
  have hsplit : KelGroups.told (integration name auth C skew)
      (before ++ happening :: after) s
      = KelGroups.told (integration name auth C skew) after
          (KelGroups.tell (integration name auth C skew)
            (KelGroups.told (integration name auth C skew) before s) happening)
      := by
    simp [KelGroups.told, List.foldl_append]
  have hquiet := (decidesAbout_false_iff _ _ _ _).mp hlater
  rw [hsplit] at hp hquiet ⊢
  refine ⟨{ questionId := r.questionId, target := .permission c,
            verdict := r.verdict }, ?_, rfl, rfl, hrv⟩
  refine told_keeps_live name auth C skew after _ c _ rfl
    (baseHook_mints hr hfresh hbind (fun r' hr' hf' hm => ?_) hcount hpres) hquiet hp
  obtain ⟨hq, hv⟩ := honly r' hr' hf' _ hm rfl
  exact ⟨hq, hv.trans hrv.symm⟩

end

/-! #### Persistence until spent or replaced -/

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
    (hd : e ≠ .denyPermission c)
    (hquiet : NothingDecidedAbout a.target (bindingsAt s (some e)) s.votes s'.votes) :
    a ∈ s'.live := by
  cases e with
  | openQuestion qid kind =>
    simp only [appFoldCore] at h
    exact voteApply_keeps_live h ha hquiet
  | cast qid b =>
    simp only [appFoldCore] at h
    exact voteApply_keeps_live h ha hquiet
  | renounce qid =>
    simp only [appFoldCore] at h
    exact voteApply_keeps_live h ha hquiet
  | openBound qid kind t =>
    simp only [appFoldCore] at h
    split at h
    · exact voteApply_keeps_live h ha hquiet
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
    (hlater : decidesAbout s' next.appFold none (.permission c) = false)
    (hp : targetPresent next.appFold (.permission c) = true) :
    ∃ a ∈ next.appFold.live,
      a.questionId = qid ∧ a.target = .permission c ∧ a.verdict = .negative := by
  simp only [closesNegativeBound, Bool.and_eq_true, decide_eq_true_eq] at h
  obtain ⟨⟨⟨⟨⟨r, hr, hrq, hrv, hcount⟩, hfresh⟩, hbind⟩, hpres⟩, honly⟩ := h
  subst hrq
  obtain ⟨e', s'', hdec', hcore', hres⟩ := apply_app_ok happly hdata
  obtain rfl : e' = e := Option.some.inj (hdec'.symm.trans hdec)
  obtain rfl : s'' = s' := Except.ok.inj (hcore'.symm.trans hcore)
  have hquiet := (decidesAbout_false_iff _ _ _ _).mp hlater
  rw [hres] at hp hquiet ⊢
  have hmint := appFoldCore_mints hcore hr hfresh hbind (fun r' hr' hf' hm => by
    obtain ⟨hq, hv⟩ := honly r' hr' hf' _ hm rfl
    exact ⟨hq, hv.trans hrv.symm⟩) hcount
  refine ⟨{ questionId := r.questionId, target := .permission c,
            verdict := r.verdict }, ?_, rfl, rfl, hrv⟩
  refine told_keeps_live name auth C skew _ _ c _ rfl ?_ ?_ hp
  · exact List.mem_filter.mpr ⟨hmint, hpres⟩
  · exact nothingDecidedAbout_part hquiet (fun b hb => (List.mem_filter.mp hb).1)
      (fun _ h => h) (fun _ h => h)

/-- **Persistence.** A negative authorization for collection `c` survives every
action that keeps `c`, is not an applied `denyPermission c` and closes no
question about `c`. -/
theorem apply_keeps_negative {c : CollId} {a : LiveAuth}
    (happly : apply name auth C skew hosted now gs action = some (next, out))
    (ha : a ∈ gs.appFold.live) (hv : a.verdict = .negative)
    (ht : a.target = .permission c)
    (hd : ¬(out = .applied ∧ eventOf action = some (.denyPermission c)))
    (hmet : targetPresent (met name auth C skew gs action) (.permission c) = true)
    (hpres : targetPresent next.appFold (.permission c) = true)
    (hnew : decidesAbout gs.appFold next.appFold (eventOf action) (.permission c)
      = false) :
    a ∈ next.appFold.live := by
  have hquiet := (decidesAbout_false_iff _ _ _ _).mp hnew
  have hold := subset_bindingsAt gs.appFold (eventOf action)
  have hmetb : ∀ b ∈ (met name auth C skew gs action).bindings,
      b ∈ gs.appFold.bindings :=
    told_bindings_subset name auth C skew _ gs.appFold
  have hmetv : ∀ r ∈ gs.appFold.votes.closed,
      r ∈ (met name auth C skew gs action).votes.closed :=
    (authStep_told name auth C skew _ gs.appFold).1
  have hpassed : (∀ r ∈ (met name auth C skew gs action).votes.closed,
        r ∈ next.appFold.votes.closed) →
      a ∈ (met name auth C skew gs action).live := fun hle =>
    told_keeps_live name auth C skew
      (brought name auth C skew gs action).passed gs.appFold c a ht ha
      (nothingDecidedAbout_part hquiet hold (fun _ h => h) hle) hmet
  rcases apply_cases happly with ⟨hout, e, s', hevent, hcore, hres⟩ | ⟨-, heq⟩
  · have hcorev := (authStep_appFoldCore hcore).1
    have hlastv : ∀ r ∈ s'.votes.closed, r ∈ next.appFold.votes.closed := by
      rw [hres]
      exact (authStep_told name auth C skew _ (pruneAuth s')).1
    have hb : ∀ b ∈ bindingsAt (met name auth C skew gs action) (some e),
        b ∈ bindingsAt gs.appFold (eventOf action) := by
      rw [hevent]
      exact bindingsAt_mono hmetb (some e)
    have hkeep := appFoldCore_keeps_negative hcore
      (hpassed (fun r hr => hlastv r (hcorev r hr))) hv ht
      (fun hh => hd ⟨hout, by rw [hevent, hh]⟩)
      (by rw [ht]; exact nothingDecidedAbout_part hquiet hb hmetv hlastv)
    rw [hres] at hpres hquiet ⊢
    refine told_keeps_live name auth C skew _ _ c a ht ?_ ?_ hpres
    · refine List.mem_filter.mpr ⟨hkeep, ?_⟩
      have := told_present name auth C skew _ _ c hpres
      rw [targetPresent_pruneAuth] at this
      rw [ht]
      exact this
    · exact nothingDecidedAbout_part hquiet
        (fun b hbm => hb b (appFoldCore_bindings_subset hcore b
          (List.mem_filter.mp hbm).1))
        (fun r hr => hcorev r (hmetv r hr)) (fun _ h => h)
  · have hle : ∀ r ∈ (met name auth C skew gs action).votes.closed,
        r ∈ next.appFold.votes.closed := by
      rw [heq]
      exact (authStep_told name auth C skew _ _).1
    have hpassed := hpassed hle
    rw [heq] at hpres hquiet ⊢
    exact told_keeps_live name auth C skew _ _ c a ht hpassed
      (nothingDecidedAbout_part hquiet (fun b hbm => hold b (hmetb b hbm))
        hmetv (fun _ h => h)) hpres

/-- **The continuation holds.** Replaying actions that keep `c`, never spend
and close nothing about it leaves the authorization unspent, `c` present, and the aggregate a production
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
          simp only [Bool.and_eq_true, Bool.not_eq_true'] at hpres
          exact runHolding_keeps_negative hv ht rest next gsN
            (.admit hist hosted now action happly)
            (apply_keeps_negative happly ha hv ht hne hpres.1.1 hpres.1.2
              hpres.2)
            hpres.1.2 hrun
        · cases hrun
    · cases hrun

/-- **No stranding until replaced.** In a production history, once a negative
authorization for the permission of collection `c` is unspent, every
continuation that keeps `c`, does not spend it and closes no other question
about `c` is again a production history in which `c` is present and the
authorization is unspent. The unspent authorization is what `denyPermission c`
spends; see `spend_refunds`. It is minted by the part of an action that closes
the bound question: `told_mints_negative` for a happening,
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

/-- What the account of `u` takes when `col` is dissolved: a member their own
pledges, the common fund those of everybody who has left. -/
def givenBack (view : KelGroups.GroupView) (col : Collection) (u : KelGroups.Key) : Int :=
  sumPledges ((toPayees view (col.accepted ++ col.pending)).filter (fun p => p.user == u))

/-- A member is given back exactly what they pledged. -/
theorem givenBack_member {view : KelGroups.GroupView} {col : Collection}
    {u : KelGroups.Key} (hu : u ≠ comuneId)
    (hm : KelGroups.GroupView.isMember u view = true) :
    givenBack view col u = pledgedBy col u := by
  have same : ∀ l : List Pledge,
      sumPledges ((toPayees view l).filter (fun p => p.user == u))
        = sumPledges (l.filter (fun p => p.user == u)) := by
    intro l
    induction l with
    | nil => rfl
    | cons p t ih =>
      show sumPledges ((({ p with user := payee view p.user } : Pledge)
          :: toPayees view t).filter (fun q => q.user == u)) = _
      have who : (payee view p.user == u) = (p.user == u) := by
        unfold payee
        split
        · rfl
        · next h =>
          have : p.user ≠ u := fun e => h (e ▸ hm)
          rw [beq_eq_false_iff_ne.mpr (Ne.symm hu), beq_eq_false_iff_ne.mpr this]
      rw [List.filter_cons, List.filter_cons]
      dsimp only
      rw [who]
      split
      · simp only [sumPledges, ih]
      · exact ih
  exact same _

/-- Somebody who is not a member is given back nothing. -/
theorem givenBack_stranger {view : KelGroups.GroupView} {col : Collection}
    {u : KelGroups.Key} (hu : u ≠ comuneId)
    (hm : KelGroups.GroupView.isMember u view = false) : givenBack view col u = 0 := by
  have none : (toPayees view (col.accepted ++ col.pending)).filter
      (fun p => p.user == u) = [] := by
    refine List.filter_eq_nil_iff.mpr (fun p hp => ?_)
    obtain ⟨q, _, rfl⟩ := List.mem_map.mp hp
    show ¬(payee view q.user == u) = true
    rw [beq_iff_eq]
    intro e
    rcases payee_member_or_fund view q.user with h | h
    · exact hu (e ▸ h)
    · rw [e, hm] at h
      cases h
  rw [givenBack, none]
  rfl

/-- **Spending refunds.** The negative continuation hands each member who
pledged on `c` exactly the sum of their pledges, and the common fund the
pledges of those who have left, and conserves money: what leaves escrow
arrives in the accounts. -/
theorem denyByClosure_refunds {view : KelGroups.GroupView} {s s' : State}
    {c : CollId} (h : denyByClosure view s c = some s') :
    ∃ col, pullCollection c s.collections = some (col, s'.collections)
      ∧ (∀ u, bal s'.conti u = bal s.conti u + givenBack view col u)
      ∧ sumBal s'.conti + escrowSum s'.collections
        = sumBal s.conti + escrowSum s.collections := by
  obtain ⟨a, rest, col, cs, _, hcol, hs⟩ := denyByClosure_spec h
  subst hs
  refine ⟨col, hcol,
    fun u => bal_refundAll (toPayees view (col.accepted ++ col.pending)) s.conti u, ?_⟩
  have hsum := pullCollection_sum hcol
  show sumBal (refundAll s.conti (toPayees view (col.accepted ++ col.pending)))
      + escrowSum cs = sumBal s.conti + escrowSum s.collections
  rw [refundAll_sum, sumPledges_toPayees, sumPledges_append, hsum]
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
          = bal (met name auth C skew gs action).conti u
            + givenBack (KelGroups.keyedView name
                (brought name auth C skew gs action).view) col u := by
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
succeeds and refunds every pledge to its payee exactly.** -/
theorem spend_refunds {view : KelGroups.GroupView} {s : State} {c : CollId} {a : LiveAuth}
    (ha : a ∈ s.live) (hv : a.verdict = .negative) (ht : a.target = .permission c)
    (hp : targetPresent s (.permission c) = true) :
    ∃ s' col, denyByClosure view s c = some s'
      ∧ pullCollection c s.collections = some (col, s'.collections)
      ∧ (∀ u, bal s'.conti u = bal s.conti u + givenBack view col u)
      ∧ sumBal s'.conti + escrowSum s'.collections
        = sumBal s.conti + escrowSum s.collections := by
  obtain ⟨hit, rest, hpull⟩ := pullLive_of_mem ha ht hv
  obtain ⟨col, cs, hcol⟩ := pullCollection_of_present hp
  have hden : denyByClosure view s c = some { s with
      live := rest,
      conti := refundAll s.conti (toPayees view (col.accepted ++ col.pending)),
      collections := cs } := by
    simp [denyByClosure, hpull, hcol]
  obtain ⟨col', hcol', hbal, hsum⟩ := denyByClosure_refunds hden
  exact ⟨_, col', hden, hcol', hbal, hsum⟩

/-- `votedNo` reads what is held: an unused negative authorization for `c`, and a
closure of the same question that the votes decided. -/
theorem votedNo_iff (s : State) (c : CollId) :
    votedNo s c = true ↔
      ∃ a ∈ s.live, a.target = .permission c ∧ a.verdict = .negative
        ∧ ∃ r ∈ s.votes.closed, r.questionId = a.questionId ∧ votesDecided r.cause = true := by
  simp [votedNo, List.any_eq_true, and_assoc]

/-- **Nobody dissolves a collection without the votes.** An applied
`denyPermission c` met a held no whose question the votes decided: not one taken
back by who asked it, nor one whose asker went. -/
theorem deny_needs_votes {name : Ident → KelGroups.Key}
    {auth : BackdonateAuth} {C : Assumptions} {skew now : Nat}
    {hosted : Ident → Bool} {gs next : KelGroups.GroupState State}
    {action : Action} {data : Nat} {c : CollId}
    (h : apply name auth C skew hosted now gs action = some (next, .applied))
    (hdata : action.payload = .app data)
    (hevent : decodeEvent data = some (.denyPermission c)) :
    ∃ a ∈ (met name auth C skew gs action).live,
      a.target = .permission c ∧ a.verdict = .negative
        ∧ ∃ r ∈ (met name auth C skew gs action).votes.closed,
            r.questionId = a.questionId ∧ votesDecided r.cause = true := by
  obtain ⟨e, s', hdec, hcore, _⟩ := apply_app_ok h hdata
  obtain rfl : e = .denyPermission c := Option.some.inj (hdec.symm.trans hevent)
  simp only [appFoldCore] at hcore
  split at hcore
  · next hboth => exact (votedNo_iff _ _).mp (Bool.and_eq_true_iff.mp hboth).2
  · cases hcore

/-- **A no of the votes is enough.** Any responsabile spends it, and every pledge
goes back to its payee exactly. -/
theorem voted_no_refunds {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s : State} {c : CollId}
    (hs : isResponsabile view signer = true) (hv : votedNo s c = true)
    (hp : targetPresent s (.permission c) = true) :
    ∃ s' col, appFoldCore auth threshold signer view s (.denyPermission c) = .ok s'
      ∧ pullCollection c s.collections = some (col, s'.collections)
      ∧ (∀ u, bal s'.conti u = bal s.conti u + givenBack view col u) := by
  obtain ⟨a, ha, ht, hn, _⟩ := (votedNo_iff s c).mp hv
  obtain ⟨s', col, hd, hcol, hbal, _⟩ := spend_refunds (view := view) ha hn ht hp
  exact ⟨s', col, by simp [appFoldCore, hs, hv, hd, ofOption], hcol, hbal⟩

#print axioms deny_needs_votes
#print axioms voted_no_refunds
#print axioms syncAuth_keeps_unvoted
#print axioms apply_mints_negative
#print axioms apply_keeps_negative
#print axioms told_mints_negative
#print axioms noStranding_of_history
#print axioms holdsNegativeAuth_iff
#print axioms spend_refunds
#print axioms givenBack_member
#print axioms givenBack_stranger
#print axioms apply_deny_refunds

end Reactivegas.Composition
