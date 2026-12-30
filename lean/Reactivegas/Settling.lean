import Reactivegas.Adoption
import Reactivegas.CompositionRefund

/-!
# A pledge is the most a member pays

A piece of cheese is never exactly a kilogram: what it costs is known when it is
bought. So a member pledges the most they are willing to pay, and that money is set
aside. The buyer accepts it or gives it back, and never changes it. When the buyer
closes the purchase they say what each member's part came to, never more than the
pledge, and in the same step the rest goes back to that member.

Only a member changes their own pledge, up or down, until the last day to order;
what they changed waits for the buyer again, as a changed order does.

These are newer rules than the ones in force. A group has them when its admins vote
for them, and what was signed before stays judged by the rules of its time.
-/

namespace Reactivegas.Buying

open KelGroups (Key GroupView)

/-! ## Closing -/

/-- What the buyer says the part of `u` came to; nothing said is zero. -/
def spentOn (spent : List (Key × Int)) (u : Key) : Int := (spent.lookup u).getD 0

/-- Does the buyer say a figure for each accepted pledge, and for nobody else, none
below zero and none above the pledge? -/
def fits (accepted : List Pledge) (spent : List (Key × Int)) : Bool :=
  spent.length == accepted.length
    && accepted.all fun p =>
      (spent.lookup p.user).any fun v => decide (0 ≤ v) && decide (v ≤ p.amount)

/-- What is left of each pledge. -/
def leftOver (accepted : List Pledge) (spent : List (Key × Int)) : List Pledge :=
  accepted.map fun p => ⟨p.user, p.amount - spentOn spent p.user⟩

/-- The rest was not spent: it is in the buyer's cash still, and on the members'
accounts again. That of somebody who has left goes to the common fund. -/
def returned (view : GroupView) (buyer : Key) (s : State) (left : List Pledge) : State :=
  { s with
    conti := refundAll s.conti (toPayees view left),
    casse := bump s.casse buyer (sumPledges left) }

/-- Closing a purchase: it is closed under the conditions there have always been,
and the rest of each pledge goes back. -/
def settled (auth : BackdonateAuth) (time : Nat)
    (threshold : KelGroups.Sovereign.ThresholdRule) (signer : Key) (view : GroupView)
    (w : Buying) (c : CollId) (spent : List (Key × Int)) : Except StepError Buying :=
  match pullCollection c w.money.collections with
  | none => .error StepError.rejected
  | some (col, _) =>
    if fits col.accepted spent then
      match fold auth time threshold signer view w (.money (.closePurchase c)) with
      | .ok closed =>
        .ok { closed with money := returned view signer closed.money (leftOver col.accepted spent) }
      | .error err => .error err
    else .error StepError.rejected

/-! ## Changing one's own pledge -/

/-- May `u`, who `had` pledged on a purchase without an offer, have `v` there? More only
while the common fund is not below zero, and never more than their account holds. Who
has nothing there, or was brought to nothing by the buyer under earlier rules, pledges
anew this way too. -/
def mayChange (view : GroupView) (w : Buying) (u : Key) (c : CollId) (had v : Int) : Bool :=
  GroupView.isMember u view && !isBound w.supply c && decide (0 ≤ v)
    && decide (v ≠ had) && !(decide (stalled w.money) && decide (had < v))
    && decide (0 ≤ bal w.money.conti u + had - v)

/-- A member's own pledge, put in place of the one before: it waits for the buyer
again, unless it is the buyer's own. -/
def changed (view : GroupView) (w : Buying) (u : Key) (c : CollId) (v : Int) :
    Option Buying := do
  let (col, rest) ← pullCollection c w.money.collections
  demand (mayChange view w u c (pledgedBy u col) v)
  pure { w with money := { w.money with
    conti := bump w.money.conti u (pledgedBy u col - v),
    collections := repledged col u v :: rest } }

/-! ## The rules -/

/-- Today's rules, but for a change to a pledge and for the closing. -/
def foldMost (auth : BackdonateAuth) :
    KelGroups.IntegratedAppFold Buying BuyingEvent StepError :=
  fun time threshold signer view w event =>
    match event with
    | .money (.correctPledge u c v) =>
        if signer == u && !tooLate time w.supply c then
          match changed view w u c v with
          | some w' => .ok w'
          | none => .error StepError.rejected
        else .error StepError.rejected
    | .money (.closePurchase _) => .error StepError.rejected
    | .settle c spent => settled auth time threshold signer view w c spent
    | other => fold auth time threshold signer view w other

/-- The rules where a pledge is the most a member pays, as one version. -/
def pledgeIsTheMost (auth : BackdonateAuth) (decode : Nat → Option BuyingEvent) :
    MoneyRules where
  decode := decode
  appFold := foldMost auth
  baseHook := hook

/-! ## What holds -/

variable {auth : BackdonateAuth} {time : Nat}
  {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
  {w w' : Buying}

theorem settled_spec {c : CollId} {spent : List (Key × Int)}
    (h : settled auth time threshold signer view w c spent = .ok w') :
    ∃ col rest closed, pullCollection c w.money.collections = some (col, rest)
      ∧ fits col.accepted spent = true
      ∧ fold auth time threshold signer view w (.money (.closePurchase c)) = .ok closed
      ∧ w' = { closed with
          money := returned view signer closed.money (leftOver col.accepted spent) } := by
  unfold settled at h
  split at h
  · cases h
  · next col rest hp =>
    split at h
    · next ok =>
      split at h
      · next closed hc => cases h; exact ⟨col, rest, closed, hp, ok, hc, rfl⟩
      · cases h
    · cases h

theorem changed_spec {u : Key} {c : CollId} {v : Int} (h : changed view w u c v = some w') :
    ∃ col rest, pullCollection c w.money.collections = some (col, rest)
      ∧ mayChange view w u c (pledgedBy u col) v = true
      ∧ w' = { w with money := { w.money with
          conti := bump w.money.conti u (pledgedBy u col - v),
          collections := repledged col u v :: rest } } := by
  simp only [changed, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at h
  obtain ⟨⟨col, rest⟩, hp, _, may, e⟩ := h
  cases e
  exact ⟨col, rest, hp, demand_eq_true_of_some may, rfl⟩

/-- **Nobody pays more than they pledged**, and nobody is given back more. -/
theorem nobody_pays_more {accepted : List Pledge} {spent : List (Key × Int)}
    (h : fits accepted spent = true) {p : Pledge} (hp : p ∈ accepted) :
    0 ≤ spentOn spent p.user ∧ spentOn spent p.user ≤ p.amount := by
  simp only [fits, Bool.and_eq_true, List.all_eq_true] at h
  have own := h.2 p hp
  cases e : spent.lookup p.user with
  | none => simp [e] at own
  | some v => simpa [e, spentOn] using own

theorem leftOver_nonneg {accepted : List Pledge} {spent : List (Key × Int)}
    (h : fits accepted spent = true) : ∀ p ∈ leftOver accepted spent, 0 ≤ p.amount := by
  intro p hp
  simp only [leftOver, List.mem_map] at hp
  obtain ⟨q, hq, rfl⟩ := hp
  have := nobody_pays_more h hq
  dsimp only
  omega

theorem moneySound_returned {s : State} {left : List Pledge} (hs : MoneySound s)
    (h : ∀ p ∈ left, 0 ≤ p.amount) : MoneySound (returned view signer s left) := by
  refine ⟨?_, fun u hu => ?_, hs.pledges⟩
  · have := hs.conserved
    simp only [conservation, returned] at this ⊢
    rw [refundAll_sum, sumPledges_toPayees, bump_sum]
    omega
  · have more : bal (refundAll s.conti (toPayees view left)) u ≥ bal s.conti u :=
      refundAll_bal_ge fun p hp => by
        obtain ⟨q, hq, e⟩ := amount_of_mem_toPayees hp
        rw [e]; exact h q hq
    have := hs.accounts u hu
    simp only [returned]
    omega

theorem promised_settled {c : CollId} {spent : List (Key × Int)} (p : Promised w)
    (h : settled auth time threshold signer view w c spent = .ok w') : Promised w' := by
  obtain ⟨col, rest, closed, _, ok, hc, rfl⟩ := settled_spec h
  have q := promised_fold p hc
  exact ⟨moneySound_returned q.sound (leftOver_nonneg ok),
    ⟨q.matched.numbers, q.matched.rows, q.matched.once, q.matched.orders, q.matched.held,
      q.matched.paid⟩⟩

theorem promised_changed {u : Key} {c : CollId} {v : Int} (p : Promised w)
    (h : changed view w u c v = some w') : Promised w' := by
  obtain ⟨col, rest, hp, may, rfl⟩ := changed_spec h
  simp only [mayChange, Bool.and_eq_true, decide_eq_true_eq, Bool.not_eq_true'] at may
  obtain ⟨⟨⟨⟨⟨_, free⟩, v0⟩, _⟩, _⟩, holds⟩ := may
  have hcol := pullCollection_mem hp
  have number := pullCollection_id hp
  have m := p.matched
  refine ⟨⟨?_, fun k hk => ?_, fun y hy q hr => ?_⟩, ?_, fun y hy => ?_, m.once, m.orders,
    fun b hb => ?_, fun b hb name hn => ?_⟩
  · have hc := p.sound.conserved
    simp only [conservation] at hc ⊢
    rw [pullCollection_sum hp] at hc
    rw [bump_sum, escrowSum_cons, escrow_repledged _ _ v0]
    omega
  · dsimp only
    by_cases e : k = u
    · rw [e, bal_bump]; omega
    · rw [bal_bump_ne e]; exact p.sound.accounts k hk
  · rcases List.mem_cons.mp hy with rfl | hy
    · have hr := (repledged_rows ..).mem_iff.mp hr
      simp only [List.mem_append, List.mem_filter] at hr
      rcases hr with hr | ⟨hr, _⟩ | ⟨hr, _⟩
      · split at hr
        · rw [List.mem_singleton] at hr; subst hr; exact v0
        · cases hr
      · exact p.sound.pledges col hcol q (List.mem_append_left _ hr)
      · exact p.sound.pledges col hcol q (List.mem_append_right _ hr)
    · exact p.sound.pledges y (pullCollection_sublist hp y hy) q hr
  · have n := ((pulled hp).map (·.id)).nodup_iff.mp m.numbers
    simpa using n
  · rcases List.mem_cons.mp hy with rfl | hy
    · exact rows_repledged u _ (m.rows col hcol)
    · exact m.rows y (pullCollection_sublist hp y hy)
  · obtain ⟨x, hx, ex, rx⟩ := m.held b hb
    rcases List.mem_cons.mp ((pulled hp).mem_iff.mp hx) with rfl | hr
    · exact ⟨_, List.mem_cons_self, by simpa using ex, by simpa using rx⟩
    · exact ⟨x, List.mem_cons_of_mem _ hr, ex, rx⟩
  · obtain ⟨offer, ho, paid⟩ := m.paid b hb name hn
    refine ⟨offer, ho, fun y hy ey key => ?_⟩
    rcases List.mem_cons.mp hy with rfl | hy
    · have here : b.purchase = c := by
        rw [← ey, ← number]; simp
      have bound : isBound w.supply c = true := here ▸ bound_of m.once hb (by rw [hn]; rfl)
      rw [bound] at free; cases free
    · exact paid y (pullCollection_sublist hp y hy) ey key

/-- What is signed under these rules is one of the two new things, or is judged as
it is today. -/
theorem foldMost_cases {event : BuyingEvent}
    (h : foldMost auth time threshold signer view w event = .ok w') :
    (∃ u c v, event = .money (.correctPledge u c v) ∧ signer = u
        ∧ tooLate time w.supply c = false ∧ changed view w u c v = some w')
      ∨ (∃ c spent, event = .settle c spent
        ∧ settled auth time threshold signer view w c spent = .ok w')
      ∨ ((∀ u c v, event ≠ .money (.correctPledge u c v))
        ∧ (∀ c, event ≠ .money (.closePurchase c))
        ∧ fold auth time threshold signer view w event = .ok w') := by
  unfold foldMost at h
  split at h
  · next u c v =>
    split at h
    · next own =>
      split at h
      · next hc =>
        cases h
        simp only [Bool.and_eq_true, beq_iff_eq, Bool.not_eq_true'] at own
        exact .inl ⟨u, c, v, rfl, own.1, own.2, hc⟩
      · cases h
    · cases h
  · cases h
  · next c spent => exact .inr (.inl ⟨c, spent, rfl, h⟩)
  · next noChange noClose _ =>
    exact .inr (.inr ⟨noChange, noClose, h⟩)

/-- **These rules keep what every version owes**: the books add up, no account goes
below zero, and on a purchase by an offer each member's money is their order. -/
theorem pledgeIsTheMost_keeps (auth : BackdonateAuth) (decode : Nat → Option BuyingEvent) :
    Keeps (pledgeIsTheMost auth decode) where
  signed p h := by
    rcases foldMost_cases h with ⟨_, _, _, _, _, _, hc⟩ | ⟨_, _, _, hs⟩ | ⟨_, _, hf⟩
    · exact promised_changed p hc
    · exact promised_settled p hs
    · exact promised_fold p hf
  happened := (rulesToday_keeps auth decode).happened
  adopted := (rulesToday_keeps auth decode).adopted

/-- **Only the member changes their pledge**: whoever else signs a change, the buyer
too, is refused. -/
theorem only_the_member_changes {u : Key} {c : CollId} {v : Int} (other : signer ≠ u) :
    foldMost auth time threshold signer view w (.money (.correctPledge u c v))
      = .error StepError.rejected := by
  simp [foldMost, other]

/-- A purchase is not closed without saying what each part came to. -/
theorem no_closing_without_figures {c : CollId} :
    foldMost auth time threshold signer view w (.money (.closePurchase c))
      = .error StepError.rejected := rfl

/-! ## What closing does to the money -/

/-- Closing under today's conditions: the buyer's own purchase, voted, with nothing
waiting; the whole of the pledges leaves the buyer's cash and no account moves. -/
theorem closing_spec {closed : Buying} {c : CollId}
    (h : fold auth time threshold signer view w (.money (.closePurchase c)) = .ok closed) :
    ∃ col rest, pullCollection c w.money.collections = some (col, rest)
      ∧ col.referente = signer ∧ col.permitted = true ∧ col.pending = []
      ∧ closed.money.conti = w.money.conti
      ∧ closed.money.casse = bump w.money.casse signer (-(sumPledges col.accepted))
      ∧ closed.money.collections = rest := by
  have moved : appFold auth threshold signer view w.money (.closePurchase c)
      = .ok closed.money := fold_money h
  unfold appFold at moved
  split at moved
  · next t ht =>
    have hs : step view w.money signer (.closePurchase c) auth = some t := by
      simp only [appFoldCore] at ht
      cases o : step view w.money signer (.closePurchase c) auth with
      | none => rw [o] at ht; cases ht
      | some x => rw [o] at ht; cases ht; rfl
    simp only [step, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at hs
    obtain ⟨⟨col, rest⟩, hp, _, hd, hs⟩ := hs
    cases hs
    have ok := demand_eq_true_of_some hd
    simp only [Bool.and_eq_true, beq_iff_eq, List.isEmpty_iff] at ok
    have eq := Except.ok.inj moved
    refine ⟨col, rest, hp, ok.1.1.1.2, ok.1.1.2, ok.1.2, ?_, ?_, ?_⟩
    · rw [← eq]; rfl
    · rw [← eq, ← ok.1.1.1.2]; rfl
    · rw [← eq]; rfl
  · cases moved

theorem sum_leftOver (accepted : List Pledge) (spent : List (Key × Int)) :
    sumPledges (leftOver accepted spent)
      = sumPledges accepted - (accepted.map fun p => spentOn spent p.user).sum := by
  induction accepted with
  | nil => rfl
  | cons p t ih =>
    simp only [leftOver, List.map_cons, sumPledges, List.sum_cons] at ih ⊢
    omega

/-- **Closing takes from the buyer's cash what was really spent**: the sum of the
figures, not the sum of the pledges. The purchase is the buyer's own, voted, and
over. -/
theorem closing_spends_what_was_said {c : CollId} {spent : List (Key × Int)}
    (h : settled auth time threshold signer view w c spent = .ok w') :
    ∃ col rest, pullCollection c w.money.collections = some (col, rest)
      ∧ col.referente = signer ∧ col.permitted = true ∧ col.pending = []
      ∧ w'.money.collections = rest
      ∧ bal w'.money.casse signer = bal w.money.casse signer
          - (col.accepted.map fun p => spentOn spent p.user).sum := by
  obtain ⟨col, rest, closed, hp, _, hc, rfl⟩ := settled_spec h
  obtain ⟨col', rest', hp', mine, voted, none, _, cash, left⟩ := closing_spec hc
  rw [hp] at hp'
  cases hp'
  refine ⟨col, rest, hp, mine, voted, none, left, ?_⟩
  simp only [returned, cash, bal_bump, sum_leftOver]
  omega

theorem share_of_member {u : Key} (notFund : u ≠ comuneId)
    (here : GroupView.isMember u view = true) (l : List Pledge) :
    sumPledges ((toPayees view l).filter fun p => p.user == u)
      = sumPledges (l.filter fun p => p.user == u) := by
  induction l with
  | nil => rfl
  | cons p t ih =>
    show sumPledges ((({ p with user := payee view p.user } : Pledge)
        :: toPayees view t).filter fun q => q.user == u) = _
    have who : (payee view p.user == u) = (p.user == u) := by
      unfold payee
      split
      · rfl
      · next h =>
        have other : p.user ≠ u := fun e => h (e ▸ here)
        rw [beq_eq_false_iff_ne.mpr (Ne.symm notFund), beq_eq_false_iff_ne.mpr other]
    rw [List.filter_cons, List.filter_cons]
    dsimp only
    rw [who]
    split
    · simp only [sumPledges, ih]
    · exact ih

theorem leftOver_absent {accepted : List Pledge} {spent : List (Key × Int)} {u : Key}
    (out : ∀ p ∈ accepted, p.user ≠ u) :
    (leftOver accepted spent).filter (fun p => p.user == u) = [] := by
  refine List.filter_eq_nil_iff.mpr fun p hp => ?_
  simp only [leftOver, List.mem_map] at hp
  obtain ⟨q, hq, rfl⟩ := hp
  simpa using out q hq

theorem leftOver_own {accepted : List Pledge} {spent : List (Key × Int)}
    (once : (accepted.map (·.user)).Nodup) {p : Pledge} (mem : p ∈ accepted) :
    sumPledges ((leftOver accepted spent).filter fun q => q.user == p.user)
      = p.amount - spentOn spent p.user := by
  induction accepted with
  | nil => cases mem
  | cons a t ih =>
    rw [List.map_cons, List.nodup_cons] at once
    show sumPledges (((⟨a.user, a.amount - spentOn spent a.user⟩ : Pledge)
      :: leftOver t spent).filter fun q => q.user == p.user) = _
    rw [List.filter_cons]
    rcases List.mem_cons.mp mem with rfl | later
    · have out : ∀ q ∈ t, q.user ≠ p.user := fun q hq e =>
        once.1 (List.mem_map.mpr ⟨q, hq, e⟩)
      rw [leftOver_absent out]
      simp [sumPledges]
    · have other : a.user ≠ p.user := fun e =>
        once.1 (List.mem_map.mpr ⟨p, later, e.symm⟩)
      simp only [beq_eq_false_iff_ne.mpr other]
      exact ih once.2 later

/-- **The rest comes back**: a member of the group has on their account again what
they pledged less what their part came to. -/
theorem the_rest_comes_back {c : CollId} {spent : List (Key × Int)} (r : Matched w)
    (h : settled auth time threshold signer view w c spent = .ok w')
    {col : Collection} {rest : List Collection}
    (hp : pullCollection c w.money.collections = some (col, rest))
    {p : Pledge} (mem : p ∈ col.accepted) (notFund : p.user ≠ comuneId)
    (here : GroupView.isMember p.user view = true) :
    bal w'.money.conti p.user
      = bal w.money.conti p.user + (p.amount - spentOn spent p.user) := by
  obtain ⟨col', rest', closed, hp', _, hc, rfl⟩ := settled_spec h
  rw [hp] at hp'
  cases hp'
  obtain ⟨_, _, hq, _, _, empty, accounts, _, _⟩ := closing_spec hc
  rw [hp] at hq
  cases hq
  have once : (col.accepted.map (·.user)).Nodup := by
    simpa [rowsOf, empty] using r.rows col (pullCollection_mem hp)
  simp only [returned]
  rw [Reactivegas.Composition.bal_refundAll, share_of_member notFund here, leftOver_own once mem, accounts]

/-- Who pledged nothing there sees no change on their account. -/
theorem others_are_not_touched {c : CollId} {spent : List (Key × Int)}
    (h : settled auth time threshold signer view w c spent = .ok w')
    {col : Collection} {rest : List Collection}
    (hp : pullCollection c w.money.collections = some (col, rest))
    {u : Key} (notFund : u ≠ comuneId) (out : ∀ p ∈ col.accepted, p.user ≠ u) :
    bal w'.money.conti u = bal w.money.conti u := by
  obtain ⟨col', rest', closed, hp', _, hc, rfl⟩ := settled_spec h
  rw [hp] at hp'
  cases hp'
  obtain ⟨_, _, _, _, _, _, accounts, _, _⟩ := closing_spec hc
  have none : (toPayees view (leftOver col.accepted spent)).filter (fun p => p.user == u) = [] := by
    refine List.filter_eq_nil_iff.mpr fun p hq => ?_
    simp only [toPayees, leftOver, List.map_map, List.mem_map, Function.comp] at hq
    obtain ⟨q, mem, rfl⟩ := hq
    simp only [beq_iff_eq, payee]
    split
    · exact out q mem
    · exact Ne.symm notFund
  simp only [returned]
  rw [Reactivegas.Composition.bal_refundAll, none, accounts]
  simp [sumPledges]

/-! ## Nobody else touches a pledge -/

/- What `k` has on a purchase now is nothing, or what they had there before. A
wording for the lemmas below, not a predicate of the model. -/
set_option quotPrecheck false in
local notation "Kept" => fun (k : Key) (before : List Collection) (y : Collection) =>
  pledgedBy k y = 0 ∨ ∃ x ∈ before, x.id = y.id ∧ pledgedBy k y = pledgedBy k x

theorem kept_repledged {c : CollId} {u k : Key} {v : Int} {cols rest : List Collection}
    {col : Collection} (hp : pullCollection c cols = some (col, rest)) (v0 : 0 ≤ v)
    (other : k ≠ u) : ∀ y ∈ repledged col u v :: rest, Kept k cols y := by
  intro y hy
  rcases List.mem_cons.mp hy with rfl | hy
  · exact .inr ⟨col, pullCollection_mem hp, by simp, by rw [pledged_repledged _ _ v0, if_neg other]⟩
  · exact .inr ⟨y, pullCollection_sublist hp y hy, rfl, rfl⟩

theorem kept_pledged {s s' : State} {u k : Key} {c : CollId} {v : Int}
    (h : appFold auth threshold signer view s (.pledge u c v) = .ok s') (other : k ≠ signer) :
    ∀ y ∈ s'.collections, Kept k s.collections y := by
  unfold appFold at h
  split at h
  · next t ht =>
    cases h
    have hs : step view s signer (.pledge u c v) auth = some t := by
      simp only [appFoldCore] at ht
      cases o : step view s signer (.pledge u c v) auth with
      | none => rw [o] at ht; cases ht
      | some x => rw [o] at ht; cases ht; rfl
    simp only [step, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at hs
    obtain ⟨⟨col, rest⟩, hp, _, hd, hs⟩ := hs
    cases hs
    have ok := demand_eq_true_of_some hd
    simp only [Bool.and_eq_true, beq_iff_eq] at ok
    have mine : signer = u := ok.1.1.1.1.1.1
    intro y hy
    rcases List.mem_cons.mp hy with rfl | hy
    · refine .inr ⟨col, pullCollection_mem hp, by simp, ?_⟩
      have apart : u ≠ k := fun e => other (e ▸ mine.symm)
      simp only [pledgedBy, placePledge]
      split <;> simp [List.filter_append, List.filter_cons, apart]
    · exact .inr ⟨y, pullCollection_sublist hp y hy, rfl, rfl⟩
  · cases h

theorem kept_opened {s s' : State} {k : Key} {c : CollId}
    (h : appFold auth threshold signer view s (.openPurchase c) = .ok s') :
    ∀ y ∈ s'.collections, Kept k s.collections y := by
  unfold appFold at h
  split at h
  · next t ht =>
    cases h
    have hs : step view s signer (.openPurchase c) auth = some t := by
      simp only [appFoldCore] at ht
      cases o : step view s signer (.openPurchase c) auth with
      | none => rw [o] at ht; cases ht
      | some x => rw [o] at ht; cases ht; rfl
    simp only [step] at hs
    split at hs
    · cases hs
      intro y hy
      rcases List.mem_cons.mp hy with rfl | hy
      · exact .inl rfl
      · exact .inr ⟨y, hy, rfl, rfl⟩
    · cases hs
  · cases h

/-- **Only you raise what you have pledged.** Whatever somebody else signs, the
buyer too, on every purchase that is still open you have pledged what you had, or
nothing: never more, and never a part of it. -/
theorem nobody_else_touches_a_pledge {event : BuyingEvent} {k : Key} (m : Matched w)
    (h : foldMost auth time threshold signer view w event = .ok w') (other : k ≠ signer) :
    ∀ y ∈ w'.money.collections, Kept k w.money.collections y := by
  have same : ∀ y ∈ w.money.collections, Kept k w.money.collections y :=
    fun y hy => .inr ⟨y, hy, rfl, rfl⟩
  rcases foldMost_cases h with ⟨u, c, v, _, mine, _, hc⟩ | ⟨c, spent, _, hs⟩ | ⟨noChange, _, hf⟩
  · obtain ⟨col, rest, hp, may, rfl⟩ := changed_spec hc
    simp only [mayChange, Bool.and_eq_true, decide_eq_true_eq] at may
    exact kept_repledged hp may.1.1.1.2 (mine ▸ other)
  · obtain ⟨col, rest, hp, _, _, _, left, _⟩ := closing_spends_what_was_said hs
    rw [left]
    exact fun y hy => same y (pullCollection_sublist hp y hy)
  · have moved := fold_money hf
    cases event with
    | settle _ _ | askSharing _ | paySharing _ => exact moved.elim
    | supply e => rw [moved]; exact same
    | closeOn c closes => rw [moved]; exact same
    | order c lines =>
      obtain ⟨_, offer, col, rest, _, _, hp, e⟩ := moved
      rw [e]
      exact kept_repledged hp (Int.natCast_nonneg _) other
    | openFrom c producer offer request closes arrives =>
      exact kept_opened moved
    | money e =>
      cases pledging : e with
      | pledge u c v => subst pledging; exact kept_pledged moved other
      | openPurchase c => subst pledging; simp [fold, opensPurchase] at hf
      | correctPledge u c v => exact absurd (congrArg _ pledging) (noChange u c v)
      | _ =>
        intro y hy
        obtain ⟨x, hx, ex, _, rows⟩ := (carried_money (bound := fun _ => true) m.numbers moved
          (by rw [pledging]; rfl) (by intro _ _ _ e'; rw [pledging] at e'; cases e')
          (by intro _ _ _ e'; rw [pledging] at e'; cases e')).2 y hy
        have now := (rows (m.rows x hx)).2 rfl k
        split at now
        · exact .inl now
        · exact .inr ⟨x, hx, ex.symm, now⟩

end Reactivegas.Buying
