import Reactivegas.Settling

/-!
# The common fund goes back to who bought

What is in the common fund was left there by people who bought together. When it is
shared out, all of it goes, and each member has a part in proportion to what they
spent since the last time. Somebody who spent nothing has nothing: a member added
yesterday takes no part of what others put aside.

What counts as spent is what a member's part came to in a purchase that was paid.
Money handed in, given to the fund, or still set aside for an open purchase does not.
It is counted under every version of the rules, though only these read it, so the
first sharing out looks back to the beginning of the group.

An admin asks and the admins answer yes or no; nobody chooses an amount. What the
fund holds and what each member spent are written down when the question is asked,
and what was written down is what is paid. The part of somebody who has left
meanwhile stays in the fund, and so do the cents that do not divide. After a sharing
out, answers to questions asked before it pay nothing.

These are newer rules than the ones in force, and a group has them when its admins
vote for them. The equal share for everybody is not among them.
-/

namespace Reactivegas.Buying

open KelGroups (Key GroupView)

/-! ## Counting what was spent -/

/-- What was accepted on a purchase. -/
def acceptedOn (w : Buying) (c : CollId) : List Pledge :=
  match pullCollection c w.money.collections with
  | some (col, _) => col.accepted
  | none => []

/-- What an event spends when it is accepted, for each who pledged: what the parts
came to when a purchase is paid, and nothing otherwise. Where no figures are given
the whole pledge is spent. -/
def spends (w : Buying) : BuyingEvent → List (Key × Nat)
  | .money (.closePurchase c) => (acceptedOn w c).map fun p => (p.user, p.amount.toNat)
  | .settle c spent => (acceptedOn w c).map fun p => (p.user, (spentOn spent p.user).toNat)
  | _ => []

/-- What `u` has spent, as counted. -/
def spentBy (rows : List (Key × Nat)) (u : Key) : Nat :=
  (rows.lookup u).getD 0

/-- `u` spent `v` more. -/
def spendMore (rows : List (Key × Nat)) (u : Key) (v : Nat) : List (Key × Nat) :=
  (u, spentBy rows u + v) :: rows.filter (·.1 != u)

/-- What was spent is counted for who is a member now. -/
def noted (view : GroupView) (s : Spending) (more : List (Key × Nat)) : Spending :=
  { s with spent := more.foldl (fun rows x =>
      if GroupView.isMember x.1 view then spendMore rows x.1 x.2 else rows) s.spent }

/-- Who leaves takes no part in what is shared out later, and it is noted that they
left, for what was asked before. -/
def leftBehind (change : KelGroups.BaseChange) (s : Spending) : Spending :=
  match departed change with
  | some key => { s with spent := s.spent.filter (·.1 != key), left := key :: s.left }
  | none => s

/-- A version of the rules, with what is spent counted beside it. -/
def counting (r : MoneyRules) : MoneyRules where
  decode := r.decode
  appFold := fun time threshold signer view w event =>
    match r.appFold time threshold signer view w event with
    | .ok w' => .ok { w' with spending := noted view w'.spending (spends w event) }
    | .error err => .error err
  baseHook := fun change pre post threshold w =>
    let w' := r.baseHook change pre post threshold w
    { w' with spending := leftBehind change w'.spending }

/-! ## The parts -/

/-- All that was spent. -/
def spentInAll (rows : List (Key × Nat)) : Nat := (rows.map (·.2)).sum

/-- The part of somebody who spent `v`: the fund, times what they spent, over what
everybody spent, in whole cents. -/
def partOf (what : Sharing) (v : Nat) : Nat := what.fund * v / spentInAll what.spent

/-- Everybody's part. -/
def parts (what : Sharing) : List (Key × Nat) :=
  what.spent.map fun x => (x.1, partOf what x.2)

/-- Did `u` leave the group after this was asked? Who comes back later did too. -/
def goneSince (s : Spending) (what : Sharing) (u : Key) : Bool :=
  (s.left.take (s.left.length - what.left)).contains u

/-- The parts of those who were members all the time since the question: what is
paid. -/
def paidParts (view : GroupView) (s : Spending) (what : Sharing) : List (Key × Nat) :=
  (parts what).filter fun x => GroupView.isMember x.1 view && !goneSince s what x.1

/-- What the admins are asked about now: the whole of the fund, and what each member
has spent since it was last shared out. -/
def toShare (w : Buying) : Sharing where
  round := w.spending.round
  fund := (comuneBal w.money).toNat
  spent := w.spending.spent.filter fun x => decide (0 < x.2)
  left := w.spending.left.length

/-- Is there anything for anybody? -/
def worthAsking (what : Sharing) : Bool := (parts what).any fun x => decide (0 < x.2)

/-! ## Asking and paying -/

/-- Is it about the sharing out that comes next, not about one already done? -/
def ofNow (w : Buying) : EconomicTarget → Bool
  | .sharing what => what.round == w.spending.round
  | _ => false

/-- An admin asks the admins, together, to share out the fund as it is now. They are
asked one thing at a time: not while they are voting on it already. -/
def asked (threshold : KelGroups.Sovereign.ThresholdRule) (signer : Key) (view : GroupView)
    (w : Buying) (q : KelGroups.Vote.QuestionId) : Except StepError Buying :=
  if (KelGroups.Vote.lookupQuestion q w.money.votes).isNone
      && !(w.money.votes.closed.any fun r => r.questionId == q)
      && !(w.money.bindings.any fun b => ofNow w b.2)
      && isResponsabile view signer && worthAsking (toShare w) then
    match voteApply threshold.count view
        { w.money with bindings := (q, .sharing (toShare w)) :: w.money.bindings }
        signer (.openQuestion q .collective) with
    | .ok money => .ok { w with money := pruneAuth money }
    | .error err => .error err
  else .error StepError.rejected

/-- Is it an answer of the admins about sharing out the fund as it is counted now? One
from before the fund was last shared out is not, nor a question that was taken back. -/
def answersNow (w : Buying) (a : LiveAuth) : Bool :=
  ofNow w a.target && w.money.votes.closed.any fun r =>
    r.questionId == a.questionId && votesDecided r.cause

/-- The last answer of the admins about it: a newer one takes the place of the older,
a no as well as a yes. -/
def standing (w : Buying) : Option LiveAuth := (w.money.live.filter (answersNow w)).getLast?

/-- What the admins said yes to under this question, not paid yet, with no answer
after it. -/
def agreed (w : Buying) (q : KelGroups.Vote.QuestionId) : Option Sharing :=
  match standing w with
  | some a =>
      match a.target with
      | .sharing what => if a.questionId = q ∧ a.verdict = .positive then some what else none
      | _ => none
  | none => none

def isSharing : EconomicTarget → Bool
  | .sharing _ => true
  | _ => false

/-- The money once the parts are paid: out of the fund, onto the accounts. No answer
about sharing out is left to be used. -/
def handedOut (s : State) (rows : List (Key × Nat)) : State :=
  { s with
    conti := rows.foldl (fun m x => bump m x.1 x.2) (bump s.conti comuneId (-(spentInAll rows : Int)))
    live := s.live.filter fun a => !isSharing a.target }

/-- What is counted once the parts are paid: what was spent since the question. Of who
left and came back all is counted, for the count began again when they left. -/
def countedAnew (s : Spending) (what : Sharing) : Spending where
  round := s.round + 1
  spent := s.spent.map fun x =>
    (x.1, if goneSince s what x.1 then x.2 else x.2 - spentBy what.spent x.1)
  left := []

/-- An admin pays what the admins said yes to: once, only while no other sharing out
came between, and only when the fund still holds it. -/
def sharedOut (signer : Key) (view : GroupView) (w : Buying)
    (q : KelGroups.Vote.QuestionId) : Option Buying := do
  let what ← agreed w q
  demand (isResponsabile view signer
    && decide ((spentInAll (paidParts view w.spending what) : Int) ≤ comuneBal w.money))
  pure { w with
    money := handedOut w.money (paidParts view w.spending what)
    spending := countedAnew w.spending what }

/-! ## The rules -/

/-- Is it about the equal share, that these rules have not? -/
def equalShare : AppEvent → Bool
  | .backdonate _ => true
  | .openBound _ _ (.backdonation _) => true
  | _ => false

/-- The rules where a pledge is the most a member pays, and the fund is shared out by
what was spent. -/
def foldBySpending (auth : BackdonateAuth) :
    KelGroups.IntegratedAppFold Buying BuyingEvent StepError :=
  fun time threshold signer view w event =>
    match event with
    | .askSharing q => asked threshold signer view w q
    | .paySharing q =>
        match sharedOut signer view w q with
        | some w' => .ok w'
        | none => .error StepError.rejected
    | .money e =>
        if equalShare e then .error StepError.rejected
        else foldMost auth time threshold signer view w (.money e)
    | other => foldMost auth time threshold signer view w other

/-- The rules where the fund goes back to who bought, as one version. -/
def fundBySpending (auth : BackdonateAuth) (decode : Nat → Option BuyingEvent) :
    MoneyRules :=
  counting
    { decode := decode
      appFold := foldBySpending auth
      baseHook := hook }

/-! ## Counting moves nothing -/

variable {auth : BackdonateAuth} {time : Nat}
  {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
  {w w' : Buying}

theorem promised_of_same {w w' : Buying} (p : Promised w) (money : w'.money = w.money)
    (supply : w'.supply = w.supply) : Promised w' := by
  obtain ⟨m, s, c, k⟩ := w
  obtain ⟨m', s', c', k'⟩ := w'
  cases money; cases supply
  exact ⟨p.sound, ⟨p.matched.numbers, p.matched.rows, p.matched.once, p.matched.orders,
    p.matched.held, p.matched.paid⟩⟩

/-- **Counting what is spent moves no money**: a version keeps what it owes with the
count beside it. -/
theorem counting_keeps {r : MoneyRules} (h : Keeps r) : Keeps (counting r) where
  signed p hs := by
    simp only [counting] at hs
    split at hs
    · next w₁ h₁ => cases hs; exact promised_of_same (h.signed p h₁) rfl rfl
    · cases hs
  happened change pre post threshold p :=
    promised_of_same (h.happened change pre post threshold p) rfl rfl
  adopted w pre post threshold := h.adopted w pre post threshold

/-- What is signed counts, or is refused, as it did without the count, with the same
money and the same purchases after it. -/
theorem counting_judges_the_same (r : MoneyRules) (event : BuyingEvent) :
    ((counting r).appFold time threshold signer view w event).map (fun x => (x.money, x.supply))
      = (r.appFold time threshold signer view w event).map (fun x => (x.money, x.supply)) := by
  simp only [counting]
  cases r.appFold time threshold signer view w event <;> rfl

/-! ## The parts are fair -/

theorem spentInAll_cons (x : Key × Nat) (l : List (Key × Nat)) :
    spentInAll (x :: l) = x.2 + spentInAll l := by simp [spentInAll]

private theorem add_div_le (a b d : Nat) : a / d + b / d ≤ (a + b) / d := by
  rcases Nat.eq_zero_or_pos d with rfl | hd
  · simp
  · rw [Nat.le_div_iff_mul_le hd, Nat.add_mul]
    exact Nat.add_le_add (Nat.div_mul_le_self _ _) (Nat.div_mul_le_self _ _)

private theorem sum_of_quotients (t d : Nat) (l : List Nat) :
    (l.map fun v => t * v / d).sum ≤ t * l.sum / d := by
  induction l with
  | nil => simp
  | cons v rest ih =>
    simp only [List.map_cons, List.sum_cons, Nat.mul_add]
    exact Nat.le_trans (Nat.add_le_add_left ih _) (add_div_le _ _ _)

theorem spentInAll_parts (what : Sharing) :
    spentInAll (parts what)
      = ((what.spent.map (·.2)).map fun v => what.fund * v / spentInAll what.spent).sum := by
  simp [spentInAll, parts, partOf, List.map_map, Function.comp_def]

theorem spentInAll_filter_le (l : List (Key × Nat)) (p : Key × Nat → Bool) :
    spentInAll (l.filter p) ≤ spentInAll l := by
  induction l with
  | nil => exact Nat.le_refl _
  | cons x t ih =>
    rw [List.filter_cons, spentInAll_cons]
    split
    · rw [spentInAll_cons]; omega
    · omega

/-- **No more goes out than the fund held** when the admins were asked. -/
theorem parts_fit (what : Sharing) : spentInAll (parts what) ≤ what.fund := by
  rw [spentInAll_parts]
  refine Nat.le_trans (sum_of_quotients _ _ _) ?_
  exact Nat.div_le_of_le_mul (by rw [Nat.mul_comm]; exact Nat.le_refl _)

private theorem quotients_reach (t : Nat) {d : Nat} (hd : 0 < d) (l : List Nat) :
    t * l.sum + l.length ≤ d * ((l.map fun v => t * v / d).sum + l.length) := by
  induction l with
  | nil => simp
  | cons v rest ih =>
    have own : t * v + 1 ≤ d * (t * v / d + 1) := by
      have := Nat.lt_mul_div_succ (t * v) hd
      omega
    simp only [List.map_cons, List.sum_cons, List.length_cons, Nat.mul_add] at ih own ⊢
    omega

/-- **All of it goes**, when somebody has spent anything: what is left over is less
than a cent for each who has a part. -/
theorem all_of_it_goes {what : Sharing} (somebody : 0 < spentInAll what.spent) :
    what.fund < spentInAll (parts what) + what.spent.length := by
  have reach := quotients_reach what.fund somebody (what.spent.map (·.2))
  rw [spentInAll_parts]
  have many : 0 < what.spent.length := by
    cases h : what.spent with
    | nil => simp [h, spentInAll] at somebody
    | cons _ _ => simp
  rw [List.length_map] at reach
  have : what.fund * spentInAll what.spent < spentInAll what.spent
      * (((what.spent.map (·.2)).map fun v => what.fund * v / spentInAll what.spent).sum
        + what.spent.length) := by
    simp only [spentInAll] at reach ⊢; omega
  rw [Nat.mul_comm] at this
  exact Nat.lt_of_mul_lt_mul_left this

/-- **In proportion**: a part is what the fund held times what one spent over what
everybody spent, short of it by less than a cent. -/
theorem in_proportion {what : Sharing} (somebody : 0 < spentInAll what.spent) (v : Nat) :
    partOf what v * spentInAll what.spent ≤ what.fund * v
      ∧ what.fund * v < (partOf what v + 1) * spentInAll what.spent := by
  refine ⟨Nat.div_mul_le_self _ _, ?_⟩
  rw [Nat.mul_comm (partOf what v + 1)]
  exact Nat.lt_mul_div_succ _ somebody

/-- Who spent more never has less. -/
theorem more_spent_no_less (what : Sharing) {v v' : Nat} (h : v ≤ v') :
    partOf what v ≤ partOf what v' :=
  Nat.div_le_div_right (Nat.mul_le_mul_left _ h)

/-- **Who spent nothing has no part**, whoever let them in and whenever. -/
theorem nothing_spent_no_part {u : Key} (h : spentBy w.spending.spent u = 0)
    (once : (w.spending.spent.map (·.1)).Nodup) :
    ∀ x ∈ parts (toShare w), x.1 ≠ u := by
  intro x hx e
  simp only [parts, toShare, List.mem_map, List.mem_filter, decide_eq_true_eq] at hx
  obtain ⟨y, ⟨hy, pos⟩, rfl⟩ := hx
  have found : ∀ (l : List (Key × Nat)), (l.map (·.1)).Nodup → y ∈ l → l.lookup y.1 = some y.2 := by
    intro l
    induction l with
    | nil => intro _ h; cases h
    | cons z t ih =>
      intro nd mem
      rw [List.map_cons, List.nodup_cons] at nd
      rcases List.mem_cons.mp mem with rfl | later
      · simp [List.lookup]
      · have other : (y.1 == z.1) = false := by
          rw [beq_eq_false_iff_ne]
          exact fun e => nd.1 (List.mem_map.mpr ⟨y, later, e⟩)
        simp only [List.lookup, other]
        exact ih nd.2 later
  dsimp only at e
  rw [spentBy, ← e, found _ once hy] at h
  simp only [Option.getD_some] at h
  omega

/-! ## The count -/

/-- One row for each member. -/
def OneRow (s : Spending) : Prop := (s.spent.map (·.1)).Nodup

/-- The same, decided. -/
def oneRowB (s : Spending) : Bool := distinctB (s.spent.map (·.1))
where
  distinctB : List Key → Bool
    | [] => true
    | u :: t => !t.contains u && distinctB t

theorem oneRow_corr (s : Spending) : OneRow s ↔ oneRowB s = true := by
  unfold OneRow oneRowB
  induction s.spent.map (·.1) with
  | nil => simp [oneRowB.distinctB]
  | cons u t ih => simp [oneRowB.distinctB, List.nodup_cons, ih]

theorem oneRow_spendMore {rows : List (Key × Nat)} (h : (rows.map (·.1)).Nodup) (u : Key)
    (v : Nat) : ((spendMore rows u v).map (·.1)).Nodup := by
  simp only [spendMore, List.map_cons, List.nodup_cons]
  refine ⟨fun mem => ?_, (h.sublist ((List.filter_sublist).map _))⟩
  obtain ⟨x, hx, e⟩ := List.mem_map.mp mem
  have := (List.mem_filter.mp hx).2
  simp [e] at this

theorem oneRow_noted {s : Spending} (h : OneRow s) (more : List (Key × Nat)) :
    OneRow (noted view s more) := by
  unfold OneRow noted
  dsimp only
  have base : (s.spent.map (·.1)).Nodup := h
  revert base
  generalize s.spent = rows
  induction more generalizing rows with
  | nil => exact id
  | cons x t ih =>
    intro base
    rw [List.foldl_cons]
    refine ih _ ?_
    split
    · exact oneRow_spendMore base _ _
    · exact base

theorem oneRow_leftBehind {s : Spending} (h : OneRow s) (change : KelGroups.BaseChange) :
    OneRow (leftBehind change s) := by
  unfold leftBehind
  split
  · exact h.sublist ((List.filter_sublist).map _)
  · exact h

theorem oneRow_countedAnew {s : Spending} (h : OneRow s) (what : Sharing) :
    OneRow (countedAnew s what) := by
  simpa [OneRow, countedAnew, List.map_map, Function.comp_def] using h

theorem spentBy_spendMore (rows : List (Key × Nat)) (u k : Key) (v : Nat) :
    spentBy (spendMore rows u v) k = spentBy rows k + if k = u then v else 0 := by
  by_cases e : k = u
  · subst e; simp [spentBy, spendMore]
  · have other : (k == u) = false := beq_eq_false_iff_ne.mpr e
    simp only [spentBy, spendMore, List.lookup, other, if_neg e, Nat.add_zero]
    congr 1
    induction rows with
    | nil => rfl
    | cons x t ih =>
      by_cases ex : x.1 = u
      · have hx : (k == x.1) = false := by rw [ex]; exact other
        simp only [List.filter_cons, ex, bne_self_eq_false, List.lookup]
        simpa [other] using ih
      · have keep : (x.1 != u) = true := by simpa using ex
        simp only [List.filter_cons, keep, if_true, List.lookup]
        split <;> simp_all

/-- **Who leaves takes nothing with them and has nothing to come back to**: what they
spent is counted no more. -/
theorem who_leaves_is_not_counted (s : Spending) (u : Key) :
    spentBy (leftBehind (.memberRemoved u) s).spent u = 0 := by
  simp only [spentBy, leftBehind, departed]
  have : (s.spent.filter (·.1 != u)).lookup u = none := by
    induction s.spent with
    | nil => rfl
    | cons x t ih =>
      by_cases ex : x.1 = u
      · simp [ex, ih]
      · have hx : (u == x.1) = false := beq_eq_false_iff_ne.mpr (Ne.symm ex)
        have keep : (x.1 != u) = true := by simpa using ex
        simp [keep, List.lookup, hx, ih]
  rw [this]; rfl

private theorem lookup_map (f : Key → Nat → Nat) (rows : List (Key × Nat)) (u : Key) :
    (rows.map fun x => (x.1, f x.1 x.2)).lookup u = (rows.lookup u).map (f u) := by
  induction rows with
  | nil => rfl
  | cons x t ih =>
    simp only [List.map_cons, List.lookup]
    split
    · next e => rw [beq_iff_eq.mp e]; rfl
    · exact ih

/-- **Each euro counts once**: after a sharing out what was counted for it is taken
off, and what was spent since the question is left for the next. -/
theorem each_euro_counts_once {s : Spending} {what : Sharing} {u : Key}
    (stayed : goneSince s what u = false) :
    spentBy (countedAnew s what).spent u = spentBy s.spent u - spentBy what.spent u := by
  simp only [spentBy, countedAnew]
  rw [lookup_map fun k v => if goneSince s what k then v else v - (what.spent.lookup k).getD 0]
  cases s.spent.lookup u <;> simp [stayed]

/-- **Who left and came back loses nothing of what they spent after**: a sharing out
asked before they left takes nothing off. -/
theorem who_came_back_counts_anew {s : Spending} {what : Sharing} {u : Key}
    (gone : goneSince s what u = true) :
    spentBy (countedAnew s what).spent u = spentBy s.spent u := by
  simp only [spentBy, countedAnew]
  rw [lookup_map fun k v => if goneSince s what k then v else v - (what.spent.lookup k).getD 0]
  cases s.spent.lookup u <;> simp [gone]

/-- Who leaves is gone for every question asked until then. -/
theorem who_leaves_is_gone (s : Spending) (what : Sharing) (u : Key)
    (before : what.left ≤ s.left.length) :
    goneSince (leftBehind (.memberRemoved u) s) what u = true := by
  simp only [goneSince, leftBehind, departed, List.length_cons]
  rw [Nat.succ_sub before, List.take_succ_cons]
  simp

/-- Who left has no part in what was asked before, though they came back. -/
theorem who_left_is_paid_nothing {s : Spending} {what : Sharing} {u : Key}
    (gone : goneSince s what u = true) : ∀ x ∈ paidParts view s what, x.1 ≠ u := by
  intro x hx e
  have := (List.mem_filter.mp hx).2
  simp [e, gone] at this

/-! ## Asking and paying, read back -/

theorem asked_spec {q : KelGroups.Vote.QuestionId}
    (h : asked threshold signer view w q = .ok w') :
    isResponsabile view signer = true ∧ worthAsking (toShare w) = true
      ∧ ∃ money, voteApply threshold.count view
          { w.money with bindings := (q, .sharing (toShare w)) :: w.money.bindings }
          signer (.openQuestion q .collective) = .ok money
        ∧ w' = { w with money := pruneAuth money } := by
  unfold asked at h
  split at h
  · next ok =>
    simp only [Bool.and_eq_true] at ok
    split at h
    · next money hm => cases h; exact ⟨ok.1.2, ok.2, money, hm, rfl⟩
    · cases h
  · cases h

/-- **One question at a time**: while the admins vote on sharing out the fund, nobody
asks them again. So one answer follows another, and which one is the last is plain. -/
theorem one_question_at_a_time {b : KelGroups.Vote.QuestionId × EconomicTarget}
    (voting : b ∈ w.money.bindings) (now : ofNow w b.2 = true)
    (q : KelGroups.Vote.QuestionId) :
    asked threshold signer view w q = .error StepError.rejected := by
  have : (w.money.bindings.any fun b => ofNow w b.2) = true :=
    List.any_eq_true.mpr ⟨b, voting, now⟩
  simp [asked, this]

theorem sharedOut_spec {q : KelGroups.Vote.QuestionId} (h : sharedOut signer view w q = some w') :
    ∃ what, agreed w q = some what ∧ isResponsabile view signer = true
      ∧ (spentInAll (paidParts view w.spending what) : Int) ≤ comuneBal w.money
      ∧ w' = { w with money := handedOut w.money (paidParts view w.spending what),
                      spending := countedAnew w.spending what } := by
  simp only [sharedOut, Option.bind_eq_bind, Option.pure_def, Option.bind_eq_some_iff] at h
  obtain ⟨what, ha, _, hd, h⟩ := h
  cases h
  have ok := demand_eq_true_of_some hd
  simp only [Bool.and_eq_true, decide_eq_true_eq] at ok
  exact ⟨what, ha, ok.1, ok.2, rfl⟩

theorem agreed_spec {q : KelGroups.Vote.QuestionId} {what : Sharing}
    (h : agreed w q = some what) :
    ∃ a, standing w = some a ∧ a.questionId = q ∧ a.verdict = .positive
      ∧ a.target = .sharing what := by
  unfold agreed at h
  split at h
  · next a ha =>
    split at h
    · next s hs =>
      split at h
      · next ok => cases h; exact ⟨a, ha, ok.1, ok.2, hs⟩
      · cases h
    · cases h
  · cases h

/-- **Nothing is paid without the admins' yes**: what is paid is what a closed
question was about, answered yes by their votes and not used yet. -/
theorem paid_only_when_agreed {q : KelGroups.Vote.QuestionId} {what : Sharing}
    (h : agreed w q = some what) :
    ∃ a ∈ w.money.live, a.questionId = q ∧ a.verdict = .positive ∧ a.target = .sharing what
      ∧ ∃ r ∈ w.money.votes.closed, r.questionId = q ∧ votesDecided r.cause = true := by
  obtain ⟨a, ha, id, yes, about⟩ := agreed_spec h
  have mem := List.mem_filter.mp (List.mem_of_getLast? ha)
  refine ⟨a, mem.1, id, yes, about, ?_⟩
  have now := mem.2
  simp only [answersNow, ofNow, about, Bool.and_eq_true, List.any_eq_true, beq_iff_eq] at now
  obtain ⟨_, r, hr, same, votes⟩ := now
  exact ⟨r, hr, same.trans id, votes⟩

/-- **The last word counts**: once the admins have answered a newer question about it,
no older yes is paid, whether they said yes or no. -/
theorem only_the_last_answer {q : KelGroups.Vote.QuestionId} {a : LiveAuth} {older : List LiveAuth}
    (last : w.money.live.filter (answersNow w) = older ++ [a])
    (other : a.questionId ≠ q ∨ a.verdict ≠ .positive) :
    sharedOut signer view w q = none := by
  cases h : sharedOut signer view w q with
  | none => rfl
  | some x =>
    obtain ⟨what, ha, _⟩ := sharedOut_spec h
    obtain ⟨b, hb, id, yes, _⟩ := agreed_spec ha
    rw [standing, last, List.getLast?_append] at hb
    simp only [List.getLast?_singleton, Option.some_or, Option.some.injEq] at hb
    subst hb
    rcases other with e | e
    · exact absurd id e
    · exact absurd yes e

private theorem bal_hand (rows : List (Key × Nat)) (m : List (Key × Int)) (u : Key) :
    bal (rows.foldl (fun m x => bump m x.1 (x.2 : Int)) m) u
      = bal m u + (spentInAll (rows.filter fun x => x.1 == u) : Int) := by
  induction rows generalizing m with
  | nil => simp [spentInAll]
  | cons x t ih =>
    rw [List.foldl_cons, ih, List.filter_cons]
    by_cases e : x.1 = u
    · have : (x.1 == u) = true := beq_iff_eq.mpr e
      rw [if_pos this, spentInAll_cons, ← e, bal_bump]; omega
    · have : (x.1 == u) = false := beq_eq_false_iff_ne.mpr e
      rw [this, bal_bump_ne (Ne.symm e)]; simp

private theorem sum_hand (rows : List (Key × Nat)) (m : List (Key × Int)) :
    sumBal (rows.foldl (fun m x => bump m x.1 (x.2 : Int)) m)
      = sumBal m + (spentInAll rows : Int) := by
  induction rows generalizing m with
  | nil => simp [spentInAll]
  | cons x t ih => rw [List.foldl_cons, ih, bump_sum, spentInAll_cons]; omega

theorem moneySound_handedOut {s : State} (hs : MoneySound s) (rows : List (Key × Nat)) :
    MoneySound (handedOut s rows) := by
  refine ⟨?_, fun u hu => ?_, hs.pledges⟩
  · have := hs.conserved
    simp only [conservation, handedOut] at this ⊢
    rw [sum_hand, bump_sum]; omega
  · have := hs.accounts u hu
    simp only [handedOut]
    rw [bal_hand, bal_bump_ne hu]; omega

theorem promised_asked {q : KelGroups.Vote.QuestionId} (p : Promised w)
    (h : asked threshold signer view w q = .ok w') : Promised w' := by
  obtain ⟨_, _, money, hm, rfl⟩ := asked_spec h
  have sound : MoneySound money := moneySound_voteApply
    (s := { w.money with bindings := (q, .sharing (toShare w)) :: w.money.bindings })
    ⟨p.sound.conserved, p.sound.accounts, p.sound.pledges⟩ hm
  have same : money.collections = w.money.collections := by
    unfold voteApply at hm
    split at hm
    · cases hm
    · cases hm; rfl
  refine ⟨moneySound_pruneAuth sound, ?_, ?_, p.matched.once, p.matched.orders, ?_, ?_⟩
  · show (money.collections.map _).Nodup
    rw [same]; exact p.matched.numbers
  · show ∀ col ∈ money.collections, _
    rw [same]; exact p.matched.rows
  · show ∀ b ∈ w.supply.buys, ∃ col ∈ money.collections, _
    rw [same]; exact p.matched.held
  · intro b hb name hn
    obtain ⟨offer, ho, paid⟩ := p.matched.paid b hb name hn
    refine ⟨offer, ho, ?_⟩
    show ∀ col ∈ money.collections, _
    rw [same]; exact paid

theorem promised_sharedOut {q : KelGroups.Vote.QuestionId} (p : Promised w)
    (h : sharedOut signer view w q = some w') : Promised w' := by
  obtain ⟨what, _, _, _, rfl⟩ := sharedOut_spec h
  exact ⟨moneySound_handedOut p.sound _, p.matched.numbers, p.matched.rows, p.matched.once,
    p.matched.orders, p.matched.held, p.matched.paid⟩

/-- What is signed under these rules is one of the two new things, or is judged as it
was before them. -/
theorem foldBySpending_cases {event : BuyingEvent}
    (h : foldBySpending auth time threshold signer view w event = .ok w') :
    (∃ q, event = .askSharing q ∧ asked threshold signer view w q = .ok w')
      ∨ (∃ q, event = .paySharing q ∧ sharedOut signer view w q = some w')
      ∨ foldMost auth time threshold signer view w event = .ok w' := by
  unfold foldBySpending at h
  split at h
  · next q => exact .inl ⟨q, rfl, h⟩
  · next q =>
    split at h
    · next x hx => cases h; exact .inr (.inl ⟨q, rfl, hx⟩)
    · cases h
  · split at h
    · cases h
    · exact .inr (.inr h)
  · exact .inr (.inr h)

/-- **These rules keep what every version owes**: the books add up, no account goes
below zero, and on a purchase by an offer each member's money is their order. -/
theorem fundBySpending_keeps (auth : BackdonateAuth) (decode : Nat → Option BuyingEvent) :
    Keeps (fundBySpending auth decode) :=
  counting_keeps
    { signed := fun p h => by
        rcases foldBySpending_cases h with ⟨_, _, ha⟩ | ⟨_, _, hs⟩ | hf
        · exact promised_asked p ha
        · exact promised_sharedOut p hs
        · exact (pledgeIsTheMost_keeps auth decode).signed p hf
      happened := (rulesToday_keeps auth decode).happened
      adopted := (rulesToday_keeps auth decode).adopted }

/-! ## What sharing out does -/

/-- **Each member has their part**, and an account moves by nothing else. -/
theorem each_has_their_part {q : KelGroups.Vote.QuestionId} (h : sharedOut signer view w q = some w')
    {u : Key} (notFund : u ≠ comuneId) :
    ∃ what, agreed w q = some what ∧ bal w'.money.conti u = bal w.money.conti u
      + (spentInAll ((paidParts view w.spending what).filter fun x => x.1 == u) : Int) := by
  obtain ⟨what, ha, _, _, rfl⟩ := sharedOut_spec h
  refine ⟨what, ha, ?_⟩
  simp only [handedOut]
  rw [bal_hand, bal_bump_ne notFund]

/-- **Who is in no row is paid nothing.** -/
theorem others_are_paid_nothing {q : KelGroups.Vote.QuestionId} {what : Sharing}
    (h : sharedOut signer view w q = some w') (ha : agreed w q = some what)
    {u : Key} (notFund : u ≠ comuneId) (out : ∀ x ∈ paidParts view w.spending what, x.1 ≠ u) :
    bal w'.money.conti u = bal w.money.conti u := by
  obtain ⟨what', ha', e⟩ := each_has_their_part h notFund
  rw [ha] at ha'
  cases ha'
  have none : (paidParts view w.spending what).filter (fun x => x.1 == u) = [] :=
    List.filter_eq_nil_iff.mpr fun x hx => by simpa using out x hx
  rw [e, none]; simp [spentInAll]

/-- **The fund pays, and never goes below zero for it**: the parts leave it, and the
part of who left since the question stays. -/
theorem the_fund_pays {q : KelGroups.Vote.QuestionId} (h : sharedOut signer view w q = some w')
    (nobody : GroupView.isMember comuneId view = false) :
    ∃ what, agreed w q = some what
      ∧ comuneBal w'.money
          = comuneBal w.money - (spentInAll (paidParts view w.spending what) : Int)
      ∧ 0 ≤ comuneBal w'.money := by
  obtain ⟨what, ha, _, enough, rfl⟩ := sharedOut_spec h
  have none : (paidParts view w.spending what).filter (fun x => x.1 == comuneId) = [] :=
    List.filter_eq_nil_iff.mpr fun x hx => by
      have here := (List.mem_filter.mp hx).2
      simp only [beq_iff_eq]
      intro e
      simp [e, nobody] at here
  have now : comuneBal (handedOut w.money (paidParts view w.spending what))
      = comuneBal w.money - (spentInAll (paidParts view w.spending what) : Int) := by
    simp only [comuneBal, handedOut]
    rw [bal_hand, none, bal_bump]
    simp [spentInAll]; omega
  exact ⟨what, ha, now, by rw [now]; omega⟩

/-- **It is paid once, and what was asked before it is worth nothing after it**: no
answer about sharing out is left, and one that comes later for an older question is
of an older round. -/
theorem older_answers_pay_nothing {q q' : KelGroups.Vote.QuestionId}
    (h : sharedOut signer view w q = some w') :
    agreed w' q' = none ∧ w'.spending.round = w.spending.round + 1 := by
  obtain ⟨what, _, _, _, rfl⟩ := sharedOut_spec h
  refine ⟨?_, rfl⟩
  cases ha : agreed (w := { w with money := handedOut w.money (paidParts view w.spending what),
                                   spending := countedAnew w.spending what }) q' with
  | none => rfl
  | some other =>
    obtain ⟨a, mem, _, _, about, _⟩ := paid_only_when_agreed ha
    have := (List.mem_filter.mp mem).2
    simp [about, isSharing] at this

/-- What the admins said yes to is of the sharing out that comes next, not of one
already done. -/
theorem an_older_round_pays_nothing {q : KelGroups.Vote.QuestionId} {what : Sharing}
    (ha : agreed w q = some what) : what.round = w.spending.round := by
  obtain ⟨a, hs, _, _, about⟩ := agreed_spec ha
  have now := (List.mem_filter.mp (List.mem_of_getLast? hs)).2
  simp only [answersNow, ofNow, about, Bool.and_eq_true, beq_iff_eq] at now
  exact now.1

/-- **There is no equal share any more**, asked for or paid. -/
theorem no_equal_share {e : AppEvent} (h : equalShare e = true) :
    foldBySpending auth time threshold signer view w (.money e)
      = .error StepError.rejected := by
  simp [foldBySpending, h]

/-- **The older rules know nothing of this**: under them neither is taken. -/
theorem not_under_older_rules (q : KelGroups.Vote.QuestionId) :
    foldMost auth time threshold signer view w (.askSharing q) = .error StepError.rejected
      ∧ foldMost auth time threshold signer view w (.paySharing q) = .error StepError.rejected :=
  ⟨rfl, rfl⟩

/-! ## Through every version -/

theorem fold_spending {event : BuyingEvent}
    (h : fold auth time threshold signer view w event = .ok w') : w'.spending = w.spending := by
  cases event with
  | order c lines =>
    obtain ⟨_, _, _, _, _, _, _, _, rfl⟩ := order_spec (order_of_fold h)
    rfl
  | settle _ _ | askSharing _ | paySharing _ | producer _ => cases h
  | _ =>
    simp only [fold] at h
    (repeat' split at h) <;> cases h <;> rfl

theorem foldMost_spending {event : BuyingEvent}
    (h : foldMost auth time threshold signer view w event = .ok w') :
    w'.spending = w.spending := by
  rcases foldMost_cases h with ⟨_, _, _, _, _, _, hc⟩ | ⟨_, _, _, hs⟩ | ⟨_, _, hf⟩
  · obtain ⟨_, _, _, _, rfl⟩ := changed_spec hc; rfl
  · obtain ⟨_, _, closed, _, _, hc, rfl⟩ := settled_spec hs
    have same := fold_spending hc
    exact same
  · exact fold_spending hf

theorem oneRow_foldBySpending {event : BuyingEvent} (one : OneRow w.spending)
    (h : foldBySpending auth time threshold signer view w event = .ok w') :
    OneRow w'.spending := by
  rcases foldBySpending_cases h with ⟨_, _, ha⟩ | ⟨_, _, hs⟩ | hf
  · obtain ⟨_, _, _, _, rfl⟩ := asked_spec ha; exact one
  · obtain ⟨_, _, _, _, rfl⟩ := sharedOut_spec hs; exact oneRow_countedAnew one _
  · rw [foldMost_spending hf]; exact one

/-- **Each member is counted once in every history**, whatever versions the admins
chose, when each version counts what is spent. With `nothing_spent_no_part`: in every
history, who spent nothing has no part. -/
theorem counted_once_through_versions {V : KelGroups.Versions Buying BuyingEvent StepError}
    (hstart : V.initial = Buying.empty)
    (hrules : ∀ v r, V.rules v = some r → ∃ r₀ : MoneyRules, r = counting r₀
      ∧ (∀ {time threshold signer view w w' event}, OneRow w.spending →
          r₀.appFold time threshold signer view w event = .ok w' → OneRow w'.spending)
      ∧ (∀ change pre post threshold w,
          (r₀.baseHook change pre post threshold w).spending = w.spending))
    {gs : KelGroups.GroupState Buying} (h : V.Reached gs) : OneRow gs.appFold.spending := by
  refine KelGroups.Versions.kept_through_every_version
    (P := fun gs => OneRow gs.appFold.spending) ?_ ?_ h
  · show OneRow V.initial.spending
    rw [hstart]; exact .nil
  · intro v r hr hosted now gs next action out one hstep
    obtain ⟨r₀, rfl, signed, happened⟩ := hrules v r hr
    have told : ∀ (happenings : List KelGroups.Sovereign.Happening) (w : Buying),
        OneRow w.spending →
        OneRow (KelGroups.told (V.under (counting r₀)) happenings w).spending := by
      intro happenings
      induction happenings with
      | nil => exact fun _ p => p
      | cons h rest ih =>
        intro w p
        refine ih _ ?_
        show OneRow (leftBehind _ (r₀.baseHook _ _ _ _ w).spending)
        rw [happened]
        exact oneRow_leftBehind p _
    obtain ⟨_, hresult⟩ := KelGroups.admitAction_eq_some.mp hstep
    have hnext := congrArg Prod.fst hresult
    dsimp only at hnext
    rw [hnext]
    unfold KelGroups.interpret
    simp only
    split
    · split
      · exact told _ _ (told _ _ one)
      · split
        · next heq =>
          refine told _ _ ?_
          have judged : (counting r₀).appFold _ _ _ _ _ _ = .ok _ := heq
          simp only [counting] at judged
          split at judged
          · next w₁ h₁ =>
            cases judged
            exact oneRow_noted (signed (told _ _ one) h₁) _
          · cases judged
        · exact told _ _ (told _ _ one)
    · exact told _ _ (told _ _ one)

end Reactivegas.Buying
