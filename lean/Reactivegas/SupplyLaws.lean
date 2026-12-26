import Reactivegas.Buying

/-!
# What holds of producers, offers, requests and orders
-/

namespace Reactivegas.Supply

open KelGroups (Key GroupView)

/-! ## The members decide the list -/

/-- A vote moves a producer on or off the list only when more than half of those who
count said yes. -/
theorem listing_needs_more_than_half (view : GroupView) (p : Producer)
    (h : (judge view p).listed ≠ p.listed) :
    ∃ poll, p.poll = some poll ∧ (counted view poll).length < 2 * poll.yes.length := by
  unfold judge at h
  split at h
  · exact absurd rfl h
  · next poll hp =>
    split at h
    · exact absurd rfl h
    · split at h
      · next hy => exact ⟨poll, hp, by simp only [needed] at hy; omega⟩
      · split at h <;> exact absurd rfl h

/-- More than half of those who count saying no ends the vote and changes nothing
else. -/
theorem refusal_changes_nothing (view : GroupView) (p : Producer) (poll : Poll)
    (hp : p.poll = some poll) (someone : someonePresent view = true)
    (short : poll.yes.length < needed view poll) (no : needed view poll ≤ poll.no.length) :
    judge view p = { p with poll := none } := by
  unfold judge; rw [hp]; simp [someone, no, Nat.not_le.mpr short]

/-- Who counts: the members present and those who voted, and nobody else. -/
theorem counted_iff (view : GroupView) (poll : Poll) (key : Key) :
    key ∈ counted view poll ↔ GroupView.isMember key view = true
      ∧ (view.presentKeys.contains key = true ∨ poll.voted key = true) := by
  simp [counted, GroupView.isMember]

/-- Being an admin gives no more say: the admins of the view are never read. -/
theorem admins_have_no_more_say (view : GroupView) (admins : List Key) (s : State)
    (signer : Key) (event : Event) :
    step { view with adminKeys := admins } s signer event = step view s signer event := rfl

/-- Only the latest ballot of a member counts, and it counts once. -/
theorem cast_replaces (poll : Poll) (key : Key) (ballot : KelGroups.Vote.Ballot) :
    (poll.cast key ballot).yes.count key + (poll.cast key ballot).no.count key = 1 := by
  have gone (l : List Key) : (l.filter (· != key)).count key = 0 :=
    List.count_eq_zero.mpr (by simp)
  cases ballot <;> simp [Poll.cast, gone]

/-- A member voting changes nobody else's ballot. -/
theorem cast_keeps_others (poll : Poll) (key other : Key)
    (ballot : KelGroups.Vote.Ballot) (h : other ≠ key) :
    (other ∈ (poll.cast key ballot).yes ↔ other ∈ poll.yes)
      ∧ (other ∈ (poll.cast key ballot).no ↔ other ∈ poll.no) := by
  cases ballot <;> simp [Poll.cast, h]

/-- With a single member, proposing a producer puts it on the list. -/
theorem alone_lists_at_once (view : GroupView) (s s' : State) (key : Key) (name about)
    (alone : view.members = [key]) (present : view.presentKeys.contains key = true)
    (h : step view s key (.proposeProducer name about) = some s') :
    ∃ p ∈ s'.producers, p.name = name ∧ p.listed = true ∧ p.poll = none := by
  simp only [step, GroupView.isMember, alone] at h
  split at h
  · cases h
  · split at h
    · cases h
    · cases h
      refine ⟨_, List.mem_append_right _ (List.mem_singleton.mpr rfl), ?_⟩
      have hp : key ∈ view.presentKeys := by simpa using present
      simp [judge, someonePresent, needed, counted, openPoll, alone, hp]

/-! ## Offers never change -/

/-- Whatever a member signs, an offer already there stays as it is. -/
theorem offers_never_change {view : GroupView} {s s' : State} {signer : Key}
    {event : Event} (h : step view s signer event = some s') {o : Offer}
    (ho : o ∈ s.offers) : o ∈ s'.offers := by
  unfold step at h
  split at h
  · cases h
  · cases event <;> simp only at h <;> (repeat' split at h) <;>
      cases h <;> first
        | exact ho
        | exact List.mem_append_left _ ho

theorem settle_offers (stillOpen paid) (s : State) :
    (settle stillOpen paid s).offers = s.offers := rfl

theorem without_offers (key : Key) (s : State) : (without key s).offers = s.offers := rfl

theorem sweep_offers (view : GroupView) (s : State) : (sweep view s).offers = s.offers := rfl

/-- What is said is never taken back. -/
theorem statements_stay {view : GroupView} {s s' : State} {signer : Key}
    {event : Event} (h : step view s signer event = some s') :
    s.statements <+: s'.statements := by
  unfold step at h
  split at h
  · cases h
  · cases event <;> simp only at h <;> (repeat' split at h) <;>
      cases h <;> first
        | exact List.prefix_rfl
        | exact List.prefix_append _ _

/-! ## Purchases already open -/

/-- The members' votes never touch a purchase already open. -/
theorem votes_keep_purchases (view : GroupView) (s : State) :
    (sweep view s).buys = s.buys := rfl

/-- Whoever signs an order changes only their own. -/
theorem order_is_ones_own {view : GroupView} {s s' : State} {signer : Key}
    {c : CollId} {lines : List Line}
    (h : step view s signer (.order c lines) = some s') (other : Key)
    (hne : other ≠ signer) (theirs : List Line) (purchase : CollId) :
    (∃ b ∈ s'.buys, b.purchase = purchase ∧ (other, theirs) ∈ b.orders)
      ↔ ∃ b ∈ s.buys, b.purchase = purchase ∧ (other, theirs) ∈ b.orders := by
  simp only [step] at h
  split at h
  · cases h
  · split at h
    · split at h
      · cases h
      · cases h
        simp only [State.onBuy, List.mem_map]
        constructor
        · rintro ⟨_, ⟨b, hb, rfl⟩, hp, ho⟩
          refine ⟨b, hb, ?_, ?_⟩
          · split at hp <;> exact hp
          · split at ho
            · rcases List.mem_append.mp ho with ho | ho
              · exact (List.mem_filter.mp ho).1
              · split at ho
                · cases ho
                · simp at ho; exact absurd ho.1 hne
            · exact ho
        · rintro ⟨b, hb, hp, ho⟩
          refine ⟨_, ⟨b, hb, rfl⟩, ?_, ?_⟩
          · split <;> exact hp
          · split
            · exact List.mem_append_left _ (List.mem_filter.mpr ⟨ho, by simpa using hne⟩)
            · exact ho
    · cases h

/-! ## Requests -/

/-- A purchase that was paid takes the request it answered with it. -/
theorem paid_request_goes (stillOpen : CollId → Bool) (c : CollId) (s : State) :
    ∀ r ∈ (settle stillOpen (some c) s).requests, r.taken = some c → False := by
  intro r hr ht
  simp only [settle, List.mem_map, List.mem_filter] at hr
  obtain ⟨q, ⟨_, hq⟩, rfl⟩ := hr
  cases hc : q.taken with
  | none => rw [hc] at ht; simp only at ht; rw [hc] at ht; cases ht
  | some d =>
    rw [hc] at ht
    simp only at ht
    split at ht
    · rw [hc] at ht; cases ht; simp [hc] at hq
    · cases ht

/-- A request is held only by a purchase that is open: when that purchase is called
off, it can be picked up again. -/
theorem request_held_by_open (stillOpen : CollId → Bool) (paid : Option CollId)
    (s : State) (r : Request) (hr : r ∈ (settle stillOpen paid s).requests)
    (c : CollId) (ht : r.taken = some c) : stillOpen c = true := by
  simp only [settle, List.mem_map, List.mem_filter] at hr
  obtain ⟨q, _, rfl⟩ := hr
  cases hc : q.taken with
  | none => rw [hc] at ht; simp only at ht; rw [hc] at ht; cases ht
  | some d =>
    rw [hc] at ht
    simp only at ht
    split at ht
    · next ho => rw [hc] at ht; cases ht; exact ho
    · cases ht

/-! ## Prices -/

/-- What a quantity costs is the exact sum with tax, to the nearest cent. -/
theorem cost_is_nearest (good : Good) (quantity : Nat) (h : 0 < good.per) :
    let over := quantity * good.price * (10000 + good.tax)
    let under := good.per * 10000
    2 * under * cost good quantity ≤ 2 * over + under
      ∧ 2 * over < 2 * under * cost good quantity + under := by
  intro over under
  have hu : 0 < 2 * under := by
    have : 0 < good.per * 10000 := Nat.mul_pos h (by decide)
    omega
  have h1 := Nat.div_add_mod (2 * over + under) (2 * under)
  have h2 := Nat.mod_lt (2 * over + under) hu
  have hc : cost good quantity = (2 * over + under) / (2 * under) := rfl
  rw [hc]
  constructor <;> omega

/-! ## Prices played: a box of twelve, a kilo, a rounded half -/

private def penne : Good :=
  { code := "IS103", title := "Penne", measure := .piece, price := 984, per := 12,
    tax := 400, box := some 12 }

private def flour : Good :=
  { code := "FA7", title := "Corn flour", measure := .gram, price := 225, per := 1000,
    tax := 400, box := none }

#guard cost penne 12 == 1023
#guard cost penne 1 == 85
#guard cost flour 2000 == 468
#guard cost flour 1500 == 351
#guard cost { flour with price := 1, per := 2, tax := 0 } 1 == 1

end Reactivegas.Supply
