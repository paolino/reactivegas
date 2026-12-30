import Reactivegas.OrderLaws

/-!
# The last day to order

Whoever opens a purchase says its last day. From that instant nobody orders or
pledges, nor changes or takes away what they had: what was accepted then is what the
buyer can count on. The day can be moved later and never sooner, so nobody finds a
purchase closed earlier than they had read.
-/

namespace Reactivegas.Buying

open KelGroups (Key GroupView)
open Reactivegas.Supply (Buy Line)

variable {auth : BackdonateAuth} {time : Nat}
  {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
  {w w' : Buying}

/-- From the last day on every order is refused, also one that takes an order away,
also the buyer's own. -/
theorem no_order_after_the_last_day {c : CollId} {lines : List Line} {b : Buy} {closes : Nat}
    (hb : w.supply.buy? c = some b) (last : b.closes = some closes) (passed : closes ≤ time) :
    fold auth time threshold signer view w (.order c lines) = .error StepError.rejected := by
  have refused : order time view w signer c lines = none := by
    cases h : order time view w signer c lines with
    | none => rfl
    | some w' =>
      obtain ⟨b', _, _, _, hb', _, _, may, _⟩ := order_spec h
      rw [hb] at hb'; cases hb'
      simp only [mayOrder, Supply.Buy.inTime, last, Option.all_some, Bool.and_eq_true,
        decide_eq_true_eq] at may
      omega
  simp only [fold, refused]

/-- And so is every pledge on a purchase without an offer. -/
theorem no_pledge_after_the_last_day {u : Key} {c : CollId} {v : Int} {b : Buy} {closes : Nat}
    (hb : w.supply.buy? c = some b) (last : b.closes = some closes) (passed : closes ≤ time) :
    fold auth time threshold signer view w (.money (.pledge u c v))
      = .error StepError.rejected := by
  have over : tooLate time w.supply c = true := by
    simp only [tooLate, hb, Option.any_some, Supply.Buy.inTime, last, Option.all_some]
    simpa using passed
  simp [fold, late, over]

/-- Nor does anybody change or take back what they have there themselves, accepted or
not, the buyer neither: whoever opened the purchase moves the day first. -/
theorem no_change_after_the_last_day {c : CollId} {v : Int} {b : Buy} {closes : Nat}
    (hb : w.supply.buy? c = some b) (last : b.closes = some closes) (passed : closes ≤ time) :
    fold auth time threshold signer view w (.money (.correctPledge signer c v))
      = .error StepError.rejected := by
  have over : tooLate time w.supply c = true := by
    simp only [tooLate, hb, Option.any_some, Supply.Buy.inTime, last, Option.all_some]
    simpa using passed
  simp [fold, late, over]

/-- Refusing one's own is the same as taking it back. -/
theorem no_refusing_ones_own_after_the_last_day {c : CollId} {b : Buy} {closes : Nat}
    (hb : w.supply.buy? c = some b) (last : b.closes = some closes) (passed : closes ≤ time) :
    fold auth time threshold signer view w (.money (.refusePledge signer c))
      = .error StepError.rejected := by
  have over : tooLate time w.supply c = true := by
    simp only [tooLate, hb, Option.any_some, Supply.Buy.inTime, last, Option.all_some]
    simpa using passed
  simp [fold, late, over]

/-- The buyer's work for the others does not stop: accepting, giving back what waits,
correcting what was accepted of somebody else, paying and calling off are answered after
the last day as before it. -/
theorem the_buyer_goes_on {u : Key} {c : CollId} (event : AppEvent)
    (buyers : event = .acceptPledge u c ∨ event = .closePurchase c ∨ event = .failPurchase c
      ∨ signer ≠ u ∧ (event = .refusePledge u c ∨ ∃ v, event = .correctPledge u c v))
    (sooner : Nat) :
    fold auth time threshold signer view w (.money event)
      = fold auth sooner threshold signer view w (.money event) := by
  rcases buyers with rfl | rfl | rfl | ⟨others, rfl | ⟨v, rfl⟩⟩
  · rfl
  · rfl
  · rfl
  · simp [fold, late, others]
  · simp [fold, late, others]

/-- Moving the day: only the buyer, only to a day still to come and later than the one
there was. It changes that day and nothing else. -/
theorem the_last_day_moves_later {c : CollId} {closes : Nat}
    (h : fold auth time threshold signer view w (.closeOn c closes) = .ok w') :
    time < closes ∧ w'.money = w.money
      ∧ w'.supply = w.supply.onBuy c (fun b => { b with closes := some closes })
      ∧ ∃ b, w.supply.buy? c = some b ∧ b.buyer = signer
          ∧ ∀ was, b.closes = some was → was < closes := by
  simp only [fold] at h
  split at h
  · next can =>
    cases h
    simp only [canCloseOn, Bool.and_eq_true, decide_eq_true_eq, Option.any_eq_true] at can
    obtain ⟨⟨_, ahead⟩, b, hb, mine, later⟩ := can
    refine ⟨ahead, rfl, rfl, b, hb, by simpa using mine, fun was e => ?_⟩
    simpa [e] using later
  · cases h

/-- The buyer can always move it, also when it has passed: from then on one can order
again. -/
theorem the_last_day_can_move {c : CollId} {closes : Nat} {b : Buy}
    (member : GroupView.isMember signer view = true) (hb : w.supply.buy? c = some b)
    (mine : b.buyer = signer) (ahead : time < closes)
    (later : ∀ was, b.closes = some was → was < closes) :
    fold auth time threshold signer view w (.closeOn c closes)
      = .ok { w with supply := w.supply.onBuy c fun b => { b with closes := some closes } } := by
  have can : canCloseOn time view w.supply signer c closes = true := by
    simp only [canCloseOn, member, ahead, hb, mine, Option.any_some, Bool.and_eq_true,
      decide_true, beq_self_eq_true, true_and]
    cases e : b.closes with
    | none => rfl
    | some was => simpa using later was e
  simp only [fold, can, if_true]

private theorem no_sooner (d : Option Nat) : ∀ t, d = some t → ∃ t', d = some t' ∧ t ≤ t' :=
  fun t e => ⟨t, e, Nat.le_refl t⟩

private theorem ordering_keeps_days (s : Supply.State) (c : CollId) (u : Key) (lines : List Line) :
    ∀ b' ∈ (s.onBuy c fun b => b.withOrder u lines).buys,
      ∃ b ∈ s.buys, b.purchase = b'.purchase ∧ b'.closes = b.closes := by
  intro b' hb'
  simp only [Supply.State.onBuy, List.mem_map] at hb'
  obtain ⟨b, hb, rfl⟩ := hb'
  exact ⟨b, hb, by split <;> exact ⟨rfl, rfl⟩⟩

/-- **Whatever the members sign**, the last day of a purchase that stays open is never
brought sooner: a day that was said stays said, and is that one or later. -/
theorem the_last_day_is_never_sooner {event : BuyingEvent} (r : Reached auth w)
    (h : fold auth time threshold signer view w event = .ok w') :
    ∀ b' ∈ w'.supply.buys,
      (∃ b ∈ w.supply.buys, b.purchase = b'.purchase
          ∧ ∀ was, b.closes = some was → ∃ now, b'.closes = some now ∧ was ≤ now)
        ∨ (∃ producer offer request closes arrives,
            event = .openFrom b'.purchase producer offer request closes arrives
              ∧ b'.closes = some closes) := by
  intro b' hb'
  cases event with
  | settle _ _ | askSharing _ | paySharing _ | producer _ => cases h
  | money e =>
    refine Or.inl ?_
    simp only [fold] at h
    split at h
    · cases h
    · split at h
      · cases h
        have inside : b' ∈ (dropOrder w.supply (givenBack e)).buys := (List.mem_filter.mp hb').1
        cases g : givenBack e with
        | none => rw [g] at inside; exact ⟨b', inside, rfl, no_sooner _⟩
        | some uc =>
          rw [g] at inside
          obtain ⟨b, hb, e, same⟩ := ordering_keeps_days _ _ _ _ b' inside
          exact ⟨b, hb, e, same ▸ no_sooner _⟩
      · cases h
  | supply e =>
    refine Or.inl ?_
    simp only [fold] at h
    split at h
    · next supply hs =>
      cases h
      obtain ⟨b, hb, e⟩ := (supply_keeps hs).2 b' hb'
      exact ⟨b, hb, by rw [e], by rw [e]; exact no_sooner _⟩
    · cases h
  | order c lines =>
    refine Or.inl ?_
    simp only [fold] at h
    split at h
    · next x hx =>
      cases h
      obtain ⟨_, _, _, _, _, _, _, _, rfl⟩ := order_spec hx
      obtain ⟨b, hb, e, same⟩ := ordering_keeps_days _ _ _ _ b' hb'
      exact ⟨b, hb, e, same ▸ no_sooner _⟩
    · cases h
  | openFrom c producer offer request closes arrives =>
    simp only [fold] at h
    split at h
    · split at h
      · cases h
        have inside : b' ∈ w.supply.buys
            ∨ b' = (⟨c, signer, producer, offer, request, [], true, some closes, arrives⟩ : Buy) := by
          cases request <;>
            simpa [Supply.opened, Supply.State.onRequest, List.mem_append] using hb'
        rcases inside with old | rfl
        · exact Or.inl ⟨b', old, rfl, no_sooner _⟩
        · exact Or.inr ⟨producer, offer, request, closes, arrives, rfl, rfl⟩
      · cases h
    · cases h
  | closeOn c closes =>
    refine Or.inl ?_
    obtain ⟨_, _, there, b₀, hb₀, _, later⟩ := the_last_day_moves_later h
    rw [there] at hb'
    simp only [Supply.State.onBuy, List.mem_map] at hb'
    obtain ⟨b, hb, rfl⟩ := hb'
    refine ⟨b, hb, by split <;> rfl, ?_⟩
    split
    · next e =>
      have eb : b = b₀ := same_by _ (reached_matched r).once hb (buy_of hb₀).1
        (by rw [(buy_of hb₀).2]; simpa using e)
      intro t ht
      exact ⟨closes, rfl, Nat.le_of_lt (later t (eb ▸ ht))⟩
    · exact no_sooner _

/-- Nor by what happens to the members. -/
theorem members_do_not_move_it (change : KelGroups.BaseChange) (pre post : GroupView) :
    ∀ b' ∈ (hook change pre post threshold w).supply.buys,
      ∃ b ∈ w.supply.buys, b.purchase = b'.purchase ∧ b'.closes = b.closes := by
  intro b' hb'
  unfold hook at hb'
  refine ⟨b', ?_, rfl, rfl⟩
  cases h : departed change with
  | none => rw [h] at hb'; exact (List.mem_filter.mp hb').1
  | some key => rw [h] at hb'; exact (List.mem_filter.mp hb').1

/-- What day the goods arrive is the buyer's word: it moves no money and no last day,
and whoever ordered keeps their order. -/
theorem arriving_only_says {c : CollId} {day : Option String}
    (h : fold auth time threshold signer view w (.supply (.arriveOn c day)) = .ok w') :
    w'.money = w.money ∧ w'.supply = w.supply.onBuy c (fun b => { b with arrives := day })
      ∧ ∃ b, w.supply.buy? c = some b ∧ b.buyer = signer := by
  simp only [fold] at h
  split at h
  · next supply hs =>
    cases h
    unfold Supply.step at hs
    split at hs
    · cases hs
    · simp only at hs
      split at hs
      · next b hb =>
        split at hs
        · next ok =>
          cases hs
          simp only [Bool.and_eq_true, beq_iff_eq] at ok
          exact ⟨rfl, rfl, b, hb, ok.1.1⟩
        · cases hs
      · cases hs
  · cases h

end Reactivegas.Buying
