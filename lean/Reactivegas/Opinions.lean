import Reactivegas.Sharing
import Reactivegas.ProducersLaws

/-!
# Members say what they think of a producer; the admins decide the purchases

The rules where a producer is known by what the group writes of it, and not by a vote
that lets it in or keeps it out (`Reactivegas.Producers`). A purchase can be opened
from any producer known, whatever anybody thinks of it: the opinions are there for the
admins to read when they decide, and for each member when they order.

Nothing written about a producer is there for ever: an admin can take it off, and
nothing of it is left. Its identifier is never used again.

These are newer rules than the ones in force, and a group has them when its admins
vote for them. The members' vote on a list of producers is not among them. The money
rules are those of `Reactivegas.Sharing`.
-/

namespace Reactivegas.Buying

open KelGroups (Key GroupView)

/-- Is it about the list the members voted on, that these rules have not? -/
def aboutTheList : Supply.Event → Bool
  | .proposeProducer _ _ | .proposeChange _ | .voteProducer _ _ | .withdrawProposal _ => true
  | _ => false

/-- What is known of the producers, read as these rules read it. -/
def allKnown (w : Buying) : Buying := { w with supply := Producers.known w.supply }

/-- The rules where members say what they think of a producer. -/
def foldByOpinion (auth : BackdonateAuth) :
    KelGroups.IntegratedAppFold Buying BuyingEvent StepError :=
  fun time threshold signer view w event =>
    match event with
    | .producer e =>
        match Producers.step threshold.count view (allKnown w).supply w.producers signer e with
        | some (supply, producers) => .ok { w with supply, producers }
        | none => .error StepError.rejected
    | .supply e =>
        if aboutTheList e then .error StepError.rejected
        else foldBySpending auth time threshold signer view (allKnown w) (.supply e)
    | other => foldBySpending auth time threshold signer view (allKnown w) other

/-- What one happening does: as before, and to what members say of the producers. -/
def hookByOpinion : KelGroups.BaseHook Buying :=
  fun change pre post threshold w =>
    let w' := hook change pre post threshold w
    { w' with producers := Producers.after threshold.count post w'.producers }

/-- The rules where members say what they think of a producer, as one version. -/
def opinionsNotVotes (auth : BackdonateAuth) (decode : Nat → Option BuyingEvent) :
    MoneyRules :=
  counting
    { decode := decode
      appFold := foldByOpinion auth
      baseHook := hookByOpinion }

variable {auth : BackdonateAuth} {time : Nat}
  {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
  {w w' : Buying}

/-! ## No money moves -/

/-- The promise looks at the money, the open purchases and the offers they are by. -/
theorem promised_beside {w w' : Buying} (p : Promised w) (money : w'.money = w.money)
    (buys : w'.supply.buys = w.supply.buys)
    (offers : ∀ b ∈ w.supply.buys, ∀ name, b.offer = some name →
      w'.supply.offer? name = w.supply.offer? name) : Promised w' := by
  refine ⟨money ▸ p.sound, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · rw [money]; exact p.matched.numbers
  · rw [money]; exact p.matched.rows
  · rw [buys]; exact p.matched.once
  · rw [buys]; exact p.matched.orders
  · rw [buys, money]; exact p.matched.held
  · rw [buys, money]
    intro b hb name hn
    rw [offers b hb name hn]
    exact p.matched.paid b hb name hn

theorem promised_allKnown (p : Promised w) : Promised (allKnown w) :=
  promised_beside p rfl rfl fun _ _ _ _ => rfl

/-- What is signed under these rules is about a producer, or is judged as it was before
them, with every producer known. -/
theorem foldByOpinion_cases {event : BuyingEvent}
    (h : foldByOpinion auth time threshold signer view w event = .ok w') :
    (∃ e supply producers, event = .producer e
        ∧ Producers.step threshold.count view (allKnown w).supply w.producers signer e
            = some (supply, producers)
        ∧ w' = { w with supply, producers })
      ∨ foldBySpending auth time threshold signer view (allKnown w) event = .ok w' := by
  unfold foldByOpinion at h
  split at h
  · next e =>
    split at h
    · next s p hs => cases h; exact .inl ⟨e, s, p, rfl, hs, rfl⟩
    · cases h
  · split at h
    · cases h
    · exact .inr h
  · exact .inr h

/-- **These rules keep what every version owes**: the books add up, no account goes
below zero, and on a purchase by an offer each member's money is their order. -/
theorem opinionsNotVotes_keeps (auth : BackdonateAuth) (decode : Nat → Option BuyingEvent) :
    Keeps (opinionsNotVotes auth decode) :=
  counting_keeps
    { signed := fun {time threshold signer view w w' event} p h => by
        rcases foldByOpinion_cases h with ⟨e, supply, producers, _, hs, rfl⟩ | hf
        · obtain ⟨buys, offers⟩ := Producers.purchases_go_on hs
          exact promised_beside (promised_allKnown p) rfl buys offers
        · rcases foldBySpending_cases hf with ⟨_, _, ha⟩ | ⟨_, _, hs⟩ | hm
          · exact promised_asked (promised_allKnown p) ha
          · exact promised_sharedOut (promised_allKnown p) hs
          · exact (pledgeIsTheMost_keeps auth decode).signed (promised_allKnown p) hm
      happened := fun change pre post threshold p =>
        promised_beside ((rulesToday_keeps auth decode).happened change pre post threshold p)
          rfl rfl fun _ _ _ _ => rfl
      adopted := (rulesToday_keeps auth decode).adopted }

/-- **Nothing said or voted about a producer moves money**, nor touches an open
purchase. -/
theorem producers_move_no_money {e : Producers.Event}
    (h : foldByOpinion auth time threshold signer view w (.producer e) = .ok w') :
    w'.money = w.money ∧ w'.spending = w.spending ∧ w'.supply.buys = w.supply.buys := by
  rcases foldByOpinion_cases h with ⟨_, _, _, _, hs, rfl⟩ | hf
  · exact ⟨rfl, rfl, (Producers.purchases_go_on hs).1⟩
  · cases hf

/-- **The members' vote on the list is not among these rules.** -/
theorem no_vote_on_a_list {e : Supply.Event} (h : aboutTheList e = true) :
    foldByOpinion auth time threshold signer view w (.supply e) = .error StepError.rejected := by
  simp [foldByOpinion, h]

/-- **The older rules know nothing of this**: under them none of it is taken. -/
theorem opinions_not_under_older_rules (e : Producers.Event) :
    foldBySpending auth time threshold signer view w (.producer e) = .error StepError.rejected :=
  rfl

/-! ## Through every version -/

/-- What the older rules sign says nothing of what members think. -/
theorem foldBySpending_producers {event : BuyingEvent}
    (h : foldBySpending auth time threshold signer view w event = .ok w') :
    w'.producers = w.producers := by
  have today : ∀ {w w' : Buying} {event : BuyingEvent},
      fold auth time threshold signer view w event = .ok w' → w'.producers = w.producers := by
    intro w w' event h
    cases event with
    | order c lines =>
      obtain ⟨_, _, _, _, _, _, _, _, rfl⟩ := order_spec (order_of_fold h)
      rfl
    | settle _ _ | askSharing _ | paySharing _ | producer _ => cases h
    | _ =>
      simp only [fold] at h
      (repeat' split at h) <;> cases h <;> rfl
  rcases foldBySpending_cases h with ⟨_, _, ha⟩ | ⟨_, _, hs⟩ | hm
  · obtain ⟨_, _, _, _, rfl⟩ := asked_spec ha; rfl
  · obtain ⟨_, _, _, _, rfl⟩ := sharedOut_spec hs; rfl
  · rcases foldMost_cases hm with ⟨_, _, _, _, _, _, hc⟩ | ⟨_, _, _, hs⟩ | ⟨_, _, hf⟩
    · obtain ⟨_, _, _, _, rfl⟩ := changed_spec hc; rfl
    · obtain ⟨_, _, closed, _, _, hc, rfl⟩ := settled_spec hs
      have same := today hc
      exact same
    · exact today hf

/-- **Each member has one opinion of each producer** after anything signed under these
rules. -/
theorem one_opinion_each {event : BuyingEvent} (one : Producers.OneEach w.producers)
    (h : foldByOpinion auth time threshold signer view w event = .ok w') :
    Producers.OneEach w'.producers := by
  rcases foldByOpinion_cases h with ⟨_, _, _, _, hs, rfl⟩ | hf
  · exact Producers.oneEach_step one hs
  · rw [foldBySpending_producers hf]; exact one

end Reactivegas.Buying
