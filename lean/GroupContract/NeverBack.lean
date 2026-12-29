import GroupContract.Versions

/-!
# The version of the rules never goes back

The version in a group's settings changes only by an open proposal that is still
valid when it takes effect, and one that names an older version is not. So along
a history the version in force only stays or grows, by a vote that comes into
force at once, by one that comes into force with the waiting time, and by one
that comes into force because somebody left or went silent.
-/

namespace KelGroups.NeverBack

open KelGroups.Sovereign

/-- The version in `g'` is that of `g` or a newer one. -/
abbrev Onward (g g' : Group) : Prop := g.config.rules ≤ g'.config.rules

theorem cleanup_config (g : Group) : (cleanup g).config = g.config := by
  rcases (later_cleanup g).config with h | _
  · exact h
  · unfold cleanup; rfl

theorem apply_onward (g : Group) (t : Nat) (m : Mutation) (h : m.validAt g = true) :
    Onward g (m.apply g t) := by
  cases m with
  | configure c =>
    simp only [Mutation.validAt, Bool.and_eq_true, decide_eq_true_eq] at h
    exact h.1
  | _ => exact Nat.le_refl _

theorem enact_onward (g : Group) (t : Nat) (p : Proposal) : Onward g (enact g t p).1 := by
  unfold enact
  simp only
  split
  · next hv =>
    have := apply_onward _ t _ hv
    show _ ≤ (lapse (cleanup _) t).1.config.rules
    simp only [lapse, hush]
    split <;> simpa [cleanup_config] using this
  · exact Nat.le_refl _

theorem enactFull_onward (t : Nat) : ∀ (n : Nat) (acc : Group × List Happening),
    Onward acc.1 (enactFull t n acc).1
  | 0, _ => Nat.le_refl _
  | n + 1, acc => by
    unfold enactFull
    split
    · exact Nat.le_refl _
    · next p _ =>
      exact Nat.le_trans (enact_onward acc.1 t p)
        (enactFull_onward t n ((enact acc.1 t p).1, acc.2 ++ (enact acc.1 t p).2))

theorem hush_config (g : Group) (t : Nat) (who : List Ident) :
    (hush g t who).1.config = g.config := by
  unfold hush; split <;> rfl

theorem tick_onward (g : Group) (i : Nat) (k : Tick) : Onward g (tick g i k).1 := by
  cases k with
  | silence who => show _ ≤ (hush g i who).1.config.rules; rw [hush_config]; exact Nat.le_refl _
  | deadline p => exact Nat.le_trans (enact_onward g i p) (enactFull_onward i _ _)

theorem advanceFrom_onward (t : Nat) : ∀ (n now : Nat) (g : Group),
    Onward g (advanceFrom t n now g).1
  | 0, _, _ => Nat.le_refl _
  | n + 1, now, g => by
    unfold advanceFrom
    split
    · exact Nat.le_refl _
    · next i k _ => exact Nat.le_trans (tick_onward g i k) (advanceFrom_onward t n i _)

/-- **Time alone never brings older rules.** -/
theorem advance_onward (g : Group) (t : Nat) : Onward g (advance g t).1 :=
  advanceFrom_onward t _ _ g

theorem judge_onward (skew : Nat) (g : Group) (t : Nat) : Onward g (judge skew g t).1 := by
  have h := enactFull_onward t g.proposals.length (cleanup g, [])
  have e : Onward g (cleanup g) := by show _ ≤ _; rw [cleanup_config]; exact Nat.le_refl _
  exact Nat.le_trans e h

theorem direct_onward (id : KERI.Crypto.Digest) (g : Group) (a : Action)
    (h : ∀ c k, a.payload ≠ .genesis c k) : Onward g (direct id g a) := by
  unfold direct
  cases hp : a.payload with
  | genesis c k => exact absurd hp (h c k)
  | _ => exact Nat.le_refl _

/-- **An action never brings older rules**, whatever it is, but the first of a
group, which chooses them. -/
theorem step_onward (idOf : Action → KERI.Crypto.Digest) (skew : Nat) (g : Group) (a : Action)
    (h : ∀ c k, a.payload ≠ .genesis c k) :
    Onward (advance g a.time).1 (g.step idOf skew a).group
      ∨ (g.step idOf skew a).group.config.rules ≥ g.config.rules ∧ a.payload.isCome = true := by
  by_cases hc : a.payload.isCome = true
  · refine .inr ⟨?_, hc⟩
    cases hp : a.payload with
    | come to key =>
      simp only [Group.step, hp, Group.arrive]
      split
      · exact judge_onward skew (g.landed a.time ⟨some to, key⟩) a.time
      · exact Nat.le_refl _
    | _ => simp [hp, Payload.isCome] at hc
  · refine .inl ?_
    rw [step_on idOf skew g a (by simpa using hc)]
    refine Nat.le_trans ?_ (judge_onward skew _ a.time)
    refine Nat.le_trans ?_ (direct_onward _ _ _ h)
    show _ ≤ (cleanup _).config.rules
    rw [cleanup_config]; exact Nat.le_refl _

/-- What an action is judged on is no older than the group before it. -/
theorem judgedOn_onward (g : Group) (a : Action) : Onward g (g.judgedOn a) := by
  unfold Group.judgedOn
  split
  · exact Nat.le_refl _
  · exact advance_onward g a.time

/-- After an action the group is no older than what the action was judged on. -/
theorem judged_step_onward (idOf : Action → KERI.Crypto.Digest) (skew : Nat) (g : Group)
    (a : Action) (h : ∀ c k, a.payload ≠ .genesis c k) :
    Onward (g.judgedOn a) (g.step idOf skew a).group := by
  by_cases hc : a.payload.isCome = true
  · rcases step_onward idOf skew g a h with up | up
    · exact Nat.le_trans (by simp [Group.judgedOn, hc]; exact advance_onward g a.time) up
    · simpa [Group.judgedOn, hc] using up.1
  · rcases step_onward idOf skew g a h with up | up
    · simpa [Group.judgedOn, hc] using up
    · exact absurd up.2 hc

/-- **The version an action is judged by is never older than that of the action
before it**, also while a group comes to another server. -/
theorem judged_onward {S E R : Type} (V : KelGroups.Versions S E R) (before : List Action)
    (a b : Action) (ha : ∀ c k, a.payload ≠ .genesis c k)
    (hb : ∀ c k, b.payload ≠ .genesis c k) :
    V.at_ before a ≤ V.at_ (before ++ [a]) b := by
  have one : V.at_ before a = ((replay V.idOf V.skew before).judgedOn a).config.rules := by
    unfold KelGroups.Versions.at_; split
    · next c k hp => exact absurd hp (ha c k)
    · rfl
  have two : V.at_ (before ++ [a]) b
      = ((replay V.idOf V.skew (before ++ [a])).judgedOn b).config.rules := by
    unfold KelGroups.Versions.at_; split
    · next c k hp => exact absurd hp (hb c k)
    · rfl
  rw [one, two]
  refine Nat.le_trans (judged_step_onward V.idOf V.skew _ a ha) ?_
  have e : replay V.idOf V.skew (before ++ [a])
      = ((replay V.idOf V.skew before).step V.idOf V.skew a).group := by
    rw [replay, replay, List.foldl_append]; rfl
  rw [e]
  exact judgedOn_onward _ b

theorem step_from_onward (idOf : Action → KERI.Crypto.Digest) (skew : Nat) (g : Group)
    (a : Action) (h : ∀ c k, a.payload ≠ .genesis c k) :
    Onward g (g.step idOf skew a).group := by
  rcases step_onward idOf skew g a h with h | h
  · exact Nat.le_trans (advance_onward g a.time) h
  · exact h.1

/-- **The version of the rules never goes back**: from any point of a chain on,
as long as the group is not founded again, which the server refuses, the version
in the settings only stays or grows. -/
theorem replay_onward (idOf : Action → KERI.Crypto.Digest) (skew : Nat)
    (before : List Action) : ∀ (rest : List Action),
      (∀ a ∈ rest, ∀ c k, a.payload ≠ .genesis c k) →
      Onward (replay idOf skew before) (replay idOf skew (before ++ rest)) := by
  intro rest
  induction rest generalizing before with
  | nil => intro _; simp
  | cons a rest ih =>
    intro h
    have one : Onward (replay idOf skew before) (replay idOf skew (before ++ [a])) := by
      rw [replay, replay, List.foldl_append]
      exact step_from_onward idOf skew _ a (h a List.mem_cons_self)
    have more := ih (before ++ [a]) fun b hb => h b (List.mem_cons_of_mem _ hb)
    rw [List.append_assoc] at more
    exact Nat.le_trans one more

end KelGroups.NeverBack
