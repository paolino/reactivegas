import GroupContract.NeverBack

/-!
# A group never comes to rules that nobody has

The admins adopt newer rules by a vote. If they could vote for a version that no
program has, everybody's program would stop at that vote, and nobody could sign a
way back. So neither such a proposal nor an approval of it is admitted
(`Versions.offers`), and then the
version in force is always one that the application has: also when the vote comes
into force with the waiting time, and when it does because somebody left or went
silent. It is a rule on what is admitted, not on what a page proposes.
-/

namespace KelGroups.AlwaysRead

open KelGroups.Sovereign

variable {S E R : Type}

/-- Every open question for new settings asks for a version the application has. -/
def Asked (V : Versions S E R) (g : Group) : Prop :=
  ∀ p ∈ g.proposals, ∀ c, p.mutation = .configure c → (V.rules c.rules).isSome

/-- The application has the version in force. -/
def InForce (V : Versions S E R) (g : Group) : Prop := (V.rules g.config.rules).isSome

variable {V : Versions S E R}

theorem Asked.later {g g' : Group} (h : Later g g') (a : Asked V g) : Asked V g' := by
  intro q hq c hc
  obtain ⟨p, hp, k⟩ := h.proposals q hq
  exact a p hp c (by rw [← k.mutation]; exact hc)

theorem InForce.later {g g' : Group} (h : Later g g') (a : Asked V g) (f : InForce V g) :
    InForce V g' := by
  rcases h.config with e | ⟨p, hp, hm⟩
  · unfold InForce; rw [e]; exact f
  · exact a p hp _ hm

theorem later_of_judge (skew : Nat) (g : Group) (t : Nat) (a : Asked V g) :
    Asked V (judge skew g t).1 ∧ (InForce V g → InForce V (judge skew g t).1) := by
  have enacted := later_enactFull t g.proposals.length (cleanup g, [])
  have h : Later g (enactFull t g.proposals.length (cleanup g, [])).1 :=
    (later_cleanup g).trans enacted
  have forced : InForce V g → InForce V (enactFull t g.proposals.length (cleanup g, [])).1 :=
    InForce.later h a
  refine ⟨fun q hq c hc => ?_, forced⟩
  obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hq
  refine Asked.later h a p hp c ?_
  rw [← hc]; unfold mark; split <;> rfl

/-- What an action asks for, when the application offers it. -/
theorem direct_asked (id : KERI.Crypto.Digest) (g : Group) (before : List Action)
    (action : Action) (offered : V.offers before action = true) (a : Asked V g) :
    Asked V (direct id g action) := by
  unfold direct
  cases hp : action.payload with
  | propose m =>
    intro q hq c hc
    rcases List.mem_append.mp hq with hq | hq
    · exact a q hq c hc
    · obtain rfl := List.mem_singleton.mp hq
      obtain rfl : m = .configure c := hc
      simpa [Versions.offers, Versions.has, hp] using offered
  | approve i =>
    intro q hq c hc
    obtain ⟨p, hp', rfl⟩ := List.mem_map.mp hq
    refine a p hp' c ?_
    rw [← hc]; split <;> rfl
  | withdraw i => exact fun q hq c hc => a q (List.mem_filter.mp hq).1 c hc
  | _ => exact a

theorem landed_asked (g : Group) (t : Nat) (site : Site) (a : Asked V g) :
    Asked V (g.landed t site) := by
  intro q hq c hc
  obtain ⟨p, hp, rfl⟩ := List.mem_map.mp hq
  exact a p (List.mem_filter.mp hp).1 c hc

/-- One action keeps both, if the application has the version it is met by and
offers what it asks for. -/
theorem step_reads {before : List Action} {action : Action}
    (offered : V.offers before action = true)
    (has : (V.rules (V.at_ before action)).isSome)
    (a : Asked V (replay V.idOf V.skew before)) :
    Asked V (replay V.idOf V.skew (before ++ [action]))
      ∧ InForce V (replay V.idOf V.skew (before ++ [action])) := by
  have e : replay V.idOf V.skew (before ++ [action])
      = ((replay V.idOf V.skew before).step V.idOf V.skew action).group := by
    rw [replay, replay, List.foldl_append]; rfl
  rw [e]
  generalize hg : replay V.idOf V.skew before = g at a
  by_cases hc : action.payload.isCome = true
  · cases hp : action.payload with
    | come to key =>
      have f : InForce V g := by
        simpa [Versions.at_, hp, hg, Group.judgedOn, Payload.isCome, InForce] using has
      simp only [Group.step, hp, Group.arrive]
      split
      · have := later_of_judge V.skew (g.landed action.time ⟨some to, key⟩) action.time
          (landed_asked g _ _ a)
        exact ⟨this.1, this.2 f⟩
      · exact ⟨a, f⟩
    | _ => simp [hp, Payload.isCome] at hc
  · rw [step_on V.idOf V.skew g action (by simpa using hc)]
    have ready : Later (advance g action.time).1
        (cleanup ((advance g action.time).1.see action.signer action.time)) :=
      (later_see _ _ _).trans (later_cleanup _)
    have later := (later_advance g action.time).trans ready
    have judged := later_of_judge V.skew
      (direct (V.idOf action)
        (cleanup ((advance g action.time).1.see action.signer action.time)) action)
      action.time (direct_asked _ _ before _ offered (Asked.later later a))
    refine ⟨judged.1, judged.2 ?_⟩
    cases hp : action.payload with
    | genesis c k =>
      simpa [Versions.at_, hp, direct, InForce] using has
    | come to key => exact absurd (by simp [hp, Payload.isCome]) hc
    | _ =>
      have f : InForce V (advance g action.time).1 := by
        simpa [Versions.at_, hp, hg, Group.judgedOn, Payload.isCome, InForce] using has
      have := InForce.later ready (Asked.later (later_advance g action.time) a) f
      simpa [direct, hp, InForce] using this

theorem reads {gs : GroupState S} (h : V.Reached gs) :
    Asked V (replay V.idOf V.skew gs.chain)
      ∧ (gs.chain ≠ [] → InForce V (replay V.idOf V.skew gs.chain)) := by
  induction h with
  | empty => exact ⟨by simp [Asked, Versions.nothing, replay, Group.none], (absurd rfl ·)⟩
  | admit prior hosted now action h ih =>
    obtain ⟨r, hr, _⟩ := Versions.step_is_of_one_version h
    rw [Versions.Reached.appended h]
    have := step_reads (Versions.admitted_is_offered h) (by simp [hr]) ih.1
    exact ⟨this.1, fun _ => this.2⟩

/-- **A group that was founded always has rules that the application has**: no vote
can bring it to a version that nobody has. -/
theorem always_has_its_rules {gs : GroupState S} (h : V.Reached gs) (founded : gs.chain ≠ []) :
    (V.rules (replay V.idOf V.skew gs.chain).config.rules).isSome :=
  (reads h).2 founded

/-- The same of the rules that the next action is met by, whatever the time that
passed has brought: so there is always a way on. -/
theorem next_action_has_its_rules {gs : GroupState S} (h : V.Reached gs)
    (founded : gs.chain ≠ []) (action : Action) (notFirst : ∀ c k, action.payload ≠ .genesis c k) :
    (V.rules (V.at_ gs.chain action)).isSome := by
  have ⟨a, f⟩ := reads h
  have e : V.at_ gs.chain action
      = ((replay V.idOf V.skew gs.chain).judgedOn action).config.rules := by
    unfold Versions.at_; split
    · next c k hp => exact absurd hp (notFirst c k)
    · rfl
  rw [e]
  unfold Group.judgedOn
  split
  · exact f founded
  · exact InForce.later (later_advance _ _) a (f founded)

end KelGroups.AlwaysRead
