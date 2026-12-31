import Reactivegas.Invariants

/-!
# What is given back to somebody who has left

A pledge stays in its purchase when its owner leaves or is removed. Given
back afterwards, it goes to the common fund, like the rest of their account.
So no account of somebody who is not a member ever holds anything, and what
the members' accounts, the common fund and the open purchases hold is the cash
the admins hold.
-/

namespace Reactivegas

open KelGroups.Sovereign (Group Happening Change Ident Mutation)

/-- The accounts are in order: one for each name, and nothing on that of
somebody who is not a member. -/
structure Books (view : KelGroups.GroupView) (s : State) : Prop where
  accounts : (s.conti.map Prod.fst).Nodup
  strangers : ∀ u, u ≠ comuneId →
    KelGroups.GroupView.isMember u view = false → bal s.conti u = 0

/-! ### One movement of money -/

theorem payee_member_or_fund (view : KelGroups.GroupView) (u : KelGroups.Key) :
    payee view u = comuneId ∨ KelGroups.GroupView.isMember (payee view u) view = true := by
  unfold payee
  split
  · next h => exact .inr h
  · exact .inl rfl

private theorem bump_keys (k : KelGroups.Key) (d : Int) :
    ∀ m : List (KelGroups.Key × Int), (m.map Prod.fst).Nodup →
      ((bump m k d).map Prod.fst).Nodup
        ∧ ∀ u ∈ (bump m k d).map Prod.fst, u = k ∨ u ∈ m.map Prod.fst := by
  intro m
  induction m with
  | nil => intro _; simp [bump]
  | cons e t ih =>
    intro hm
    obtain ⟨a, b⟩ := e
    simp only [List.map_cons, List.nodup_cons] at hm
    rw [bump]
    split
    · refine ⟨by simpa using hm, fun u hu => .inr ?_⟩
      simpa using hu
    · next hne =>
      obtain ⟨nodup, sub⟩ := ih hm.2
      refine ⟨?_, fun u hu => ?_⟩
      · simp only [List.map_cons, List.nodup_cons]
        refine ⟨fun h => ?_, nodup⟩
        rcases sub a h with h | h
        · exact hne h
        · exact hm.1 h
      · rcases List.mem_cons.mp hu with rfl | hu
        · exact .inr (List.mem_cons_self ..)
        · rcases sub u hu with h | h
          · exact .inl h
          · exact .inr (List.mem_cons_of_mem _ h)

/-- A movement on the common fund's account or a member's keeps the books. -/
private theorem Books.bumped {view : KelGroups.GroupView} {s t : State}
    {k : KelGroups.Key} {d : Int} (hs : Books view s)
    (hk : k = comuneId ∨ KelGroups.GroupView.isMember k view = true)
    (ht : t.conti = bump s.conti k d) : Books view t := by
  refine ⟨ht ▸ (bump_keys k d s.conti hs.accounts).1, fun u hu hnot => ?_⟩
  have hne : u ≠ k := by
    rintro rfl
    rcases hk with hk | hk
    · exact hu hk
    · rw [hnot] at hk; cases hk
  rw [ht, bal_bump_ne hne]
  exact hs.strangers u hu hnot

/-- Nothing moved on any account. -/
private theorem Books.same {view : KelGroups.GroupView} {s t : State}
    (hs : Books view s) (ht : t.conti = s.conti) : Books view t :=
  ⟨ht ▸ hs.accounts, fun u hu hnot => ht ▸ hs.strangers u hu hnot⟩

/-- Pledges given back keep the books. -/
private theorem Books.refunded {view : KelGroups.GroupView} (l : List Pledge) :
    ∀ {s t : State}, Books view s → t.conti = refundAll s.conti (toPayees view l) →
      Books view t := by
  induction l with
  | nil => intro s t hs ht; exact hs.same ht
  | cons p r ih =>
    intro s t hs ht
    have one : Books view { s with conti := bump s.conti (payee view p.user) p.amount } :=
      hs.bumped (payee_member_or_fund view p.user) rfl
    exact ih one ht

/-! ### One event -/

/-- Every event of the economic core keeps the accounts of non-members empty. -/
theorem step_books {view : KelGroups.GroupView} {auth : BackdonateAuth}
    {s s' : State} {signer : KelGroups.Key} {e : AppEvent}
    (hs : Books view s) (h : step view s signer e auth = some s') :
    Books view s' := by
  cases e with
  | openPurchase c =>
    simp only [step] at h
    split at h
    · cases h; exact hs.same rfl
    · cases h
  | grantPermission c =>
    simp only [step, bind, pure, Option.bind_eq_some_iff] at h
    obtain ⟨_, _, _, _, h⟩ := h
    cases h; exact hs.same rfl
  | denyPermission c =>
    simp only [step, bind, pure, Option.bind_eq_some_iff] at h
    obtain ⟨_, _, _, _, h⟩ := h
    cases h; exact Books.refunded _ hs rfl
  | deposit u v =>
    simp only [step] at h
    split at h
    · next g =>
      cases h
      simp only [Bool.and_eq_true] at g
      exact hs.bumped (.inr g.1.1.2) rfl
    · cases h
  | withdraw u v =>
    simp only [step] at h
    split at h
    · next g =>
      cases h
      simp only [Bool.and_eq_true] at g
      exact hs.bumped (.inr g.1.1.1.1.2) rfl
    · cases h
  | transferCassa f v =>
    simp only [step] at h
    split at h
    · cases h; exact hs.same rfl
    · cases h
  | donate v =>
    simp only [step] at h
    split at h
    · next g =>
      cases h
      simp only [Bool.and_eq_true] at g
      exact (hs.bumped (t := { s with conti := bump s.conti signer (-v) }) (.inr g.1.1) rfl).bumped (.inl rfl) rfl
    · cases h
  | backdonate w =>
    simp only [step] at h
    split at h
    · cases h
      have all : ∀ (l : List KelGroups.Key) (s₀ : State),
          (∀ k ∈ l, KelGroups.GroupView.isMember k view = true) → Books view s₀ →
          Books view { s₀ with conti := l.foldl (fun acc k => bump acc k w) s₀.conti } := by
        intro l
        induction l with
        | nil => intro s₀ _ h₀; exact h₀.same rfl
        | cons k t ih =>
          intro s₀ hl h₀
          have one : Books view { s₀ with conti := bump s₀.conti k w } :=
            h₀.bumped (.inr (hl k (List.mem_cons_self ..))) rfl
          exact (ih _ (fun x hx => hl x (List.mem_cons_of_mem _ hx)) one).same rfl
      have first : Books view
          { s with conti := bump s.conti comuneId (-(((memberKeys view).length : Int) * w)) } :=
        hs.bumped (.inl rfl) rfl
      exact (all (memberKeys view) _ (fun k hk => by
        simpa [KelGroups.GroupView.isMember, memberKeys] using hk) first).same rfl
    · cases h
  | pledge u c v =>
    simp only [step, bind, pure, Option.bind_eq_some_iff] at h
    obtain ⟨_, _, _, hd, h⟩ := h
    cases h
    have g := demand_eq_true_of_some hd
    simp only [Bool.and_eq_true] at g
    exact hs.bumped (.inr g.1.1.1.1.1.2) rfl
  | acceptPledge u c =>
    simp only [step, bind, pure, Option.bind_eq_some_iff] at h
    obtain ⟨_, _, _, _, _, _, h⟩ := h
    cases h; exact hs.same rfl
  | refusePledge u c =>
    simp only [step, bind, pure, Option.bind_eq_some_iff] at h
    obtain ⟨_, _, h⟩ := h
    split at h
    · obtain ⟨_, _, h⟩ := Option.bind_eq_some_iff.mp h
      cases h; exact hs.bumped (payee_member_or_fund view u) rfl
    · obtain ⟨_, _, h⟩ := Option.bind_eq_some_iff.mp h
      obtain ⟨_, _, h⟩ := Option.bind_eq_some_iff.mp h
      cases h; exact hs.bumped (payee_member_or_fund view u) rfl
  | correctPledge u c v' =>
    simp only [step, bind, pure, Option.bind_eq_some_iff] at h
    obtain ⟨_, _, h⟩ := h
    split at h
    · obtain ⟨_, _, h⟩ := Option.bind_eq_some_iff.mp h
      cases h; exact hs.bumped (payee_member_or_fund view u) rfl
    · obtain ⟨_, _, h⟩ := Option.bind_eq_some_iff.mp h
      obtain ⟨_, _, h⟩ := Option.bind_eq_some_iff.mp h
      cases h; exact hs.bumped (payee_member_or_fund view u) rfl
  | closePurchase c =>
    simp only [step, bind, pure, Option.bind_eq_some_iff] at h
    obtain ⟨_, _, _, _, h⟩ := h
    cases h; exact hs.same rfl
  | failPurchase c =>
    simp only [step, bind, pure, Option.bind_eq_some_iff] at h
    obtain ⟨_, _, _, _, h⟩ := h
    cases h; exact Books.refunded _ hs rfl
  | openQuestion _ _ => simp [step] at h
  | cast _ _ => simp [step] at h
  | renounce _ => simp [step] at h
  | openBound _ _ _ => simp [step] at h

/-- A negative verdict gives every pledge back without filling the account of a
non-member. -/
theorem denyByClosure_books {view : KelGroups.GroupView} {s s' : State}
    {c : CollId} (hs : Books view s)
    (h : denyByClosure view s c = some s') : Books view s' := by
  unfold denyByClosure at h
  split at h
  · cases h
  · split at h
    · cases h
    · cases h; exact Books.refunded _ hs rfl

/-- The same for what the group rules answer to an event. -/
theorem appFold_books {auth : BackdonateAuth}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : KelGroups.Key}
    {view : KelGroups.GroupView} {s s' : State} {e : AppEvent}
    (hs : Books view s)
    (h : appFold auth threshold signer view s e = .ok s') :
    Books view s' := by
  have money : ∀ t : State, t.conti = s.conti → Books view t :=
    fun _ ht => hs.same ht
  have vote : ∀ (s₀ t : State) (ev : KelGroups.Vote.VoteEvent), s₀.conti = s.conti →
      voteApply threshold.count view s₀ signer ev = .ok t →
      Books view t := by
    intro s₀ t ev h0 hv
    unfold voteApply at hv
    split at hv
    · cases hv
    · cases hv; exact money _ h0
  have spent : ∀ (target : EconomicTarget) (verdict : KelGroups.Vote.Verdict)
      (ev : AppEvent) (t : State),
      spendThen target verdict s (fun s₁ => step view s₁ signer ev auth) = .ok t →
      Books view t := by
    intro target verdict ev t hsp
    unfold spendThen at hsp
    split at hsp
    · cases hsp
    · next used rest _ =>
      split at hsp
      · next after heq =>
        cases hsp
        exact step_books (money { s with live := rest } rfl) heq
      · cases hsp
  have of : ∀ (o : Option State) (t : State), ofOption o = .ok t → o = some t := by
    intro o t ho
    cases o with
    | none => cases ho
    | some x => cases ho; rfl
  have core : ∀ t, appFoldCore auth threshold signer view s e = .ok t →
      Books view t := by
    intro t ht
    cases e with
    | openQuestion _ _ => exact vote s t _ rfl ht
    | cast _ _ => exact vote s t _ rfl ht
    | renounce _ => exact vote s t _ rfl ht
    | openBound qid kind target =>
      simp only [appFoldCore] at ht
      split at ht
      · exact vote { s with bindings := (qid, target) :: s.bindings } t _ rfl ht
      · cases ht
    | grantPermission _ => exact spent _ _ _ t ht
    | backdonate _ => exact spent _ _ _ t ht
    | denyPermission c =>
      simp only [appFoldCore] at ht
      split at ht
      · exact denyByClosure_books hs (of _ _ ht)
      · cases ht
    | openPurchase _ => exact step_books hs (of _ _ ht)
    | deposit _ _ => exact step_books hs (of _ _ ht)
    | withdraw _ _ => exact step_books hs (of _ _ ht)
    | transferCassa _ _ => exact step_books hs (of _ _ ht)
    | donate _ => exact step_books hs (of _ _ ht)
    | pledge _ _ _ => exact step_books hs (of _ _ ht)
    | acceptPledge _ _ => exact step_books hs (of _ _ ht)
    | refusePledge _ _ => exact step_books hs (of _ _ ht)
    | correctPledge _ _ _ => exact step_books hs (of _ _ ht)
    | closePurchase _ => exact step_books hs (of _ _ ht)
    | failPurchase _ => exact step_books hs (of _ _ ht)
  unfold appFold at h
  split at h
  · next t ht =>
    cases h
    exact (core t ht).same rfl
  · cases h

/-! ### One change to the members -/

/-- Winding up an admin gives their purchases' pledges back without filling the
account of a non-member. -/
theorem windUpAdmin_books {view : KelGroups.GroupView} {s : State}
    (key : KelGroups.Key) (hs : Books view s) :
    Books view (windUpAdmin view s key) :=
  by
  let given := toPayees view (stripCollections key s.collections).2
  have back : Books view { s with conti := refundAll s.conti given } :=
    Books.refunded _ hs rfl
  exact back.bumped (.inl rfl) rfl

/-- Joining moves no money, so whoever joins, again or for the first time,
finds their account as it was before: empty. -/
theorem joining_moves_nothing (key : KelGroups.Key) (pre post : KelGroups.GroupView)
    (s : State) : economicCleanup (.memberAdded key) pre post s = s := rfl

/-- A change keeps the accounts of non-members empty when everybody it did not
remove is still a member after it. -/
theorem economicCleanup_books {change : KelGroups.BaseChange}
    {pre post : KelGroups.GroupView} {s : State}
    (still : ∀ u, KelGroups.GroupView.isMember u pre = true →
      change ≠ .memberRemoved u → KelGroups.GroupView.isMember u post = true)
    (hs : Books pre s) :
    Books post (economicCleanup change pre post s) := by
  have keeps : ∀ t : State, (∀ u, change ≠ .memberRemoved u) →
      Books pre t → Books post t := by
    intro t hc ht
    refine ⟨ht.accounts, fun u hu hnot => ht.strangers u hu ?_⟩
    cases hm : KelGroups.GroupView.isMember u pre
    · rfl
    · rw [still u hm (hc u)] at hnot; cases hnot
  cases change with
  | memberRemoved key =>
    have wound : Books pre
        (if KelGroups.GroupView.hasAdmin key pre then windUpAdmin pre s key else s) := by
      split
      · exact windUpAdmin_books key hs
      · exact hs
    simp only [economicCleanup]
    generalize (if KelGroups.GroupView.hasAdmin key pre
      then windUpAdmin pre s key else s) = t at wound ⊢
    refine ⟨(bump_keys _ _ _ (bump_keys _ _ _ wound.accounts).1).1, fun u hu hnot => ?_⟩
    show bal (bump (bump t.conti key (-(bal t.conti key))) comuneId (bal t.conti key)) u = 0
    rw [bal_bump_ne hu]
    by_cases hk : u = key
    · subst hk
      rw [bal_bump]; omega
    · rw [bal_bump_ne hk]
      refine wound.strangers u hu ?_
      cases hm : KelGroups.GroupView.isMember u pre
      · rfl
      · rw [still u hm (by intro h; cases h; exact hk rfl)] at hnot; cases hnot
  | adminRevoked key =>
    refine keeps _ (fun _ h => by cases h) ?_
    simp only [economicCleanup]
    split
    · exact windUpAdmin_books key hs
    · exact hs
  | memberAdded _ => exact keeps _ (fun _ h => by cases h) hs
  | adminGranted _ => exact keeps _ (fun _ h => by cases h) hs
  | wentSilent _ => exact keeps _ (fun _ h => by cases h) hs
  | cameBack _ => exact keeps _ (fun _ h => by cases h) hs
  | configured => exact keeps _ (fun _ h => by cases h) hs

/-! ### What the group tells the money rules

Each function of the group rules that reports happenings reports them so that
the accounts of non-members stay empty from the group before to the group
after. -/

section

variable {name : Ident → KelGroups.Key} {auth : BackdonateAuth}
  {C : KelGroups.Sovereign.Assumptions} {skew : Nat}

private theorem told_append (hs ks : List Happening) (s : State) :
    KelGroups.told (integration name auth C skew) (hs ++ ks) s
      = KelGroups.told (integration name auth C skew) ks
          (KelGroups.told (integration name auth C skew) hs s) := by
  simp [KelGroups.told, List.foldl_append]

private theorem isMember_keyed {g : Group} {u : KelGroups.Key} :
    KelGroups.GroupView.isMember u (KelGroups.keyedView name g.view) = true
      ↔ ∃ i ∈ g.members, name i = u := by
  simp [KelGroups.GroupView.isMember, KelGroups.keyedView, Group.view]

private theorem stays {g g' : Group} {s : State}
    (kept : ∀ i ∈ g.members, i ∈ g'.members)
    (hs : Books (KelGroups.keyedView name g.view) s) :
    Books (KelGroups.keyedView name g'.view) s := by
  refine ⟨hs.accounts, fun u hu hnot => hs.strangers u hu ?_⟩
  cases hm : KelGroups.GroupView.isMember u (KelGroups.keyedView name g.view)
  · rfl
  · obtain ⟨i, hi, rfl⟩ := isMember_keyed.mp hm
    rw [isMember_keyed.mpr ⟨i, kept i hi, rfl⟩] at hnot
    cases hnot

private theorem one {g g' : Group} {t : Nat} {c : Change} {s : State}
    (kept : ∀ i ∈ g.members, c ≠ .removed i → i ∈ g'.members)
    (hs : Books (KelGroups.keyedView name g.view) s) :
    Books (KelGroups.keyedView name g'.view)
      (KelGroups.told (integration name auth C skew)
        [KelGroups.Sovereign.happening t c g g'] s) := by
  show Books (KelGroups.keyedView name g'.view)
    (baseHook (KelGroups.keyedChange name c) (KelGroups.keyedView name g.view)
      (KelGroups.keyedView name g'.view) g'.config.threshold s)
  refine (economicCleanup_books (change := KelGroups.keyedChange name c)
    (pre := KelGroups.keyedView name g.view)
    (post := KelGroups.keyedView name g'.view) (fun u hm hne => ?_) hs).same rfl
  obtain ⟨i, hi, rfl⟩ := isMember_keyed.mp hm
  refine isMember_keyed.mpr ⟨i, kept i hi ?_, rfl⟩
  rintro rfl
  exact hne rfl

/-- From `g` to the group of `r`, telling `r`'s happenings. -/
private theorem hush_carries (g : Group) (t : Nat) (who : List Ident) (s : State)
    (hs : Books (KelGroups.keyedView name g.view) s) :
    Books
      (KelGroups.keyedView name (KelGroups.Sovereign.hush g t who).1.view)
      (KelGroups.told (integration name auth C skew)
        (KelGroups.Sovereign.hush g t who).2 s) := by
  unfold KelGroups.Sovereign.hush
  split
  · exact hs
  · exact one (fun i hi _ => hi) hs

private theorem enact_carries (g : Group) (t : Nat) (p : KelGroups.Sovereign.Proposal)
    (s : State) (hs : Books (KelGroups.keyedView name g.view) s) :
    Books
      (KelGroups.keyedView name (KelGroups.Sovereign.enact g t p).1.view)
      (KelGroups.told (integration name auth C skew)
        (KelGroups.Sovereign.enact g t p).2 s) := by
  unfold KelGroups.Sovereign.enact
  simp only
  split
  · rw [← List.singleton_append, told_append]
    refine hush_carries _ _ _ _ ?_
    refine stays (g := p.mutation.apply _ t) (fun i hi => hi) ?_
    refine one (fun i hi hne => ?_) (stays (fun i hi => hi) hs)
    cases hm : p.mutation with
    | remove y =>
      refine List.mem_filter.mpr ⟨hi, ?_⟩
      simp only [bne_iff_ne, ne_eq]
      rintro rfl
      exact hne (by rw [hm]; rfl)
    | grant y => exact hi
    | revoke y => exact hi
    | configure c => exact hi
    | elect y => exact hi
    | move a => exact hi
    | accept k => exact hi
  · exact stays (fun i hi => hi) hs

private theorem enactFull_carries (g : Group) (t : Nat) :
    ∀ (fuel : Nat) (acc : Group × List Happening) (s : State),
      Books (KelGroups.keyedView name acc.1.view)
        (KelGroups.told (integration name auth C skew) acc.2 s) →
      Books
        (KelGroups.keyedView name (KelGroups.Sovereign.enactFull t fuel acc).1.view)
        (KelGroups.told (integration name auth C skew)
          (KelGroups.Sovereign.enactFull t fuel acc).2 s) := by
  intro fuel
  induction fuel with
  | zero => intro acc s h; exact h
  | succ n ih =>
    intro acc s h
    unfold KelGroups.Sovereign.enactFull
    split
    · exact h
    · refine ih _ _ ?_
      dsimp only
      rw [told_append]
      exact enact_carries _ _ _ _ h

private theorem tick_carries (g : Group) (i : Nat) (k : KelGroups.Sovereign.Tick)
    (s : State) (hs : Books (KelGroups.keyedView name g.view) s) :
    Books
      (KelGroups.keyedView name (KelGroups.Sovereign.tick g i k).1.view)
      (KelGroups.told (integration name auth C skew)
        (KelGroups.Sovereign.tick g i k).2 s) := by
  cases k with
  | silence who => exact hush_carries _ _ _ _ hs
  | deadline p =>
    exact enactFull_carries g i _ _ _ (enact_carries _ _ _ _ hs)

private theorem advanceFrom_carries (t : Nat) :
    ∀ (fuel now : Nat) (g : Group) (s : State),
      Books (KelGroups.keyedView name g.view) s →
      Books
        (KelGroups.keyedView name
          (KelGroups.Sovereign.advanceFrom t fuel now g).1.view)
        (KelGroups.told (integration name auth C skew)
          (KelGroups.Sovereign.advanceFrom t fuel now g).2 s) := by
  intro fuel
  induction fuel with
  | zero => intro now g s h; exact h
  | succ n ih =>
    intro now g s h
    unfold KelGroups.Sovereign.advanceFrom
    split
    · exact h
    · dsimp only
      rw [told_append]
      exact ih _ _ _ (tick_carries _ _ _ _ h)

/-- Being told that somebody is back, or that the group is somewhere else,
moves no money. -/
private theorem quiet (view : KelGroups.GroupView) :
    ∀ (hs : List Happening),
      (∀ h ∈ hs, h.change = .configured ∨ ∃ x, h.change = .cameBack x) →
      ∀ s : State, Books view s →
        Books view (KelGroups.told (integration name auth C skew) hs s) := by
  intro hs
  induction hs with
  | nil => intro _ s books; exact books
  | cons h rest ih =>
    intro plain s books
    rw [← List.singleton_append, told_append]
    refine ih (fun k hk => plain k (List.mem_cons_of_mem _ hk)) _ ?_
    refine books.same ?_
    show (baseHook (KelGroups.keyedChange name h.change) _ _ _ s).conti = s.conti
    rcases plain h List.mem_cons_self with hc | ⟨x, hc⟩ <;> rw [hc] <;> rfl

/-- One recorded action: what passed before it is judged from the group before
to the view it is offered in, and what it causes from there to the group
after. A founding action meets a group with nobody in it. -/
private theorem step_carries (g : Group) (a : KelGroups.Sovereign.Action)
    (founding : a.payload.isGenesis = true → g = Group.none) :
    (∀ s : State, Books (KelGroups.keyedView name g.view) s →
      Books
        (KelGroups.keyedView name
          (g.step (KelGroups.Sovereign.idOf C) skew a).view)
        (KelGroups.told (integration name auth C skew)
          (g.step (KelGroups.Sovereign.idOf C) skew a).passed s)) ∧
    (∀ s : State,
      Books
        (KelGroups.keyedView name
          (g.step (KelGroups.Sovereign.idOf C) skew a).view) s →
      Books
        (KelGroups.keyedView name
          (g.step (KelGroups.Sovereign.idOf C) skew a).group.view)
        (KelGroups.told (integration name auth C skew)
          (g.step (KelGroups.Sovereign.idOf C) skew a).caused s)) := by
  cases coming : a.payload.isCome with
  | true =>
    obtain ⟨to, key, hp⟩ : ∃ to key, a.payload = .come to key := by
      cases hp : a.payload <;> simp_all [KelGroups.Sovereign.Payload.isCome]
    simp only [Group.step, hp]
    constructor
    · intro s hs
      refine quiet _ _ (fun h hh => ?_) s hs
      split at hh
      · obtain ⟨x, _, rfl⟩ := List.mem_map.mp hh
        exact .inr ⟨x, rfl⟩
      · cases hh
    · intro s hs
      unfold Group.arrive
      split
      · -- the group is there: its open questions are judged, everybody heard
        unfold Group.arrivalHappenings
        dsimp only
        rw [← List.singleton_append, told_append]
        have there := quiet (name := name) (auth := auth) (C := C) (skew := skew)
          (KelGroups.keyedView name g.view)
          [KelGroups.Sovereign.happening a.time .configured g
            { (KelGroups.Sovereign.judge skew
                (g.landed a.time ⟨some to, key⟩) a.time).1 with
              last := a.time, coming := [] }]
          (fun h hh => by
            rw [List.mem_singleton] at hh
            subst hh
            exact .inl rfl) s hs
        exact enactFull_carries (g.landed a.time ⟨some to, key⟩) a.time _
          (KelGroups.Sovereign.cleanup (g.landed a.time ⟨some to, key⟩), [])
          _ (stays (g := g) (fun i hi => hi) there)
      · exact hs
  | false =>
  rw [KelGroups.Sovereign.step_on _ _ _ _ coming]
  constructor
  · intro s hs
    have run := advanceFrom_carries (name := name) (auth := auth) (C := C)
      (skew := skew) a.time
      ((g.proposals.length + 1) * (g.members.length + 1)) g.last g s hs
    dsimp only [Group.stepOn]
    rw [told_append]
    split
    · exact one (g := (KelGroups.Sovereign.advance g a.time).1)
        (fun i hi _ => hi) run
    · exact stays (g := (KelGroups.Sovereign.advance g a.time).1)
        (fun i hi => hi) run
  · intro s hs
    have empty : a.payload.isGenesis = true →
        (KelGroups.Sovereign.cleanup
          ((KelGroups.Sovereign.advance g a.time).1.see a.signer a.time)).members = [] := by
      intro h
      rw [founding h]
      rfl
    dsimp only [Group.stepOn] at hs ⊢
    generalize KelGroups.Sovereign.cleanup
      ((KelGroups.Sovereign.advance g a.time).1.see a.signer a.time) = g₁ at hs empty ⊢
    rw [told_append]
    refine stays (g := (KelGroups.Sovereign.judge skew
      (KelGroups.Sovereign.direct (KelGroups.Sovereign.idOf C a) g₁ a) a.time).1)
      (fun i hi => hi) ?_
    refine enactFull_carries (KelGroups.Sovereign.cleanup
      (KelGroups.Sovereign.direct (KelGroups.Sovereign.idOf C a) g₁ a)) a.time _ _ _ ?_
      |> stays (fun i hi => hi)
    show Books
      (KelGroups.keyedView name
        (KelGroups.Sovereign.direct (KelGroups.Sovereign.idOf C a) g₁ a).view) _
    unfold KelGroups.Sovereign.directHappening KelGroups.Sovereign.direct
    cases hp : a.payload with
    | genesis c =>
      refine one (fun i hi _ => ?_) hs
      rw [empty (by rw [hp]; rfl)] at hi
      cases hi
    | add x => exact one (fun i hi _ => List.mem_cons_of_mem _ hi) hs
    | leave =>
      refine one (fun i hi hne => List.mem_filter.mpr ⟨hi, ?_⟩) hs
      simp only [bne_iff_ne, ne_eq]
      rintro rfl
      exact hne rfl
    | propose m => exact stays (fun i hi => hi) hs
    | approve i => exact stays (fun i hi => hi) hs
    | withdraw i => exact stays (fun i hi => hi) hs
    | present => exact hs
    | vouch d n => exact hs
    | app d => exact hs
    | come to key => rw [hp] at coming; cases coming

/-! ### Every state a history reaches -/

/-- The books are in order in every state a production history reaches. -/
theorem history_books {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) :
    Books (KelGroups.groupView (integration name auth C skew) gs) gs.appFold := by
  induction h with
  | empty => exact ⟨List.nodup_nil, fun _ _ _ => rfl⟩
  | @admit gs next out _ hosted now action h ih =>
    obtain ⟨admits, hresult⟩ := KelGroups.admitAction_eq_some.mp h
    have hnext := congrArg Prod.fst hresult
    dsimp only at hnext
    subst hnext
    have founding : action.payload.isGenesis = true →
        KelGroups.groupOf (integration name auth C skew) gs.chain = Group.none := by
      intro hg
      rw [admits.1 hg]
      rfl
    obtain ⟨passed, caused⟩ := step_carries (name := name) (auth := auth) (C := C)
      (skew := skew) _ action founding
    have chain : (KelGroups.interpret (integration name auth C skew) gs action).1.chain
        = gs.chain ++ [action] := by
      unfold KelGroups.interpret
      simp only
      split
      · split
        · rfl
        · split <;> rfl
      · rfl
    have view : KelGroups.groupView (integration name auth C skew)
          (KelGroups.interpret (integration name auth C skew) gs action).1
        = KelGroups.keyedView name (KelGroups.stepped
            (integration name auth C skew) gs.chain action).group.view := by
      unfold KelGroups.groupView
      rw [chain]
      show KelGroups.keyedView name (KelGroups.Sovereign.replay
        (KelGroups.Sovereign.idOf C) skew (gs.chain ++ [action])).view = _
      unfold KelGroups.Sovereign.replay
      rw [List.foldl_append]
      rfl
    rw [view]
    have before := passed gs.appFold ih
    unfold KelGroups.interpret
    simp only
    split
    · split
      · exact caused _ before
      · split
        · next heq => exact caused _ (appFold_books before heq)
        · exact caused _ before
    · exact caused _ before

/-- **No account of somebody who is not a member holds anything**, in any state
a production history reaches. -/
theorem history_strangers_hold_nothing {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) (u : KelGroups.Key)
    (hu : u ≠ comuneId)
    (hnot : KelGroups.GroupView.isMember u
      (KelGroups.groupView (integration name auth C skew) gs) = false) :
    bal gs.appFold.conti u = 0 :=
  (history_books h).strangers u hu hnot

private theorem bal_of_absent {u : KelGroups.Key} :
    ∀ {m : List (KelGroups.Key × Int)}, u ∉ m.map Prod.fst → bal m u = 0 := by
  intro m
  induction m with
  | nil => intro _; rfl
  | cons e t ih =>
    intro h
    obtain ⟨k, v⟩ := e
    simp only [List.map_cons, List.mem_cons, not_or] at h
    simp [bal, Ne.symm h.1, ih h.2]

private theorem sumBal_split (view : KelGroups.GroupView)
    (hfund : KelGroups.GroupView.isMember comuneId view = false) :
    ∀ (m : List (KelGroups.Key × Int)), (m.map Prod.fst).Nodup →
      (∀ u, u ≠ comuneId → KelGroups.GroupView.isMember u view = false → bal m u = 0) →
      sumBal m
        = sumBal (m.filter fun e => KelGroups.GroupView.isMember e.1 view)
          + bal m comuneId := by
  intro m
  induction m with
  | nil => intro _ _; simp [sumBal, bal]
  | cons e t ih =>
    intro hkeys hzero
    obtain ⟨k, v⟩ := e
    simp only [List.map_cons, List.nodup_cons] at hkeys
    obtain ⟨hk, ht⟩ := hkeys
    have absent : bal t k = 0 := bal_of_absent hk
    have here : bal ((k, v) :: t) k = v := by simp [bal]
    have total : sumBal ((k, v) :: t) = v + sumBal t := by simp [sumBal]
    have other : ∀ u, u ≠ k → bal ((k, v) :: t) u = bal t u := by
      intro u hu
      simp [bal, Ne.symm hu]
    have rest := ih ht (fun u hu hnot => by
      by_cases huk : u = k
      · subst huk; exact absent
      · rw [← other u huk]; exact hzero u hu hnot)
    cases hm : KelGroups.GroupView.isMember k view with
    | true =>
      have fund : bal ((k, v) :: t) comuneId = bal t comuneId :=
        other comuneId (fun h => by rw [h, hm] at hfund; cases hfund)
      have kept : sumBal (((k, v) :: t).filter
            fun e => KelGroups.GroupView.isMember e.1 view)
          = v + sumBal (t.filter fun e => KelGroups.GroupView.isMember e.1 view) := by
        simp [hm, sumBal]
      rw [total, kept, fund, rest]
      omega
    | false =>
      have dropped : ((k, v) :: t).filter
            (fun e => KelGroups.GroupView.isMember e.1 view)
          = t.filter fun e => KelGroups.GroupView.isMember e.1 view := by
        simp [hm]
      rw [total, dropped]
      by_cases hc : k = comuneId
      · subst hc
        rw [here, rest, absent]
        omega
      · have zero : v = 0 := by
          have := hzero k hc hm
          rwa [here] at this
        rw [other comuneId (Ne.symm hc), rest, zero]
        omega

end

section

variable {name : Ident → KelGroups.Key} {auth : BackdonateAuth}
  {C : KelGroups.Sovereign.Assumptions} {skew : Nat}

/-- **What is shown adds up to the cash**: the accounts of the members, the
common fund and what the open purchases hold are what the admins hold, in any
state a production history reaches. -/
theorem history_shown_adds_up (hfund : ComuneNotAnIdentity name)
    {gs : KelGroups.GroupState State}
    (h : ProductionHistory name auth C skew gs) :
    sumBal (gs.appFold.conti.filter fun account =>
        KelGroups.GroupView.isMember account.1
          (KelGroups.groupView (integration name auth C skew) gs))
      + comuneBal gs.appFold + escrowSum gs.appFold.collections
      = sumBal gs.appFold.casse := by
  have books := history_books h
  have fund : KelGroups.GroupView.isMember comuneId
      (KelGroups.groupView (integration name auth C skew) gs) = false := by
    cases hm : KelGroups.GroupView.isMember comuneId
      (KelGroups.groupView (integration name auth C skew) gs)
    · rfl
    · exact absurd rfl (member_ne_comune hfund _ comuneId (by
        simpa [KelGroups.GroupView.isMember] using hm))
  have split := sumBal_split _ fund gs.appFold.conti books.accounts books.strangers
  have cons := history_conservation h
  unfold conservation at cons
  unfold comuneBal
  omega

end

end Reactivegas
