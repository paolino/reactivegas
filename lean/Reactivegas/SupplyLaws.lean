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

/-- Half of those who count saying no ends the vote and changes nothing else. -/
theorem refusal_changes_nothing (view : GroupView) (p : Producer) (poll : Poll)
    (hp : p.poll = some poll) (someone : someonePresent view = true)
    (short : poll.yes.length < needed view poll)
    (no : (counted view poll).length ≤ 2 * poll.no.length) :
    judge view p = { p with poll := none } := by
  unfold judge; rw [hp]; simp [someone, no, Nat.not_le.mpr short]

/-- A vote ends once there are as many ballots as people who count, however they are
split: a tie does not wait for anybody. -/
theorem everybody_voted_ends (view : GroupView) (p : Producer) (poll : Poll)
    (hp : p.poll = some poll) (someone : someonePresent view = true)
    (all : (counted view poll).length ≤ poll.yes.length + poll.no.length) :
    (judge view p).poll = none := by
  unfold judge; rw [hp]
  by_cases yes : needed view poll ≤ poll.yes.length
  · simp [someone, yes]
  · have no : (counted view poll).length ≤ 2 * poll.no.length := by
      simp only [needed] at yes; omega
    simp [someone, yes, no]

/-- Who counts: the members present and those who voted, and nobody else. -/
theorem counted_iff (view : GroupView) (poll : Poll) (key : Key) :
    key ∈ counted view poll ↔ GroupView.isMember key view = true
      ∧ (view.presentKeys.contains key = true ∨ poll.voted key = true) := by
  simp [counted, GroupView.isMember]

/-- Being an admin gives no more say: but for the name of the group, the admins of the
view are never read. -/
theorem admins_have_no_more_say (view : GroupView) (admins : List Key) (s : State)
    (signer : Key) (event : Event) (other : ∀ name, event ≠ .callGroup name) :
    step { view with adminKeys := admins } s signer event = step view s signer event := by
  cases event with
  | callGroup name => exact absurd rfl (other name)
  | _ => rfl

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

/-! ## Whose ballots they are -/

/-- Every open vote holds one ballot of each who voted, and only members' ones. -/
def OnePerMember (members : List Key) (s : State) : Prop :=
  ∀ p ∈ s.producers, ∀ poll, p.poll = some poll →
    (poll.yes ++ poll.no).Nodup ∧ ∀ key ∈ poll.yes ++ poll.no, key ∈ members

/-- The same, as something to run. -/
def onePerMemberB (members : List Key) (s : State) : Bool :=
  s.producers.all fun p => match p.poll with
    | none => true
    | some poll => decide (poll.yes ++ poll.no).Nodup && (poll.yes ++ poll.no).all fun key => decide (key ∈ members)

theorem onePerMember_corr (members : List Key) (s : State) :
    OnePerMember members s ↔ onePerMemberB members s = true := by
  simp only [OnePerMember, onePerMemberB, List.all_eq_true]
  refine forall_congr' fun p => forall_congr' fun _ => ?_
  cases p.poll with
  | none => simp
  | some poll => simp [List.all_eq_true, or_imp, forall_and]

theorem one_per_member_empty (members : List Key) : OnePerMember members State.empty := by
  intro p hp; cases hp

private theorem judge_poll {view : GroupView} {p : Producer} {poll : Poll}
    (h : (judge view p).poll = some poll) : p.poll = some poll := by
  unfold judge at h
  split at h
  · exact h
  · next q hq =>
    split at h
    · exact h
    · split at h
      · cases h
      · split at h
        · cases h
        · exact h

private theorem cast_fair {members : List Key} {poll : Poll} {key : Key}
    (ballot : KelGroups.Vote.Ballot) (hk : key ∈ members)
    (h : (poll.yes ++ poll.no).Nodup ∧ ∀ k ∈ poll.yes ++ poll.no, k ∈ members) :
    ((poll.cast key ballot).yes ++ (poll.cast key ballot).no).Nodup
      ∧ ∀ k ∈ (poll.cast key ballot).yes ++ (poll.cast key ballot).no, k ∈ members := by
  obtain ⟨hn, hm⟩ := h
  rw [List.nodup_append] at hn
  obtain ⟨hy, hno, hd⟩ := hn
  have fy := hy.filter (· != key)
  have fn := hno.filter (· != key)
  cases ballot
  · refine ⟨?_, ?_⟩
    · simp only [Poll.cast]
      rw [List.nodup_append]
      refine ⟨List.nodup_cons.mpr ⟨by simp, fy⟩, fn, ?_⟩
      intro a ha b hb
      rcases List.mem_cons.mp ha with rfl | ha
      · intro e; subst e; simp at hb
      · exact hd a (List.mem_filter.mp ha).1 b (List.mem_filter.mp hb).1
    · intro k hkm
      simp only [Poll.cast, List.cons_append, List.mem_cons, List.mem_append, List.mem_filter] at hkm
      rcases hkm with rfl | ⟨h, _⟩ | ⟨h, _⟩
      · exact hk
      · exact hm k (List.mem_append_left _ h)
      · exact hm k (List.mem_append_right _ h)
  · refine ⟨?_, ?_⟩
    · simp only [Poll.cast]
      rw [List.nodup_append]
      refine ⟨fy, List.nodup_cons.mpr ⟨by simp, fn⟩, ?_⟩
      intro a ha b hb
      rcases List.mem_cons.mp hb with rfl | hb
      · intro e; subst e; simp at ha
      · exact hd a (List.mem_filter.mp ha).1 b (List.mem_filter.mp hb).1
    · intro k hkm
      simp only [Poll.cast, List.mem_cons, List.mem_append, List.mem_filter] at hkm
      rcases hkm with ⟨h, _⟩ | rfl | ⟨h, _⟩
      · exact hm k (List.mem_append_left _ h)
      · exact hk
      · exact hm k (List.mem_append_right _ h)

private theorem open_fair {members : List Key} {key : Key} (hk : key ∈ members) :
    ((openPoll key).yes ++ (openPoll key).no).Nodup
      ∧ ∀ k ∈ (openPoll key).yes ++ (openPoll key).no, k ∈ members := by
  simp [openPoll, hk]

/-- It stays so whatever a member signs. -/
theorem one_per_member_step {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (inv : OnePerMember view.members s) (h : step view s signer event = some s') :
    OnePerMember view.members s' := by
  unfold step at h
  split at h
  · cases h
  · next hm =>
    have hk : signer ∈ view.members := by simpa [GroupView.isMember] using hm
    cases event with
    | proposeProducer name about =>
      simp only at h
      split at h
      · cases h
      · cases h
        intro p hp poll hpoll
        rcases List.mem_append.mp hp with hp | hp
        · exact inv p hp poll hpoll
        · rw [List.mem_singleton] at hp
          subst hp
          have := judge_poll hpoll
          cases this
          exact open_fair hk
    | proposeChange name =>
      simp only at h
      split at h
      · cases h
        intro p hp poll hpoll
        simp only [State.onProducer, List.mem_map] at hp
        obtain ⟨q, hq, rfl⟩ := hp
        split at hpoll
        · have := judge_poll hpoll
          cases this
          exact open_fair hk
        · exact inv q hq poll hpoll
      · cases h
    | voteProducer name ballot =>
      simp only at h
      split at h
      · next hfound =>
        cases h
        intro p hp poll hpoll
        simp only [State.onProducer, List.mem_map] at hp
        obtain ⟨q, hq, rfl⟩ := hp
        split at hpoll
        · have := judge_poll hpoll
          cases this
          exact cast_fair ballot hk (inv _ (List.mem_of_find?_eq_some hfound) _ rfl)
        · exact inv q hq poll hpoll
      · cases h
    | withdrawProposal name =>
      simp only at h
      split at h
      · split at h
        · cases h
          intro p hp poll hpoll
          simp only [State.onProducer, List.mem_map] at hp
          obtain ⟨q, hq, rfl⟩ := hp
          split at hpoll
          · cases hpoll
          · exact inv q hq poll hpoll
        · cases h
      · cases h
    | _ =>
      simp only at h
      (repeat' split at h) <;> cases h <;> exact inv

/-- And when somebody goes: their ballot goes with them. -/
theorem one_per_member_departed {before after : GroupView} {s : State} {key : Key}
    (inv : OnePerMember before.members s)
    (stay : ∀ k ∈ before.members, k ≠ key → k ∈ after.members)
    (stillOpen : CollId → Bool) (paid : Option CollId) :
    OnePerMember after.members (sweep after (settle stillOpen paid (without key s))) := by
  intro p hp poll hpoll
  simp only [sweep, settle, without, List.mem_map] at hp
  obtain ⟨_, ⟨q, hq, rfl⟩, rfl⟩ := hp
  have hpoll := judge_poll hpoll
  simp only [Option.map_eq_some_iff] at hpoll
  obtain ⟨old, hold, rfl⟩ := hpoll
  obtain ⟨hn, hm⟩ := inv q hq old hold
  rw [← List.filter_append]
  refine ⟨hn.filter _, ?_⟩
  intro k hk
  obtain ⟨hk, hne⟩ := List.mem_filter.mp hk
  exact stay k (hm k hk) (by simpa using hne)

/-- And when members come, or are heard from, or fall silent. -/
theorem one_per_member_sweep {before after : GroupView} {s : State}
    (inv : OnePerMember before.members s)
    (stay : ∀ k ∈ before.members, k ∈ after.members)
    (stillOpen : CollId → Bool) (paid : Option CollId) :
    OnePerMember after.members (sweep after (settle stillOpen paid s)) := by
  intro p hp poll hpoll
  simp only [sweep, settle, List.mem_map] at hp
  obtain ⟨q, hq, rfl⟩ := hp
  obtain ⟨hn, hm⟩ := inv q hq poll (judge_poll hpoll)
  exact ⟨hn, fun k hk => stay k (hm k hk)⟩

/-- So a producer moves on or off the list by the yes of different members who
count, and they are more than half of those who do. -/
theorem listing_is_the_members (view : GroupView) (s : State)
    (inv : OnePerMember view.members s) (p : Producer) (hp : p ∈ s.producers)
    (h : (judge view p).listed ≠ p.listed) :
    ∃ poll, p.poll = some poll ∧ poll.yes.Nodup
      ∧ (∀ key ∈ poll.yes, key ∈ counted view poll)
      ∧ (counted view poll).length < 2 * poll.yes.length := by
  obtain ⟨poll, hpoll, many⟩ := listing_needs_more_than_half view p h
  obtain ⟨hn, hm⟩ := inv p hp poll hpoll
  refine ⟨poll, hpoll, (List.nodup_append.mp hn).1, ?_, many⟩
  intro key hk
  simp only [counted, List.mem_filter, Poll.voted, Bool.or_eq_true, List.contains_iff_mem]
  exact ⟨hm key (List.mem_append_left _ hk), Or.inr (Or.inl hk)⟩

/-- Enough yes do move it, on the list or off it. -/
theorem enough_yes_moves (view : GroupView) (p : Producer) (poll : Poll)
    (hp : p.poll = some poll) (someone : someonePresent view = true)
    (yes : needed view poll ≤ poll.yes.length) :
    judge view p = { p with listed := !p.listed, poll := none } := by
  unfold judge; rw [hp]; simp [someone, yes]

/-- Any member may propose a producer nobody proposed before. -/
theorem any_member_proposes (view : GroupView) (s : State) (signer : Key) (name about)
    (member : GroupView.isMember signer view = true) (named : name ≠ "")
    (unknown : s.producer? name = none) :
    (step view s signer (.proposeProducer name about)).isSome = true := by
  simp [step, member, named, unknown]

/-- Any member may vote while a vote is open. -/
theorem any_member_votes (view : GroupView) (s : State) (signer : Key) (name ballot)
    (member : GroupView.isMember signer view = true) {p : Producer} {poll : Poll}
    (known : s.producer? name = some p) (asked : p.poll = some poll) :
    (step view s signer (.voteProducer name ballot)).isSome = true := by
  obtain ⟨n, a, l, q⟩ := p
  simp only at asked; subst asked
  simp [step, member, known]

/-! ## What each event leaves alone -/

/-- Deciding on a producer, on the list or off it, never touches a purchase. -/
theorem producers_keep_purchases {view : GroupView} {s s' : State} {signer : Key}
    {event : Event} (h : step view s signer event = some s')
    (about : (∃ name, event = .proposeChange name) ∨ (∃ name ballot, event = .voteProducer name ballot)
      ∨ (∃ name, event = .withdrawProposal name) ∨ (∃ name text, event = .proposeProducer name text)) :
    s'.buys = s.buys := by
  unfold step at h
  split at h
  · cases h
  · rcases about with ⟨_, rfl⟩ | ⟨_, _, rfl⟩ | ⟨_, rfl⟩ | ⟨_, _, rfl⟩ <;> simp only at h <;>
      (repeat' split at h) <;> cases h <;> rfl

/-- What a member says is kept as they said it, and does nothing else. -/
theorem saying_only_says {view : GroupView} {s s' : State} {signer : Key} {about : About}
    {text : String} (h : step view s signer (.say about text) = some s') :
    s' = { s with statements := s.statements ++ [⟨signer, about, text⟩] } := by
  simp only [step] at h
  (repeat' split at h) <;> cases h
  rfl

/-- An offer is found by its name as it was first written, whatever is signed after. -/
theorem offer_found_as_written {view : GroupView} {s s' : State} {signer : Key}
    {event : Event} (h : step view s signer event = some s') {name : Name} {o : Offer}
    (ho : s.offer? name = some o) : s'.offer? name = some o := by
  unfold step at h
  split at h
  · cases h
  · cases event <;> simp only at h <;> (repeat' split at h) <;>
      cases h <;> first
        | exact ho
        | (simp only [State.offer?, List.find?_append] at ho ⊢; rw [ho]; rfl)

/-- A new offer is kept as written, and changes nothing else. -/
theorem offering_only_offers {view : GroupView} {s s' : State} {signer : Key}
    {name producer : Name} {validFrom validUntil : Option String} {note : String}
    {terms : Terms} {goods : List Good}
    (h : step view s signer (.addOffer name producer validFrom validUntil note terms goods)
      = some s') :
    s' = { s with offers := s.offers ++
      [{ name, producer, author := signer, validFrom, validUntil, note, terms, goods }] } := by
  simp only [step] at h
  (repeat' split at h) <;> cases h
  rfl

theorem lookup_of_others {α : Type} (l : List (Key × α)) {signer key : Key} (e : key ≠ signer) :
    (l.filter (·.1 != signer)).lookup key = l.lookup key := by
  induction l with
  | nil => rfl
  | cons p ps ih =>
    obtain ⟨k, n⟩ := p
    by_cases ek : k = signer
    · subst ek
      have apart : (key == k) = false := beq_false_of_ne e
      simp [List.lookup_cons, apart, ih]
    · simp [ek, List.lookup_cons, ih]

theorem lookup_once_gone {α : Type} (l : List (Key × α)) (key : Key) :
    (l.filter (·.1 != key)).lookup key = none := by
  simp only [List.lookup_eq_none_iff, List.mem_filter, bne_iff_ne, ne_eq, and_imp]
  intro p _ other same
  exact other (by simpa using same.symm)

/-- Every member can say what they are called, whatever the others are called, and
it is what everybody then reads. -/
theorem can_be_called {view : GroupView} (s : State) {signer : Key} {name : Name}
    (member : GroupView.isMember signer view = true) (said : name ≠ "") :
    ∃ s', step view s signer (.callMe name) = some s' ∧ s'.called.lookup signer = some name := by
  refine ⟨{ s with called := s.called.filter (·.1 != signer) ++ [(signer, name)] }, ?_, ?_⟩
  · simp [step, member, said]
  · simp [List.lookup_append, lookup_once_gone]

/-- Whoever has left keeps the name in the history of what they did. -/
theorem gone_keep_their_name (key : Key) (s : State) : (without key s).called = s.called := rfl

/-- What a member is called is what they said last, and nobody else says it. -/
theorem called_as_they_say {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (h : step view s signer event = some s') (key : Key) (moved : s'.called.lookup key ≠ s.called.lookup key) :
    key = signer ∧ ∃ name, event = .callMe name ∧ s'.called.lookup key = some name := by
  unfold step at h
  split at h
  · cases h
  · cases event with
    | callMe name =>
      simp only at h
      split at h
      · cases h
      · cases h
        by_cases e : key = signer
        · subst e
          refine ⟨rfl, name, rfl, ?_⟩
          simp [List.lookup_append, lookup_once_gone]
        · exfalso; apply moved
          have apart : (key == signer) = false := beq_false_of_ne e
          simp [List.lookup_append, lookup_of_others _ e, List.lookup_cons, apart]
    | _ =>
      simp only at h
      (repeat' split at h) <;> cases h <;> first | exact absurd rfl moved | (simp at moved)

/-- Saying what one is called, or what the group is, does nothing else. -/
theorem calling_only_calls {view : GroupView} {s s' : State} {signer : Key} {name : Name}
    (h : step view s signer (.callMe name) = some s' ∨ step view s signer (.callGroup name) = some s') :
    s' = { s with called := s'.called, groupName := s'.groupName } := by
  rcases h with h | h <;> simp only [step] at h <;> (repeat' split at h) <;> cases h <;> rfl

/-- Only an admin says what the group is called. -/
theorem group_called_by_admins {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (h : step view s signer event = some s') (moved : s'.groupName ≠ s.groupName) :
    GroupView.isAdmin signer view = true ∧ ∃ name, event = .callGroup name ∧ s'.groupName = some name := by
  unfold step at h
  split at h
  · cases h
  · cases event with
    | callGroup name =>
      simp only at h
      split at h
      · cases h
      · next ok => cases h; simp at ok; exact ⟨ok.2, name, rfl, rfl⟩
    | _ =>
      simp only at h
      (repeat' split at h) <;> cases h <;> exact absurd rfl moved

/-! ## How the members can be reached -/

/-- Every member can say how they are reached, and it is what the others then read. -/
theorem can_be_reached {view : GroupView} (s : State) {signer : Key} {contacts : List Contact}
    (member : GroupView.isMember signer view = true) (some_ : contacts ≠ [])
    (written : contactsWellFormed contacts = true) :
    ∃ s', step view s signer (.reachMe contacts) = some s'
      ∧ s'.contacts.lookup signer = some contacts := by
  refine ⟨{ s with contacts := s.contacts.filter (·.1 != signer) ++ [(signer, contacts)] }, ?_, ?_⟩
  · simp [step, member, written, some_]
  · simp [List.lookup_append, lookup_once_gone]

/-- A member can always take their contacts away, and then nobody reads any. -/
theorem contacts_taken_away {view : GroupView} (s : State) {signer : Key}
    (member : GroupView.isMember signer view = true) :
    ∃ s', step view s signer (.reachMe []) = some s' ∧ s'.contacts.lookup signer = none := by
  refine ⟨{ s with contacts := s.contacts.filter (·.1 != signer) }, ?_, ?_⟩
  · simp [step, member, contactsWellFormed]
  · exact lookup_once_gone _ _

/-- How a member is reached is what they said last, and nobody else says it. -/
theorem reached_as_they_say {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (h : step view s signer event = some s') (key : Key)
    (moved : s'.contacts.lookup key ≠ s.contacts.lookup key) :
    key = signer ∧ ∃ contacts, event = .reachMe contacts
      ∧ (s'.contacts.lookup key).getD [] = contacts := by
  unfold step at h
  split at h
  · cases h
  · cases event with
    | reachMe contacts =>
      simp only at h
      split at h
      · cases h
      · cases h
        by_cases e : key = signer
        · subst e
          refine ⟨rfl, contacts, rfl, ?_⟩
          cases contacts <;> simp [List.lookup_append, lookup_once_gone]
        · exfalso; apply moved
          have apart : (key == signer) = false := beq_false_of_ne e
          cases contacts <;>
            simp [List.lookup_append, lookup_of_others _ e, List.lookup_cons, apart]
    | _ =>
      simp only at h
      (repeat' split at h) <;> cases h <;> first | exact absurd rfl moved | (simp at moved)

/-- Saying how one is reached does nothing else. -/
theorem reaching_only_reaches {view : GroupView} {s s' : State} {signer : Key}
    {contacts : List Contact} (h : step view s signer (.reachMe contacts) = some s') :
    s' = { s with contacts := s'.contacts } := by
  simp only [step] at h
  (repeat' split at h) <;> cases h <;> rfl

/-- Nobody reads any more how to reach somebody who has left. -/
theorem gone_are_not_reached (key : Key) (s : State) :
    (without key s).contacts.lookup key = none := lookup_once_gone _ _

/-- Somebody leaving takes nobody else's contacts away. -/
theorem others_still_reached {key other : Key} (s : State) (apart : other ≠ key) :
    (without key s).contacts.lookup other = s.contacts.lookup other :=
  lookup_of_others _ apart

/-! ## What is said about a purchase -/

/-- A purchase just opened can be talked about, as one more of its name. -/
theorem opened_is_talked_about (s : State) (buyer : Key) (c : CollId) (producer : Name)
    (offer request : Option Name) (closes : Option Nat) (arrives : Option String) :
    aboutExists (opened s buyer c producer offer request closes arrives) (.purchase c (s.openings.count c + 1))
      = true := by
  simp [aboutExists, opened]

/-- Nothing was said about it before: what is there is about earlier ones. -/
theorem not_talked_about_before (s : State) (c : CollId) :
    aboutExists s (.purchase c (s.openings.count c + 1)) = false := by
  simp [aboutExists]

/-- Once a purchase was opened it can always be talked about, whatever is signed
after, also when it is over and when its name is used again. -/
theorem talked_about_after {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (h : step view s signer event = some s') {c : CollId} {time : Nat} :
    aboutExists s' (.purchase c time) = aboutExists s (.purchase c time) := by
  unfold step at h
  split at h
  · cases h
  · cases event <;> simp only at h <;> (repeat' split at h) <;> cases h <;> rfl

theorem talked_about_when_over (stillOpen : CollId → Bool) (paid : Option CollId) (s : State)
    (c : CollId) (time : Nat) :
    aboutExists (settle stillOpen paid s) (.purchase c time) = aboutExists s (.purchase c time) := rfl

theorem talked_about_when_others_open (s : State) (buyer : Key) (c d : CollId) (producer : Name)
    (offer request : Option Name) {time : Nat}
    (closes : Option Nat) (arrives : Option String) (there : aboutExists s (.purchase c time) = true) :
    aboutExists (opened s buyer d producer offer request closes arrives) (.purchase c time) = true := by
  simp only [aboutExists, Bool.and_eq_true, decide_eq_true_eq, opened, List.count_cons] at there ⊢
  exact ⟨there.1, by omega⟩

/-! ## A request, followed by its name -/

/-- Once a purchase is opened for a request, no other can be. -/
theorem picked_up_once (s : State) (buyer : Key) (c : CollId) (producer : Name)
    (offer : Option Name) (r : Name) (producer' : Name) (offer' : Option Name)
    (closes : Option Nat) (arrives : Option String) :
    canOpen (opened s buyer c producer offer (some r) closes arrives) producer' offer' (some r) = false := by
  have key : ∀ q, (opened s buyer c producer offer (some r) closes arrives).request? r = some q →
      q.taken = some c := by
    intro q hq
    have hn : q.name = r := by simpa using List.find?_some hq
    have hm := List.mem_of_find?_eq_some hq
    simp only [opened, State.onRequest, List.mem_map] at hm
    obtain ⟨p, _, rfl⟩ := hm
    split at hn <;> rename_i hp
    · simp [hp]
    · exact absurd (by simpa using hn) (by simpa using hp)
  cases hq : (opened s buyer c producer offer (some r) closes arrives).request? r with
  | none => simp [canOpen, hq]
  | some q => simp [canOpen, hq, key q hq]

/-- When that purchase ends without being paid, the request is there as it was, for
anybody to pick up. -/
theorem called_off_gives_it_back (stillOpen : CollId → Bool) (paid : Option CollId)
    (s : State) (r : Request) (hr : r ∈ s.requests) (c : CollId) (ht : r.taken = some c)
    (ended : stillOpen c = false) (unpaid : paid ≠ some c) :
    { r with taken := none } ∈ (settle stillOpen paid s).requests := by
  simp only [settle, List.mem_map, List.mem_filter]
  refine ⟨r, ⟨hr, ?_⟩, ?_⟩
  · simp only [ht, Option.isSome_some, Bool.true_and, Bool.not_eq_true', beq_eq_false_iff_ne]
    exact fun e => unpaid e.symm
  · simp [ht, ended]

/-- No two requests have one name, now or ever: a used name is remembered. -/
def RequestsNamedOnce (s : State) : Prop :=
  (s.requests.map (·.name)).Nodup ∧ ∀ name ∈ s.requests.map (·.name), name ∈ s.usedRequests

/-- The same, as something to run. -/
def requestsNamedOnceB (s : State) : Bool :=
  decide (s.requests.map (·.name)).Nodup &&
    (s.requests.map (·.name)).all fun name => decide (name ∈ s.usedRequests)

theorem requestsNamedOnce_corr (s : State) :
    RequestsNamedOnce s ↔ requestsNamedOnceB s = true := by
  simp only [RequestsNamedOnce, requestsNamedOnceB, Bool.and_eq_true, List.all_eq_true,
    decide_eq_true_eq]

theorem named_once_empty : RequestsNamedOnce State.empty := by
  simp [RequestsNamedOnce, State.empty]

private theorem named_once_sub {s s' : State} (inv : RequestsNamedOnce s)
    (fewer : (s'.requests.map (·.name)).Sublist (s.requests.map (·.name)))
    (used : s'.usedRequests = s.usedRequests) : RequestsNamedOnce s' :=
  ⟨inv.1.sublist fewer, fun name h => used ▸ inv.2 name (fewer.subset h)⟩

private theorem onRequest_names (s : State) (name : Name) (f : Request → Request)
    (keeps : ∀ r, (f r).name = r.name) :
    (s.onRequest name f).requests.map (·.name) = s.requests.map (·.name) := by
  simp only [State.onRequest, List.map_map]
  apply List.map_congr_left
  intro r _
  simp only [Function.comp]
  split
  · exact keeps r
  · rfl

private theorem onRequest_sub (s : State) (name : Name) (f : Request → Request)
    (keeps : ∀ r, (f r).name = r.name) :
    ((s.onRequest name f).requests.map (·.name)).Sublist (s.requests.map (·.name)) := by
  rw [onRequest_names s name f keeps]; exact List.Sublist.refl _

/-- It stays so whatever a member signs. -/
theorem named_once_step {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (inv : RequestsNamedOnce s) (h : step view s signer event = some s') :
    RequestsNamedOnce s' := by
  unfold step at h
  split at h
  · cases h
  · cases event with
    | request name producer offer text wish =>
      simp only at h
      split at h
      · cases h
      · next fresh =>
        cases h
        have unused : name ∉ s.usedRequests := by
          intro used; apply fresh; simp [used]
        refine ⟨?_, ?_⟩
        · simp only [List.map_append, List.map_cons, List.map_nil, List.nodup_append]
          refine ⟨inv.1, by simp, ?_⟩
          intro a ha b hb e
          simp only [List.mem_singleton] at hb
          subst hb; subst e
          exact unused (inv.2 _ ha)
        · intro n hn
          simp only [List.map_append, List.map_cons, List.map_nil, List.mem_append,
            List.mem_singleton] at hn
          rcases hn with hn | rfl
          · exact List.mem_cons_of_mem _ (inv.2 n hn)
          · exact List.mem_cons_self
    | takeBack name =>
      simp only at h
      (repeat' split at h) <;> cases h
      exact named_once_sub inv (List.filter_sublist.map _) rfl
    | join name wish =>
      simp only at h
      (repeat' split at h) <;> cases h
      exact named_once_sub inv
        (by apply onRequest_sub; intro _; rfl) rfl
    | leave name =>
      simp only at h
      (repeat' split at h) <;> cases h
      exact named_once_sub inv
        (by apply onRequest_sub; intro _; rfl) rfl
    | _ =>
      simp only at h
      (repeat' split at h) <;> cases h <;> exact inv

/-- And when a purchase opens or ends, and when somebody goes. -/
theorem named_once_opened {s : State} (inv : RequestsNamedOnce s) (buyer c producer offer request closes arrives) :
    RequestsNamedOnce (opened s buyer c producer offer request closes arrives) := by
  cases request with
  | none => exact inv
  | some r =>
    exact named_once_sub inv
      (by simp only [opened]; apply onRequest_sub; intro _; rfl) rfl

theorem named_once_settle {s : State} (inv : RequestsNamedOnce s) (stillOpen paid) :
    RequestsNamedOnce (settle stillOpen paid s) := by
  refine named_once_sub inv ?_ rfl
  simp only [settle, List.map_map]
  rw [List.map_congr_left (g := (·.name))]
  · exact List.filter_sublist.map _
  · intro r _
    simp only [Function.comp]
    split
    · split <;> rfl
    · rfl

theorem named_once_without {s : State} (inv : RequestsNamedOnce s) (key : Key) :
    RequestsNamedOnce (without key s) := by
  refine named_once_sub inv ?_ rfl
  simp only [without, List.map_map]
  exact List.filter_sublist.map _

private theorem one_name {l : List Request} (unique : (l.map (·.name)).Nodup) {p r : Request}
    (hp : p ∈ l) (hr : r ∈ l) (same : p.name = r.name) : p = r := by
  induction l with
  | nil => cases hp
  | cons q l ih =>
    simp only [List.map_cons, List.nodup_cons, List.mem_map, not_exists, not_and] at unique
    rcases List.mem_cons.mp hp with rfl | hp <;> rcases List.mem_cons.mp hr with rfl | hr
    · rfl
    · exact absurd same.symm (unique.1 r hr)
    · exact absurd same (unique.1 p (by assumption))
    · exact ih unique.2 hp hr

/-- When it is paid, the request is gone, and its name with it. -/
theorem paid_request_is_gone (stillOpen : CollId → Bool) (c : CollId) (s : State)
    (inv : RequestsNamedOnce s) (r : Request) (hr : r ∈ s.requests)
    (ht : r.taken = some c) :
    (settle stillOpen (some c) s).request? r.name = none := by
  simp only [State.request?, List.find?_eq_none]
  intro q hq hn
  simp only [settle, List.mem_map, List.mem_filter] at hq
  obtain ⟨p, ⟨hp, hkeep⟩, rfl⟩ := hq
  have same : p.name = r.name := by
    simp only [beq_iff_eq] at hn
    revert hn; split
    · split <;> exact id
    · exact id
  have both : p = r := one_name inv.1 hp hr same
  subst both
  simp [ht] at hkeep

/-! ## Prices -/

/-! ## What a signed event does to the list, from before it to after it -/

/-- A yes is counted as a yes and a no as a no, whatever was said before. -/
theorem cast_as_said (poll : Poll) (key : Key) :
    (key ∈ (poll.cast key .assent).yes ∧ key ∉ (poll.cast key .assent).no)
      ∧ (key ∈ (poll.cast key .dissent).no ∧ key ∉ (poll.cast key .dissent).yes) := by
  simp [Poll.cast]

private theorem judge_name (view : GroupView) (p : Producer) : (judge view p).name = p.name := by
  unfold judge; (repeat' split) <;> rfl

private theorem find_changed (ps : List Producer) (name other : Name) (f : Producer → Producer)
    (keeps : ∀ p, (f p).name = p.name) :
    (ps.map fun p => if p.name == name then f p else p).find? (·.name == other)
      = (ps.find? (·.name == other)).map fun p => if p.name == name then f p else p := by
  induction ps with
  | nil => rfl
  | cons p ps ih =>
    have same : (if p.name == name then f p else p).name = p.name := by
      split
      · exact keeps p
      · rfl
    simp only [List.map_cons, List.find?_cons, same]
    split
    · rfl
    · exact ih

private theorem listed_changed {s : State} {name other : Name} {f : Producer → Producer}
    (keeps : ∀ p, (f p).name = p.name) {p : Producer} (hp : s.producer? name = some p)
    (moved : (s.onProducer name f).isListed other ≠ s.isListed other) :
    other = name ∧ (f p).listed ≠ p.listed := by
  simp only [State.isListed, State.producer?, State.onProducer, find_changed _ _ _ _ keeps] at moved
  cases hq : s.producers.find? (·.name == other) with
  | none => simp [hq] at moved
  | some q =>
    have qn : q.name = other := by simpa using List.find?_some hq
    simp only [hq, Option.map_some] at moved
    by_cases e : q.name = name
    · have eo : other = name := qn.symm.trans e
      subst eo
      have : q = p := by
        have := hp; simp only [State.producer?] at this; rw [hq] at this; exact Option.some.inj this
      subst this
      simp only [e, beq_self_eq_true, if_true] at moved
      exact ⟨rfl, moved⟩
    · simp [e] at moved

/-- The ballots a signed event leaves on the table for a producer, before anybody
counts them: the ones there were, with what the signer says now. -/
def tally (s : State) (signer : Key) (name : Name) : Event → Option Poll
  | .proposeProducer n _ => if n = name then some (openPoll signer) else none
  | .proposeChange n => if n = name then some (openPoll signer) else none
  | .voteProducer n ballot =>
      if n = name then ((s.producer? n).bind (·.poll)).map (·.cast signer ballot) else none
  | _ => none

/-- Nothing anybody signs moves a producer on or off the list, unless more than half
of those who count said yes to it, what is signed now included. -/
theorem list_moves_by_majority {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (h : step view s signer event = some s') (name : Name)
    (moved : s'.isListed name ≠ s.isListed name) :
    ∃ poll, tally s signer name event = some poll
      ∧ (counted view poll).length < 2 * poll.yes.length := by
  unfold step at h
  split at h
  · cases h
  · cases event with
    | proposeProducer n about =>
      simp only at h
      split at h
      · cases h
      · next fresh =>
        cases h
        have unknown : s.producers.find? (·.name == n) = none := by
          simp only [State.producer?, Bool.or_eq_true, not_or, Option.not_isSome_iff_eq_none] at fresh
          exact fresh.2
        simp only [State.isListed, State.producer?, List.find?_append] at moved
        by_cases e : n = name
        · subst e
          simp only [unknown, Option.none_or, List.find?_cons, judge_name, beq_self_eq_true] at moved
          obtain ⟨poll, hp, many⟩ := listing_needs_more_than_half view
            { name := n, about, listed := false, poll := some (openPoll signer) } moved
          cases hp
          exact ⟨_, by simp [tally], many⟩
        · exfalso; apply moved
          cases hq : s.producers.find? (·.name == name) <;>
            simp [judge_name, e]
    | proposeChange n =>
      simp only at h
      split at h
      · next hp =>
        cases h
        obtain ⟨rfl, now⟩ := listed_changed (keeps := by intro p; exact judge_name view _) hp moved
        obtain ⟨poll, hpoll, many⟩ := listing_needs_more_than_half view _ now
        cases hpoll
        exact ⟨_, by simp [tally], many⟩
      · cases h
    | voteProducer n ballot =>
      simp only at h
      split at h
      · next poll hp =>
        cases h
        obtain ⟨rfl, now⟩ := listed_changed (keeps := by intro p; exact judge_name view _) hp moved
        obtain ⟨poll', hpoll, many⟩ := listing_needs_more_than_half view _ now
        cases hpoll
        exact ⟨_, by simp [tally, hp], many⟩
      · cases h
    | withdrawProposal n =>
      simp only at h
      split at h
      · next poll hp =>
        split at h
        · cases h
          exact absurd rfl (listed_changed (f := fun p => { p with poll := none })
            (fun _ => rfl) hp moved).2
        · cases h
      · cases h
    | _ =>
      simp only at h
      (repeat' split at h) <;> cases h <;> exact absurd rfl moved

/-! ## A request stays with the purchase that picked it up -/

private theorem find_request (rs : List Request) (name other : Name) (f : Request → Request)
    (keeps : ∀ r, (f r).name = r.name) (apart : other ≠ name) :
    (rs.map fun r => if r.name == name then f r else r).find? (·.name == other)
      = rs.find? (·.name == other) := by
  induction rs with
  | nil => rfl
  | cons r rs ih =>
    simp only [List.map_cons, List.find?_cons]
    by_cases e : r.name = name
    · have : r.name ≠ other := fun h => apart (h.symm.trans e)
      have hn : ((f r).name == other) = false := by simp [keeps, this]
      have ho : (r.name == other) = false := by simp [this]
      have hb : (r.name == name) = true := by simp [e]
      simp only [hb, if_true, hn, ho]; exact ih
    · have hb : (r.name == name) = false := by simp [e]
      simp only [hb]; simp only [Bool.false_eq_true, if_false]
      split
      · rfl
      · exact ih

/-- While a purchase holds a request, nothing a member signs changes that request:
nobody joins, leaves, takes it back or picks it up again. -/
theorem held_request_untouched {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (h : step view s signer event = some s') {name : Name} {r : Request}
    (there : s.request? name = some r) (held : r.taken.isSome = true) :
    s'.request? name = some r := by
  unfold step at h
  split at h
  · cases h
  · cases event with
    | request n producer offer text wish =>
      simp only at h
      split at h
      · cases h
      · cases h
        simp only [State.request?, List.find?_append] at there ⊢
        rw [there]; rfl
    | join n wish =>
      simp only at h
      split at h
      · next q hq =>
        split at h
        · cases h
        · next free =>
          cases h
          have apart : name ≠ n := by
            rintro rfl; rw [there] at hq; cases hq; simp [held] at free
          simp only [State.request?, State.onRequest] at there ⊢
          exact (find_request s.requests n name _ (by intro _; rfl) apart).trans there
      · cases h
    | leave n =>
      simp only at h
      split at h
      · next q hq =>
        split at h
        · cases h
        · next free =>
          cases h
          have apart : name ≠ n := by
            rintro rfl; rw [there] at hq; cases hq; simp [held] at free
          simp only [State.request?, State.onRequest] at there ⊢
          exact (find_request s.requests n name _ (by intro _; rfl) apart).trans there
      · cases h
    | takeBack n =>
      simp only at h
      split at h
      · next q hq =>
        split at h
        · cases h
        · next free =>
          cases h
          have apart : name ≠ n := by
            rintro rfl; rw [there] at hq; cases hq; simp [held] at free
          simp only [State.request?] at there ⊢
          rw [List.find?_filter, ← there]
          congr 1; funext x
          by_cases e : x.name = name
          · simp [e, apart]
          · simp [e]
      · cases h
    | _ =>
      simp only at h
      (repeat' split at h) <;> cases h <;> exact there

/-- Nor does another purchase being opened, or ending while this one is open. -/
theorem held_request_waits (stillOpen : CollId → Bool) (paid : Option CollId) {s : State}
    {r : Request} {c : CollId} (there : r ∈ s.requests) (held : r.taken = some c)
    (goes_on : stillOpen c = true) (unpaid : paid ≠ some c) :
    r ∈ (settle stillOpen paid s).requests := by
  simp only [settle, List.mem_map, List.mem_filter]
  refine ⟨r, ⟨there, ?_⟩, ?_⟩
  · have : (some c == paid) = false := by
      cases paid with
      | none => rfl
      | some d => simpa using fun e : c = d => unpaid (e ▸ rfl)
    simp [held, this]
  · simp [held, goes_on]

/-- And so no other purchase can be opened for it. -/
theorem held_request_not_picked (s : State) (producer : Name) (offer : Option Name)
    {name : Name} {r : Request} (there : s.request? name = some r)
    (held : r.taken.isSome = true) : canOpen s producer offer (some name) = false := by
  cases ht : r.taken with
  | none => simp [ht] at held
  | some c => simp [canOpen, there, ht]

/-! ## The name of a request is used once -/

/-- A name that was used stays used, whatever is signed. -/
theorem used_name_stays {view : GroupView} {s s' : State} {signer : Key} {event : Event}
    (h : step view s signer event = some s') {name : Name} (used : name ∈ s.usedRequests) :
    name ∈ s'.usedRequests := by
  unfold step at h
  split at h
  · cases h
  · cases event <;> simp only at h <;> (repeat' split at h) <;> cases h <;>
      first | exact used | exact List.mem_cons_of_mem _ used

/-- Whatever becomes of purchases and members, too. -/
theorem used_names_only_grow (s : State) :
    (∀ stillOpen paid, (settle stillOpen paid s).usedRequests = s.usedRequests)
      ∧ (∀ key, (without key s).usedRequests = s.usedRequests)
      ∧ (∀ view, (sweep view s).usedRequests = s.usedRequests)
      ∧ (∀ buyer c producer offer request closes arrives,
          (opened s buyer c producer offer request closes arrives).usedRequests = s.usedRequests) := by
  refine ⟨fun _ _ => rfl, fun _ => rfl, fun _ => rfl, fun _ _ _ _ request _ _ => ?_⟩
  cases request <;> rfl

/-- And nobody can ask under it again. -/
theorem used_name_refused (view : GroupView) (s : State) (signer : Key) {name : Name}
    (used : name ∈ s.usedRequests) (producer offer text wish) :
    step view s signer (.request name producer offer text wish) = none := by
  simp [step, used]

/-! ## Every member can -/

/-- Any member may say something about what is there. -/
theorem any_member_says (view : GroupView) (s : State) (signer : Key) (about : About) (text)
    (member : GroupView.isMember signer view = true) (said : text ≠ "")
    (there : aboutExists s about = true) :
    (step view s signer (.say about text)).isSome = true := by
  simp [step, member, said, there]

/-- Any member may write down what a known producer offers. -/
theorem any_member_offers (view : GroupView) (s : State) (signer : Key)
    (name producer validFrom validUntil note terms goods)
    (member : GroupView.isMember signer view = true) (named : name ≠ "")
    (fresh : s.offer? name = none) (known : (s.producer? producer).isSome = true)
    (good : goodsWellFormed goods = true) :
    (step view s signer
      (.addOffer name producer validFrom validUntil note terms goods)).isSome = true := by
  cases hp : s.producer? producer with
  | none => simp [hp] at known
  | some p => simp [step, member, named, fresh, hp, good]

/-- Any member may ask for something from a known producer. -/
theorem any_member_asks (view : GroupView) (s : State) (signer : Key)
    (name producer offer text wish)
    (member : GroupView.isMember signer view = true) (named : name ≠ "")
    (fresh : name ∉ s.usedRequests) (known : (s.producer? producer).isSome = true)
    (theirs : (offer.all fun o => (s.offer? o).any (·.producer == producer)) = true)
    (fits : linesFit s offer wish.lines = true) :
    (step view s signer (.request name producer offer text wish)).isSome = true := by
  cases hp : s.producer? producer with
  | none => simp [hp] at known
  | some p => simp only [step, member, hp, theirs, fits]; simp [named, fresh]

/-- Any member may join a request nobody has picked up. -/
theorem any_member_joins (view : GroupView) (s : State) (signer : Key) (name wish)
    (member : GroupView.isMember signer view = true) {r : Request}
    (there : s.request? name = some r) (free : r.taken = none)
    (fits : linesFit s r.offer wish.lines = true) :
    (step view s signer (.join name wish)).isSome = true := by
  simp [step, member, there, free, fits]

/-- A purchase being opened, for another request or for none, leaves a request that is
held as it was: still held by the purchase that has it. -/
theorem held_request_survives_opening {auth : BackdonateAuth} {time closes : Nat}
    {arrives : Option String}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w w' : Buying.Buying} {c : CollId} {producer : Name} {offer request : Option Name}
    (h : Buying.fold auth time threshold signer view w
      (.openFrom c producer offer request closes arrives) = .ok w')
    {name : Name} {r : Request} (there : w.supply.request? name = some r)
    (held : r.taken.isSome = true) : w'.supply.request? name = some r := by
  simp only [Buying.fold] at h
  split at h
  · next can =>
    split at h
    · cases h
      cases request with
      | none => exact there
      | some n =>
        have apart : name ≠ n := by
          rintro rfl
          rw [held_request_not_picked w.supply producer offer there held] at can
          cases can
        simp only [opened, State.request?, State.onRequest] at there ⊢
        exact (find_request w.supply.requests n name _ (by intro _; rfl) apart).trans there
    · cases h
  · cases h

/-- An offer is not used up: a purchase opened by it, in answer to a request or not,
leaves every offer as good for the next purchase as it was. -/
theorem offer_used_again {auth : BackdonateAuth} {time closes : Nat}
    {arrives : Option String}
    {threshold : KelGroups.Sovereign.ThresholdRule} {signer : Key} {view : GroupView}
    {w w' : Buying.Buying} {c : CollId} {producer : Name} {offer request : Option Name}
    (h : Buying.fold auth time threshold signer view w
      (.openFrom c producer offer request closes arrives) = .ok w')
    (producer' : Name) (offer' : Option Name) :
    w'.supply.offers = w.supply.offers
      ∧ canOpen w'.supply producer' offer' none = canOpen w.supply producer' offer' none := by
  simp only [Buying.fold] at h
  split at h
  · split at h
    · cases h; cases request <;> exact ⟨rfl, rfl⟩
    · cases h
  · cases h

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
