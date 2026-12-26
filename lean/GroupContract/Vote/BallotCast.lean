import GroupContract.Vote.Invariants

/-!
# A ballot cast keeps counting

Rule 11 as amended on 2026-12-26 (reactivegas issue 160): an admin who has
voted on a question counts in it, with that ballot, also after going silent; a
silent admin who has not voted is still dropped at once.
-/

namespace KelGroups.Vote

/-! ## Statements -/

/-- `quieter` is `view` after some of those present have gone silent: the same
members and admins, and nobody present who was not. -/
def Quieter (view quieter : GroupView) : Prop :=
  quieter.members = view.members ∧ quieter.adminKeys = view.adminKeys
    ∧ ∀ key ∈ quieter.presentKeys, key ∈ view.presentKeys

/-- The verdict as it was reached before this change: the threshold read at the
present admins, and the ballots of silent admins not heard. -/
def verdictDroppingSilent (threshold : Threshold) (view : GroupView)
    (question : Question) : Verdict :=
  match question.kind with
  | .collective =>
      let required := threshold (franchiseSize view)
      if allSilent view then .open
      else if (heard view question.assents).length ≥ required then .positive
      else if (heard view question.dissents).length ≥ required then .negative
      else .open
  | .permission designee =>
      if (heard view question.assents).contains designee then .positive
      else if (heard view question.dissents).contains designee then .negative
      else .open

/-- The closure cause as it was decided before this change. -/
def causeDroppingSilent (view : GroupView) (question : Question)
    (verdict : Verdict) : ClosureCause :=
  match verdict with
  | .positive => if question.assents.all (isResponsabile · view) then .tally else .franchiseChange
  | .negative => if question.dissents.all (isResponsabile · view) then .tally else .franchiseChange
  | .open => .tally

/-- A list without repetitions is no longer than any list holding all of it. -/
private theorem length_le_of_nodup_subset {small large : List Key}
    (once : small.Nodup) (sub : ∀ key ∈ small, key ∈ large) :
    small.length ≤ large.length := by
  induction small generalizing large with
  | nil => exact Nat.zero_le _
  | cons head tail ih =>
      obtain ⟨fresh, tailOnce⟩ := List.nodup_cons.1 once
      have here : head ∈ large := sub head (List.mem_cons_self ..)
      have rest : ∀ key ∈ tail, key ∈ large.erase head := fun key among =>
        (List.mem_erase_of_ne fun (same : key = head) => fresh (by rw [← same]; exact among)).2
          (sub key (List.mem_cons_of_mem _ among))
      have shorter := ih tailOnce rest
      rw [List.length_erase_of_mem here] at shorter
      have some := List.length_pos_of_mem here
      simp only [List.length_cons]
      omega

/-- Where some admin is still present after others went silent, some admin was
present before. -/
private theorem someone_stays {view quieter : GroupView}
    (silence : Quieter view quieter) (someone : allSilent quieter = false) :
    allSilent view = false := by
  obtain ⟨members, admins, sub⟩ := silence
  have member : ∀ key, GroupView.isMember key quieter = GroupView.isMember key view := by
    intro key
    simp only [GroupView.isMember, members]
  cases was : allSilent view with
  | false => rfl
  | true =>
      simp only [allSilent, franchiseSize, franchise, GroupView.admins, GroupView.silentAdmins,
        Bool.and_eq_true, beq_iff_eq, List.length_eq_zero_iff, Bool.not_eq_true',
        List.isEmpty_eq_false_iff_exists_mem, List.filter_eq_nil_iff] at was
      obtain ⟨none, silent, among⟩ := was
      have noneNow : allSilent quieter = true := by
        simp only [allSilent, franchiseSize, franchise, GroupView.admins,
          GroupView.silentAdmins, Bool.and_eq_true, beq_iff_eq, List.length_eq_zero_iff,
          Bool.not_eq_true', List.isEmpty_eq_false_iff_exists_mem, List.filter_eq_nil_iff,
          admins, member]
        refine ⟨fun key admin both => none key admin ?_, silent, ?_⟩
        · refine ⟨both.1, ?_⟩
          rw [List.contains_iff_mem]
          exact sub key (List.contains_iff_mem.1 both.2)
        · simp only [List.mem_filter, Bool.and_eq_true, Bool.not_eq_true'] at among ⊢
          refine ⟨among.1, among.2.1, ?_⟩
          cases now : quieter.presentKeys.contains silent with
          | false => rfl
          | true =>
              have had : view.presentKeys.contains silent = true :=
                List.contains_iff_mem.2 (sub silent (List.contains_iff_mem.1 now))
              rw [among.2.2] at had
              exact absurd had Bool.false_ne_true
      rw [noneNow] at someone
      exact someone

/-- In a question count the admins who are present or have voted on it, and
nobody else. -/
theorem counted_iff (view : GroupView) (question : Question) (key : Key) :
    key ∈ counted view question ↔
      GroupView.hasAdmin key view = true
        ∧ (view.presentKeys.contains key = true ∨ hasVoted key question = true) := by
  simp only [counted, List.mem_filter, GroupView.hasAdmin, Bool.and_eq_true,
    Bool.or_eq_true, List.contains_iff_mem]
  exact ⟨fun ⟨admin, member, how⟩ => ⟨⟨admin, member⟩, how⟩,
    fun ⟨⟨admin, member⟩, how⟩ => ⟨admin, member, how⟩⟩

/-- Admins who have voted can go silent without changing the verdict, as long
as some admin stays present. -/
theorem voters_going_silent_change_nothing (threshold : Threshold)
    (view quieter : GroupView) (question : Question)
    (collective : question.kind = .collective)
    (silence : Quieter view quieter)
    (onlyVoters : ∀ key ∈ view.presentKeys, key ∉ quieter.presentKeys →
      hasVoted key question = true)
    (someone : allSilent quieter = false) :
    verdictOf threshold quieter question = verdictOf threshold view question := by
  have same : counted quieter question = counted view question := by
    obtain ⟨members, admins, sub⟩ := silence
    unfold counted
    rw [admins]
    refine List.filter_congr fun key _ => ?_
    have member : GroupView.isMember key quieter = GroupView.isMember key view := by
      simp only [GroupView.isMember, members]
    rw [member]
    cases voted : hasVoted key question with
    | true => simp
    | false =>
        have present : quieter.presentKeys.contains key = view.presentKeys.contains key := by
          rw [Bool.eq_iff_iff, List.contains_iff_mem, List.contains_iff_mem]
          refine ⟨sub key, fun was => Classical.byContradiction fun gone => ?_⟩
          have heSaid := onlyVoters key was gone
          rw [voted] at heSaid
          exact Bool.false_ne_true heSaid
        rw [present]
  have before : allSilent view = false := someone_stays silence someone
  simp only [verdictOf, collective, same, someone, before]

/-- Silence alone turns an open question into a yes only when the yes ballots
already cast reach the group's part of those who still count, and those include
every admin who has voted. -/
theorem silence_passes_only_by_ballots_cast (threshold : Threshold)
    (view quieter : GroupView) (question : Question)
    (collective : question.kind = .collective)
    (silence : Quieter view quieter)
    (was : verdictOf threshold view question = .open)
    (now : verdictOf threshold quieter question = .positive) :
    threshold (counted quieter question).length ≤ question.assents.length
      ∧ ∀ key, GroupView.hasAdmin key view = true → hasVoted key question = true →
          key ∈ counted quieter question := by
  refine ⟨?_, fun key admin voted => ?_⟩
  · simp only [verdictOf, collective] at now
    split at now
    · cases now
    · split at now
      · assumption
      · split at now <;> cases now
  · obtain ⟨members, admins, _⟩ := silence
    refine (counted_iff quieter question key).2 ⟨?_, .inr voted⟩
    simpa only [GroupView.hasAdmin, GroupView.isMember, members, admins] using admin

/-- An admin who never votes does not hold a question up once silent: those who
count are then the admins who voted, and when they all said yes it is yes. -/
theorem silent_non_voters_do_not_hold_up (threshold : Threshold)
    (view : GroupView) (question : Question)
    (collective : question.kind = .collective)
    (once : view.adminKeys.Nodup)
    (someone : allSilent view = false)
    (quiet : ∀ key, GroupView.hasAdmin key view = true → hasVoted key question = false →
      view.presentKeys.contains key = false)
    (yes : ∀ key ∈ counted view question, key ∈ question.assents)
    (reachable : threshold (counted view question).length ≤ (counted view question).length) :
    (∀ key ∈ counted view question, hasVoted key question = true)
      ∧ verdictOf threshold view question = .positive := by
  have voters : ∀ key ∈ counted view question, hasVoted key question = true := by
    intro key among
    obtain ⟨admin, how⟩ := (counted_iff view question key).1 among
    cases voted : hasVoted key question with
    | true => rfl
    | false =>
        rcases how with present | said
        · rw [quiet key admin voted] at present
          exact absurd present Bool.false_ne_true
        · rw [voted] at said
          exact said
  refine ⟨voters, ?_⟩
  have enough : threshold (counted view question).length ≤ question.assents.length :=
    Nat.le_trans reachable
      (length_le_of_nodup_subset (List.Pairwise.filter _ once) yes)
  simp only [verdictOf, collective, someone, Bool.false_eq_true, if_false]
  rw [if_pos enough]

/-- Where no silent admin has voted, the verdict and the closure cause are what
they were. -/
theorem no_silent_ballot_no_change (threshold : Threshold) (view : GroupView)
    (question : Question)
    (notVoted : ∀ key ∈ GroupView.silentAdmins view, hasVoted key question = false) :
    verdictOf threshold view question = verdictDroppingSilent threshold view question
      ∧ ∀ verdict, closureCause view question verdict
          = causeDroppingSilent view question verdict := by
  have voterPresent : ∀ key, hasVoted key question = true →
      GroupView.hasAdmin key view = true → view.presentKeys.contains key = true := by
    intro key voted admin
    cases present : view.presentKeys.contains key with
    | true => rfl
    | false =>
        have silent : key ∈ GroupView.silentAdmins view := by
          simp only [GroupView.hasAdmin, Bool.and_eq_true, List.contains_iff_mem] at admin
          simp only [GroupView.silentAdmins, List.mem_filter, Bool.and_eq_true,
            present, Bool.not_false, and_true]
          exact admin
        rw [notVoted key silent] at voted
        exact absurd voted Bool.false_ne_true
  have assented : ∀ key ∈ question.assents, hasVoted key question = true := by
    intro key among
    simp [hasVoted, among]
  have dissented : ∀ key ∈ question.dissents, hasVoted key question = true := by
    intro key among
    simp [hasVoted, among]
  have allHeard : ∀ ballots : List Key, (∀ key ∈ ballots, hasVoted key question = true) →
      heard view ballots = ballots := by
    intro ballots voted
    refine List.filter_eq_self.2 fun key among => ?_
    cases silent : (GroupView.silentAdmins view).contains key with
    | false => rfl
    | true =>
        have said := voted key among
        rw [notVoted key (List.contains_iff_mem.1 silent)] at said
        exact absurd said Bool.false_ne_true
  have same : counted view question = franchise view := by
    unfold counted franchise GroupView.admins
    refine List.filter_congr fun key among => ?_
    cases member : GroupView.isMember key view with
    | false => simp
    | true =>
        cases voted : hasVoted key question with
        | false => simp
        | true =>
            have admin : GroupView.hasAdmin key view = true := by
              simp [GroupView.hasAdmin, among, member]
            rw [voterPresent key voted admin]
            rfl
  have responsible : ∀ ballots : List Key, (∀ key ∈ ballots, hasVoted key question = true) →
      ballots.all (GroupView.hasAdmin · view) = ballots.all (isResponsabile · view) := by
    intro ballots voted
    rw [Bool.eq_iff_iff, List.all_eq_true, List.all_eq_true]
    refine forall_congr' fun key => forall_congr' fun among => ?_
    simp only [isResponsabile, GroupView.isAdmin, Bool.and_eq_true]
    exact ⟨fun admin => ⟨voterPresent key (voted key among) admin, admin⟩, And.right⟩
  refine ⟨?_, fun verdict => ?_⟩
  · unfold verdictOf verdictDroppingSilent
    cases question.kind with
    | collective =>
        simp only [franchiseSize, same, allHeard _ assented, allHeard _ dissented]
    | permission designee => rfl
  · cases verdict with
    | positive => simp only [closureCause, causeDroppingSilent, responsible _ assented]
    | negative => simp only [closureCause, causeDroppingSilent, responsible _ dissented]
    | «open» => rfl

/-- A question addressed to one person is judged as before. -/
theorem permission_verdict_unchanged (threshold : Threshold) (view : GroupView)
    (question : Question) (designee : Key)
    (kind : question.kind = .permission designee) :
    verdictOf threshold view question = verdictDroppingSilent threshold view question := by
  simp only [verdictOf, verdictDroppingSilent, kind]

/-- Open for ever: every admin has voted and neither side reaches the group's
part of them. Whoever goes silent, it stays open. -/
theorem all_voted_and_short_stays_open (threshold : Threshold) (view : GroupView)
    (question : Question)
    (collective : question.kind = .collective)
    (allVoted : ∀ key, GroupView.hasAdmin key view = true → hasVoted key question = true)
    (shortYes : question.assents.length
      < threshold (view.adminKeys.filter (GroupView.isMember · view)).length)
    (shortNo : question.dissents.length
      < threshold (view.adminKeys.filter (GroupView.isMember · view)).length)
    (present : List Key) :
    verdictOf threshold { view with presentKeys := present } question = .open := by
  have same : counted { view with presentKeys := present } question
      = view.adminKeys.filter (GroupView.isMember · view) := by
    unfold counted
    refine List.filter_congr fun key among => ?_
    show (GroupView.isMember key view && (present.contains key || hasVoted key question))
      = GroupView.isMember key view
    cases member : GroupView.isMember key view with
    | false => rfl
    | true =>
        rw [allVoted key (by simp [GroupView.hasAdmin, among, member])]
        simp
  simp only [verdictOf, collective, same]
  split
  · rfl
  · rw [if_neg (Nat.not_le_of_lt shortYes), if_neg (Nat.not_le_of_lt shortNo)]

/-- While every admin is silent a collective question stays open, also when
ballots were cast. -/
theorem all_silent_stays_open (threshold : Threshold) (view : GroupView)
    (question : Question)
    (collective : question.kind = .collective)
    (silent : allSilent view = true) :
    verdictOf threshold view question = .open := by
  simp only [verdictOf, collective, silent, if_true]

/-! ## The four cases of the issue

Three admins, a question that needs all of them, fifteen quiet days. They go
silent one at a time, in the order they last signed, which is the order of the
ballots; after each, every open question is judged again. -/

private def three (present : List Key) : GroupView :=
  { members := ["anna", "bruno", "elena"]
    adminKeys := ["anna", "bruno", "elena"]
    presentKeys := present }

private def allOfThem : Threshold := fun admins => admins

/-- The vote payload after the ballots and after everybody has gone silent. -/
private def afterTheQuietDays (ballots : List (Key × Ballot)) : VoteState :=
  let signers := ballots.map Prod.fst
  let opened : List (Key × VoteEvent) :=
    ("anna", .openQuestion "purchase" .collective)
      :: ballots.map fun b => (b.1, .cast "purchase" b.2)
  (List.range 4).foldl
    (fun gs gone => sweepClosures allOfThem (three (signers.drop gone)) gs)
    (foldVote allOfThem (three ["anna", "bruno", "elena"]) opened)

private def stillOpen (gs : VoteState) : Bool :=
  (lookupQuestion "purchase" gs).isSome && gs.closed.isEmpty

private def closedAs (verdict : Verdict) (gs : VoteState) : Bool :=
  gs.closed.map (·.verdict) == [verdict]

-- Anna no, Bruno no, Elena yes: was yes, and paid.
#guard stillOpen (afterTheQuietDays
  [("anna", .dissent), ("bruno", .dissent), ("elena", .assent)])

-- Elena no, Anna yes, Bruno yes: was yes, and paid.
#guard stillOpen (afterTheQuietDays
  [("elena", .dissent), ("anna", .assent), ("bruno", .assent)])

-- Anna yes, Bruno no, Elena no: was no.
#guard stillOpen (afterTheQuietDays
  [("anna", .assent), ("bruno", .dissent), ("elena", .dissent)])

-- Anna yes, Bruno yes, Elena no: was no.
#guard stillOpen (afterTheQuietDays
  [("anna", .assent), ("bruno", .assent), ("elena", .dissent)])

-- All three yes: yes, as before.
#guard closedAs .positive (afterTheQuietDays
  [("anna", .assent), ("bruno", .assent), ("elena", .assent)])

-- Elena never votes: once silent, Elena no longer holds the purchase up.
#guard closedAs .positive (afterTheQuietDays
  [("anna", .assent), ("bruno", .assent)])

-- Elena never votes and Bruno says no: silence does not pass it.
#guard stillOpen (afterTheQuietDays
  [("anna", .assent), ("bruno", .dissent)])

end KelGroups.Vote
