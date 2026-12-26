import GroupContract.Vote.Fold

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

/-- In a question count the admins who are present or have voted on it, and
nobody else. -/
theorem counted_iff (view : GroupView) (question : Question) (key : Key) :
    key ∈ counted view question ↔
      GroupView.hasAdmin key view = true
        ∧ (view.presentKeys.contains key = true ∨ hasVoted key question = true) := by
  sorry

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
  sorry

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
  sorry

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
  sorry

/-- Where no silent admin has voted, the verdict and the closure cause are what
they were. -/
theorem no_silent_ballot_no_change (threshold : Threshold) (view : GroupView)
    (question : Question)
    (notVoted : ∀ key ∈ GroupView.silentAdmins view, hasVoted key question = false) :
    verdictOf threshold view question = verdictDroppingSilent threshold view question
      ∧ ∀ verdict, closureCause view question verdict
          = causeDroppingSilent view question verdict := by
  sorry

/-- A question addressed to one person is judged as before. -/
theorem permission_verdict_unchanged (threshold : Threshold) (view : GroupView)
    (question : Question) (designee : Key)
    (kind : question.kind = .permission designee) :
    verdictOf threshold view question = verdictDroppingSilent threshold view question := by
  sorry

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
  sorry

/-- While every admin is silent a collective question stays open, also when
ballots were cast. -/
theorem all_silent_stays_open (threshold : Threshold) (view : GroupView)
    (question : Question)
    (collective : question.kind = .collective)
    (silent : allSilent view = true) :
    verdictOf threshold view question = .open := by
  sorry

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
