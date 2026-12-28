import Reactivegas.Fixtures
import GroupContract.Vote.Invariants

/-!
# Executed witnesses: votes and money across membership actions

Every group is reached from the empty chain by the production step, and every
row runs that step. A removal or a change of role is a proposal and approvals;
the consequences run in the step of the approval that carries it. An event the
money rules refuse is not admitted at all.

Identities 1 to 4 are alice, bob, dora and eve; 9 is a stranger.
-/

namespace Reactivegas

open KelGroups.Sovereign (Action Ident Payload concrete)

namespace VoteWitnesses

abbrev Root := KelGroups.GroupState State
abbrev Res := Option (Root × KelGroups.Outcome StepError)

def keys : List KelGroups.Key := ["alice", "bob", "dora", "eve"]
def name : Ident → KelGroups.Key := Fixtures.names keys

def alice : Ident := 1
def bob : Ident := 2
def dora : Ident := 3
def eve : Ident := 4
def stranger : Ident := 9

abbrev θ : KelGroups.Vote.Threshold := KelGroups.Vote.legacyThreshold

def step (gs : Root) (signer : Ident) (payload : Payload) : Res :=
  Fixtures.step name gs signer payload

def act (gs : Root) (signer : Ident) (event : AppEvent) : Res :=
  step gs signer (Fixtures.app event)

def runAll (gs : Root) (actions : List (Ident × Payload)) : Root :=
  Fixtures.runAll name gs actions

def founded (admins members : List Ident) : Root :=
  runAll Fixtures.empty (Fixtures.founding alice admins members)

/-- The same founding in a group whose settings carry another threshold. -/
def foundedUnder (rule : KelGroups.Sovereign.ThresholdRule)
    (admins members : List Ident) : Root :=
  runAll Fixtures.empty
    ((alice, .genesis { Fixtures.config with threshold := rule } Fixtures.server)
      :: (Fixtures.founding alice admins members).drop 1)

def view (gs : Root) : KelGroups.GroupView :=
  KelGroups.groupView (Fixtures.integrationOf name) gs

/-- What the group rules say one action changes. -/
def changesOf (gs : Root) (signer : Ident) (payload : Payload) :
    List KelGroups.BaseChange :=
  (KelGroups.stepped (Fixtures.integrationOf name) gs.chain
      (Fixtures.actionOf name gs signer payload)).caused.map
    (fun happening => KelGroups.keyedChange name happening.change)

/-- A member's event is not admitted, though the same member can still act. -/
def refusedOn (gs : Root) (signer : Ident) (event : AppEvent) : Bool :=
  (act gs signer event).isNone && (step gs signer .present).isSome

/-- The state on which one more approval carries the proposal: alice has
proposed it and `first` have approved. -/
def pending (gs : Root) (mutation : KelGroups.Sovereign.Mutation)
    (first : List Ident) : Root :=
  runAll gs
    ((alice, .propose mutation) :: first.map (·, Fixtures.approveNewest))

/-- The approval by `last` carries the proposal and makes these changes. -/
def carries (gs : Root) (last : Ident) (changes : List KelGroups.BaseChange) :
    Option Root :=
  match step gs last Fixtures.approveNewest with
  | some (next, .changed) =>
      if changesOf gs last Fixtures.approveNewest == changes then some next
      else none
  | _ => none

/-- One responsabile and one plain member. -/
def mixedGroup : Root := founded [] [bob]

/-- Three responsabili. -/
def threeResponsabili : Root := founded [dora, eve] []

/-- Three responsabili and one plain member. -/
def threeAndOne : Root := founded [dora, eve] [bob]

end VoteWitnesses

open VoteWitnesses

/-! ## A franchise change alone closes a question -/

def v3Question : KelGroups.Vote.Question :=
  { kind := .collective, proposer := "alice", assents := ["alice"], dissents := [] }

/-- One open collective question carrying a single assent among three
responsabili: the majority is two, so it is open. -/
def v3Group : Root :=
  runAll threeResponsabili
    [ (alice, Fixtures.app (.openQuestion "q" .collective))
    , (alice, Fixtures.app (.cast "q" .assent)) ]

/-- The removal of the third responsabile, carried by dora's approval. -/
def v3Removed : Option Root :=
  carries (pending v3Group (.remove eve) [eve]) dora [.memberRemoved "eve"]

/-- No ballot is cast and no vote event occurs: the one removal moves the
verdict of the unchanged tallies from open to positive and writes the
closure. -/
def checkV3BaseReachable : Bool :=
  (KelGroups.assocLookup "q" v3Group.appFold.votes.openQuestions == some v3Question)
    && (KelGroups.Vote.verdictOf θ (view v3Group) v3Question == KelGroups.Vote.Verdict.open)
    && (match v3Removed with
        | some next =>
            next.appFold.votes.openQuestions == []
              && (match next.appFold.votes.closed with
                  | [record] =>
                      record.questionId == "q"
                        && record.verdict == KelGroups.Vote.Verdict.positive
                        && record.question == v3Question
                  | _ => false)
        | _ => false)

/-- The vote payload after the removal is the recomputation of the payload
before it under the new view, and the recomputation moved it. -/
def checkBaseRecomputeReachable : Bool :=
  match v3Removed with
  | some next =>
      (next.appFold.votes
        == KelGroups.Vote.sweepClosures θ (view next) v3Group.appFold.votes)
        && !(next.appFold.votes == v3Group.appFold.votes)
  | _ => false

/-! ## The recomputation cannot duplicate a closure -/

def v3SweptOnce : KelGroups.Vote.VoteState :=
  match v3Removed with
  | some next => next.appFold.votes
  | none => KelGroups.Vote.emptyVoteState

def v3PostView : KelGroups.GroupView :=
  match v3Removed with
  | some next => view next
  | none => view v3Group

/-- A second sweep under the same threshold and view changes nothing, and the
first one did close something. -/
def checkSweepIdempotent : Bool :=
  (KelGroups.Vote.sweepClosures θ v3PostView v3SweptOnce == v3SweptOnce)
    && !(v3SweptOnce == v3Group.appFold.votes)

/-- The mutant that keeps closed questions in the open set is applied and is
not idempotent: its second application duplicates the closure record. -/
def checkSweepIdempotentMutant : Bool :=
  let once := KelGroups.Vote.sweepDuplicating θ v3PostView v3Group.appFold.votes
  let twice := KelGroups.Vote.sweepDuplicating θ v3PostView once
  !(once == v3Group.appFold.votes) && !(twice == once)

/-! ## Money across removal and demotion -/

/-- A plain member with a credit of 40 is removed: the credit goes to the
common fund and the accounts keep their total. -/
def checkMemberDepartureCleanup : Bool :=
  let gs := runAll mixedGroup [(alice, Fixtures.app (.deposit "bob" 40))]
  match carries (pending gs (.remove bob) []) alice [.memberRemoved "bob"] with
  | some next =>
      let s := next.appFold
      !KelGroups.GroupView.isMember "bob" (view next)
        && bal gs.appFold.conti "bob" == 40
        && bal s.conti "bob" == 0
        && comuneBal s == 40
        && sumBal s.conti == sumBal gs.appFold.conti
  | _ => false

/-- A responsabile holding a cash box and an open collection with an accepted
pledge. -/
def busyResponsabile : Root :=
  runAll (founded [dora] [bob])
    [ (dora, Fixtures.app (.deposit "bob" 30))
    , (dora, Fixtures.app (.openPurchase 1))
    , (bob, Fixtures.app (.pledge "bob" 1 20))
    , (dora, Fixtures.app (.acceptPledge "bob" 1)) ]

/-- Their removal cancels the collection, refunds the pledger and charges the
cash box to the common fund, which goes negative; money is conserved. -/
def checkAdminDepartureCleanup : Bool :=
  (bal busyResponsabile.appFold.conti "bob" == 10)
    && (bal busyResponsabile.appFold.casse "dora" == 30)
    && (match carries (pending busyResponsabile (.remove dora) []) dora
          [.memberRemoved "dora"] with
        | some next =>
            let s := next.appFold
            !KelGroups.GroupView.isMember "dora" (view next)
              && s.collections == []
              && bal s.conti "bob" == 30
              && bal s.casse "dora" == 0
              && comuneBal s == -30
              && sumBal s.casse - sumBal s.conti - escrowSum s.collections == 0
        | _ => false)

/-- Demoting them winds up the same things and keeps them a member. -/
def checkRoleChangeReachable : Bool :=
  match carries (pending busyResponsabile (.revoke dora) []) dora
      [.adminRevoked "dora"] with
  | some next =>
      let s := next.appFold
      KelGroups.GroupView.isMember "dora" (view next)
        && !KelGroups.GroupView.isAdmin "dora" (view next)
        && s.collections == []
        && bal s.conti "bob" == 30
        && bal s.casse "dora" == 0
  | _ => false

def checkIntegratedTheoremWitness : Bool :=
  checkMemberDepartureCleanup && checkAdminDepartureCleanup
    && checkRoleChangeReachable && checkBaseRecomputeReachable

/-! ## A voted backdonation pays the listed members -/

/-- Account keys read off the payload: the mutant of the member list. -/
def economyMutantMembers (s : State) : List KelGroups.Key :=
  s.conti.map Prod.fst

def economyMutantCaught : Bool :=
  let s0 : State :=
    { State.empty with conti := [(comuneId, 100), ("ghost", 0), ("ghost2", 0)] }
  (economyMutantMembers s0).length != (memberKeys (view mixedGroup)).length
    && memberKeys (view mixedGroup) == ["bob", "alice"]
    && (economyMutantMembers s0).contains "ghost"
    && !(memberKeys (view mixedGroup)).contains "ghost"

/-- The step with an authorization that admits a backdonation; the fixtures'
probe refuses every one. -/
def backdonate (gs : Root) (signer : Ident) (share : Int) : Res :=
  let action :=
    Fixtures.actionOf name gs signer (Fixtures.app (.backdonate share))
  Reactivegas.written name (fun _ _ => true) concrete Fixtures.skew Fixtures.hosted
    action.time gs action

/-- A backdonation of one share, voted and then applied, credits each listed
member once and debits the common fund by the number of them. -/
def checkCanonicalEconomy : Bool :=
  let gs := runAll mixedGroup
    [ (alice, Fixtures.app (.deposit "bob" 100))
    , (bob, Fixtures.app (.donate 100))
    , (alice, Fixtures.app (.openBound "share" .collective (.backdonation 1)))
    , (alice, Fixtures.app (.cast "share" .assent)) ]
  (match backdonate gs alice 1 with
   | some (next, .applied) =>
       bal next.appFold.conti "alice" == 1
         && bal next.appFold.conti "bob" == 1
         && comuneBal next.appFold == 98
   | _ => false)
    && !(memberKeys (view mixedGroup)).contains comuneId
    && economyMutantCaught

/-! ## Vote admission through the production step -/

/-- Mutation-only bypass: effect and sweep with no `validateVoteEvent`. -/
def voteApplyBypass (threshold : KelGroups.Vote.Threshold) (groupView : KelGroups.GroupView)
    (s : State) (signer : KelGroups.Key) (ev : KelGroups.Vote.VoteEvent) :
    Except StepError State :=
  .ok { s with
    votes :=
      KelGroups.Vote.sweepClosures threshold groupView
        (KelGroups.Vote.effectedState s.votes signer ev) }

/-- Mutation-only duplicate: a second `validateVoteEvent` after the checked
step. Production never makes that second decision. -/
def voteApplyDuplicate (threshold : KelGroups.Vote.Threshold)
    (groupView : KelGroups.GroupView) (s : State) (signer : KelGroups.Key)
    (ev : KelGroups.Vote.VoteEvent) : Except StepError State :=
  match KelGroups.Vote.applyVoteEventChecked threshold groupView s.votes signer ev with
  | .error _ => .error StepError.rejected
  | .ok votes' =>
      match KelGroups.Vote.validateVoteEvent threshold groupView votes' signer ev with
      | .ok () => .error StepError.rejected
      | .error _ => .error StepError.rejected

def checkVoteApplyBypassCaught : Bool :=
  refusedOn mixedGroup bob (.openQuestion "q-byp" .collective)
    && (match voteApplyBypass θ (view mixedGroup) mixedGroup.appFold "bob"
          (.openQuestion "q-byp" .collective) with
        | .ok s => (KelGroups.assocLookup "q-byp" s.votes.openQuestions).isSome
        | .error _ => false)

def checkVoteApplyDuplicateCaught : Bool :=
  match
      voteApply θ (view mixedGroup) mixedGroup.appFold "alice"
        (.openQuestion "q-dup" .collective),
      voteApplyDuplicate θ (view mixedGroup) mixedGroup.appFold "alice"
        (.openQuestion "q-dup" .collective) with
  | .ok production, .error _ =>
      (KelGroups.assocLookup "q-dup" production.votes.openQuestions).isSome
  | _, _ => false

/-- A stranger's action and a member's refused vote are both not admitted: one
decision stands before effect and sweep. -/
def checkI57Boundary : Bool :=
  (act mixedGroup stranger (.donate 1)).isNone
    && refusedOn mixedGroup bob (.openQuestion "q-b1" .collective)
    && (match act mixedGroup alice (.openQuestion "q-b1" .collective) with
        | some (next, .applied) =>
            (KelGroups.assocLookup "q-b1" next.appFold.votes.openQuestions).isSome
        | _ => false)
    && checkVoteApplyBypassCaught
    && checkVoteApplyDuplicateCaught

/-- A responsabile's vote event reaches the fold and changes no membership. -/
def checkI57Exhaustive : Bool :=
  match act mixedGroup alice (.openQuestion "q-exh" .collective) with
  | some (next, .applied) =>
      (KelGroups.assocLookup "q-exh" next.appFold.votes.openQuestions).isSome
        && view next == view mixedGroup
  | _ => false

/-- A refused event changes neither application state nor membership. -/
def checkI57Noop : Bool :=
  checkI57Boundary
    && (step mixedGroup bob (.add eve)).isNone
    && refusedOn mixedGroup bob (.openQuestion "q-noop" .collective)

/-- A member who is not a responsabile is inert for every vote event. -/
def checkI57Auth : Bool :=
  [ AppEvent.openQuestion "q-auth" .collective
  , .cast "q-auth" .assent
  , .renounce "q-auth" ].all
    (fun event => refusedOn mixedGroup bob event)

/-- A stranger's ballot cannot change an open question. -/
def checkI57R45 : Bool :=
  (act v3Group stranger (.cast "q" .assent)).isNone
    && (KelGroups.assocLookup "q" v3Group.appFold.votes.openQuestions).isSome

/-- After a membership change the opened ids are split between open and
closed. -/
def checkI57Partition : Bool :=
  match v3Removed with
  | some next =>
      let opens := next.appFold.votes.openQuestions.map Prod.fst
      let closeds := next.appFold.votes.closed.map (·.questionId)
      opens.all (fun qid => !closeds.contains qid)
        && closeds.contains "q"
        && !opens.contains "q"
  | none => false

/-- A switched ballot leaves the voter on one side only. -/
def checkI57Disjoint : Bool :=
  let gs := runAll threeAndOne
    [ (alice, Fixtures.app (.openQuestion "qd" .collective))
    , (alice, Fixtures.app (.cast "qd" .assent))
    , (alice, Fixtures.app (.cast "qd" .dissent)) ]
  match KelGroups.assocLookup "qd" gs.appFold.votes.openQuestions with
  | some q =>
      !q.assents.contains "alice" && q.dissents.contains "alice"
        && q.assents.all (fun k => !q.dissents.contains k)
  | none => false

/-- Placement mutant: inserting one side does not erase the other. -/
def placeBallotMutant (voter : KelGroups.Key)
    (ballot : KelGroups.Vote.Ballot) (question : KelGroups.Vote.Question) :
    KelGroups.Vote.Question :=
  match ballot with
  | .assent =>
      { question with assents := KelGroups.setInsert voter question.assents }
  | .dissent =>
      { question with dissents := KelGroups.setInsert voter question.dissents }

def checkI57DisjointMutant : Bool :=
  let qM := placeBallotMutant "alice" .dissent v3Question
  qM.assents.contains "alice" && qM.dissents.contains "alice"
    && checkI57Disjoint

/-- Every open question is open under the franchise the change leaves. -/
def checkI57NoStale : Bool :=
  checkV3BaseReachable && checkBaseRecomputeReachable

def franchiseOpened : Root :=
  runAll threeAndOne [(alice, Fixtures.app (.openQuestion "qf" .collective))]

/-- A ballot counts only from a responsabile. -/
def checkI57Franchise : Bool :=
  let afterAlice :=
    runAll franchiseOpened [(alice, Fixtures.app (.cast "qf" .assent))]
  refusedOn afterAlice bob (.cast "qf" .assent)
    && (match KelGroups.assocLookup "qf" afterAlice.appFold.votes.openQuestions with
        | some q =>
            q.assents == ["alice"]
              && KelGroups.GroupView.isAdmin "alice" (view afterAlice)
              && !q.assents.contains "bob"
        | none => false)

/-- Cast-admission mutant: skip the responsabile check on `cast`. -/
def voteApplyUnfranchisedCast (threshold : KelGroups.Vote.Threshold)
    (groupView : KelGroups.GroupView) (s : State) (signer : KelGroups.Key)
    (ev : KelGroups.Vote.VoteEvent) : Except StepError State :=
  match ev with
  | .cast _ _ =>
      .ok { s with
        votes :=
          KelGroups.Vote.sweepClosures threshold groupView
            (KelGroups.Vote.effectedState s.votes signer ev) }
  | _ => voteApply threshold groupView s signer ev

def checkI57FranchiseMutant : Bool :=
  (match voteApplyUnfranchisedCast θ (view franchiseOpened) franchiseOpened.appFold
      "bob" (.cast "qf" .assent) with
   | .ok s =>
       match KelGroups.assocLookup "qf" s.votes.openQuestions with
       | some q => q.assents.contains "bob"
       | none => false
   | .error _ => false)
    && checkI57Franchise

/-- The same ballots close a question or leave it open according to the
threshold in the group's settings. -/
def checkI57PolicyFree : Bool :=
  let ballots :=
    [ (alice, Fixtures.app (.openQuestion "qp" .collective))
    , (alice, Fixtures.app (.cast "qp" .assent)) ]
  let atLegacy := runAll threeAndOne ballots
  let atOne := runAll (foundedUnder (.atLeast 1 4) [dora, eve] [bob]) ballots
  (KelGroups.assocLookup "qp" atLegacy.appFold.votes.openQuestions).isSome
    && (KelGroups.assocLookup "qp" atOne.appFold.votes.openQuestions).isNone
    && atOne.appFold.votes.closed.any (fun r =>
        r.questionId == "qp" && r.verdict == .positive)

/-- Threshold-threading mutant: ignore the caller's threshold. -/
def voteApplyHardPolicy (groupView : KelGroups.GroupView) (s : State)
    (signer : KelGroups.Key) (ev : KelGroups.Vote.VoteEvent) :
    Except StepError State :=
  voteApply (fun _ => 2) groupView s signer ev

def checkI57PolicyFreeMutant : Bool :=
  let opened :=
    runAll threeAndOne [(alice, Fixtures.app (.openQuestion "qp" .collective))]
  let ev := KelGroups.Vote.VoteEvent.cast "qp" .assent
  match voteApply (fun _ => 1) (view opened) opened.appFold "alice" ev,
        voteApplyHardPolicy (view opened) opened.appFold "alice" ev,
        voteApply θ (view opened) opened.appFold "alice" ev with
  | .ok atOne, .ok hard, .ok atLegacy =>
      (KelGroups.assocLookup "qp" atOne.votes.openQuestions).isNone
        && (KelGroups.assocLookup "qp" hard.votes.openQuestions).isSome
        && (KelGroups.assocLookup "qp" atLegacy.votes.openQuestions).isSome
        && checkI57PolicyFree
  | _, _, _ => false

/-- An unrelated vote event keeps an open question as it was. -/
def checkI57NoExpiry : Bool :=
  match act v3Group alice (.openQuestion "other" .collective) with
  | some (next, .applied) =>
      KelGroups.assocLookup "q" next.appFold.votes.openQuestions == some v3Question
  | _ => false

/-! ## The rows, decided -/

set_option maxRecDepth 100000
set_option maxHeartbeats 8000000

theorem base_change_can_close_without_ballot : checkV3BaseReachable = true := by decide
theorem base_recompute_reachable_holds : checkBaseRecomputeReachable = true := by decide
theorem sweep_idempotent_witness : checkSweepIdempotent = true := by decide
theorem sweep_idempotent_mutant_caught : checkSweepIdempotentMutant = true := by decide
theorem integrated_theorem_witness_holds :
    checkIntegratedTheoremWitness = true := by decide
theorem canonical_economy_holds : checkCanonicalEconomy = true := by decide
theorem i57_boundary_holds : checkI57Boundary = true := by decide
theorem i57_exhaustive_holds : checkI57Exhaustive = true := by decide
theorem i57_noop_holds : checkI57Noop = true := by decide
theorem i57_auth_holds : checkI57Auth = true := by decide
theorem i57_r45_holds : checkI57R45 = true := by decide
theorem i57_partition_holds : checkI57Partition = true := by decide
theorem i57_disjoint_holds : checkI57Disjoint = true := by decide
theorem i57_disjoint_mutant_caught : checkI57DisjointMutant = true := by decide
theorem i57_nostale_holds : checkI57NoStale = true := by decide
theorem i57_franchise_holds : checkI57Franchise = true := by decide
theorem i57_franchise_mutant_caught : checkI57FranchiseMutant = true := by decide
theorem i57_policyfree_holds : checkI57PolicyFree = true := by decide
theorem i57_policyfree_mutant_caught : checkI57PolicyFreeMutant = true := by decide
theorem i57_noexpiry_holds : checkI57NoExpiry = true := by decide

end Reactivegas
