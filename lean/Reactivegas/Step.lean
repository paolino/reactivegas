import Reactivegas.State
import Reactivegas.EventData
import GroupContract.Integration
import GroupContract.Vote.Types
import GroupContract.Vote.Fold

/-!
# The money rules and the membership contract

`step` is the economic core: one total function over the application events;
`none` means the event is rejected. The signer and the roster view are
explicit: AUTH is `GroupView.isAdmin signer view`, and member-scoped guards
read `GroupView.isMember`. No application event can write membership.

`baseHook` is the other half: the consequences of one admitted membership
change, computed from the views before and after it and run inside the step
that admits it. It returns a state: there is no way for it to refuse the
change.

`apply` is the production step: kelgroups' admission, then either the
consequences of a membership change or the application event.
-/
/-- Rejection guard: `demand b` succeeds exactly when `b` holds. -/
def demand (b : Bool) : Option Unit := if b then some () else none

/-- Look up an open collection by id. -/
def findCollection (s : State) (c : CollId) : Option Collection :=
  s.collections.find? (fun x => x.id == c)

/-- Is `u` a current responsabile in the canonical view? -/
def isResponsabile (view : KelGroups.GroupView) (u : KelGroups.Key) : Bool :=
  KelGroups.GroupView.isAdmin u view

/-- Member keys of the canonical view, in store order. -/
def memberKeys (view : KelGroups.GroupView) : List KelGroups.Key :=
  view.members

/-- Caller-supplied backdonation veto: a guard of the economic core's
`backdonate`, alongside the signer, share and funds guards. It authorizes
nothing. In the production root a backdonation is authorized only by spending a
closure-derived authorization bound to that exact share `w`; this callback is
consulted after it, can only refuse, and supplies neither provenance nor `w`. -/
abbrev BackdonateAuth := State → Int → Bool

/-- The rejecting transition of the integrated economic machine. -/
def step (view : KelGroups.GroupView) (s : State) (signer : KelGroups.Key)
    (e : AppEvent) (auth : BackdonateAuth) : Option State :=
  match e with
  | .openPurchase c =>
    if isResponsabile view signer
        && !(s.collections.any (fun x => x.id == c)) then
      some { s with collections := ⟨c, signer, false, [], []⟩ :: s.collections }
    else none
  | .grantPermission c => do
    let (col, rest) ← pullCollection c s.collections
    demand (isResponsabile view signer)
    pure { s with collections := { col with permitted := true } :: rest }
  | .denyPermission c => do
    let (col, rest) ← pullCollection c s.collections
    demand (isResponsabile view signer)
    pure { s with
      conti := refundAll s.conti (col.accepted ++ col.pending),
      collections := rest }
  | .deposit u v =>
    if isResponsabile view signer && KelGroups.GroupView.isMember u view
        && signer != u && decide (0 ≤ v) then
      some { s with conti := bump s.conti u v, casse := bump s.casse signer v }
    else none
  | .withdraw u v =>
    if isResponsabile view signer && KelGroups.GroupView.isMember u view
        && signer != u && decide (bal s.conti u ≥ v)
        && !(decide (stalled s)) then
      some { s with
        conti := bump s.conti u (-v), casse := bump s.casse signer (-v) }
    else none
  | .transferCassa f v =>
    if isResponsabile view signer && isResponsabile view f
        && signer != f && v > 0 then
      some { s with casse := bump (bump s.casse f (-v)) signer v }
    else none
  | .donate v =>
    if isResponsabile view signer && decide (0 < v) then
      some { s with
        casse := bump s.casse signer v,
        conti := bump s.conti comuneId v }
    else none
  | .backdonate w =>
    let members := memberKeys view
    let n : Int := members.length
    if isResponsabile view signer && decide (0 < w)
        && decide (comuneBal s ≥ n * w) && auth s w then
      some { s with
        conti := members.foldl (fun acc u => bump acc u w)
          (bump s.conti comuneId (-(n * w))) }
    else none
  | .pledge u c v => do
    let (col, rest) ← pullCollection c s.collections
    demand (signer == u && KelGroups.GroupView.isMember u view
      && !(col.accepted.any (fun p => p.user == u))
      && !(col.pending.any (fun p => p.user == u))
      && decide (0 < v) && decide (bal s.conti u ≥ v)
      && !(decide (stalled s)))
    pure { s with
      conti := bump s.conti u (-v),
      collections := { col with pending := ⟨u, v⟩ :: col.pending } :: rest }
  | .acceptPledge u c => do
    let (col, rest) ← pullCollection c s.collections
    let (v, pend') ← splitUser u col.pending
    demand (isResponsabile view signer && col.referente == signer
      && !(decide (stalled s)))
    pure { s with collections :=
      { col with pending := pend', accepted := ⟨u, v⟩ :: col.accepted } :: rest }
  | .refusePledge u c => do
    let (col, rest) ← pullCollection c s.collections
    let (v, pend') ← splitUser u col.pending
    demand (isResponsabile view signer && col.referente == signer)
    pure { s with
      conti := bump s.conti u v,
      collections := { col with pending := pend' } :: rest }
  | .correctPledge u c v' => do
    let (col, rest) ← pullCollection c s.collections
    match splitUser u col.accepted with
    | some (v, acc') => do
      demand (isResponsabile view signer && col.referente == signer
        && decide (0 ≤ v') && decide (bal s.conti u + (v - v') ≥ 0))
      pure { s with
        conti := bump s.conti u (v - v'),
        collections := { col with accepted := ⟨u, v'⟩ :: acc' } :: rest }
    | none => do
      let (v, pend') ← splitUser u col.pending
      demand (signer == u && decide (0 ≤ v') && decide (bal s.conti u + (v - v') ≥ 0))
      pure { s with
        conti := bump s.conti u (v - v'),
        collections :=
          { col with pending := if v' = 0 then pend' else ⟨u, v'⟩ :: pend' } :: rest }
  | .closePurchase c => do
    let (col, rest) ← pullCollection c s.collections
    demand (isResponsabile view signer && col.referente == signer
      && col.permitted && col.pending.isEmpty && !(decide (stalled s)))
    pure { s with
      casse := bump s.casse col.referente (-(sumPledges col.accepted)),
      collections := rest }
  | .failPurchase c => do
    let (col, rest) ← pullCollection c s.collections
    demand (isResponsabile view signer && col.referente == signer
      && col.pending.isEmpty)
    pure { s with
      conti := refundAll s.conti (col.accepted ++ col.pending),
      collections := rest }
  | .openQuestion _ _ => none
  | .cast _ _ => none
  | .renounce _ => none
  | .openBound _ _ _ => none

/-- Event-shaped wrapper used by inherited #45/#48 theorems. The fourteen
surviving economic constructors delegate to `step`, the economic core: it
carries no closure-derived authorization, which only the production root
`Reactivegas.apply` adds. -/
def stepEvent (view : KelGroups.GroupView) (s : State) (e : Event)
    (auth : BackdonateAuth) : Option State :=
  let go (signer : KelGroups.Key) (app : AppEvent) : Option State :=
    step view s signer app auth
  match e with
  | .openPurchase a c => go a (.openPurchase c)
  | .grantPermission a c => go a (.grantPermission c)
  | .denyPermission a c => go a (.denyPermission c)
  | .deposit a u v => go a (.deposit u v)
  | .withdraw a u v => go a (.withdraw u v)
  | .transferCassa a f v => go a (.transferCassa f v)
  | .donate a v => go a (.donate v)
  | .backdonate a w => go a (.backdonate w)
  | .pledge a u c v => go a (.pledge u c v)
  | .acceptPledge a u c => go a (.acceptPledge u c)
  | .refusePledge a u c => go a (.refusePledge u c)
  | .correctPledge a u c v' => go a (.correctPledge u c v')
  | .closePurchase a c => go a (.closePurchase c)
  | .failPurchase a c => go a (.failPurchase c)

namespace Reactivegas

/-! ## Closure-derived economic authorization (#76)

`grantPermission`, `denyPermission` and `backdonate` are app-decided. In the
production root each one spends an unspent `LiveAuth` naming its exact target
under the verdict it needs, atomically with its economic effect, and is refused
without one. A `LiveAuth` exists only because this root's vote step closed a
question opened with `openBound`, whose target the proposer fixed at opening,
before any ballot. The economic core `step` holds no authorization of its own
beyond the signer guards: it is the effect layer, and the frozen economic corpus
replays it unchanged.
-/

/-- Map the economic core's refusal onto the integrated rejection. -/
def ofOption : Option State → Except StepError State
  | some s => .ok s
  | none => .error StepError.rejected

/-- Spend one unspent authorization for `target` under `verdict`, then run
`effect` on the remainder; refuse, changing nothing, unless both succeed. -/
def spendThen (target : EconomicTarget) (verdict : KelGroups.Vote.Verdict)
    (s : State) (effect : State → Option State) : Except StepError State :=
  match pullLive target verdict s.live with
  | none => .error StepError.rejected
  | some (_, rest) =>
      match effect { s with live := rest } with
      | some s' => .ok s'
      | none => .error StepError.rejected

/-- **Negative permission continuation.** Spend a negative authorization for
collection `c` and dissolve `c`, refunding every accepted and pending pledge to
its owner. Every negative closure of a question bound to `c` mints that
authorization, whatever its cause — tally, franchise change, renounce, or the
proposer's departure — so this is the one interface for all of them. It reads
no signer: the production root adds the responsabile guard, and a signer-free
caller can use it as it is. -/
def denyByClosure (s : State) (c : CollId) : Option State :=
  match pullLive (.permission c) .negative s.live with
  | none => none
  | some (_, rest) =>
      match pullCollection c s.collections with
      | none => none
      | some (col, cs) =>
          some { s with
            live := rest
            conti := refundAll s.conti (col.accepted ++ col.pending)
            collections := cs }

/-- Can `qid` be opened bound to `target`? A fresh id — neither open nor ever
closed — and, for permission, a present collection. -/
def bindable (s : State) (qid : KelGroups.Vote.QuestionId)
    (target : EconomicTarget) : Bool :=
  (KelGroups.Vote.lookupQuestion qid s.votes).isNone
    && !(s.votes.closed.any (fun r => r.questionId == qid))
    && match target with
      | .permission c => s.collections.any (fun col => col.id == c)
      | .backdonation w => decide (0 < w)

/-- Install a vote step's payload, minting one authorization for every question
it closed that was opened bound — carrying the record's own id and verdict and
the bound target — and dropping the bindings of questions no longer open. -/
def syncAuth (s : State) (votes : KelGroups.Vote.VoteState) : State :=
  let fresh := votes.closed.filter
    (fun r => !(s.votes.closed.any (fun p => p.questionId == r.questionId)))
  let minted := fresh.filterMap (fun r =>
    (List.lookup r.questionId s.bindings).map
      (fun target => { questionId := r.questionId, target, verdict := r.verdict }))
  { s with
    votes
    bindings := s.bindings.filter
      (fun b => (KelGroups.Vote.lookupQuestion b.1 votes).isSome)
    live := s.live ++ minted }

/-- A permission target stands while its collection is present; a share
always stands. -/
def targetPresent (s : State) : EconomicTarget → Bool
  | .permission c => s.collections.any (fun col => col.id == c)
  | .backdonation _ => true

/-- Drop bindings and authorizations whose collection has left, so a reused
collection id never inherits them. -/
def pruneAuth (s : State) : State :=
  { s with
    bindings := s.bindings.filter (fun b => targetPresent s b.2)
    live := s.live.filter (fun a => targetPresent s a.target) }

/-- Apply a vote event to an integrated payload under the canonical view.
Exactly one validation decision: `applyVoteEventChecked`. Refusal is
`Except.error`, not payload identity. Closures of bound questions mint their
authorizations here. -/
def voteApply (θ : KelGroups.Vote.Threshold) (view : KelGroups.GroupView)
    (s : State) (signer : KelGroups.Key) (ev : KelGroups.Vote.VoteEvent) :
    Except StepError State :=
  match KelGroups.Vote.applyVoteEventChecked θ view s.votes signer ev with
  | .error _ => .error StepError.rejected
  | .ok votes => .ok (syncAuth s votes)

/-- The app fold before authorization pruning. Vote constructors run
`voteApply`; the three app-decided constructors spend a closure-derived
authorization; every other economic constructor runs `step`. -/
def appFoldCore (θ : KelGroups.Vote.Threshold) (auth : BackdonateAuth) :
    KelGroups.IntegratedAppFold State AppEvent StepError :=
  fun signer pre _post s e =>
    match e with
    | .openQuestion qid kind => voteApply θ pre s signer (.openQuestion qid kind)
    | .cast qid ballot => voteApply θ pre s signer (.cast qid ballot)
    | .renounce qid => voteApply θ pre s signer (.renounce qid)
    | .openBound qid kind target =>
        if bindable s qid target then
          voteApply θ pre { s with bindings := (qid, target) :: s.bindings } signer
            (.openQuestion qid kind)
        else .error StepError.rejected
    | .grantPermission c =>
        spendThen (.permission c) .positive s
          (fun s₁ => step pre s₁ signer (.grantPermission c) auth)
    | .denyPermission c =>
        if isResponsabile pre signer then ofOption (denyByClosure s c)
        else .error StepError.rejected
    | .backdonate w =>
        spendThen (.backdonation w) .positive s
          (fun s₁ => step pre s₁ signer (.backdonate w) auth)
    | .openPurchase _ | .deposit _ _ | .withdraw _ _ | .transferCassa _ _
    | .donate _ | .pledge _ _ _ | .acceptPledge _ _ | .refusePledge _ _
    | .correctPledge _ _ _ | .closePurchase _ | .failPurchase _ =>
        ofOption (step pre s signer e auth)

/-- The integrated app fold: payload or rejection, never a group. -/
def appFold (θ : KelGroups.Vote.Threshold) (auth : BackdonateAuth) :
    KelGroups.IntegratedAppFold State AppEvent StepError :=
  fun signer pre post s e =>
    match appFoldCore θ auth signer pre post s e with
    | .ok s' => .ok (pruneAuth s')
    | .error err => .error err

/-! ## The consequences of a membership change -/

/-- Absorb a departing member's own claim into the reserved comune account.
The leaver's conto moves to the comune with no balance gate — a zero balance is
a no-op movement, not a separate form. -/
def absorbConto (s : State) (key : KelGroups.Key) : State :=
  { s with
    conti := bump (bump s.conti key (-(bal s.conti key))) comuneId (bal s.conti key) }

/-- Wind up a key that has just lost admin status: their open collections are
cancelled, every pledge those collections held is refunded to its pledger, and
their cash box is charged to the common fund. -/
def windUpAdmin (s : State) (key : KelGroups.Key) : State :=
  let (rest, ps) := stripCollections key s.collections
  { s with
    conti := bump (refundAll s.conti ps) comuneId (-(bal s.casse key)),
    casse := bump s.casse key (-(bal s.casse key)),
    collections := rest }

/-- The money consequences of one membership change. A state comes back for
every change, whatever the common fund holds.

An addition settles nothing: a returning member finds what is held under
their key. A member removed or leaving who was an admin is wound up first;
then their own account moves to the common fund. A granted admin has nothing
to settle; a revoked one is wound up. -/
def economicCleanup (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView) (s : State) : State :=
  match change with
  | .memberAdded _ => s
  | .memberRemoved key =>
      absorbConto
        (if KelGroups.GroupView.isAdmin key pre then windUpAdmin s key else s) key
  | .adminGranted _ => s
  | .adminRevoked key =>
      if KelGroups.GroupView.isAdmin key pre
          && !(KelGroups.GroupView.isAdmin key post) then windUpAdmin s key
      else s

/-- **The consequences of a membership change.** Money first, then the vote
recomputation every change owes the question set: the questions of a removed
member are closed, and every open question is evaluated against the
post-change franchise, so a question can close because the electorate changed
and no ballot was cast.

The recomputation reads `s.votes`, the payload before the change, because
`economicCleanup` never touches the vote payload. Closures of bound questions
mint their authorizations here, exactly as in `voteApply`, and a collection the
cleanup dissolved takes its authorizations with it. -/
def baseHook (θ : KelGroups.Vote.Threshold) : KelGroups.BaseHook State :=
  fun change pre post s =>
    let cleaned := economicCleanup change pre post s
    let departed :=
      match change with
      | .memberRemoved key => KelGroups.Vote.closeProposerQuestions key s.votes
      | .memberAdded _ => s.votes
      | .adminGranted _ => s.votes
      | .adminRevoked _ => s.votes
    pruneAuth (syncAuth cleaned (KelGroups.Vote.sweepClosures θ post departed))

/-! ## The production step -/

/-- What the common fund's key asks of a naming: no identity is named with it.
It stands for the fact that an identity is a digest and the fund's key is not
one. It is a premise of the theorems that need it, never part of the
transition. -/
def ComuneNotAnIdentity (name : KelGroups.Sovereign.Ident → KelGroups.Key) : Prop :=
  ∀ identity, name identity ≠ comuneId

/-- The Reactivegas instance of the membership contract: the naming of
identities, the reading of log data, the app fold and the consequences. -/
def integration (name : KelGroups.Sovereign.Ident → KelGroups.Key)
    (θ : KelGroups.Vote.Threshold) (auth : BackdonateAuth) :
    KelGroups.Integration State AppEvent StepError where
  name := name
  decode := decodeEvent
  initial := State.empty
  appFold := appFold θ auth
  baseHook := baseHook θ

/-- The sole Reactivegas production step: `none` exactly when kelgroups refuses
the signer or the membership rule. -/
def apply (name : KelGroups.Sovereign.Ident → KelGroups.Key)
    (θ : KelGroups.Vote.Threshold) (auth : BackdonateAuth)
    (C : KelGroups.Sovereign.Assumptions)
    (hosted : KelGroups.Sovereign.Ident → Bool)
    (gs : KelGroups.GroupState State) (action : KelGroups.Sovereign.Action) :
    Option (KelGroups.GroupState State × KelGroups.Outcome StepError) :=
  KelGroups.admitAction (integration name θ auth) C hosted gs action

/-- A production history: the empty chain, whose first admitted action can only
be a genesis, then the actions `apply` admits. -/
abbrev ProductionHistory (name : KelGroups.Sovereign.Ident → KelGroups.Key)
    (θ : KelGroups.Vote.Threshold) (auth : BackdonateAuth)
    (C : KelGroups.Sovereign.Assumptions) : KelGroups.GroupState State → Prop :=
  KelGroups.History (integration name θ auth) C

/-- Probe-only authorization. Not the unruled #47 product policy. -/
def probeAuth : BackdonateAuth := fun _ _ => false

#print axioms appFold
#print axioms apply

end Reactivegas
