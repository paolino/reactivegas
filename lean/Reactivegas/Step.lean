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

/-- Is `u` a present admin in the canonical view? Silent admins do not act. -/
def isResponsabile (view : KelGroups.GroupView) (u : KelGroups.Key) : Bool :=
  KelGroups.GroupView.isAdmin u view

/-- Member keys of the canonical view, in store order. -/
def memberKeys (view : KelGroups.GroupView) : List KelGroups.Key :=
  view.members

/-- Whose account takes what is given back to `u`: their own while they are a
member, the common fund's once they have left or been removed. -/
def payee (view : KelGroups.GroupView) (u : KelGroups.Key) : KelGroups.Key :=
  if KelGroups.GroupView.isMember u view then u else comuneId

/-- Pledges as they are given back: each to its payee. -/
def toPayees (view : KelGroups.GroupView) (pledges : List Pledge) : List Pledge :=
  pledges.map fun p => { p with user := payee view p.user }

/-- Redirecting a pledge changes whose it is, never how much it is. -/
theorem sumPledges_toPayees (view : KelGroups.GroupView) (pledges : List Pledge) :
    sumPledges (toPayees view pledges) = sumPledges pledges := by
  induction pledges with
  | nil => rfl
  | cons p t ih =>
    show p.amount + sumPledges (toPayees view t) = p.amount + sumPledges t
    rw [ih]

theorem amount_of_mem_toPayees {view : KelGroups.GroupView} {pledges : List Pledge}
    {p : Pledge} (h : p ∈ toPayees view pledges) :
    ∃ q ∈ pledges, p.amount = q.amount := by
  obtain ⟨q, hq, rfl⟩ := List.mem_map.mp h
  exact ⟨q, hq, rfl⟩

/-- Caller-supplied backdonation veto: a guard of the economic core's
`backdonate`, alongside the signer, share and funds guards. It authorizes
nothing. In the production root a backdonation is authorized only by spending a
closure-derived authorization bound to that exact share `w`; this callback is
consulted after it, can only refuse, and supplies neither provenance nor `w`. -/
abbrev BackdonateAuth := State → Int → Bool

/-- Put a new pledge in its purchase. What the buyer pledges in their own
purchase is accepted at once, as nobody else could accept it; what anybody else
pledges waits for the buyer. -/
def placePledge (col : Collection) (u : KelGroups.Key) (v : Int) : Collection :=
  if col.referente = u then { col with accepted := ⟨u, v⟩ :: col.accepted }
  else { col with pending := ⟨u, v⟩ :: col.pending }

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
      conti := refundAll s.conti (toPayees view (col.accepted ++ col.pending)),
      collections := rest }
  | .deposit u v =>
    if isResponsabile view signer && KelGroups.GroupView.isMember u view
        && signer != u && decide (0 < v) then
      some { s with conti := bump s.conti u v, casse := bump s.casse signer v }
    else none
  | .withdraw u v =>
    if isResponsabile view signer && KelGroups.GroupView.isMember u view
        && signer != u && decide (0 < v) && decide (bal s.conti u ≥ v)
        && !(decide (stalled s)) then
      some { s with
        conti := bump s.conti u (-v), casse := bump s.casse signer (-v) }
    else none
  | .transferCassa f v =>
    -- The status is enough: cash can be collected from a silent admin.
    if isResponsabile view signer && KelGroups.GroupView.hasAdmin f view
        && signer != f && v > 0 then
      some { s with casse := bump (bump s.casse f (-v)) signer v }
    else none
  | .donate v =>
    if KelGroups.GroupView.isMember signer view && decide (0 < v)
        && decide (bal s.conti signer ≥ v) then
      some { s with
        conti := bump (bump s.conti signer (-v)) comuneId v }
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
      collections := placePledge col u v :: rest }
  | .acceptPledge u c => do
    let (col, rest) ← pullCollection c s.collections
    let (v, pend') ← splitUser u col.pending
    demand (isResponsabile view signer && col.referente == signer
      && !(decide (stalled s)))
    pure { s with collections :=
      { col with pending := pend', accepted := ⟨u, v⟩ :: col.accepted } :: rest }
  | .refusePledge u c => do
    let (col, rest) ← pullCollection c s.collections
    match splitUser u col.pending with
    | some (v, pend') => do
      demand (isResponsabile view signer && col.referente == signer)
      pure { s with
        conti := bump s.conti (payee view u) v,
        collections := { col with pending := pend' } :: rest }
    | none => do
      -- the buyer takes their own pledge out, which waited for nobody
      let (v, acc') ← splitUser u col.accepted
      demand (isResponsabile view signer && col.referente == signer && signer == u)
      pure { s with
        conti := bump s.conti (payee view u) v,
        collections := { col with accepted := acc' } :: rest }
  | .correctPledge u c v' => do
    let (col, rest) ← pullCollection c s.collections
    match splitUser u col.accepted with
    | some (v, acc') => do
      demand (isResponsabile view signer && col.referente == signer
        && decide (0 ≤ v') && decide (bal s.conti u + (v - v') ≥ 0))
      pure { s with
        conti := bump s.conti (payee view u) (v - v'),
        collections := { col with accepted := ⟨u, v'⟩ :: acc' } :: rest }
    | none => do
      let (v, pend') ← splitUser u col.pending
      demand (signer == u && decide (0 ≤ v') && decide (bal s.conti u + (v - v') ≥ 0))
      pure { s with
        conti := bump s.conti (payee view u) (v - v'),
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
      conti := refundAll s.conti (toPayees view (col.accepted ++ col.pending)),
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
its payee. It reads neither who signs nor what closed the question: the
production root adds both guards, the responsabile and `votedNo`. -/
def denyByClosure (view : KelGroups.GroupView) (s : State) (c : CollId) :
    Option State :=
  match pullLive (.permission c) .negative s.live with
  | none => none
  | some (_, rest) =>
      match pullCollection c s.collections with
      | none => none
      | some (col, cs) =>
          some { s with
            live := rest
            conti := refundAll s.conti (toPayees view (col.accepted ++ col.pending))
            collections := cs }

/-- Can `qid` be opened bound to `target`? A fresh id — neither open nor ever
closed — and, for permission, a present collection. Nobody asks this way to share
out the fund by what was spent: these rules do not know what was spent. -/
def bindable (s : State) (qid : KelGroups.Vote.QuestionId)
    (target : EconomicTarget) : Bool :=
  (KelGroups.Vote.lookupQuestion qid s.votes).isNone
    && !(s.votes.closed.any (fun r => r.questionId == qid))
    && match target with
      | .permission c => s.collections.any (fun col => col.id == c)
      | .backdonation w => decide (0 < w)
      | .sharing _ => false

/-- Whether a closure is the group's answer: the votes reached the threshold,
also where a silent admin stopped counting. A question withdrawn by the one who
asked it, or closed because they left or were removed, is closed without one. -/
def votesDecided : KelGroups.Vote.ClosureCause → Bool
  | .tally | .franchiseChange => true
  | .renounced | .proposerDeparted => false

/-- The group voted no on collection `c`, and the answer is unused: a negative
authorization is held whose question the votes decided. A question taken back by
who asked it, or whose asker went, closes as a no that decides nothing: nobody
dissolves a collection with it. -/
def votedNo (s : State) (c : CollId) : Bool :=
  s.live.any (fun a =>
    decide (a.target = .permission c ∧ a.verdict = .negative)
      && s.votes.closed.any (fun r =>
        decide (r.questionId = a.questionId) && votesDecided r.cause))

/-- Install one minted answer, given whether the votes decided it. A decided one
replaces every unused one about the same thing. One nobody voted on is held only
when nothing is held about the thing, so it never takes an earlier answer back.
An answer already spent is not in the list, so what it did stays done. -/
def supersede (live : List LiveAuth) (m : LiveAuth × Bool) : List LiveAuth :=
  if m.2 || !live.any (fun b => decide (b.target = m.1.target)) then
    live.filter (fun b => decide (b.target ≠ m.1.target)) ++ [m.1]
  else live

/-- The authorizations a vote step mints: one for every question it newly
closed that was opened bound, in the order of the closure log, carrying the
record's own id and verdict and the bound target, and whether the votes decided
it. -/
def mintedBy (s : State) (votes : KelGroups.Vote.VoteState) :
    List (LiveAuth × Bool) :=
  (votes.closed.filter
    (fun r => !(s.votes.closed.any (fun p => p.questionId == r.questionId)))).filterMap
    (fun r => (List.lookup r.questionId s.bindings).map
      (fun target =>
        ({ questionId := r.questionId, target, verdict := r.verdict },
          votesDecided r.cause)))

/-- Install a vote step's payload, minting what `mintedBy` says and dropping the
bindings of questions no longer open. At most one unused authorization about a
thing comes out: that of the last question about it the votes decided, or, when
they decided none, the one already held. -/
def syncAuth (s : State) (votes : KelGroups.Vote.VoteState) : State :=
  { s with
    votes
    bindings := s.bindings.filter
      (fun b => (KelGroups.Vote.lookupQuestion b.1 votes).isSome)
    live := (mintedBy s votes).foldl supersede s.live }

/-- A permission target stands while its collection is present; a share, equal or
by what was spent, always stands. -/
def targetPresent (s : State) : EconomicTarget → Bool
  | .permission c => s.collections.any (fun col => col.id == c)
  | .backdonation _ | .sharing _ => true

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
`voteApply` under the group's own threshold; the three app-decided
constructors spend a closure-derived authorization; every other economic
constructor runs `step`. A question bound to money goes to the admins
together: one addressed to a single person cannot be bound. -/
def appFoldCore (auth : BackdonateAuth) :
    KelGroups.TimelessAppFold State AppEvent StepError :=
  fun threshold signer view s e =>
    let θ := threshold.count
    match e with
    | .openQuestion qid kind => voteApply θ view s signer (.openQuestion qid kind)
    | .cast qid ballot => voteApply θ view s signer (.cast qid ballot)
    | .renounce qid => voteApply θ view s signer (.renounce qid)
    | .openBound qid kind target =>
        if bindable s qid target && decide (kind = .collective) then
          voteApply θ view { s with bindings := (qid, target) :: s.bindings } signer
            (.openQuestion qid kind)
        else .error StepError.rejected
    | .grantPermission c =>
        spendThen (.permission c) .positive s
          (fun s₁ => step view s₁ signer (.grantPermission c) auth)
    | .denyPermission c =>
        if isResponsabile view signer && votedNo s c then ofOption (denyByClosure view s c)
        else .error StepError.rejected
    | .backdonate w =>
        spendThen (.backdonation w) .positive s
          (fun s₁ => step view s₁ signer (.backdonate w) auth)
    | .openPurchase _ | .deposit _ _ | .withdraw _ _ | .transferCassa _ _
    | .donate _ | .pledge _ _ _ | .acceptPledge _ _ | .refusePledge _ _
    | .correctPledge _ _ _ | .closePurchase _ | .failPurchase _ =>
        ofOption (step view s signer e auth)

/-- The integrated app fold: payload or rejection, never a group. -/
def appFold (auth : BackdonateAuth) :
    KelGroups.TimelessAppFold State AppEvent StepError :=
  fun threshold signer view s e =>
    match appFoldCore auth threshold signer view s e with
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
cancelled, every pledge those collections held is refunded to its payee, and
their cash box is charged to the common fund. -/
def windUpAdmin (view : KelGroups.GroupView) (s : State) (key : KelGroups.Key) :
    State :=
  let (rest, ps) := stripCollections key s.collections
  { s with
    conti := bump (refundAll s.conti (toPayees view ps)) comuneId (-(bal s.casse key)),
    casse := bump s.casse key (-(bal s.casse key)),
    collections := rest }

/-- The money consequences of one happening. A state comes back for every one,
whatever the common fund holds.

Money follows the admin *status*, silent or not. A member removed or leaving
who held it is wound up first; then their own account moves to the common fund.
A revoked admin is wound up. An addition, a grant, an admin going silent or
coming back and a change of settings move no money: a returning member finds
what is held under their key. -/
def economicCleanup (change : KelGroups.BaseChange)
    (pre post : KelGroups.GroupView) (s : State) : State :=
  match change with
  | .memberRemoved key =>
      absorbConto
        (if KelGroups.GroupView.hasAdmin key pre then windUpAdmin pre s key else s) key
  | .adminRevoked key =>
      if KelGroups.GroupView.hasAdmin key pre
          && !(KelGroups.GroupView.hasAdmin key post) then windUpAdmin pre s key
      else s
  | .memberAdded _ | .adminGranted _ | .wentSilent _ | .cameBack _
  | .configured => s

/-- Take `key`'s ballots off every open question. -/
def withoutBallots (key : KelGroups.Key) (votes : KelGroups.Vote.VoteState) :
    KelGroups.Vote.VoteState :=
  { votes with
    openQuestions := votes.openQuestions.map fun entry =>
      (entry.1, { entry.2 with
        assents := entry.2.assents.filter (· != key),
        dissents := entry.2.dissents.filter (· != key) }) }

/-- An admin who is silent when they lose the role loses the ballots they had
cast. Those ballots counted until then; this is what was done before a ballot
cast kept counting, and it is left as it was. -/
def quietVotes (key : KelGroups.Key) (pre : KelGroups.GroupView)
    (votes : KelGroups.Vote.VoteState) : KelGroups.Vote.VoteState :=
  if (KelGroups.GroupView.silentAdmins pre).contains key then
    withoutBallots key votes
  else votes

/-- The vote payload one happening leaves to be judged again. -/
def departedVotes (change : KelGroups.BaseChange) (pre : KelGroups.GroupView)
    (votes : KelGroups.Vote.VoteState) : KelGroups.Vote.VoteState :=
  match change with
  | .memberRemoved key =>
      KelGroups.Vote.closeProposerQuestions key (quietVotes key pre votes)
  | .adminRevoked key => quietVotes key pre votes
  | .memberAdded _ | .adminGranted _ | .wentSilent _ | .cameBack _
  | .configured => votes

/-- **The consequences of a happening.** Money first, then the vote
recomputation every happening owes the question set: the questions of a removed
member are closed, and every open question is judged against the views and the
threshold that follow, so a question can close because who votes, or how many
it takes, changed and no ballot was cast.

The recomputation reads `s.votes`, the payload before the change, because
`economicCleanup` never touches the vote payload. Closures of bound questions
mint their authorizations here, exactly as in `voteApply`, and a collection the
cleanup dissolved takes its authorizations with it. -/
def baseHook : KelGroups.BaseHook State :=
  fun change pre post threshold s =>
    let cleaned := economicCleanup change pre post s
    pruneAuth (syncAuth cleaned
      (KelGroups.Vote.sweepClosures threshold.count post
        (departedVotes change pre s.votes)))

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
    (auth : BackdonateAuth) (C : KelGroups.Sovereign.Assumptions) (skew : Nat) :
    KelGroups.Integration State AppEvent StepError where
  name := name
  idOf := KelGroups.Sovereign.idOf C
  skew := skew
  decode := decodeEvent
  initial := State.empty
  appFold := fun _ => appFold auth
  baseHook := baseHook

/-- The sole Reactivegas production step: `none` exactly when the server refuses
the action. What the money rules refuse is recorded and counts for nothing. -/
def apply (name : KelGroups.Sovereign.Ident → KelGroups.Key)
    (auth : BackdonateAuth) (C : KelGroups.Sovereign.Assumptions) (skew : Nat)
    (hosted : KelGroups.Sovereign.Ident → Bool) (now : Nat)
    (gs : KelGroups.GroupState State) (action : KelGroups.Sovereign.Action) :
    Option (KelGroups.GroupState State × KelGroups.Outcome StepError) :=
  KelGroups.admitAction (integration name auth C skew) hosted now gs action

/-- The production step as a writer takes it who does not send what the rules
refuse: nothing unless the action is counted. -/
def written (name : KelGroups.Sovereign.Ident → KelGroups.Key)
    (auth : BackdonateAuth) (C : KelGroups.Sovereign.Assumptions) (skew : Nat)
    (hosted : KelGroups.Sovereign.Ident → Bool) (now : Nat)
    (gs : KelGroups.GroupState State) (action : KelGroups.Sovereign.Action) :
    Option (KelGroups.GroupState State × KelGroups.Outcome StepError) :=
  (apply name auth C skew hosted now gs action).filter fun r =>
    match r.2 with
    | .applied | .changed => true
    | .refused _ | .unreadable => false

theorem written_is_apply {name auth C skew hosted now gs action result}
    (h : written name auth C skew hosted now gs action = some result) :
    apply name auth C skew hosted now gs action = some result :=
  (Option.filter_eq_some_iff.mp h).1

/-- A production history: the empty chain, whose first admitted action can only
be a genesis, then the actions `apply` admits. -/
abbrev ProductionHistory (name : KelGroups.Sovereign.Ident → KelGroups.Key)
    (auth : BackdonateAuth) (C : KelGroups.Sovereign.Assumptions) (skew : Nat) :
    KelGroups.GroupState State → Prop :=
  KelGroups.History (integration name auth C skew)

/-- Probe-only authorization. Not the unruled #47 product policy. -/
def probeAuth : BackdonateAuth := fun _ _ => false

#print axioms appFold
#print axioms apply

end Reactivegas
