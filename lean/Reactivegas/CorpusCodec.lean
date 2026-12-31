import Reactivegas.Invariants
import Reactivegas.FiniteHistory
import Reactivegas.Fixtures

/-!
# How the corpora spell a production step

A corpus step is one signed payload of a writer who does not send what the rules
refuse, and what it leaves. The JSON instances for the payload, the action, the aggregate and the
membership change live here, beside the corpora that need them; an application
payload is written as the event it encodes.

Signers are written as keys. The naming is the list of keys a corpus declares:
identity `n` has the `n`th of them, counting from one. An action's time is one
second after the last recorded one, so a corpus step needs no clock of its own.
-/

namespace Reactivegas

open KelGroups.Sovereign (Config Ident Mutation Payload concrete)

deriving instance Lean.ToJson, Lean.FromJson for
  KelGroups.Sovereign.ThresholdRule, KelGroups.Sovereign.Config,
  KelGroups.Sovereign.Mutation

instance : Lean.ToJson Payload where
  toJson
    | .genesis settings server => Lean.Json.mkObj
        [("genesis", Lean.toJson settings), ("server", Lean.toJson server)]
    | .add x => Lean.Json.mkObj [("add", Lean.toJson x)]
    | .propose m => Lean.Json.mkObj [("propose", Lean.toJson m)]
    | .approve i => Lean.Json.mkObj [("approve", Lean.toJson i)]
    | .withdraw i => Lean.Json.mkObj [("withdraw", Lean.toJson i)]
    | .leave => Lean.Json.str "leave"
    | .present => Lean.Json.str "present"
    | .come to key => Lean.Json.mkObj
        [("come", Lean.toJson to), ("server", Lean.toJson key)]
    | .vouch at_ print => Lean.Json.mkObj
        [("vouch", Lean.toJson at_), ("print", Lean.toJson print)]
    | .app data =>
        match decodeEvent data with
        | some event => Lean.Json.mkObj [("app", Lean.toJson event)]
        | none => Lean.Json.mkObj [("data", Lean.toJson data)]

instance : Lean.FromJson Payload where
  fromJson? j :=
    match j with
    | .str "leave" => .ok .leave
    | .str "present" => .ok .present
    | _ =>
        match j.getObjValAs? Config "genesis", j.getObjValAs? Nat "add",
            j.getObjValAs? Mutation "propose", j.getObjValAs? Nat "approve",
            j.getObjValAs? Nat "data", j.getObjValAs? AppEvent "app" with
        | .ok settings, _, _, _, _, _ =>
            (j.getObjValAs? Nat "server").map (.genesis settings)
        | _, .ok x, _, _, _, _ => .ok (.add x)
        | _, _, .ok m, _, _, _ => .ok (.propose m)
        | _, _, _, .ok i, _, _ => .ok (.approve i)
        | _, _, _, _, .ok data, _ => .ok (.app data)
        | _, _, _, _, _, .ok event => .ok (.app (encodeEvent event))
        | _, _, _, _, _, _ =>
            match j.getObjValAs? Nat "come" with
            | .ok to => (j.getObjValAs? Nat "server").map (.come to)
            | .error _ =>
                match j.getObjValAs? Nat "withdraw" with
                | .ok i => .ok (.withdraw i)
                | .error _ =>
                    match j.getObjValAs? Nat "vouch" with
                    | .ok at_ => (j.getObjValAs? Nat "print").map (.vouch at_)
                    | .error _ => .error s!"unknown payload {j.compress}"

deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Sovereign.Action
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.GroupState
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.BaseChange

/-- The identity named with a key. -/
def identityOf (keys : List KelGroups.Key) (key : KelGroups.Key) : Ident :=
  keys.idxOf key + 1

/-- The action a signed payload of a corpus makes on a state, one second after
the last recorded action. `Fixtures.approveNewest` approves the newest open
proposal. -/
def corpusAction (keys : List KelGroups.Key) (gs : KelGroups.GroupState State)
    (signer : KelGroups.Key) (event : Payload) : KelGroups.Sovereign.Action :=
  Fixtures.actionOf (Fixtures.names keys) gs (identityOf keys signer) event

/-- What a signed payload of a corpus leaves: the aggregate, whether it was
sent, and the changes it brought. The server's
clock reads the action's own time, and every identity is hosted. -/
def corpusStep (keys : List KelGroups.Key) (gs : KelGroups.GroupState State)
    (signer : KelGroups.Key) (event : Payload) :
    KelGroups.GroupState State × Bool × List KelGroups.BaseChange :=
  let action := corpusAction keys gs signer event
  let result := stepResult (Fixtures.names keys) probeAuth concrete Fixtures.skew
    Fixtures.hosted action.time gs action
  if result.2.1 then result else (gs, false, [])

/-- A stored corpus step as the finite-history validator reads it: the action the
signed payload makes on the state before it, and what was stored for it. -/
def corpusHistoryStep (keys : List KelGroups.Key)
    (prior : KelGroups.GroupState State) (signer : KelGroups.Key)
    (event : Payload) (accepted : Bool) (state : KelGroups.GroupState State)
    (changes : List KelGroups.BaseChange) : HistoryStep :=
  let action := corpusAction keys prior signer event
  { action, hosted := true, now := action.time, accepted, state, changes }

/-- Whether a stored corpus step says of `Reactivegas.written` what it does. The
judge is the validator, which reads that step itself and not
`corpusStep`, the function the step was recorded with. -/
def corpusJudge (keys : List KelGroups.Key)
    (prior : KelGroups.GroupState State) (step : HistoryStep) : Bool :=
  (writerStepRefusal (Fixtures.names keys) probeAuth concrete Fixtures.skew 0 prior
    step).isNone

/-! ## The spelling of a payload

A replay decodes what the same instances encoded, so the spelling is stated
here and not left to the round trip. -/

#guard (Lean.toJson ([.leave, .present, .add 1, .propose (.remove 2),
    .approve 3] : List Payload)).compress ==
  "[\"leave\",\"present\",{\"add\":1},{\"propose\":{\"remove\":{\"x\":2}}},{\"approve\":3}]"

#guard (Lean.toJson (Payload.vouch 5 6)).compress == "{\"print\":6,\"vouch\":5}"

#guard (Lean.fromJson? (Lean.toJson (Payload.vouch 5 6))).toOption ==
  some (Payload.vouch 5 6)

#guard (Lean.toJson (Fixtures.app (.deposit "bob" 40))).compress ==
  "{\"app\":{\"deposit\":{\"user\":\"bob\",\"v\":40}}}"

#guard (Lean.toJson (KelGroups.BaseChange.memberRemoved "bob")).compress ==
  "{\"memberRemoved\":{\"key\":\"bob\"}}"

end Reactivegas
