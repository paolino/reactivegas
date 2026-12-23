import Reactivegas.Invariants
import Reactivegas.FiniteHistory
import Reactivegas.Fixtures

/-!
# How the corpora spell a production step

A corpus step is one signed payload given to `Reactivegas.apply` and what it
leaves. The JSON instances for the payload, the action, the aggregate and the
membership change live here, beside the corpora that need them; an application
payload is written as the event it encodes.

Signers are written as keys. The naming is the list of keys a corpus declares:
identity `n` has the `n`th of them, counting from one.
-/

namespace Reactivegas

open KelGroups.Sovereign (Ident Payload concrete)

instance : Lean.ToJson Payload where
  toJson
    | .genesis => Lean.Json.str "genesis"
    | .leave => Lean.Json.str "leave"
    | .add x => Lean.Json.mkObj [("add", Lean.toJson x)]
    | .remove x => Lean.Json.mkObj [("remove", Lean.toJson x)]
    | .grant x => Lean.Json.mkObj [("grant", Lean.toJson x)]
    | .revoke x => Lean.Json.mkObj [("revoke", Lean.toJson x)]
    | .app data =>
        match decodeEvent data with
        | some event => Lean.Json.mkObj [("app", Lean.toJson event)]
        | none => Lean.Json.mkObj [("data", Lean.toJson data)]

instance : Lean.FromJson Payload where
  fromJson? j :=
    match j with
    | .str "genesis" => .ok .genesis
    | .str "leave" => .ok .leave
    | _ =>
        let field (name : String) := j.getObjValAs? Nat name
        match field "add", field "remove", field "grant", field "revoke",
            field "data", j.getObjValAs? AppEvent "app" with
        | .ok x, _, _, _, _, _ => .ok (.add x)
        | _, .ok x, _, _, _, _ => .ok (.remove x)
        | _, _, .ok x, _, _, _ => .ok (.grant x)
        | _, _, _, .ok x, _, _ => .ok (.revoke x)
        | _, _, _, _, .ok data, _ => .ok (.app data)
        | _, _, _, _, _, .ok event => .ok (.app (encodeEvent event))
        | _, _, _, _, _, _ => .error s!"unknown payload {j.compress}"

deriving instance Lean.ToJson, Lean.FromJson for KelGroups.Sovereign.Action
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.GroupState
deriving instance Lean.ToJson, Lean.FromJson for KelGroups.BaseChange

/-- The identity named with a key. -/
def identityOf (keys : List KelGroups.Key) (key : KelGroups.Key) : Ident :=
  keys.idxOf key + 1

/-- What the production step leaves for a signed payload of a corpus: the
aggregate, whether it was accepted, and the membership change. -/
def corpusStep (keys : List KelGroups.Key) (θ : KelGroups.Vote.Threshold)
    (gs : KelGroups.GroupState State) (signer : KelGroups.Key) (event : Payload) :
    KelGroups.GroupState State × Bool × Option KelGroups.BaseChange :=
  stepResult (Fixtures.names keys) θ probeAuth concrete Fixtures.hosted gs
    (Fixtures.actionOf (identityOf keys signer) event)

/-- A stored corpus step as the finite-history validator reads it: the action the
signed payload makes, and what was stored for it. Every identity is hosted. -/
def corpusHistoryStep (keys : List KelGroups.Key) (signer : KelGroups.Key)
    (event : Payload) (accepted : Bool) (state : KelGroups.GroupState State)
    (change : Option KelGroups.BaseChange) : HistoryStep :=
  { action := Fixtures.actionOf (identityOf keys signer) event, hosted := true
    accepted, state, change }

/-- Whether a stored corpus step says of `Reactivegas.apply` what it does. The
judge is the validator, which reads the production step itself and not
`corpusStep`, the function the step was recorded with. -/
def corpusJudge (keys : List KelGroups.Key) (θ : KelGroups.Vote.Threshold)
    (prior : KelGroups.GroupState State) (step : HistoryStep) : Bool :=
  (stepRefusal (Fixtures.names keys) θ probeAuth concrete 0 prior step).isNone

/-! ## The spelling of a payload

A replay decodes what the same instances encoded, so the spelling is stated
here and not left to the round trip. -/

#guard (Lean.toJson ([.genesis, .leave, .add 1, .remove 2, .grant 3, .revoke 4] :
    List Payload)).compress ==
  "[\"genesis\",\"leave\",{\"add\":1},{\"remove\":2},{\"grant\":3},{\"revoke\":4}]"

#guard (Lean.toJson (Fixtures.app (.deposit "bob" 40))).compress ==
  "{\"app\":{\"deposit\":{\"user\":\"bob\",\"v\":40}}}"

#guard (Lean.toJson (KelGroups.BaseChange.memberRemoved "bob")).compress ==
  "{\"memberRemoved\":{\"key\":\"bob\"}}"

end Reactivegas
