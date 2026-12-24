import Lean
import Reactivegas.VoteCorpus
import Reactivegas.Digest

/-!
# Replay context for the vote corpora

A side file beside the corpora names what a replayer cannot read from them.

* **Authority.** The voting threshold is a setting of the group, written in the
  founding action of each corpus; the side file says nothing about it.
* **What it binds.** The bytes of each corpus, by digest, and the backdonate
  authorization the corpora were produced under. `label`, `source` and
  `generatedFrom` are provenance with no operative force: nothing here
  resolves them.
* **Two outcomes short of success.** A *pre-replay refusal* is found before any
  step runs (schema, version, corpus digest, authorization semantics, a founding
  threshold that is not a rule a group can have, a corpus that does not decode).
  A *conformance mismatch* is a step that disagrees.
* **Source inputs.** `sourceInputDigest` binds the side file to the bytes of the
  files generation actually reads: pins and every `.lean` file in the exporter's
  import closure, never `lean/corpus/**`.
-/

namespace Reactivegas

open Lean (Json)

/-! ## Pre-replay validation -/

/-- A pre-replay refusal: the rule names broken, and a detail. A plain pair, so
it is not a refusal vocabulary of the mutant ledger's census. -/
abbrev ContextRefusal := List String × String

def refuse {α : Type} (rules : List String) (detail : String) : Except ContextRefusal α :=
  .error (rules, detail)

/-- `e` succeeded with exactly `a`. -/
def okEq {α : Type} [BEq α] (e : Except String α) (a : α) : Bool :=
  match e with
  | .ok x => x == a
  | .error _ => false

/-- The pre-replay checks: the side file covers these corpus bytes, under an
authorization this replayer implements. -/
def parseContext (corpusBytes sidecarBytes : String) : Except ContextRefusal Unit := do
  let j ← (Json.parse sidecarBytes).mapError (fun e => (["malformed"], e))
  unless okEq (j.getObjValAs? String "schema") "reactivegas.replay-context" do
    refuse ["schema"] "unrecognised schema"
  unless okEq (j.getObjValAs? Nat "version") 2 do refuse ["version"] "unrecognised version"
  let corpora ← ((j.getObjVal? "corpora").bind Json.getArr?).mapError
    (fun e => (["malformed"], e))
  let want := Digest.sha256 corpusBytes.toUTF8
  unless corpora.any (fun c => okEq (c.getObjValAs? String "contentSha256") want) do
    refuse ["digest"] "no corpora entry has the SHA-256 of these corpus bytes"
  let semantics := (do
    let b ← (← j.getObjVal? "policies").getObjVal? "backdonateAuth"
    b.getObjValAs? String "semantics")
  unless okEq semantics "always-refuse" do
    refuse ["semantics"] "an authorization semantics token this replayer does not implement"

/-- The founding action of the corpus sets a threshold the group rules know and
accept. It is read from the bytes, so that an unknown rule is named as such. -/
def checkFoundingRule (corpusBytes : String) : Except ContextRefusal Unit := do
  let j ← (Json.parse corpusBytes).mapError (fun e => (["corpus"], e))
  let steps ← ((j.getObjVal? "steps").bind Json.getArr?).mapError
    (fun e => (["corpus"], e))
  let founding := do
    let some first := steps[0]? | .error "no step"
    let settings ← (← first.getObjVal? "event").getObjVal? "genesis"
    settings.getObjVal? "threshold"
  let .ok threshold := founding
    | refuse ["founding-rule"] "the first step does not found a group with a threshold"
  match Lean.fromJson? (α := KelGroups.Sovereign.ThresholdRule) threshold with
  | .ok rule =>
      unless rule.valid do
        refuse ["founding-rule"]
          s!"the founding threshold {threshold.compress} is not a rule a group can have"
  | .error _ =>
      refuse ["founding-rule"]
        s!"the founding threshold {threshold.compress} is not a known rule written with whole numbers"

/-! ## Replay -/

inductive ReplayOutcome where
  | ok (steps : Nat)
  | refusal (rules : List String) (detail : String)
  | mismatch (step : Nat) (field : String)

def firstDiff (got stored : VoteTraceStep) : String :=
  if got.accepted != stored.accepted then "accepted"
  else if got.voteError != stored.voteError then "voteError"
  else if got.changes != stored.changes then "changes"
  else if got.state != stored.state then "state"
  else "event"

/-- Recompute each stored step from the stored predecessor. -/
def replaySteps (gs : KelGroups.GroupState State) (i : Nat) :
    List VoteTraceStep → ReplayOutcome
  | [] => .ok i
  | stored :: rest =>
      let got := snapshotVoteStep gs stored.signer stored.event
      if got != stored then .mismatch i (firstDiff got stored)
      else replaySteps got.state (i + 1) rest

/-- Replay a corpus under its side file. The context and the founding rule are
checked first. -/
def replayVoteCorpus (corpusBytes sidecarBytes : String) : ReplayOutcome :=
  match parseContext corpusBytes sidecarBytes >>= fun _ =>
      checkFoundingRule corpusBytes with
  | .error r => .refusal r.1 r.2
  | .ok () =>
    match decodeVoteFile corpusBytes with
    | .error e => .refusal ["corpus"] e
    | .ok (initial, steps) => replaySteps initial 0 steps

/-! ## Generation: the side file and its source digest -/

/-- Import lines of a Lean source: `import <Module>` at the start of a line. -/
def importsOf (text : String) : List String :=
  (text.splitOn "\n").filterMap (fun line =>
    if line.startsWith "import" then
      let rest := line.drop 6
      if rest.isEmpty || !rest.front.isWhitespace then none
      else
        let name := rest.trimLeft.takeWhile (fun c => c.isAlphanum || c == '_' || c == '.')
        if name.isEmpty then none else some name
    else none)

/-- The source-input projection: the pins and the `.lean` file of every module
of this package in the transitive import closure of the exporter (the exporter
included). `Init`, `Lean` and `Std` are pinned by the toolchain, `KelGroups`
and `KERI` by the manifest; both are excluded. Repository-relative, sorted
bytewise. -/
def sourceProjection (root : String) : IO (List String) := do
  let mut todo := ["Reactivegas.CorpusExport"]
  let mut seen : List String := []
  let mut files : List String := []
  while !todo.isEmpty do
    let m := todo.head!
    todo := todo.tail
    if seen.contains m then continue
    seen := m :: seen
    let top := (m.splitOn ".").head!
    if ["Init", "Lean", "Std", "KelGroups", "KERI"].contains top then continue
    let f := "lean/" ++ m.replace "." "/" ++ ".lean"
    unless ← System.FilePath.pathExists (root ++ "/" ++ f) do
      throw (IO.userError s!"projection: module {m} has no file {f}")
    files := f :: files
    todo := todo ++ importsOf (← IO.FS.readFile (root ++ "/" ++ f))
  let all := files ++ ["lean/lakefile.lean", "lean/lean-toolchain", "lean/lake-manifest.json"]
  return (all.eraseDups.toArray.qsort (· < ·)).toList

/-- SHA-256 of the records `<path> 0x00 <hex SHA-256 of the file> 0x0A`, one per
projected path in order, read from the working tree under `root`. -/
def sourceInputDigest (root : String) : IO String := do
  let mut buf := ByteArray.empty
  for p in ← sourceProjection root do
    let bytes ← IO.FS.readBinFile (root ++ "/" ++ p)
    buf := buf ++ p.toUTF8 ++ ByteArray.mk #[0] ++ (Digest.sha256 bytes).toUTF8 ++ ByteArray.mk #[10]
  return Digest.sha256 buf

/-- Provenance only: where a declaration lives and the Git blob id of that file. -/
def sourceRecord (root declaration path : String) : IO Json := do
  let bytes ← IO.FS.readBinFile (root ++ "/" ++ path)
  return Json.mkObj
    [ ("declaration", Json.str declaration), ("path", Json.str path)
    , ("gitBlobOid", Json.str (Digest.gitBlobOid bytes)) ]

/-- The exact bytes of `lean/corpus/vote.context.json` for the corpora, each
named by its path under `lean/`. -/
def contextBytes (root : String) (corpora : List (String × String)) :
    IO String := do
  let authSource ← sourceRecord root "Reactivegas.probeAuth" "lean/Reactivegas/Step.lean"
  let digest ← sourceInputDigest root
  let entries := corpora.map (fun (path, bytes) => Json.mkObj
    [ ("path", Json.str path)
    , ("contentSha256", Json.str (Digest.sha256 bytes.toUTF8)) ])
  let j := Json.mkObj
    [ ("schema", Json.str "reactivegas.replay-context")
    , ("version", Lean.toJson (2 : Nat))
    , ("corpora", Json.arr entries.toArray)
    , ("policies", Json.mkObj
        [ ("backdonateAuth", Json.mkObj
            [ ("semantics", Json.str "always-refuse")
            , ("label", Json.str "probeAuth")
            , ("source", authSource) ]) ])
    , ("generatedFrom", Json.mkObj
        [ ("sourceInputDigest", Json.str digest)
        , ("exporter", Json.str "Reactivegas.CorpusExport") ]) ]
  return j.compress ++ "\n"

end Reactivegas
