# The page and the program must run the same rules: the same questions get the
# same bytes back from the WebAssembly build and from the native one.
{
  pkgs,
  rules,
  native,
  toolchain,
}:
pkgs.runCommand "reactivegas-same-rules" { nativeBuildInputs = [ toolchain ]; } ''
  export HOME=$TMPDIR
  n=0
  for q in ${../test/questions}/*.json; do
    ${native}/bin/rules < "$q" > native.json
    wasmtime run ${rules}/rules.wasm < "$q" > page.json
    cmp native.json page.json
    grep -q '^{"ok"\|^{"detail"\|^{"error"' native.json
    n=$((n + 1))
  done
  [ "$n" -ge 5 ]
  echo "$n questions" > $out
''
