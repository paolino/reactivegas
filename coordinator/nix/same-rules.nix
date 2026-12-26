# The page and the program must run the same rules: they are compiled from the
# same modules, and the same questions get the same bytes back from the
# WebAssembly build and from the native one.
{
  pkgs,
  rules,
  native,
  libraries,
  toolchain,
  kelgroups,
}:
pkgs.runCommand "reactivegas-same-rules" { nativeBuildInputs = [ toolchain pkgs.jq ]; } ''
  export HOME=$TMPDIR

  same() { diff "$1" "$2"; }
  find ${toString libraries} -name '*.hi' \
    | grep -oE '/(Reactivegas|KelGroups|Keri)(/[A-Za-z0-9]+)*\.hi$' \
    | sort -u > modules
  same modules ${rules}/modules
  # The comparison can fail: one module less is noticed
  grep -q '/Reactivegas/Money.hi' modules
  grep -v '/Reactivegas/Money.hi' modules > fewer
  if same fewer ${rules}/modules > /dev/null; then
    echo "a missing module went unnoticed" && exit 1
  fi

  n=0
  for q in ${../test/questions}/*.json; do
    ${native}/bin/rules < "$q" > native.json
    wasmtime run ${rules}/rules.wasm < "$q" > page.json
    cmp native.json page.json
    grep -q '"ok"\|"error"' native.json
    n=$((n + 1))
  done
  [ "$n" -ge 5 ]

  # The published values of ML-KEM and the shared copies, as the page runs them
  jq -s '{fips: .[0], copies: .[1]}' \
    ${kelgroups}/test/vectors/ml-kem-768.json ${kelgroups}/test/vectors/copies.json > vectors.json
  wasmtime run ${rules}/vectors.wasm < vectors.json
  # The check can fail: one value altered is noticed
  jq '.fips.keyGen[0].d |= (if startswith("0") then "1" else "0" end) + .[1:]' vectors.json > altered.json
  if wasmtime run ${rules}/vectors.wasm < altered.json > /dev/null 2>&1; then
    echo "an altered value went unnoticed" && exit 1
  fi
  echo "$n questions, $(wc -l < modules) modules" | tee $out
''
