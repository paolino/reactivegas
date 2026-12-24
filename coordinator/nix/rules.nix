# The rules compiled to WebAssembly. Every dependency is fetched by its own
# hash from wasm-packages.json, so the build needs no package index and
# gives the same result on every machine.
{
  pkgs,
  toolchain,
  kelgroups,
  keri-hs,
  ram,
}:
let
  inherit (pkgs) lib;
  packages = lib.importJSON ./wasm-packages.json;
  tarball =
    {
      name,
      version,
      sha256,
    }:
    pkgs.fetchurl {
      url = "https://hackage.haskell.org/package/${name}-${version}/${name}-${version}.tar.gz";
      inherit sha256;
    };
  # Only the part of the package file up to the first line matching `end`:
  # the servers and tools of these packages are not for a web page
  source = name: version: end: src: ''
    mkdir ${name}-${version}
    cp -r ${src}/. ${name}-${version}
    chmod -R u+w ${name}-${version}
    sed -i "/${end}/,\$d" ${name}-${version}/${name}.cabal
    tar czf $out/${name}-${version}.tar.gz ${name}-${version}
  '';
  # A package folder of its own: nothing outside it can be used
  available = pkgs.runCommand "rules-wasm-packages" { } ''
    mkdir -p $out
    ${lib.concatMapStrings (p: "cp ${tarball p} $out/${p.name}-${p.version}.tar.gz\n") packages}
    ${source "kelgroups" "0.1.0.0" "^library$" kelgroups}
    ${source "keri-hs" "0.1.0.0" "^executable" keri-hs}
    ${source "ram" "0.22.0" "^test-suite" ram}
  '';
in
pkgs.stdenvNoCC.mkDerivation {
  name = "reactivegas-rules-wasm";
  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../cabal-wasm.project
      ../reactivegas-coordinator.cabal
      ../src
      ../page
    ];
  };
  nativeBuildInputs = [ toolchain ];
  buildPhase = ''
    export HOME=$TMPDIR/home CABAL_DIR=$TMPDIR/cabal
    mkdir -p $HOME $CABAL_DIR
    cp -rL ${available} packages
    chmod -R u+w packages
    printf 'shared: True\nrepository pinned\n  url: file+noindex://%s\n' "$PWD/packages" \
      > $CABAL_DIR/config
    export CABAL_CONFIG=$CABAL_DIR/config
    sed -e '/^index-state/d' \
        -e '/^allow-newer/,/^$/d' \
        -e '/^source-repository-package/,/^$/d' \
        cabal-wasm.project > cabal-offline.project
    # Every version is already fixed by the package folder
    printf '\nallow-newer: all\n' >> cabal-offline.project
    wasm32-wasi-cabal --project-file=cabal-offline.project build exe:rules
  '';
  installPhase = ''
    mkdir -p $out
    wasm-opt -Oz --strip-debug \
      "$(wasm32-wasi-cabal --project-file=cabal-offline.project list-bin exe:rules)" \
      -o $out/rules.wasm
  '';
}
