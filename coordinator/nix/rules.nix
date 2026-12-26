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

  # Both builds happen in the same place, so that the second finds what the
  # first compiled. The version of this package itself does not matter to them.
  prepare = ''
    export HOME=$NIX_BUILD_TOP/home CABAL_DIR=$NIX_BUILD_TOP/cabal
    export CABAL_CONFIG=$CABAL_DIR/config
    mkdir -p $HOME
    cp -rL ${available} $NIX_BUILD_TOP/packages
    chmod -R u+w $NIX_BUILD_TOP/packages
    sed -i -E 's/^(version: +).*/\12021.0.0.0/' reactivegas-coordinator.cabal
    sed -e '/^index-state/d' \
        -e '/^allow-newer/,/^$/d' \
        -e '/^source-repository-package/,/^$/d' \
        cabal-wasm.project > cabal-offline.project
    # Every version is already fixed by the package folder
    printf '\nallow-newer: all\n' >> cabal-offline.project
  '';
  cabal = "wasm32-wasi-cabal --project-file=cabal-offline.project";

  dependencies = pkgs.stdenvNoCC.mkDerivation {
    name = "reactivegas-rules-wasm-dependencies";
    # The commands and the interface of the package, without its code
    src = pkgs.runCommand "rules-wasm-interface" { } ''
      mkdir -p $out
      sed -E 's/^(version: +).*/\12021.0.0.0/' \
        ${../reactivegas-coordinator.cabal} > $out/reactivegas-coordinator.cabal
      cp ${../cabal-wasm.project} $out/cabal-wasm.project
    '';
    nativeBuildInputs = [ toolchain ];
    buildPhase = ''
      ${prepare}
      mkdir -p $CABAL_DIR
      printf 'shared: True\nrepository pinned\n  url: file+noindex://%s\n' \
        "$NIX_BUILD_TOP/packages" > $CABAL_DIR/config
      ${cabal} build --only-dependencies lib:reactivegas-coordinator
    '';
    installPhase = "tar cf $out -C $NIX_BUILD_TOP cabal";
    dontFixup = true;
  };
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
    ${prepare}
    tar xf ${dependencies} -C $NIX_BUILD_TOP
    ${cabal} build exe:rules exe:vectors
  '';
  installPhase = ''
    mkdir -p $out
    wasm-opt -Oz --strip-debug "$(${cabal} list-bin exe:rules)" -o $out/rules.wasm
    cp "$(${cabal} list-bin exe:vectors)" $out/vectors.wasm
    # The modules compiled for the page, to compare with the program's
    find dist-newstyle $CABAL_DIR/store -name '*.hi' \
      | grep -oE '/(Reactivegas|KelGroups|Keri)(/[A-Za-z0-9]+)*\.hi$' \
      | sort -u > $out/modules
  '';
}
