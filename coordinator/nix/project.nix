# The program and its tests, built by haskell.nix.
{
  pkgs,
  kelgroups,
  keri-hs,
}:
let
  inherit (pkgs) lib;
  # mlkem 0.2.4.0, which kelgroups needs, is newer than the tools are
  indexState = "2026-12-20T00:00:00Z";
  tool = {
    index-state = "2026-02-01T00:00:00Z";
  };
  project = pkgs.haskell-nix.cabalProject' {
    src = lib.fileset.toSource {
      root = ../.;
      fileset = lib.fileset.unions [
        ../app
        ../cabal.project
        ../page
        ../program
        ../reactivegas-coordinator.cabal
        ../src
        ../test
      ];
    };
    compiler-nix-name = "ghc984";
    index-state = indexState;
    cabalProjectLocal = ''
      packages:
        ${kelgroups}
        ${keri-hs}
    '';
    # A journey puts the clock forward
    modules = [
      {
        packages.reactivegas-coordinator.components.tests.journey.build-tools = [ pkgs.libfaketime ];
      }
    ];
    shell = {
      withHoogle = false;
      tools = {
        cabal = tool;
        cabal-fmt = tool;
        fourmolu = tool;
        hlint = tool;
      };
      buildInputs = with pkgs; [
        esbuild
        just
        libfaketime
        nixfmt-classic
        nodejs_20
        purs
        purs-tidy-bin.purs-tidy-0_10_0
        shellcheck
        spago-unstable
      ];
      shellHook = ''
        if [ -f reactivegas-coordinator.cabal ]; then
          printf 'packages:\n  ${kelgroups}\n  ${keri-hs}\n\npackage reactivegas-coordinator\n  tests: True\n' > cabal.project.local
        fi
      '';
    };
  };
  parts = project.hsPkgs.reactivegas-coordinator.components;
  library = package: package.components.library;
in
{
  # What the page and the program must have in common
  libraries = [
    (library project.hsPkgs.reactivegas-coordinator)
    project.hsPkgs.kelgroups.components.sublibs.pure
    (library project.hsPkgs.keri-hs)
  ];

  inherit (project) shell;
  rules = parts.exes.rules;
  program = parts.exes.reactivegas;
  money = project.hsPkgs.reactivegas-coordinator.checks.money;
  member = project.hsPkgs.reactivegas-coordinator.checks.member;
  journey = project.hsPkgs.reactivegas-coordinator.checks.journey;
  help = project.hsPkgs.reactivegas-coordinator.checks.help;
}
