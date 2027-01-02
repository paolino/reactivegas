{
  description = "Reactivegas: the money of a buying group on kelgroups";

  nixConfig = {
    extra-substituters = [ "https://cache.iog.io" ];
    extra-trusted-public-keys = [
      "cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA="
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
    ];
  };

  inputs = {
    # The same haskell.nix as kelgroups, so that both share the compiler
    haskellNix.url = "github:input-output-hk/haskell.nix/137df92446931c5206d6ab88f154009bb21666c3";
    nixpkgs.follows = "haskellNix/nixpkgs-unstable";
    purescript-overlay = {
      url = "github:thomashoneyman/purescript-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    ghc-wasm-meta.url = "github:haskell-wasm/ghc-wasm-meta/60098a5076557e327b326a1a3ba3b5fb4fec1e49";
    kelgroups = {
      url = "github:paolino/kelgroups/084b51d77e58fd515675ba1e515076ec7c299593";
      flake = false;
    };
    keri-hs = {
      url = "github:paolino/keri-hs/4cfe8ad8b06411ccececb0f578529292b20bbcb5";
      flake = false;
    };
    ram = {
      url = "github:paolino/ram/e6d863d240246e0a1af3dd12cff7047f696f81ea";
      flake = false;
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      haskellNix,
      purescript-overlay,
      ghc-wasm-meta,
      ...
    }@inputs:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs {
        inherit system;
        inherit (haskellNix) config;
        overlays = [
          haskellNix.overlay
          purescript-overlay.overlays.default
        ];
      };
      project = import ./nix/project.nix {
        inherit pkgs;
        inherit (inputs) kelgroups keri-hs;
      };
      rules = import ./nix/rules.nix {
        inherit pkgs;
        inherit (inputs) kelgroups keri-hs ram;
        toolchain = ghc-wasm-meta.packages.${system}.all_9_12;
      };
      help = import ./nix/help.nix {
        inherit pkgs;
        docs = ../docs;
      };
      page = import ./nix/page.nix {
        inherit pkgs rules help;
        web = ../web;
        offerSkill = ../skills/reactivegas-offer/SKILL.md;
        assistantSkill = ../skills/reactivegas-assistant/SKILL.md;
      };
      journeys = {
        inherit pkgs;
        inherit (release) reactivegas;
        journey = ../web/test/journey.js;
        asking = ../web/test/asking.js;
        managing = ../web/test/managing.js;
        oneself = ../web/test/oneself.js;
        finishing = ../web/test/finishing.js;
        offers = ../web/test/offers.js;
        loader = ../web/src/Reactivegas/Rules.js;
        languages = ../web/test/languages.js;
        people = ../web/test/people.js;
            moving = ../web/test/moving.js;
            newcomer = ../web/test/newcomer.js;
            told = ../web/test/told.js;
            decides = ../web/test/decides.js;
            typing = ../web/test/typing.js;
            room = ../web/test/room.js;
            adopting = ../web/test/adopting.js;
            returning = ../web/test/returning.js;
            closing = ../web/test/closing.js;
            large = ../web/test/large.js;
            quicker = ../web/test/quicker.js;
            arriving = ../web/test/arriving.js;
            late = ../web/test/late.js;
            parts = ../web/test/parts.js;
            inviting = ../web/test/inviting.js;
            helping = ../web/test/helping.js;
            talking = ../web/test/talking.js;
            opinions = ../web/test/opinions.js;
            telling = ../web/test/telling.js;
        waiting = ../web/test/waiting.js;
        moved = ../web/test/moved.js;
        changing = ../web/test/changing.js;
        supply = ../web/test/supply.js;
        naming = ../web/test/naming.js;
        elsewhere = ../web/test/elsewhere.js;
        gone = ../web/test/gone.js;
        leaving = ../web/test/leaving.js;
        asked = ../web/test/asked.js;
        released = ../web/test/released.js;
        older = ../web/test/older.js;
        newer = ../web/test/newer.js;
        sweep = ../web/test/sweep.js;
        carrying = ../web/test/carrying.js;
        firststeps = ../web/test/firststeps.js;
        locked = ../web/test/locked.js;
      };
      browser-journey = import ./nix/browser-journey.nix journeys;
      # The same journeys with Firefox and WebKit at hand, to run by hand before
      # a release: ENGINE=firefox nix run .#browser-journey-engines
      browser-journey-engines = import ./nix/browser-journey.nix
        (journeys // { browsers = pkgs.playwright-driver.browsers; });
      release = import ./nix/release.nix {
        inherit pkgs page;
        inherit (project) program;
        version = (builtins.fromJSON (builtins.readFile ../.release-please-manifest.json)).".";
        commit = self.rev or self.dirtyRev or "unknown";
      };
    in
    {
      packages.${system} = {
        inherit rules page help browser-journey browser-journey-engines;
        inherit (release) reactivegas bundle;
        default = release.reactivegas;
      };
      checks.${system} = {
        inherit (project)
          money
          member
          help
          journey
          ;
        page-units = page.units;
        # every command line the guides show is one the program reads
        usage-commands =
          pkgs.runCommand "reactivegas-usage-commands"
            { nativeBuildInputs = [ project.program ]; }
            ''
              bash ${../scripts/check-usage-commands} --self-test
              bash ${../scripts/check-usage-commands} ${../docs}
              touch $out
            '';
        same-rules = import ./nix/same-rules.nix {
          inherit pkgs rules;
          native = project.rules;
          inherit (project) libraries;
          inherit (inputs) kelgroups;
          toolchain = ghc-wasm-meta.packages.${system}.all_9_12;
        };
      };
      devShells.${system}.default = project.shell;
    };
}
