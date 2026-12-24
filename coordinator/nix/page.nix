# The web page: PureScript compiled and bundled, with the rules beside it.
{
  pkgs,
  web,
  rules,
}:
let
  lock = builtins.fromJSON (builtins.readFile (web + "/spago.lock"));
  registry = pkgs.runCommand "page-purescript-packages" { } (
    pkgs.lib.concatStrings (
      pkgs.lib.mapAttrsToList (name: info: ''
        mkdir -p $out/${name}
        tar xzf ${
          pkgs.fetchurl {
            url = "https://packages.registry.purescript.org/${name}/${info.version}.tar.gz";
            hash = info.integrity;
          }
        } -C $out/${name} --strip-components=1
      '') lock.packages
    )
  );
in
pkgs.runCommand "reactivegas-page"
  {
    nativeBuildInputs = [
      pkgs.purs
      pkgs.esbuild
    ];
  }
  ''
    shopt -s globstar
    purs compile ${web}/src/**/*.purs ${registry}/*/src/**/*.purs
    echo 'import { main } from "./output/Main/index.js"; main();' > entry.mjs
    mkdir -p $out
    esbuild --bundle entry.mjs --outfile=$out/index.js --format=esm --minify
    # the words alone, for the browser tests
    esbuild --bundle output/Reactivegas.Languages/index.js --outfile=$out/words.js --format=esm
    cp -r ${web}/static/* ${rules}/rules.wasm $out/
  ''
