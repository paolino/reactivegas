# The web page: PureScript compiled and bundled, with the rules beside it.
{
  pkgs,
  web,
  rules,
  help,
  offerSkill,
  assistantSkill,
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
  compile = ''
    shopt -s globstar
    purs compile ${web}/src/**/*.purs ${registry}/*/src/**/*.purs
  '';
  # What the page's modules promise where no browser is needed to see it
  units =
    pkgs.runCommand "reactivegas-page-units"
      {
        nativeBuildInputs = [
          pkgs.purs
          pkgs.nodejs
        ];
      }
      ''
        ${compile}
        node ${web}/unit/invitation.mjs output
        node ${web}/unit/first-purchase.mjs output
        node ${web}/unit/names.mjs output ${../test/names.json}
        node ${web}/unit/paying.mjs output
        node ${web}/unit/period.mjs output
        node ${web}/unit/reader.mjs output
        node ${web}/unit/days.mjs output
        node ${web}/unit/rules.mjs output
        node ${web}/unit/silence.mjs output
        node ${web}/unit/alerts.mjs output
        node ${web}/unit/assistant.mjs output
        node ${web}/unit/asking.mjs output
        node ${web}/unit/words.mjs output
        node ${web}/unit/contacts.mjs output
        node ${web}/unit/reads.mjs ${../program/Reactivegas/Reads.hs}
        touch $out
      '';
in
pkgs.runCommand "reactivegas-page"
  {
    nativeBuildInputs = [
      pkgs.purs
      pkgs.esbuild
    ];
    passthru = { inherit units; };
  }
  ''
    ${compile}
    echo 'import { main } from "./output/Main/index.js"; main();' > entry.mjs
    mkdir -p $out
    esbuild --bundle entry.mjs --outfile=$out/index.js --format=esm --minify
    # the words alone, for the browser tests
    esbuild --bundle output/Reactivegas.Languages/index.js --outfile=$out/words.js --format=esm
    cp -r ${web}/static/* ${rules}/rules.wasm $out/
    mkdir -p $out/help
    cp ${help}/*.json $out/help/
    # what to tell an AI that reads a price list, or prepares an order, is the skill,
    # without its heading
    awk 'f>=2{if(n++||$0!="")print} /^---$/{f++}' ${offerSkill} > $out/offer-for-ai.txt
    awk 'f>=2{if(n++||$0!="")print} /^---$/{f++}' ${assistantSkill} > $out/assistant.txt
    # the page names the files it goes with: a browser keeps those of one release,
    # and the rules answer no page of another
    substituteInPlace $out/index.html $out/rules.js --replace-fail unreleased \
      "$(cd $out && find . -type f | sort | xargs sha256sum | sha256sum | cut -c1-20)"
    # what the server sends in their place: a phone on a slow line gives up on more
    chmod -R u+w $out
    (cd $out && gzip -9 -n -k index.js rules.js rules.wasm style.css offer-for-ai.txt assistant.txt words/*.txt help/*.json)
  ''
