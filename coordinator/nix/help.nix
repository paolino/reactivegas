# The documentation as pages of the page itself: one file for each language, in
# the order they are read, drawn with the page's own style. The site and the page
# say the same thing, because both are made from docs/.
{ pkgs, docs }:
let
  pages = [
    "index"
    "guide/first-purchase"
    "guide/start-a-group"
    "guide/the-page"
    "guide/assistant"
    "guide/news"
    "guide/buying"
    "guide/running-a-purchase"
    "guide/producers"
    "guide/money"
    "guide/identity"
    "guide/decisions"
    "guide/leaving"
    "guide/when-refused"
    "guide/words"
    "guide/server"
    "installation"
    "usage"
    "help"
  ];
in
pkgs.runCommand "reactivegas-help"
  {
    nativeBuildInputs = [
      pkgs.pandoc
      pkgs.mermaid-cli
      pkgs.nodejs
      pkgs.perl
    ];
    FONTCONFIG_FILE = pkgs.makeFontsConf { fontDirectories = [ pkgs.dejavu_fonts ]; };
    LANG = "C.UTF-8";
    PAGES = pkgs.lib.concatStringsSep " " pages;
  }
  ''
    export HOME=$TMPDIR
    mkdir -p $out
    echo '{"args":["--no-sandbox"]}' > browser.json
    echo '{"theme":"neutral","fontFamily":"system-ui, sans-serif","handDrawnSeed":1,"deterministicIds":true,"flowchart":{"htmlLabels":true}}' > look.json
    for language in en it; do
      export DRAWN=$PWD/drawn-$language
      mkdir -p $DRAWN
      for page in $PAGES; do
        export PAGE=$page
        flat=$language-''${page//\//-}
        # each diagram of the page, in a file of its own
        awk -v to=$DRAWN/''${page//\//-} '/^```mermaid/{n++;f=1;next} /^```/{f=0} f{print > (to "-" n ".mmd")}' ${docs}/$language/$page.md
        for drawing in $DRAWN/''${page//\//-}-*.mmd; do
          [ -e "$drawing" ] || continue
          name=$(basename $drawing .mmd)
          mmdc --quiet -p browser.json -c look.json -b transparent -I "drawn-$language-$name" -i $drawing -o $DRAWN/$name.svg > drawing.log 2>&1 || { cat drawing.log; exit 1; }
          # a tenth of a point is more than an eye sees
          perl -pi -e 's/(\d+\.\d)\d+/$1/g' $DRAWN/$name.svg
        done
        mkdir -p $(dirname html-$language/$page)
        pandoc -f gfm+attributes-gfm_auto_identifiers -t html5 --wrap=none \
          --lua-filter=${./help/pages.lua} ${docs}/$language/$page.md -o html-$language/$page.html
      done
      node ${./help/gather.mjs} html-$language $out/$language.json $PAGES
    done
  ''
