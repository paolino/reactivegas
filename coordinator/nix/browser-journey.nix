# Three people in three browser profiles, from election to refund, one person
# with one identity in several browsers, and one who asks for a group on a server that gives them on request, against the program
# as it is released: the one built here, or the one named in
# REACTIVEGAS.
{
  pkgs,
  reactivegas,
  journey,
  asking,
  carrying,
}:
let
  run = pkgs.writeText "browser-journey.js" ''
    const fs = require("fs");
    const { execFileSync } = require("child_process");
    const { chromium } = require("${pkgs.playwright-test}/lib/node_modules/playwright");
    const journey = eval(fs.readFileSync("${journey}", "utf8"));
    const asking = eval(fs.readFileSync("${asking}", "utf8"));
    const carrying = eval(fs.readFileSync("${carrying}", "utf8"));
    const [open, onRequest, program, data] = process.argv.slice(2);
    const allow = (identifier) =>
      execFileSync(program, ["founder", "allow", identifier, "--data", data], { stdio: "inherit" });
    (async () => {
      const browser = await chromium.launch({ channel: "chromium" });
      try {
        const visit = async (address) => {
          const page = await browser.newPage();
          await page.goto(address);
          return page;
        };
        console.log(JSON.stringify(await journey(await visit(open)), null, 2));
        console.log(await carrying(await visit(open)));
        console.log(await asking(await visit(onRequest), allow));
      } finally {
        await browser.close();
      }
    })().catch((e) => {
      console.error(e);
      process.exit(1);
    });
  '';
in
pkgs.writeShellApplication {
  name = "browser-journey";
  runtimeInputs = [
    pkgs.coreutils
    pkgs.curl
    pkgs.nodejs_20
    reactivegas
  ];
  text = ''
    export PLAYWRIGHT_BROWSERS_PATH=${pkgs.playwright-driver.browsers-chromium}
    port=''${1:-18099}
    program=''${REACTIVEGAS:-reactivegas}
    folder=$(mktemp -d)
    "$program" serve --port "$port" --data "$folder/group.db" &
    server=$!
    "$program" serve --port "$((port + 1))" --data "$folder/asked.db" --ask-at ada@example.org &
    asked=$!
    trap 'kill "$server" "$asked"' EXIT
    for at in "$port" "$((port + 1))"; do
      curl --silent --retry 50 --retry-connrefused --retry-delay 1 \
        --output /dev/null "http://127.0.0.1:$at/"
    done
    timeout 120 node ${run} "http://127.0.0.1:$port/" "http://127.0.0.1:$((port + 1))/" \
      "$program" "$folder/asked.db"
  '';
}
