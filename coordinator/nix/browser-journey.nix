# Three people in three browser profiles, from election to refund, against the
# program as it is released: the one built here, or the one named in
# REACTIVEGAS.
{
  pkgs,
  reactivegas,
  script,
}:
let
  run = pkgs.writeText "browser-journey.js" ''
    const fs = require("fs");
    const { chromium } = require("${pkgs.playwright-test}/lib/node_modules/playwright");
    const journey = eval(fs.readFileSync("${script}", "utf8"));
    (async () => {
      const browser = await chromium.launch({ channel: "chromium" });
      try {
        const page = await browser.newPage();
        await page.goto(process.argv[2]);
        console.log(JSON.stringify(await journey(page), null, 2));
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
    folder=$(mktemp -d)
    "''${REACTIVEGAS:-reactivegas}" serve --port "$port" --data "$folder/group.db" &
    server=$!
    trap 'kill "$server"' EXIT
    curl --silent --retry 50 --retry-connrefused --retry-delay 1 \
      --output /dev/null "http://127.0.0.1:$port/"
    timeout 120 node ${run} "http://127.0.0.1:$port/"
  '';
}
