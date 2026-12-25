# Three people in three browser profiles, from election to refund; one person
# with one identity in several browsers; one who asks for a group on a server
# that gives them on request; what is locked for the members; a group moved
# from the one server to the other; and what the page must be able to finish:
# against the program as it is released: the one built here, or the one named
# in REACTIVEGAS.
{
  pkgs,
  reactivegas,
  journey,
  asking,
  finishing,
  offers,
  loader,
  languages,
  sweep,
  carrying,
  locked,
  moving,
  waiting,
  moved,
  newcomer,
  told,
  decides,
  typing,
  quicker,
  people,
}:
let
  run = pkgs.writeText "browser-journey.js" ''
    const fs = require("fs");
    const { execFileSync } = require("child_process");
    const { chromium } = require("${pkgs.playwright-test}/lib/node_modules/playwright");
    const journey = eval(fs.readFileSync("${journey}", "utf8"));
    const asking = eval(fs.readFileSync("${asking}", "utf8"));
    const finishing = eval(fs.readFileSync("${finishing}", "utf8"));
    const offers = eval(fs.readFileSync("${offers}", "utf8"));
    const languages = eval(fs.readFileSync("${languages}", "utf8"));
    const sweep = eval(fs.readFileSync("${sweep}", "utf8"));
    const people = eval(fs.readFileSync("${people}", "utf8"));
    const carrying = eval(fs.readFileSync("${carrying}", "utf8"));
    const locked = eval(fs.readFileSync("${locked}", "utf8"));
    const moving = eval(fs.readFileSync("${moving}", "utf8"));
    const waiting = eval(fs.readFileSync("${waiting}", "utf8"));
    const moved = eval(fs.readFileSync("${moved}", "utf8"));
    const newcomer = eval(fs.readFileSync("${newcomer}", "utf8"));
    const told = eval(fs.readFileSync("${told}", "utf8"));
    const decides = eval(fs.readFileSync("${decides}", "utf8"));
    const typing = eval(fs.readFileSync("${typing}", "utf8"));
    const quicker = eval(fs.readFileSync("${quicker}", "utf8"));
    const [open, onRequest, program, data, folder] = process.argv.slice(2);
    // The command line as of almost five minutes ago: the oldest the server takes
    const past = (who, ...args) =>
      execFileSync("faketime", ["--exclude-monotonic", "-f", "-295s", "${reactivegas}/bin/reactivegas",
        "--home", folder + "/" + who, ...args]).toString();
    const cli = (who, ...args) =>
      execFileSync("${reactivegas}/bin/reactivegas", ["--home", folder + "/" + who, ...args]).toString();
    // The command line two minutes from now, to read what will have happened
    const later = (who, ...args) =>
      execFileSync("faketime", ["--exclude-monotonic", "-f", "+120s", "${reactivegas}/bin/reactivegas",
        "--home", folder + "/" + who, ...args]).toString();
    const allow = (identifier) =>
      execFileSync(program, ["founder", "allow", identifier, "--data", data], { stdio: "inherit" });
    // More people ask to join a group than it has places for
    const flood = (code) => async (group) => {
      const run = require("util").promisify(require("child_process").execFile);
      for (let i = 0; i < 210; i += 10)
        await Promise.all([...Array(10).keys()].map((n) => run("${reactivegas}/bin/reactivegas",
          ["--home", folder + "/stranger-" + code + (i + n), "join", "--server", open.replace(/\/$/, ""), "--group", group])));
    };
    // All of them end before the browsers close: a failure is told as it was
    const all = async (journeys) => {
      const ended = await Promise.allSettled(journeys);
      for (const one of ended) if (one.status === "rejected") throw one.reason;
      return ended.map((one) => one.value);
    };
    (async () => {
      // a browser each: two runs sharing one would share its clipboard
      const browsers = {};
      try {
        for (const code of ["en", "it"]) browsers[code] = await chromium.launch({ channel: "chromium" });
        // the page's own words, to find what it shows
        const source = await (await fetch(open + "words.js")).text();
        const { speaking } = await import("data:text/javascript;base64," + Buffer.from(source).toString("base64"));
        const visit = async (address, locale) => {
          const context = await browsers[locale].newContext({ locale });
          const page = await context.newPage();
          await page.goto(address);
          return page;
        };
        // the journeys share no group: the same ones in each language, side by side
        const inLanguage = async (code) => {
          const words = speaking(code);
          const done = await all([
            journey(await visit(open, code), people, words).then((r) => JSON.stringify(r)),
            carrying(await visit(open, code), words),
            locked(await visit(open, code), people, words),
            asking(await visit(onRequest, code), allow, words),
            moving(await visit(open, code), onRequest, allow, people, words),
            waiting(await visit(open, code), flood(code), people, words),
            moved(await visit(open, code), people, words),
            finishing(await visit(open, code), past, fs.readFileSync("${loader}", "utf8"), sweep, people, words),
            offers(await visit(open, code), fs.readFileSync("${loader}", "utf8"), sweep, people, words),
            newcomer(await visit(open, code), onRequest, people, words),
            told(await visit(open, code), onRequest, allow, past, cli, later, people, words),
            decides(await visit(open, code), past, cli, people, words, speaking("en")),
            typing(await visit(open, code), people, words),
            quicker(await visit(open, code), past, people, words, speaking("en")),
          ]);
          return done.map((line) => code + ": " + line).join("\n");
        };
        const said = await all([
          inLanguage("en"),
          inLanguage("it"),
          languages(await visit(open, "en"), { en: speaking("en"), it: speaking("it") }, sweep, fs.readFileSync("${loader}", "utf8")),
        ]);
        console.log(said.join("\n"));
      } finally {
        await Promise.all(Object.values(browsers).map((browser) => browser.close()));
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
    pkgs.libfaketime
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
    timeout 240 node ${run} "http://127.0.0.1:$port/" "http://127.0.0.1:$((port + 1))/" \
      "$program" "$folder/asked.db" "$folder"
  '';
}
