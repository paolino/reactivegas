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
  managing,
  oneself,
  finishing,
  offers,
  loader,
  languages,
  sweep,
  carrying,
  firststeps,
  locked,
  moving,
  waiting,
  moved,
  newcomer,
  told,
  decides,
  typing,
  room,
  adopting,
  returning,
  closing,
  large,
  quicker,
  arriving,
  late,
  parts,
  inviting,
  helping,
  talking,
  opinions,
  telling,
  changing,
  supply,
  naming,
  elsewhere,
  gone,
  leaving,
  asked,
  released,
  older,
  newer,
  people,
  # Chromium alone is what every check runs; the other engines need them all
  browsers ? pkgs.playwright-driver.browsers-chromium,
}:
let
  run = pkgs.writeText "browser-journey.js" ''
    const fs = require("fs");
    // never the Sync ones: they stop every journey that plays beside this one
    const running = require("util").promisify(require("child_process").execFile);
    const answerOf = async (command, args) => {
      const asked = running(command, args, { maxBuffer: 1 << 26 });
      asked.child.stdin.end(); // nobody is there to answer what it asks
      return (await asked).stdout;
    };
    const playwright = require("${pkgs.playwright-test}/lib/node_modules/playwright");
    const engine = process.env.ENGINE || "chromium";
    const journey = eval(fs.readFileSync("${journey}", "utf8"));
    const asking = eval(fs.readFileSync("${asking}", "utf8"));
    const managing = eval(fs.readFileSync("${managing}", "utf8"));
    const oneself = eval(fs.readFileSync("${oneself}", "utf8"));
    const finishing = eval(fs.readFileSync("${finishing}", "utf8"));
    const offers = eval(fs.readFileSync("${offers}", "utf8"));
    const languages = eval(fs.readFileSync("${languages}", "utf8"));
    const sweep = eval(fs.readFileSync("${sweep}", "utf8"));
    const people = eval(fs.readFileSync("${people}", "utf8"));
    const carrying = eval(fs.readFileSync("${carrying}", "utf8"));
    const firststeps = eval(fs.readFileSync("${firststeps}", "utf8"));
    const locked = eval(fs.readFileSync("${locked}", "utf8"));
    const moving = eval(fs.readFileSync("${moving}", "utf8"));
    const waiting = eval(fs.readFileSync("${waiting}", "utf8"));
    const moved = eval(fs.readFileSync("${moved}", "utf8"));
    const newcomer = eval(fs.readFileSync("${newcomer}", "utf8"));
    const told = eval(fs.readFileSync("${told}", "utf8"));
    const decides = eval(fs.readFileSync("${decides}", "utf8"));
    const typing = eval(fs.readFileSync("${typing}", "utf8"));
    const room = eval(fs.readFileSync("${room}", "utf8"));
    const adopting = eval(fs.readFileSync("${adopting}", "utf8"));
    const returning = eval(fs.readFileSync("${returning}", "utf8"));
    const closing = eval(fs.readFileSync("${closing}", "utf8"));
    const large = eval(fs.readFileSync("${large}", "utf8"));
    const quicker = eval(fs.readFileSync("${quicker}", "utf8"));
    const arriving = eval(fs.readFileSync("${arriving}", "utf8"));
    const late = eval(fs.readFileSync("${late}", "utf8"));
    const parts = eval(fs.readFileSync("${parts}", "utf8"));
    const inviting = eval(fs.readFileSync("${inviting}", "utf8"));
    const helping = eval(fs.readFileSync("${helping}", "utf8"));
    const talking = eval(fs.readFileSync("${talking}", "utf8"));
    const opinions = eval(fs.readFileSync("${opinions}", "utf8"));
    const telling = eval(fs.readFileSync("${telling}", "utf8"));
    const changing = eval(fs.readFileSync("${changing}", "utf8"));
    const supply = eval(fs.readFileSync("${supply}", "utf8"));
    const naming = eval(fs.readFileSync("${naming}", "utf8"));
    const elsewhere = eval(fs.readFileSync("${elsewhere}", "utf8"));
    const gone = eval(fs.readFileSync("${gone}", "utf8"));
    const leaving = eval(fs.readFileSync("${leaving}", "utf8"));
    const asked = eval(fs.readFileSync("${asked}", "utf8"));
    const older = eval(fs.readFileSync("${older}", "utf8"));
    const newer = eval(fs.readFileSync("${newer}", "utf8"));
    const newerHistory = fs.readFileSync("${../test/newer/history.json}", "utf8");
    const newerRequest = fs.readFileSync("${../test/newer/request.txt}", "utf8");
    const released = eval(fs.readFileSync("${released}", "utf8"));
    // what the program of the release before left behind
    const releasedMade = JSON.parse(fs.readFileSync("${../test/released/made.json}", "utf8"));
    const releasedFile = fs.readFileSync("${../test/released/group.json}");
    const olderMade = JSON.parse(fs.readFileSync("${../test/older/identities.json}", "utf8"));
    const olderFile = fs.readFileSync("${../test/older/group.json}");
    const [open, onRequest, program, data, folder] = process.argv.slice(2);
    // The command line as of almost five minutes ago: the oldest the server takes
    const past = (who, ...args) =>
      answerOf("faketime", ["--exclude-monotonic", "-f", "-295s", "${reactivegas}/bin/reactivegas",
        "--home", folder + "/" + who, ...args]);
    // a server for one journey, which can stop it
    const serving = async (name, data, ...settings) => {
      if (data) {
        fs.mkdirSync(folder + "/" + name, { recursive: true });
        fs.writeFileSync(folder + "/" + name + "/group.db", fs.readFileSync(data));
      }
      const port = await new Promise((done) => {
        const free = require("net").createServer().listen(0, "127.0.0.1", () => {
          const { port } = free.address();
          free.close(() => done(port));
        });
      });
      const url = "http://127.0.0.1:" + port + "/";
      let server;
      const start = async (...others) => {
        fs.mkdirSync(folder + "/" + name, { recursive: true });
        server = require("child_process").spawn(program,
          ["serve", "--port", String(port), "--data", folder + "/" + name + "/group.db", ...(others.length ? others : settings)], { stdio: "ignore" });
        server.unref();
        for (let tries = 0; ; tries++) {
          try {
            return await fetch(url);
          } catch (e) {
            if (tries === 100) throw e;
            await new Promise((done) => setTimeout(done, 100));
          }
        }
      };
      const stop = () => new Promise((done) => server.once("exit", done).kill("SIGKILL"));
      process.on("exit", () => server.kill("SIGKILL"));
      await start();
      return {
        url,
        start,
        stop,
        // it takes every request, and answers none until it goes on
        freeze: () => server.kill("SIGSTOP"),
        goOn: () => server.kill("SIGCONT"),
        // while it is stopped, what stands before it answers in its place
        instead: (status) => new Promise((done) => {
          const other = require("http").createServer((asked, answer) => {
            answer.writeHead(status, { "content-type": "text/plain" }).end("nothing here");
          }).listen(port, "127.0.0.1", () => done(() => new Promise((gone) => {
            other.close(gone);
            other.closeAllConnections();
          })));
        }),
        // while it is stopped, its address gives the page of another release,
        // without one of its files or with one that takes long, and nothing of
        // any group
        released: (release, { without, slow, ms = 10000 } = {}) => new Promise((done) => {
          const web = require("path").dirname(require("path").dirname(fs.realpathSync(program))) + "/share/reactivegas/web";
          const own = /name="release" content="([^"]*)/.exec(fs.readFileSync(web + "/index.html"))[1];
          const other = require("http").createServer((asked, answer) => {
            const file = asked.url.split("?")[0].slice(1) || "index.html";
            if (file === without || !fs.existsSync(web + "/" + file)) return answer.writeHead(502).end("nothing here");
            const text = fs.readFileSync(web + "/" + file);
            const type = { js: "text/javascript", css: "text/css", html: "text/html", wasm: "application/wasm" }[file.split(".").pop()] ?? "text/plain";
            setTimeout(() => answer.writeHead(200, { "content-type": type, "cache-control": "no-cache" })
              .end(["index.html", "rules.js"].includes(file) ? text.toString().replaceAll(own, release) : text), file === slow ? ms : 0);
          }).listen(port, "127.0.0.1", () => done(() => new Promise((gone) => {
            other.close(gone);
            other.closeAllConnections();
          })));
        }),
        // while it is stopped: put its files aside under a name, put them back,
        // have none, or have another server started from the file of the group
        aside: (as) => fs.cpSync(folder + "/" + name, folder + "/" + name + "-" + as, { recursive: true }),
        back: (as) => {
          fs.rmSync(folder + "/" + name, { recursive: true });
          fs.cpSync(folder + "/" + name + "-" + as, folder + "/" + name, { recursive: true });
        },
        empty: () => fs.rmSync(folder + "/" + name, { recursive: true }),
        another: async (copy) => {
          fs.rmSync(folder + "/" + name, { recursive: true });
          await start();
          fs.writeFileSync(folder + "/" + name + "/copy.json", JSON.stringify(copy));
          await answerOf(program, ["recover", folder + "/" + name + "/copy.json", "--data", folder + "/" + name + "/group.db", "--server", url]);
        },
      };
    };
    const cli = (who, ...args) =>
      answerOf("${reactivegas}/bin/reactivegas", ["--home", folder + "/" + who, ...args]);
    // the folder of the command line, written from what one of its members had
    const written = (who, group, { identity, seen }) => {
      fs.mkdirSync(folder + "/" + who + "/seen", { recursive: true, mode: 0o700 });
      fs.writeFileSync(folder + "/" + who + "/identity.json", JSON.stringify(identity), { mode: 0o600 });
      if (seen) fs.writeFileSync(folder + "/" + who + "/seen/" + group + ".json", JSON.stringify(seen), { mode: 0o600 });
    };
    // The command line seven minutes from now, further than a clock that is only wrong, to read what will have happened
    const later = (who, ...args) =>
      answerOf("faketime", ["--exclude-monotonic", "-f", "+400s", "${reactivegas}/bin/reactivegas",
        "--home", folder + "/" + who, ...args]);
    const allow = (identifier) =>
      answerOf(program, ["founder", "allow", identifier, "--data", data]).then((said) => console.log(said.trim()));
    const disallow = (identifier) => answerOf(program, ["founder", "disallow", identifier, "--data", data]);
    // More people ask to join a group than it has places for
    const flood = (code) => async (group) => {
      const run = require("util").promisify(require("child_process").execFile);
      for (let i = 0; i < 210; i += 10)
        await Promise.all([...Array(10).keys()].map((n) => run("${reactivegas}/bin/reactivegas",
          ["--home", folder + "/stranger-" + code + (i + n), "join", "--server", open.replace(/\/$/, ""), "--group", group])));
    };
    // No more journeys run at once than there are cores to carry their pages: a
    // wait for the page is then about the page, not about the queue for a core.
    // Firefox and WebKit work several times slower on a password: half as many
    const atOnce = Math.max(2, Math.floor(require("os").availableParallelism() / (engine === "chromium" ? 1 : 2)));
    // All of them end before the browsers close: a failure is told as it was
    const inTurn = async (journeys) => {
      const ended = [];
      let next = 0;
      const turn = async () => {
        while (next < journeys.length) {
          const i = next++, [name, run] = journeys[i], began = Date.now();
          ended[i] = await run().then((line) => ({ line }), (reason) => ({ reason }));
          console.log(name + ("reason" in ended[i] ? " failed after " : " took ") + Math.round((Date.now() - began) / 1000) + " s");
          if ("reason" in ended[i]) console.log(String(ended[i].reason.stack).slice(0, 2000));
        }
      };
      await Promise.all(Array.from({ length: atOnce }, turn));
      for (const one of ended) if ("reason" in one) throw one.reason;
      return ended.map((one) => one.line);
    };
    (async () => {
      // a browser each: two runs sharing one would share its clipboard
      const browsers = {};
      // what the page's console said of a crash of the rules' program, which
      // it got over: not a problem, and not to be lost
      const crashed = [];
      try {
        for (const code of ["en", "it"]) {
          browsers[code] = await playwright[engine].launch(engine === "chromium" ? { channel: "chromium" } : {});
          const newContext = browsers[code].newContext.bind(browsers[code]);
          browsers[code].newContext = async ({ arriving = false, lasting = false, ...options } = {}) => {
            const context = await newContext(options);
            // Only the journey about a server that is gone keeps the page: the
            // others answer some of its requests themselves
            if (!lasting) await context.addInitScript(() =>
              Object.defineProperty(navigator, "serviceWorker", { value: undefined }));
            // A page looks for news by itself every so often. Only the journey
            // about that wants it: in the others news come when they are read
            if (!arriving) await context.addInitScript(() => {
              const every = setInterval;
              window.setInterval = (act, ms, ...more) => ms === 5000 ? 0 : every(act, ms, ...more);
            });
            context.on("console", (m) => m.type() === "warning" && m.text().startsWith("The rules program crashed")
              && !m.text().includes("made to crash") && crashed.push(m.text()));
            return context;
          };
        }
        // the page's own words, to find what it shows
        const source = await (await fetch(open + "words.js")).text();
        const { speaking } = await import("data:text/javascript;base64," + Buffer.from(source).toString("base64"));
        const visit = async (address, locale) => {
          const context = await browsers[locale].newContext({ locale });
          const page = await context.newPage();
          await page.goto(address);
          return page;
        };
        // Each on a page opened when its turn comes. The journeys share no group,
        // and each runs once in each language.
        const journeys = (code) => {
          const words = speaking(code), loader = fs.readFileSync("${loader}", "utf8");
          const at = (address) => visit(address, code);
          return {
            journey: async () => JSON.stringify(await journey(await at(open), people, words)),
            carrying: async () => carrying(await at(open), words),
            locked: async () => locked(await at(open), people, words),
            asking: async () => asking(await at(onRequest), allow, words, await serving("asking-" + code), process.env.SHOTS),
            oneself: async () => oneself(await at(onRequest), allow, disallow, words, await serving("oneself-" + code)),
            managing: async () => managing(await at("about:blank"), await at("about:blank"), await at("about:blank"),
              await serving("managing-" + code, null, "--ask-at", "ada@example.org", "--owner-pin", "482913"), "482913", words),
            moving: async () => moving(await at(open), onRequest, allow, people, words),
            waiting: async () => waiting(await at(open), flood(code), people, words),
            moved: async () => moved(await at(open), people, words),
            finishing: async () => finishing(await at(open), past, loader, sweep, people, words),
            offers: async () => offers(await at(open), loader, sweep, people, words),
            newcomer: async () => newcomer(await at(open), onRequest, allow, people, words),
            told: async () => told(await at(open), onRequest, allow, past, cli, later, people, words),
            decides: async () => decides(await at(open), past, cli, people, words, speaking("en")),
            typing: async () => typing(await at(open), people, words),
            room: async () => room(await at(open)),
            returning: async () => returning(await at(open), people, words),
            closing: async () => closing(await at(open), people, words),
            large: async () => large(await at(open), people, words),
            quicker: async () => quicker(await at(open), past, people, words, speaking("en")),
            arriving: async () => arriving(await at(open), people, words),
            late: async () => late(await at(open), people, words),
            parts: async () => parts(await at(open), people, words),
            inviting: async () => inviting(await at(open), people, words),
            helping: async () => helping(await at(open), people, words),
            talking: async () => talking(await at(open), people, words),
            opinions: async () => opinions(await at(open), people, words, process.env.SHOTS),
            telling: async () => telling(await at(open), people, words),
            adopting: async () => adopting(await at(open), people, words),
            changing: async () => changing(await at(open), past, cli, people, words),
            supply: async () => supply(await at(open), people, words, process.env.SHOTS),
            naming: async () => naming(await at(open), people, words),
            firststeps: async () => firststeps(await at(open), people, words),
            elsewhere: async () => elsewhere(await at(open), people, words),
            gone: async () => gone(await at(open), await serving("gone-" + code), people, words),
            leaving: async () => leaving(await at(open),
              [await serving("leaving-old-" + code), await serving("leaving-new-" + code), await serving("leaving-forged-" + code)],
              people, words),
            asked: async () => asked(await at(open),
              [await serving("asked-old-" + code), await serving("asked-new-" + code), await serving("asked-further-" + code), await serving("asked-again-" + code)],
              people, words),
            released: async () => released(await at(open),
              [await serving("released-" + code, "${../test/released/server.data}"), await serving("released-new-" + code)],
              cli, written, people, words, releasedMade, releasedFile),
            // both languages have the same old secret, whose list of groups a
            // server keeps: on one server the second would find the new
            // identity of the first
            older: async () => older(await at((await serving("older-" + code)).url), people, words, olderMade, olderFile),
            newer: async () => newer(await at(open), people, words, newerHistory, newerRequest),
          };
        };
        // The longest first, as timed on four cores, so that none is left to
        // run alone at the end
        const longest = [
          "offers", "finishing", "decides", "supply", "quicker", "journey", "told", "carrying",
          "moved", "moving", "newcomer", "changing", "waiting", "typing", "returning", "closing", "large", "adopting", "naming", "firststeps", "arriving", "late", "parts", "talking", "opinions", "telling", "helping", "inviting", "elsewhere", "gone", "leaving", "oneself", "managing", "asked", "released", "locked", "asking", "older", "newer", "room",
        ];
        const each = { en: journeys("en"), it: journeys("it") };
        // JOURNEYS names the only ones to run; PART=1/2 and PART=2/2 are
        // one language each, and PART=1/4 and PART=3/4 the halves of the first
        const only = process.env.JOURNEYS?.split(" ");
        const [part, of] = (process.env.PART || "1/1").split("/").map(Number);
        const said = await inTurn([
          ...longest.flatMap((name) =>
            ["en", "it"].map((code) => [code + " " + name, async () => code + ": " + await each[code][name]()])),
          ["languages", async () => languages(await visit(open, "en"),
            { en: speaking("en"), it: speaking("it") }, sweep, fs.readFileSync("${loader}", "utf8"))],
        ].filter(([name], i) => i % of === part - 1 && (!only || only.includes(name.split(" ").pop()))));
        console.log(said.join("\n"));
      } finally {
        console.log(engine + ": the rules program crashed and was asked again " + crashed.length + " times");
        for (const one of crashed) console.log("  " + one);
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
    export PLAYWRIGHT_BROWSERS_PATH=${browsers}
    # WebKit draws through EGL, which a machine without a display has not got
    if [ "''${ENGINE:-}" = webkit ]; then
      export __EGL_VENDOR_LIBRARY_DIRS=${pkgs.mesa}/share/glvnd/egl_vendor.d
      export LIBGL_DRIVERS_PATH=${pkgs.mesa}/lib/dri
      export GBM_BACKENDS_PATH=${pkgs.mesa}/lib/gbm
      export LIBGL_ALWAYS_SOFTWARE=1
    fi
    port=''${1:-18099}
    program=$(command -v "''${REACTIVEGAS:-reactivegas}")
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
    # Half a run takes 400 to 700 s on four processors, by the machine one gets:
    # the limit is twice that, to end a run that has stopped going forward and
    # not a slow one. The other engines are slower, and are run by hand
    limit=1400
    [ -n "''${PART:-}" ] || limit=2800
    [ "''${ENGINE:-chromium}" = chromium ] || limit=3600
    timeout "$limit" node ${run} "http://127.0.0.1:$port/" "http://127.0.0.1:$((port + 1))/" \
      "$program" "$folder/asked.db" "$folder"
  '';
}
