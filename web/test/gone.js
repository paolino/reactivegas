// A server that is there no more. Who had read the group still opens the page,
// sees the group as they last read it, signs nothing, and has it in a file that
// a server can start it from, if they are an admin: a member's browser keeps what
// the group had come to. Run with a page of a browser, a server that only
// this journey uses and stops, and the words of the page.
async (page, server, people, T) => {
  const problems = [];
  const { card, again, idle, press, said, person, create, join, promote, keep, close } =
    people(page.context().browser(), server.url, T, problems, { lasting: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("gone: " + what);
  };
  // the browser says so of each request to a server that is gone
  const unheard = () => {
    for (let i = problems.length; i--; ) if (/Failed to load resource|Failed to fetch|NetworkError|Load failed/.test(problems[i])) problems.splice(i, 1);
  };
  // the files of the page are kept a moment after it was opened first
  const settled = (w) => w.p.evaluate(async () => {
    await navigator.serviceWorker.ready;
    const files = async () => {
      const shelves = await caches.keys();
      return shelves.length ? (await (await caches.open(shelves[shelves.length - 1])).keys()).length : 0;
    };
    for (let tries = 0; tries < 100 && (await files()) !== 12; tries++) await new Promise((done) => setTimeout(done, 100));
    return files();
  });
  const release = (w) => w.p.evaluate(() => document.querySelector("meta[name=release]").content);
  const saves = async (w, title, name) => {
    const [file] = await Promise.all([w.p.waitForEvent("download"), press(w, title, name)]);
    const parts = [];
    for await (const part of await file.createReadStream()) parts.push(part);
    return JSON.parse(Buffer.concat(parts));
  };
  const inOrder = ({ copy, group, kels }) => JSON.stringify({ copy, group, kels: kels.map((kel) => JSON.stringify(kel)).sort() });

  const anna = await person("anna"), bruno = await person("bruno");
  const deposit = async (amount) => {
    await again(anna);
    await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
    await anna.p.locator("input[name=cash]").fill(amount);
    await press(anna, T.cash.title, T.cash.deposit);
    await said(anna, new RegExp(T.done.deposited(T.amount(100 * amount))("\n").split("\n")[0]));
  };
  await create(anna);
  await join(anna, bruno);
  await deposit("30");
  await promote(anna, bruno);
  await again(bruno);
  check((await settled(bruno)) === 12, "the page is not kept whole");
  await card(bruno, T.kept.cardTitle).getByText(T.kept.hereWhole).waitFor();
  const given = await saves(bruno, T.group.title, T.moved.download);

  // The rules answer a page of their own release and no other
  const answers = (name) => bruno.p.evaluate((name) => new Promise((done) => {
    const rules = new Worker("rules.js?release=" + name);
    rules.onmessage = () => done(true);
    rules.onerror = () => done(false);
  }), name);
  check(await answers(await release(bruno)), "the rules do not answer their own page");
  check(!(await answers("another")), "the rules answer a page of another release");


  // The server is gone, and the page is opened anew
  await server.stop();
  await again(bruno);
  const own = card(bruno, T.kept.title);
  await own.getByText(T.kept.goesOn).waitFor();
  await card(bruno, T.account.title).getByText(T.amount(3000)).first().waitFor();
  check((await bruno.p.getByRole("alert").count()) === 0, "it is said twice that the server does not answer");
  check((await card(bruno, T.supply.askFor).count()) === 0, "something can still be signed");
  check((await bruno.p.getByRole("button", { name: T.moved.download }).count()) === 0, "a server that does not answer is asked for the group");
  check((await card(bruno, T.server.title).count()) === 0, "the page speaks of a signature of a server that says nothing");
  // the help was kept with the page
  await bruno.p.getByRole("button", { name: T.help.open, exact: true }).click();
  await bruno.p.locator(".manual article:visible h1").waitFor();
  await bruno.p.locator("header .back").click();
  const saved = await saves(bruno, T.kept.title, T.kept.save);
  await said(bruno, T.kept.saved);
  check(inOrder(saved) === inOrder(given), "the file is not the group the server gave");
  // what stands before it says that nothing is there: it is the same
  const there = await server.instead(404);
  await again(bruno);
  await own.getByText(T.kept.goesOn).waitFor();
  await card(bruno, T.account.title).getByText(T.amount(3000)).first().waitFor();
  await there();

  // Another release is taken when all of it is there, and not in part; the
  // group is shown from its copy with either
  const first = await release(bruno);
  const opened = async (what, leave, wanted) => {
    await again(bruno);
    await card(bruno, T.account.title).getByText(T.amount(3000)).first().waitFor();
    check((await release(bruno)) === wanted, what + ": the page is of release " + (await release(bruno)));
    check((await settled(bruno)) === 12, what + ": the page is not kept whole");
    await leave();
  };
  await opened("a release that lacks a file", await server.released("second", { without: "rules.wasm" }), first);
  await opened("a whole release", await server.released("third"), "third");
  const engine = bruno.p.context().browser().browserType().name();
  if (engine === "chromium") {
    const devtools = await bruno.p.context().newCDPSession(bruno.p);
    const origin = new URL(server.url).origin;
    const room = (quotaSize) => devtools.send("Storage.overrideQuotaForOrigin", { origin, quotaSize });
    // there is no room for it: the server's own opens, and what was kept is
    // there when the server is not
    await room(1000000);
    await opened("a full browser", await server.released("fourth"), "fourth");
    await opened("a full browser without its server", async () => {}, "third");
    await room();
  }
  await opened("a release after it", await server.released("fifth"), "fifth");

  // On a slow line the page that is kept opens in place of the server's, and
  // that server may take nothing from it any more. That is what is said, not
  // that it does not answer, and one press brings the new page, however long it
  // takes; if it does not arrive, that is said too
  const takesNoOlder = (route) => route.fulfill({
    status: 400, contentType: "application/json", body: JSON.stringify({ error: "olderProgram", detail: "" }),
  });
  await bruno.p.context().route("**/challenges", takesNoOlder);
  const tooOld = card(bruno, T.aged.title), renewed = tooOld.getByRole("button", { name: T.aged.open, exact: true });
  const toldOld = async (what) => {
    // the page that is kept opens only after those seconds
    await bruno.p.reload({ timeout: 25000 });
    await idle(bruno);
    await tooOld.getByText(T.aged.why).waitFor();
    check((await release(bruno)) === "fifth", what + ": the page is not the one that was kept");
    check((await own.count()) === 0, what + ": a server that refuses the page is said not to answer");
    check((await bruno.p.getByRole("alert").count()) === 1, what + ": it is said twice that the page is old");
  };
  const partly = await server.released("sixth", { without: "rules.wasm" });
  await toldOld("a release that lacks a file");
  await renewed.click();
  await bruno.p.getByRole("alert").getByText(T.refusals.noAnswer).waitFor();
  await tooOld.waitFor();
  await partly();
  const slowly = await server.released("seventh", { slow: "rules.wasm" });
  await toldOld("a release that takes long");
  await renewed.click();
  await bruno.p.waitForFunction(() => document.querySelector("meta[name=release]")?.content === "seventh", null, { timeout: 30000 });
  await bruno.p.context().unroute("**/challenges", takesNoOlder);
  check((await settled(bruno)) === 12, "the page that was asked for is not kept whole");
  await again(bruno);
  await own.waitFor();
  check((await tooOld.count()) === 0, "the new page is said to be old");
  await slowly();

  // the last copy is not removed with one press, and is put back from the server
  await press(bruno, T.kept.cardTitle, T.kept.remove);
  await card(bruno, T.kept.cardTitle).getByText(T.kept.lastOne).waitFor();
  await press(bruno, T.kept.cardTitle, T.kept.leaveIt);
  await press(bruno, T.kept.cardTitle, T.kept.remove);
  await press(bruno, T.kept.cardTitle, T.kept.removeAnyway);
  await said(bruno, T.kept.removed);
  // what is on show is not the group any more: there is nothing to save
  for (const [title, name] of [[T.kept.title, T.kept.save], [T.kept.cardTitle, T.kept.allow]])
    check((await card(bruno, title).getByRole("button", { name, exact: true }).count()) === 0, "a copy that was removed can still be used");
  await server.start();
  await again(bruno);
  await press(bruno, T.kept.cardTitle, T.kept.allow);
  await said(bruno, T.kept.keptNow);
  await again(bruno);
  await server.stop();
  await again(bruno);
  await own.waitFor();
  // asked again, it still does not answer
  await press(bruno, T.kept.title, T.group.readAgain);
  await own.waitFor();

  // A server that takes every request and answers none is waited for once
  await server.start();
  server.freeze();
  const began = Date.now();
  await bruno.p.reload({ timeout: 25000 });
  const late = card(bruno, T.kept.notYet);
  await late.waitFor({ timeout: 25000 });
  check(Date.now() - began < 22000, "a server that hangs is waited for again and again: " + (Date.now() - began) + " ms");
  server.goOn();

  // It is back: the group is read from it, and can be signed on
  await again(bruno);
  check((await own.count()) + (await late.count()) === 0, "a server that answers is said not to");
  await card(bruno, T.supply.askFor).waitFor();

  // Another server, started from a copy one action old: it is not said to have
  // lost it, and this browser has it, until its copy follows the server
  await deposit("7");
  await again(bruno);
  const whole = await saves(bruno, T.group.title, T.moved.download);
  await server.stop();
  server.aside("whole");
  await server.another(given);
  await again(bruno);
  const missing = card(bruno, T.lost.title);
  await missing.getByText(T.kept.hasMissing).waitFor();
  const [accused, excused] = [T.server.hadSigned, T.server.anotherHadSigned].map((f) => f(4)("").split("4")[1]);
  check((await missing.getByText(excused).count()) === 1 && (await missing.getByText(accused).count()) === 0, "a server that lost nothing is accused");
  check(inOrder(await saves(bruno, T.lost.title, T.kept.save)) === inOrder(whole), "the copy lost what the server has not");
  await press(bruno, T.kept.cardTitle, T.kept.remove);
  await press(bruno, T.kept.cardTitle, T.kept.leaveIt);
  // the same when the last reading could not be stored: the copy has a part of
  // what is missing, and that is said of it
  await server.stop();
  server.back("whole");
  await server.start();
  await again(bruno);
  await deposit("3");
  await server.stop();
  server.aside("whole");
  await server.start();
  await bruno.p.addInitScript(() => {
    // a disk that is full is said once the page has asked for all it wants
    if (sessionStorage.getItem("full")) IDBObjectStore.prototype.put = function () {
      const { transaction } = this;
      queueMicrotask(() => {
        try {
          transaction.abort();
        } catch {
          // it was already
        }
      });
    };
  });
  await bruno.p.evaluate(() => sessionStorage.setItem("full", "yes"));
  await again(bruno);
  await card(bruno, T.account.title).getByText(T.amount(4000)).first().waitFor();
  await bruno.p.evaluate(() => sessionStorage.removeItem("full"));
  await server.stop();
  await server.another(given);
  await again(bruno);
  await missing.getByText(T.kept.hasSome).waitFor();
  check((await missing.getByText(T.kept.hasMissing).count()) === 0, "a copy that has a part is said to have all");
  check(inOrder(await saves(bruno, T.lost.title, T.kept.save)) === inOrder(whole), "the part that is here cannot be saved");
  // it can be saved, and so can what a server had signed of it: nothing else
  const offers = (await missing.getByRole("button").allTextContents()).map((name) => name.trim());
  check(offers.every((name) => [T.kept.save, T.server.saveProof, T.server.saveSigned].includes(name)), "one alone can go on without what is missing");

  // The server was started with nothing: this browser has the group
  await server.stop();
  server.empty();
  await server.start();
  await again(bruno);
  const nowhere = T.moved.notHereTitle;
  await card(bruno, nowhere).waitFor();
  check(inOrder(await saves(bruno, nowhere, T.kept.save)) === inOrder(whole), "the group is not saved where the server has nothing");
  await server.stop();
  server.back("whole");
  await server.start();
  await again(bruno);
  await card(bruno, T.supply.askFor).waitFor();

  // Who wants no copy here has none, also after the group is read again
  await press(bruno, T.kept.cardTitle, T.kept.remove);
  await said(bruno, T.kept.removed);
  await again(bruno);
  await card(bruno, T.kept.cardTitle).getByText(T.kept.none).waitFor();
  await server.stop();
  await again(bruno);
  await bruno.p.getByRole("alert").waitFor();
  check((await own.count()) === 0, "a copy that was removed is shown");
  await server.start();
  await again(bruno);
  await press(bruno, T.kept.cardTitle, T.kept.allow);
  await said(bruno, T.kept.keptNow);

  // Whom the server lets in no more has the group they had read
  await again(anna);
  // two admins, so that one of them can be removed by the others
  const dora = await person("dora");
  await join(anna, dora);
  const proposes = async (who, name) => {
    const row = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ has: anna.p.locator("code", { hasText: who.id }) });
    await row.locator("> summary").click();
    // what a removal does to their money is read before it is proposed
    if (name === T.members.remove) {
      const what = row.locator("details");
      await what.locator("summary").getByText(T.members.removing, { exact: true }).click();
      await what.locator("p").first().waitFor();
      check((await what.locator("p").first().innerText()).length > 20, "it is not said what a removal does");
    }
    await row.getByRole("button", { name, exact: true }).click();
    await idle(anna);
  };
  await proposes(dora, T.members.grant);
  await again(bruno);
  await press(bruno, T.proposals.title, T.proposals.approve);
  const last = await saves(bruno, T.group.title, T.moved.download);
  await again(anna);
  await proposes(bruno, T.members.remove);
  await again(dora);
  await press(dora, T.proposals.title, T.proposals.approve);
  await again(bruno);
  check(inOrder(await saves(bruno, T.account.outside, T.kept.save)) === inOrder(last), "who is out has another group");
  await press(bruno, T.account.outside, T.kept.remove);
  await press(bruno, T.account.outside, T.kept.removeAnyway);
  await said(bruno, T.kept.removed);
  check((await card(bruno, T.account.outside).getByRole("button", { name: T.kept.save }).count()) === 0, "it is still there");

  // A server put back to before somebody changed key has every action, and
  // takes what the old key signs: who had read the change says so and signs
  // nothing there, until the server has the change again
  const carla = await person("carla");
  await join(anna, carla);
  await again(anna);
  await server.stop();
  // a member sees the group as it was, and has no history to start it again
  await again(carla);
  await card(carla, T.kept.title).getByText(T.kept.goesOn).waitFor();
  await card(carla, T.account.title).waitFor();
  check((await card(carla, T.kept.title).getByRole("button", { name: T.kept.save }).count()) === 0, "a member is offered a history that is not here");
  await card(carla, T.kept.cardTitle).getByText(T.kept.here).waitFor();
  server.aside("before");
  await server.start();
  await again(carla);
  await keep(carla, T.identity.replace);
  await press(carla, T.identity.title, T.identity.replaceNow);
  await again(anna);
  await server.stop();
  server.aside("changed");
  server.back("before");
  await server.start();
  await again(anna);
  const old = card(anna, T.lost.keyTitle);
  await old.getByText(carla.id.slice(0, 10)).waitFor();
  check((await card(anna, T.cash.title).count()) === 0 || (await card(anna, T.cash.title).getByRole("button", { name: T.cash.deposit }).count()) === 0, "money is recorded where an old key is back");
  if (process.env.SHOTS) await anna.p.screenshot({ path: process.env.SHOTS + "/old-key.png", fullPage: true });
  // it does not pass by looking again
  await again(anna);
  await old.waitFor();
  await server.stop();
  server.back("changed");
  await server.start();
  await again(anna);
  check((await old.count()) === 0, "the change of key is there, and is still said to be gone");
  const records = async (amount) => {
    await again(anna);
    await anna.p.locator("select[name=cash-member]").selectOption(carla.id);
    await anna.p.locator("input[name=cash]").fill(amount);
    await press(anna, T.cash.title, T.cash.deposit);
    await said(anna, new RegExp(T.done.deposited(T.amount(100 * amount))("\n").split("\n")[0]));
  };
  await records("9");

  // A copy that is damaged is as none, and the next reading takes its place
  const spoil = (how) => anna.p.evaluate((how) => new Promise((done, fail) => {
    const opening = indexedDB.open("reactivegas");
    opening.onsuccess = () => {
      const all = opening.result.transaction("kept", "readwrite"), groups = all.objectStore("kept");
      const group = "somebody";
      groups.openCursor().onsuccess = ({ target: { result: at } }) => {
        if (!at) return;
        const { from, ...rest } = at.value;
        at.update(how === "none" ? rest : { ...rest, from, news: { [group]: null } });
        at.continue();
      };
      all.oncomplete = () => (opening.result.close(), done());
      all.onabort = fail;
    };
  }), how);
  await spoil("null");
  await records("8");
  await spoil("none");
  await records("6");

  unheard();
  await close();
  // the rules refused once, as they had to
  const refused = problems.findIndex((said) => said.includes("another release"));
  if (refused >= 0) problems.splice(refused, 1);
  if (problems.length) throw new Error(JSON.stringify(problems));
  return "the group is read without its server";
}
