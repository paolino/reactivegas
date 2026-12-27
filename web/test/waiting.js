// People ask to join, and strangers take their places before an admin has
// added them; one had replaced their key while waiting. Who still has the
// browser they asked from meets no dead end: reading again asks again, and who
// is added goes on with the new key. In another browser, with a saved file, the
// request is written again as the same identity, or the page says that it
// cannot be: it never makes a second one.
// `flood` asks to join a group more often than it has places for. Run with a
// page of a browser that has opened the server's address.
async (page, flood, people, T) => {
  const problems = [];
  const { card, again, idle, press, said, visitor, person, follow, create, ask, add, admitted, askToJoin, close, unshut } =
    people(page.context().browser(), page.url(), T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };

  const anna = await person("anna");
  const link = await create(anna);
  const carla = await person("carla"), erin = await person("erin");
  const carlas = await ask(carla, link);
  const erins = await ask(erin, link);
  await unshut(carla);
  await card(carla, T.identity.title).locator("details:not([open]) > summary", { hasText: T.identity.lost }).click();
  await press(carla, T.identity.title, T.identity.replace);
  await said(carla, T.done.keyReplaced);
  // Three more save their identity while they wait; one of them says who they
  // are from a group of their own
  const password = "parola della nonna";
  const save = async (w) => {
    await unshut(w);
    for (const name of ["identity-password", "identity-again"])
      await card(w, T.identity.title).locator(`input[name=${name}]`).fill(password);
    const [file] = await Promise.all([w.p.waitForEvent("download"), press(w, T.identity.title, T.identity.saveFile)]);
    return file.path();
  };
  const restore = async (name, path, prepare = async () => {}) => {
    const w = await visitor(name, link);
    await prepare(w);
    const bring = card(w, T.join.already);
    await bring.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await bring.locator("input[name=open-file]").setInputFiles(path);
    await bring.locator("input[name=open-password]").fill(password);
    await press(w, T.join.already, T.identity.openFile);
    // what would be passed to an admin is taken here
    await w.p.evaluate(() =>
      Object.defineProperty(navigator, "share", { value: async (d) => void (window.passed = d.url), configurable: true }));
    return w;
  };
  const send = async (w, title) => {
    await card(w, title).getByRole("button", { name: T.groups.askAgain, exact: true }).click({ timeout: 3000 });
    await idle(w);
  };
  // the browser's own words for the requests cut or refused here
  const forget = (who) => {
    for (let i = problems.length - 1; i >= 0; i--)
      if (problems[i].startsWith(who) && /net::ERR_FAILED|status of 429/.test(problems[i])) problems.splice(i, 1);
  };
  const places = (w) => w.p.evaluate((group) => Object.keys(localStorage)
    .filter((k) => k.startsWith("group:") && JSON.parse(localStorage[k]).entry.group === group).length, anna.id);
  const failed = [];
  const must = async (what, look) => {
    try {
      await look();
    } catch (e) {
      failed.push(what + " (" + String(e.message).split("\n")[0].slice(0, 120) + ")");
    }
  };
  const dora = await person("dora"), gino = await person("gino"), fabio = await person("fabio");
  await ask(dora, link);
  await ask(gino, link);
  await create(fabio);
  const theirs = fabio.id;
  await ask(fabio, link, theirs);
  const doraFile = await save(dora), ginoFile = await save(gino), fabioFile = await save(fabio);
  const early = await restore("early", fabioFile);
  await must("who had said who they are is not told that the request no longer says it", async () => {
    await send(early, T.account.outside);
    await early.p.getByRole("status").getByText(T.done.introductionLost).waitFor({ timeout: 3000 });
    check((await places(early)) === 1, "a second identity");
  });

  // Asked on a computer, where the request did not leave, and then on a phone:
  // the one that reached the server is the one, and the other is never sent
  const hana = await person("hana");
  const onPhone = await restore("hana's phone", await save(hana));
  const cutting = (route) => (route.request().method() === "POST" ? route.abort() : route.fallback());
  await hana.p.route("**/kel", cutting);
  await hana.p.goto(link);
  await again(hana);
  await askToJoin(hana);
  await card(hana, T.account.outside).getByRole("button", { name: T.groups.sendAgain, exact: true }).waitFor();
  await hana.p.unroute("**/kel", cutting);
  forget("hana: ");
  const hanas = await ask(onPhone, link);
  const sendIt = () => card(hana, T.account.outside).getByRole("button", { name: T.groups.sendAgain, exact: true });
  await must("with a request that waits, the one that never left is offered", async () => {
    await again(hana);
    check((await sendIt().count()) === 0, "offered to send it");
    check((await card(hana, T.account.outside).locator("code").last().innerText()) === onPhone.id, "another identity");
  });
  // Saved on the computer, which holds both: on a laptop the one the server
  // knows is the one, also where the file puts the other first
  const laptop = await restore("hana's laptop", await save(hana));
  await must("from a file, the identity never sent is taken for the one that waits", async () => {
    const waits = card(laptop, T.account.outside).locator("code").last();
    await waits.waitFor({ timeout: 3000 });
    check((await waits.innerText()) === onPhone.id, "another identity");
    check((await card(laptop, T.moved.notHereTitle).count()) === 0, "told that the server has no trace");
  });
  const field = (w, name, value) => card(w, T.identity.title).locator(`input[name=${name}]`).fill(value);
  await add(anna, hanas, T.adding.noIntroduction);
  await must("who is a member under one identity is sent a second request", async () => {
    await again(hana);
    // as who reads the page would: what is offered is pressed
    if (await sendIt().count()) {
      await sendIt().click();
      await idle(hana);
    }
    await card(hana, T.members.title).waitFor({ timeout: 3000 });
    check((await card(hana, T.invite.waiting).count()) === 0, "a request is shown");
    await press(hana, T.group.leaveTitle, T.group.another);
    const listed = card(hana, T.groups.title).getByRole("button", { name: T.entrance.open, exact: true });
    check((await listed.count()) === 1, "the group is listed more than once");
  });

  // there, a copy is left and the key replaced as the identity that is in: the
  // one never sent is no group left behind
  await must("on the laptop, a copy or a new key is refused for the identity never sent", async () => {
    const signed = [];
    laptop.p.on("request", (r) => {
      if (r.method() === "POST" && r.url().endsWith("/lists")) signed.push(Boolean(r.headers().authorization));
    });
    await again(laptop);
    await card(laptop, T.identity.title).locator("details").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    const locked = async () => {
      await field(laptop, "identity-name", "hana " + T.code);
      await field(laptop, "identity-password", password);
      await field(laptop, "identity-again", password);
    };
    await locked();
    await press(laptop, T.identity.title, T.identity.leaveCopy);
    await said(laptop, T.done.copyLeft);
    await locked();
    await press(laptop, T.identity.title, T.identity.replace);
    await said(laptop, T.done.keyReplaced);
    check(signed.length > 0 && signed.every(Boolean), "the list was written as nobody: " + signed);
  });

  // Two requests that both reached the server: a phone that did not get the
  // list asked on its own
  const ivo = await person("ivo");
  const early_ivo = await save(ivo);
  const ivosPhone = await restore("ivo's phone", early_ivo);
  ivo.request = await ask(ivo, link);
  const listless = (route) => (route.request().method() === "GET" ? route.abort() : route.fallback());
  await ivosPhone.p.route("**/lists/**", listless);
  const ivos = await ask(ivosPhone, link);
  await ivosPhone.p.unroute("**/lists/**", listless);
  forget("ivo's phone: ");
  await again(ivosPhone);
  await add(anna, ivos, T.adding.noIntroduction);
  const busy = (route) =>
    (route.request().postData() ?? "").includes(ivosPhone.id) ? route.fulfill({ status: 429, body: "" }) : route.fallback();
  await ivo.p.route("**/sessions", busy);
  await must("a busy server is taken for not being a member yet", async () => {
    await again(ivo);
    await ivo.p.getByRole("alert").getByText(T.refusals.status429).waitFor({ timeout: 3000 });
    check((await card(ivo, T.invite.waiting).count()) === 0, "a request is shown as waiting");
    check((await card(ivo, T.account.outside).count()) === 0, "told that no admin has added them");
    await press(ivo, T.group.title, T.group.another);
    const row = card(ivo, T.groups.title);
    check((await row.getByText(T.groups.notMember).count()) === 0, "listed as not a member");
  });
  await ivo.p.unroute("**/sessions", busy);
  forget("ivo: ");
  await add(anna, ivo.request, T.adding.noIntroduction);
  await must("who is in twice is not told so, nor what a removal does", async () => {
    await follow(ivo, link);
    await card(ivo, T.members.title).waitFor({ timeout: 3000 });
    const shown = await ivo.p.locator("main").innerText();
    const [one, other] = [ivo.id, ivosPhone.id].map((id) => id.slice(0, 10));
    check(shown.includes(T.group.twice([one, other])) || shown.includes(T.group.twice([other, one])), "not said");
    const pledged = T.code === "en" ? "Money in a pledge is not on the account" : "denaro impegnato in un acquisto non è sul conto";
    check(shown.includes(pledged), "nothing of pledges");
  });

  // A third time, from a tablet that did not get the list either
  const unlisting = (w) => w.p.route("**/lists/**", listless);
  const ivosTablet = await restore("ivo's tablet", early_ivo, unlisting);
  const thirds = await ask(ivosTablet, link);
  await ivosTablet.p.unroute("**/lists/**", listless);
  forget("ivo's tablet: ");
  await again(ivosTablet);
  await add(anna, thirds, T.adding.noIntroduction);
  // something for the first of the three to sign later
  await anna.p.locator("select[name=cash-member]").selectOption(ivo.id);
  await anna.p.locator("input[name=cash]").fill("5");
  await press(anna, T.cash.title, T.cash.deposit);
  await card(anna, T.purchase.openTitle).locator("input").fill("twine");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  // the note about being in more than once, whatever it says of how often
  const about = T.code === "en" ? "You are in this group" : "Sei in questo gruppo";
  const notes = async (w) => (await w.p.locator("p.note").allInnerTexts()).filter((t) => t.startsWith(about));
  const all = [ivo.id, ivosPhone.id, ivosTablet.id].map((id) => id.slice(0, 10));
  await must("who is in three times is not told so", async () => {
    await follow(ivo, link);
    await card(ivo, T.members.title).waitFor({ timeout: 3000 });
    const [said, ...more] = await notes(ivo);
    check(said && more.length === 0 && all.every((id) => said.includes(id)), "said: " + JSON.stringify([said, ...more]));
  });
  const mine = ivo.id.slice(0, 10);
  const remove = async (gone) => {
    const line = card(anna, T.members.title).locator("details").filter({ hasText: gone });
    if ((await line.getAttribute("open")) === null) await line.locator("summary").click();
    await line.getByRole("button", { name: T.members.remove, exact: true }).click();
    await idle(anna);
    const yes = card(anna, T.proposals.title).getByRole("button", { name: T.proposals.approve, exact: true });
    if (await yes.count()) {
      await yes.first().click();
      await idle(anna);
    }
  };
  // one is removed, and the page is loaded: it is in twice
  await remove(all[2]);
  await follow(ivo, link);
  await card(ivo, T.members.title).waitFor();
  // then another, while the page is open: it says so no more once it has read
  // the group again, here by signing
  await remove(all[1]);
  await must("the note stays in an open page after the other one was removed", async () => {
    check((await notes(ivo)).length === 1, "it was not there to begin with");
    await card(ivo, "twine").locator("input").first().fill("1");
    await press(ivo, "twine", T.purchase.pledge);
    await said(ivo, T.done.pledged(T.amount(100)));
    check((await card(ivo, T.members.title).getByText(all[1]).count()) === 0, "the page has not read that one was removed");
    const still = await notes(ivo);
    check(still.length === 0, "still said: " + still.join(" | "));
  });

  // Asked twice and added once, and the key then replaced on the device that
  // was added: the other one holds the old key beside an identity that waits
  const lea = await person("lea");
  const leasPhone = await restore("lea's phone", await save(lea));
  const early_lea = await save(lea);
  const lists = /\/lists($|\/)/;
  const cut = (route) => route.abort();
  await lea.p.route(lists, cut);
  const leasOwn = await ask(lea, link);
  const leas = await ask(leasPhone, link);
  await add(anna, leas, T.adding.noIntroduction);
  await again(leasPhone);
  await leasPhone.p.route(lists, cut);
  await lea.p.unroute(lists, cut);
  await card(leasPhone, T.identity.title).locator("details").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  await press(leasPhone, T.identity.title, T.identity.replace);
  await said(leasPhone, T.done.keyReplaced);
  await again(lea);
  await must("a key replaced elsewhere is not said before the request that waits", async () => {
    await card(lea, T.moved.untakenTitle).getByText(T.moved.keyReplaced).waitFor({ timeout: 3000 });
    check((await lea.p.getByRole("button", { name: T.groups.askAgain, exact: true }).count()) === 0, "the request is offered");
    check((await card(lea, T.invite.waiting).count()) === 0, "a request is shown as waiting");
    await press(lea, T.moved.untakenTitle, T.groups.askTitle);
    check((await card(lea, T.groups.title).getByText(T.groups.notMember).count()) === 0, "listed as not a member");
  });
  // A third device asks too and is added: two will get the new key
  const leasTablet = await restore("lea's tablet", early_lea, (w) => w.p.route(lists, cut));
  const tablets = await ask(leasTablet, link);
  await add(anna, tablets, T.adding.noIntroduction);
  await leasTablet.p.unroute(lists, cut);
  await again(leasTablet);
  await again(lea);
  await must("a new key is said to be everywhere when the member's was not replaced", async () => {
    await again(lea);
    if (await card(lea, T.moved.untakenTitle).count()) await press(lea, T.moved.untakenTitle, T.groups.askTitle);
    await card(lea, T.identity.title).locator("details").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await press(lea, T.identity.title, T.identity.replace);
    await lea.p.getByRole("alert").getByText(leasPhone.id.slice(0, 10)).waitFor({ timeout: 3000 });
    check((await lea.p.getByRole("status").getByText(T.done.keyReplaced).count()) === 0, "said to be replaced everywhere");
  });
  // The phone's identity is taken out and the computer's added: the old key
  // stays beside it for good
  await remove(leasPhone.id.slice(0, 10));
  await add(anna, leasOwn, T.adding.noIntroduction);
  await must("a key that stays old beside one removed is not named, or is to be tried again", async () => {
    await again(lea);
    await card(lea, T.identity.title).locator("details").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await press(lea, T.identity.title, T.identity.replace);
    const alert = lea.p.getByRole("alert");
    await alert.waitFor({ timeout: 3000 });
    const shown = await alert.innerText();
    for (const [what, id] of [["the one that keeps the old key", leasPhone.id], ["one that got the new key", lea.id],
      ["the other that got the new key", leasTablet.id]])
      check(shown.includes(id.slice(0, 10)), what + " is not named: " + shown);
    check(/your other identities there|le altre tue identità/i.test(shown), "two are spoken of as one: " + shown);
    check(!shown.includes(T.problem.pressAgain), "it is to be tried again");
  });
  forget("lea: ");
  forget("lea's phone: ");
  forget("lea's tablet: ");

  await flood(anna.id);

  // before being added: the page asks again by itself, and says what is so
  await press(erin, T.invite.waiting, T.group.readAgain);
  await card(erin, T.invite.waiting).waitFor();
  for (const said of [T.refusals.wrongKeys, T.refusals.notProven])
    check((await erin.p.getByText(said).count()) === 0, "erin is told of keys replaced elsewhere");

  // added from the request, which holds the first key: the new one follows
  await add(anna, carlas, T.adding.noIntroduction);
  await press(carla, T.invite.waiting, T.group.readAgain);
  await said(carla, T.done.olderSent);
  await card(carla, T.members.title).waitFor();
  await add(anna, erins, T.adding.noIntroduction);
  await admitted(erin);

  // Without an introduction, the identity writes its request again: it is the
  // same one, from the button and from asking to join
  const stick = await restore("stick", doraFile);
  await must("who lost the place is told that the group is not on this server", async () => {
    const shown = await stick.p.locator("main").innerText();
    const untrue = T.code === "en" ? "This group is not on this server" : "Questo gruppo non è su questo server";
    check(!shown.includes(untrue), "told so");
    check(shown.includes(T.moved.notHereWaiting), "not told that the place may be gone");
  });
  await must("who lost the place cannot send the request from a saved file", async () => {
    await send(stick, T.moved.notHereTitle);
    const asked = card(stick, T.invite.waiting);
    await asked.waitFor({ timeout: 3000 });
    check((await asked.locator("code.mine").innerText()) === dora.id, "another identity");
    check((await places(stick)) === 1, "a second identity");
    await add(anna, await asked.locator("code.request").textContent(), T.adding.noIntroduction);
    await admitted(stick);
  });
  const lamp = await restore("lamp", ginoFile);
  await must("who lost the place cannot ask to join again from a saved file", async () => {
    await press(lamp, T.moved.notHereTitle, T.groups.askTitle);
    await lamp.p.locator("input[name=join-group]").fill(anna.id);
    await press(lamp, T.groups.askTitle, T.groups.ask);
    const asked = card(lamp, T.invite.waiting);
    await asked.waitFor({ timeout: 3000 });
    check((await asked.locator("code.mine").innerText()) === gino.id, "another identity");
    check((await places(lamp)) === 1, "a second identity");
  });
  // With one, only where it was made
  const tablet = await restore("tablet", fabioFile);
  await must("who cannot write the request again is not told where it can be sent from", async () => {
    await send(tablet, T.moved.notHereTitle);
    await tablet.p.getByRole("alert").getByText(T.problem.cannotWrite).waitFor({ timeout: 3000 });
    check((await card(tablet, T.invite.waiting).count()) === 0, "a request is shown");
    check((await places(tablet)) === 1, "a second identity");
  });

  if (failed.length) throw new Error(T.code + ": " + failed.length + " places\n - " + failed.join("\n - "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "lost places taken again, and a replaced key sent again";
}
