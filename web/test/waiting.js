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
  const { card, again, idle, press, said, visitor, person, create, ask, add, admitted, close } =
    people(page.context().browser(), page.url(), T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };

  const anna = await person("anna");
  const link = await create(anna);
  const carla = await person("carla"), erin = await person("erin");
  const carlas = await ask(carla, link);
  const erins = await ask(erin, link);
  await card(carla, T.identity.title).locator("details:not([open]) > summary", { hasText: T.identity.lost }).click();
  await press(carla, T.identity.title, T.identity.replace);
  await said(carla, T.done.keyReplaced);
  // Three more save their identity while they wait; one of them says who they
  // are from a group of their own
  const password = "parola della nonna";
  const save = async (w) => {
    for (const name of ["identity-password", "identity-again"])
      await card(w, T.identity.title).locator(`input[name=${name}]`).fill(password);
    const [file] = await Promise.all([w.p.waitForEvent("download"), press(w, T.identity.title, T.identity.saveFile)]);
    return file.path();
  };
  const restore = async (name, path) => {
    const w = await visitor(name, link);
    const bring = card(w, T.join.already);
    await bring.locator("details:not([open]) > summary").evaluateAll((titles) => titles.forEach((title) => title.click()));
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
  await press(hana, T.invite.invited, T.invite.ask);
  await card(hana, T.account.outside).getByRole("button", { name: T.groups.sendAgain, exact: true }).waitFor();
  await hana.p.unroute("**/kel", cutting);
  // the browser's own word for the request cut here
  const cut = problems.findIndex((p) => p.startsWith("hana: ") && p.includes("net::ERR_FAILED"));
  if (cut >= 0) problems.splice(cut, 1);
  const hanas = await ask(onPhone, link);
  const sendIt = () => card(hana, T.account.outside).getByRole("button", { name: T.groups.sendAgain, exact: true });
  await must("with a request that waits, the one that never left is offered", async () => {
    await again(hana);
    check((await sendIt().count()) === 0, "offered to send it");
    check((await card(hana, T.account.outside).locator("code").last().innerText()) === onPhone.id, "another identity");
  });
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
    await press(lamp, T.moved.notHereTitle, T.group.another);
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
