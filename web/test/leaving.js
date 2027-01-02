// A server that stops helping, and the group goes on without its word. It is
// stopped for good: who had read the group is told what comes next; at another
// server somebody gives it the file, and two of three admins sign there that
// the group goes on, the third being silent; a member who follows is told how
// the group got there before going on. At a third server one admin brings, by
// that signature alone, a file from before the others were admins: the member
// is told who is not an admin there, and keeps what they had. Run with a page
// of a browser, the three servers, which only this journey uses, and the words
// of the page.
async (page, [old, fresh, forged], people, T) => {
  const problems = [];
  const { card, again, idle, press, said, person, create, join, close, unshut, keep } =
    people(page.context().browser(), old.url, T, problems, { lasting: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("leaving: " + what);
  };
  // the browser says so of each request to a server that is gone
  const unheard = () => {
    for (let i = problems.length; i--; ) if (/Failed to load resource|Failed to fetch|NetworkError|Load failed/.test(problems[i])) problems.splice(i, 1);
  };
  // what comes before the names, in a sentence with names in it
  const lead = (sentence) => sentence("\u0000").split("\u0000")[0];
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

  // What a button writes to a file
  const file = async (w, title, name) => {
    const [download] = await Promise.all([
      w.p.waitForEvent("download"),
      card(w, title).getByRole("button", { name, exact: true }).click(),
    ]);
    await idle(w);
    const chunks = [];
    for await (const chunk of await download.createReadStream()) chunks.push(chunk);
    return Buffer.concat(chunks);
  };
  const given = (name, buffer) => ({ name, mimeType: "application/json", buffer });
  const unfold = (w, title) =>
    card(w, title).locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  const password = "six words for a file of mine";
  const saveIdentity = async (w) => {
    await keep(w, T.first.file);
    await w.p.locator("input[name=identity-password]").fill(password);
    await w.p.locator("input[name=identity-again]").fill(password);
    return file(w, T.identity.title, T.identity.saveFile);
  };
  // at an address that knows nothing of this browser
  const openIdentity = async (w, bytes) => {
    // the card that takes it is called by where the person came from
    const takes = w.p.locator("section").filter({ has: w.p.locator("input[name=open-file]") });
    await takes.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await w.p.locator("input[name=open-file]").setInputFiles(given("identity.json", bytes));
    await w.p.locator("input[name=file-password]").fill(password);
    await takes.getByRole("button", { name: T.identity.openFile, exact: true }).click();
    await idle(w);
  };
  const giveFile = async (w, server, bytes) => {
    await w.p.goto(server.url);
    await idle(w);
    await unfold(w, T.moved.startTitle);
    await w.p.locator("input[name=group-file]").setInputFiles(given("group.json", bytes));
    await press(w, T.moved.startTitle, T.moved.start);
    await said(w, T.done.waits);
  };
  const arrive = async (w, server, group, identity) => {
    await w.p.goto(server.url + "#group=" + group);
    await idle(w);
    await openIdentity(w, identity);
  };

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla"), dora = await person("dora");
  await create(anna);
  const group = anna.id;
  await join(anna, bruno, carla, dora);
  // a file of the group from the days when anna was its only admin
  await again(anna);
  const early = await file(anna, T.group.title, T.moved.download);
  const grant = async (who) => {
    const row = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ has: anna.p.locator("code", { hasText: who.id }) });
    await row.locator("> summary").click();
    await row.getByRole("button", { name: T.members.grant, exact: true }).click();
    await idle(anna);
  };
  // alone, anna's yes is a press of its own
  await grant(bruno);
  await press(anna, T.proposals.title, T.proposals.approve);
  // of two admins, both
  await grant(carla);
  await again(bruno);
  await press(bruno, T.proposals.title, T.proposals.approve);
  await said(bruno, T.done.approved);


  await again(dora);
  await again(carla);
  check((await settled(bruno)) === 12 && (await settled(dora)) === 12, "the page is not kept whole");
  await again(anna);
  await card(anna, T.identity.title).getByText(T.identity.adminWhy).waitFor();
  check((await card(dora, T.identity.title).getByText(T.identity.adminWhy).count()) === 0, "a member who is no admin is told what admins do");
  const whole = await file(anna, T.group.title, T.moved.download);
  const annas = await saveIdentity(anna), brunos = await saveIdentity(bruno), doras = await saveIdentity(dora);

  // The server is gone for good. An admin reads what the admins can do, a
  // member whom to talk to
  await old.stop();
  await again(bruno);
  await card(bruno, T.kept.title).getByText(T.kept.adminsNext).waitFor();
  await again(dora);
  await card(dora, T.kept.title).getByText(lead(T.kept.talkTo)).waitFor();
  check((await card(dora, T.kept.title).getByText(T.kept.adminsNext).count()) === 0, "a member is told to do what admins do");

  // At the new server the group waits
  await giveFile(anna, fresh, whole);
  await openIdentity(anna, annas);
  const waits = (w) => card(w, T.elsewhere.waitingTitle);
  await waits(anna).getByText(T.elsewhere.noneSaid).waitFor();
  await waits(anna).getByText(T.elsewhere.firstSign).waitFor();
  await waits(anna).getByText(T.elsewhere.more(2)).waitFor();
  await waits(anna).getByText(T.elsewhere.knownAt(new URL(old.url).origin)).waitFor();
  await waits(anna).getByText(lead(T.elsewhere.admins)).waitFor();
  check((await card(anna, T.supply.askFor).count()) === 0, "something can be asked for while the group waits");
  await press(anna, T.elsewhere.waitingTitle, T.elsewhere.sign);
  await said(anna, T.done.comeSigned);
  await waits(anna).getByText(T.elsewhere.youSaid).waitFor();
  await waits(anna).getByText(T.elsewhere.more(1)).waitFor();

  // the second of three opens it
  await arrive(bruno, fresh, group, brunos);
  await waits(bruno).getByText(T.elsewhere.more(1)).waitFor();
  await press(bruno, T.elsewhere.waitingTitle, T.elsewhere.sign);
  await card(bruno, T.supply.askFor).waitFor();
  check((await waits(bruno).count()) === 0, "a group that is here is said to wait");
  const asked = (w) => card(w, T.elsewhere.questionTitle);
  check((await asked(bruno).count()) === 0, "who signed it there is asked about it");
  await again(anna);
  await card(anna, T.supply.askFor).waitFor();
  check((await asked(anna).count()) === 0, "who signed it there is asked about it later");

  // A member follows: all they had is there, and they are told once how it got
  // there before anything can be signed
  await arrive(dora, fresh, group, doras);
  await asked(dora).getByText(new URL(old.url).origin).waitFor();
  check((await asked(dora).getByText(T.elsewhere.lacks).count()) === 0, "a group that has everything is said to lack");
  check((await asked(dora).getByText(lead(T.elsewhere.gone)).count()) === 0, "an admin is said to be gone");
  check((await card(dora, T.supply.askFor).count()) === 0, "something can be signed before the member said so");
  await press(dora, T.elsewhere.questionTitle, T.elsewhere.goOn);
  await card(dora, T.supply.askFor).waitFor();
  check((await asked(dora).count()) === 0, "it is asked after the answer");
  await again(dora);
  await card(dora, T.supply.askFor).waitFor();
  check((await asked(dora).count()) === 0, "it is asked a second time");

  // A third server, and the early file: anna, its only admin then, brings it
  // alone. That takes nobody back to it, not even her: the group she had seen
  // has three admins
  await giveFile(anna, forged, early);
  await openIdentity(anna, annas);
  await waits(anna).getByText(T.elsewhere.waitsWithout("\u0000").split("\u0000")[0]).waitFor();
  await press(anna, T.elsewhere.waitingTitle, T.elsewhere.sign);
  const alone = async (w) => {
    await asked(w).getByText(T.elsewhere.lacks).waitFor();
    check((await asked(w).getByRole("button", { name: T.elsewhere.goOn, exact: true }).count()) === 0, "one admin alone takes others back");
    check((await card(w, T.supply.askFor).count()) === 0, "something can be signed on the other file");
  };
  await alone(anna);

  // The member is told what is not there and who is no admin there, and keeps
  // what they had
  await arrive(dora, forged, group, doras);
  await alone(dora);
  await asked(dora).getByText(lead(T.elsewhere.gone)).waitFor();
  await asked(dora).getByText(bruno.id.slice(0, 10)).first().waitFor();
  check((await dora.p.evaluate(() => document.documentElement.scrollWidth)) <= 390, "the question scrolls sideways");
  await press(dora, T.elsewhere.questionTitle, T.elsewhere.notThisOne);
  check((await asked(dora).count()) === 0, "the group that was refused stays on show");
  await dora.p.goto(fresh.url + "#group=" + group);
  await idle(dora);
  await card(dora, T.supply.askFor).waitFor();

  // a page asks the stopped server for news until it is closed
  await close();
  unheard();
  if (problems.length) throw new Error(JSON.stringify(problems));
  return "the group goes on without its server, and another file of it is told apart";
}
