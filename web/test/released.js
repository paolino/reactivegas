// A group made by the release before this one stays. What that program left —
// the server's file, the terminal folders, a browser's storage, identity files,
// a downloaded file of the group — is used by this one: the server serves the
// group on, everybody goes on where they were, and the file can be taken to a
// server that waits for the admins. Nobody is told what is not so. Run with a
// page of a browser, a server on the recorded file, a server that has nothing,
// the command line, a writer of its folders, the words of the page, what was
// recorded and the downloaded file.
async (page, [kept, fresh], cli, folder, people, T, made, file) => {
  const problems = [];
  const { card, again, idle, press, said, visitor, close } =
    people(page.context().browser(), kept.url, T, problems, { lasting: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("released: " + what);
  };
  // the recorded files name the server they were made against
  const here = kept.url.replace(/\/$/, ""), there = fresh.url.replace(/\/$/, "");
  const moved = (value) => JSON.parse(JSON.stringify(value).replaceAll(made.at, here));
  const home = (who) => "released-" + T.code + "-" + who;
  for (const [who, files] of Object.entries(made.homes)) folder(home(who), made.group, moved(files));
  const shown = async (who) => JSON.parse(await cli(home(who), "group", "show", "--json"));
  const members = [...Object.values(made.ids), made.homes.anna.identity.identities[0].identity];

  // The terminal, on the server that was upgraded
  for (const who of ["anna", "bruno", "carla", "dora"]) {
    const now = await shown(who);
    check(now.group === made.group && members.every((m) => now.members.includes(m)), who + " is not shown the group");
    check(now.admins.length === 3 && now.money.accounts[made.ids.dora] === 3000, who + " is shown other admins or money");
  }

  const askedAbout = (w) => card(w, T.elsewhere.questionTitle);
  const waits = (w) => card(w, T.elsewhere.waitingTitle);
  const nothingOdd = async (w, what) => {
    check((await w.p.getByRole("alert").count()) === 0, what + ": " + (await w.p.getByRole("alert").allInnerTexts()).join(" "));
    check((await askedAbout(w).count()) === 0 && (await waits(w).count()) === 0, what + ": said to have moved");
  };

  // Dora's browser, with what the released page had stored in it
  const dora = await visitor("dora", kept.url + "words.js");
  await dora.p.evaluate(async ({ local, groups }) => {
    for (const [key, value] of Object.entries(local)) localStorage.setItem(key, value);
    const db = await new Promise((done) => {
      const opening = indexedDB.open("reactivegas", 1);
      opening.onupgradeneeded = () => opening.result.createObjectStore("groups");
      opening.onsuccess = () => done(opening.result);
    });
    const all = db.transaction("groups", "readwrite");
    for (const [key, value] of Object.entries(groups)) all.objectStore("groups").put(value, key);
    await new Promise((done) => (all.oncomplete = done));
    db.close();
  }, moved(made.browser));
  const link = kept.url + "#group=" + made.group;
  await dora.p.goto(link);
  await again(dora);
  await card(dora, T.supply.askFor).waitFor();
  await nothingOdd(dora, "the upgraded page");

  // it goes on
  await cli(home("anna"), "money", "deposit", made.ids.dora, "5");
  check((await shown("dora")).money.accounts[made.ids.dora] === 3500, "money given after the upgrade is not there");
  await again(dora);
  await card(dora, T.supply.askFor).waitFor();
  await nothingOdd(dora, "read again");

  // at an address that knows nothing of this browser
  const openIdentity = async (w, who) => {
    const takes = w.p.locator("section").filter({ has: w.p.locator("input[name=open-file]") });
    await takes.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await w.p.locator("input[name=open-file]").setInputFiles({
      name: "identity.json", mimeType: "application/json", buffer: Buffer.from(JSON.stringify(made.identities[who])),
    });
    await w.p.locator("input[name=open-password]").fill(made.password);
    await takes.getByRole("button", { name: T.identity.openFile, exact: true }).click();
    await idle(w);
  };
  const erin = await visitor("erin", link);
  await idle(erin);
  await openIdentity(erin, "erin");
  await card(erin, T.supply.askFor).waitFor();
  await nothingOdd(erin, "from an identity file of before");

  // The old server gone, the downloaded file goes to one that has nothing
  await kept.stop();
  const anna = await visitor("anna", fresh.url);
  await idle(anna);
  await card(anna, T.moved.startTitle).locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  await anna.p.locator("input[name=group-file]").setInputFiles({ name: "group.json", mimeType: "application/json", buffer: file });
  await press(anna, T.moved.startTitle, T.moved.start);
  await said(anna, T.done.waits);
  await anna.p.goto(fresh.url + "#group=" + made.group);
  await idle(anna);
  await openIdentity(anna, "anna");
  await waits(anna).getByText(T.elsewhere.noneSaid).waitFor();
  await waits(anna).getByText(T.elsewhere.more(2)).waitFor();
  await press(anna, T.elsewhere.waitingTitle, T.elsewhere.sign);
  await said(anna, T.done.comeSigned);

  // the file is older than what bruno and dora have read since: they are told,
  // and do not go on by themselves
  const refusedFor = async (flag, ...args) => {
    try {
      await cli(...args);
    } catch (refused) {
      return String(refused.stderr).includes(flag);
    }
    return false;
  };
  const follow = (who, ...flags) => [home(who), "group", "follow", "--server", there, ...flags];
  check(await refusedFor("--anyway", ...follow("bruno")), "what is missing is not told to an admin");
  await cli(...follow("bruno", "--anyway"));
  await cli(home("bruno"), "group", "come");
  // a member is asked too before going on where the admins brought the group
  check(await refusedFor("--anyway", ...follow("dora")), "what is missing is not told to a member");
  check(await refusedFor("--yes", ...follow("dora", "--anyway")), "a member follows without being asked");
  await cli(...follow("dora", "--anyway", "--yes"));
  check((await shown("dora")).money.accounts[made.ids.dora] === 3000, "the new server has not what the file had");

  await again(anna);
  await card(anna, T.supply.askFor).waitFor();
  await nothingOdd(anna, "when it opened");
  const later = await visitor("later", fresh.url + "#group=" + made.group);
  await idle(later);
  await openIdentity(later, "dora");
  // the file of before says only where the group was: that is asked from, with
  // nothing to compare, until it is answered
  await askedAbout(later).getByText(made.at).first().waitFor({ timeout: 3000 });
  await again(later);
  await askedAbout(later).getByText(made.at).first().waitFor({ timeout: 3000 });
  check((await card(later, T.supply.askFor).count()) === 0, "something can be signed before the member said so");
  await press(later, T.elsewhere.questionTitle, T.elsewhere.goOn);
  await card(later, T.supply.askFor).waitFor();
  await nothingOdd(later, "at the new server from an identity file");

  // the browser says so of each request to a server that is gone
  for (let i = problems.length; i--; ) if (/Failed to load resource|Failed to fetch|NetworkError|Load failed/.test(problems[i])) problems.splice(i, 1);
  await close();
  if (problems.length) throw new Error(JSON.stringify(problems));
  return "a group of the release before is served, read and brought elsewhere";
}
