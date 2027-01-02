// A group taken from one server to another, in the page. A member who is no
// admin downloads it; its only admin votes it away; the server it left says
// where it went and records nothing more; and there somebody starts it from
// its file, on a server that takes groups in on request, after being allowed.
// Its members go on with the identity they had. Run with a page of a browser
// that has opened the first server, the address of the second, what allows a
// group there, and the words of the page.
async (page, there, allow, people, T) => {
  const problems = [];
  const { card, again, idle, press, said, visitor, person, follow, create, ask, add, join, close, somebody, unshut, keep } =
    people(page.context().browser(), page.url(), T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const refused = (w, text) => w.p.getByRole("alert").getByText(text).waitFor();
  const moved = new URL(there).origin;
  const address = new URL(there).host;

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
  // what restores or restarts is closed on the first screen
  const unfold = (w, title) =>
    card(w, title).locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  const start = async (w, bytes) => {
    await unfold(w, T.moved.startTitle);
    await w.p.locator("input[name=group-file]").setInputFiles(given("group.json", bytes));
    await press(w, T.moved.startTitle, T.moved.start);
  };
  const password = "six words for a file of mine";
  const saveIdentity = async (w) => {
    await keep(w, T.first.file);
    await w.p.locator("input[name=identity-password]").fill(password);
    await w.p.locator("input[name=identity-again]").fill(password);
    return file(w, T.identity.title, T.identity.saveFile);
  };
  // on the page of somebody this browser does not know yet
  const openIdentity = async (w, bytes) => {
    await unfold(w, T.join.already);
    await w.p.locator("input[name=open-file]").setInputFiles(given("identity.json", bytes));
    await w.p.locator("input[name=file-password]").fill(password);
    await press(w, T.join.already, T.identity.openFile);
  };
  const deposit = async (admin, member, amount) => {
    await admin.p.locator("select[name=cash-member]").selectOption(member.id);
    await admin.p.locator("input[name=cash]").fill(amount);
    await press(admin, T.cash.title, T.cash.deposit);
    await said(admin, somebody((name) => T.done.deposited(T.amount(Math.round(parseFloat(amount.replace(",", ".")) * 100)))(name)));
  };
  const owns = async (w, member, cents) => {
    const row = card(w, T.members.title).locator("details:has(> summary .who)").filter({ has: w.p.locator("code", { hasText: member.id }) });
    await row.locator("> summary").getByText(T.amount(cents), { exact: true }).waitFor();
  };

  const anna = await person("anna"), bruno = await person("bruno");
  const link = await create(anna);
  const group = anna.id;
  await join(anna, bruno);
  // somebody asks to join, and is not added before the group moves
  const carla = await person("carla");
  const asked = await ask(carla, link);
  await deposit(anna, bruno, "10");

  // any member takes the whole group
  await again(bruno);
  const early = await file(bruno, T.group.title, T.moved.download);
  await said(bruno, T.done.downloaded);
  check(JSON.parse(early).copy === "kelgroups 1", "the file is not a copy of a group");
  check(JSON.parse(early).group === group, "the file is of another group");
  check(await card(bruno, T.group.title).locator("details").count() === 0, "a member who is no admin is offered to move the group");

  // at the other server, somebody it does not know: what is no copy is said,
  // and a group is taken in only after being asked
  const dora = await visitor("dora", `${moved}/#group=${group}`);
  await start(dora, Buffer.from("{}"));
  await refused(dora, T.refusals.notACopy);
  const changed = JSON.parse(early);
  // the longest history, the admin's: one taken out of its middle breaks it
  const longest = changed.kels.reduce((a, b) => (b.length > a.length ? b : a));
  check(longest.length > 2, "no history long enough to damage");
  longest.splice(1, 1);
  await start(dora, Buffer.from(JSON.stringify(changed)));
  await refused(dora, T.refusals.badHistory);
  await start(dora, early);
  await card(dora, T.moved.startTitle).getByText(T.moved.askFirst("ada@example.org")).waitFor();
  await card(dora, T.moved.startTitle).locator("code", { hasText: group }).waitFor();
  await allow(group);
  // and where its admins did not vote it, it waits for them to say so
  await start(dora, early);
  await said(dora, T.done.waits);

  // the only admin moves it, reading first what happens. A change of the rules
  // that is still open goes with it, and cannot be approved here any more
  await again(anna);
  const form = card(anna, T.rules.title);
  await form.locator("summary").getByText(T.rules.change, { exact: true }).click();
  await form.getByRole("button", { name: T.settings.everyone, exact: true }).click();
  await press(anna, T.rules.title, T.rules.propose);
  await said(anna, T.done.proposed);
  await card(anna, T.group.title).locator("summary").getByText(T.moved.moveTitle).click();
  await anna.p.locator("input[name=move]").fill("not a server");
  await press(anna, T.group.title, T.moved.propose);
  await refused(anna, T.refusals.notAnAddress);
  // a server that does not answer from here cannot say its key: it is typed
  const silent = (route) => route.fulfill({ status: 503, body: "" });
  await anna.p.route(`${moved}/server`, silent);
  await anna.p.locator("input[name=move]").fill(address);
  await press(anna, T.group.title, T.moved.propose);
  await card(anna, T.group.title).getByText(T.server.keyNotKnown(moved)).waitFor();
  await anna.p.locator("input[name=move-key]").fill("D123");
  await press(anna, T.group.title, T.moved.confirm);
  await refused(anna, T.refusals.notAServerKey);
  await press(anna, T.group.title, T.moved.notNow);
  await anna.p.unroute(`${moved}/server`, silent);
  await anna.p.locator("input[name=move]").fill(` HTTP://${address}/ `);
  await press(anna, T.group.title, T.moved.propose);
  await card(anna, T.group.title).getByText(T.moved.before(moved)).waitFor();
  await card(anna, T.group.title).getByText(T.moved.theirKey("|").split("|")[0], { exact: false }).waitFor();
  await press(anna, T.group.title, T.moved.notNow);
  check(await card(anna, T.proposals.title).locator(".proposal").count() === 1, "the move is proposed already");
  await press(anna, T.group.title, T.moved.propose);
  await press(anna, T.group.title, T.moved.confirm);
  await said(anna, T.done.proposed);
  await card(anna, T.proposals.title).getByText(T.proposals.move(address)).waitFor();
  await card(anna, T.group.title).getByText(T.moved.already).waitFor();
  // who approves reads whose key they approve
  await card(anna, T.proposals.title).getByText(T.proposals.signsWith("")).waitFor();
  await card(anna, T.proposals.title).getByText(T.proposals.compareKey, { exact: true }).waitFor();
  // and a removal that is still open goes with it too
  const row = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ has: anna.p.locator("code", { hasText: bruno.id }) });
  await row.locator("> summary").click();
  await row.getByRole("button", { name: T.members.remove, exact: true }).click();
  await idle(anna);
  await card(anna, T.proposals.title).locator(".proposal").filter({ hasText: T.proposals.move(address) })
    .getByRole("button", { name: T.proposals.approve, exact: true }).click();
  await idle(anna);

  // the server it left says where it went, and offers nothing to sign
  const gone = async (w) => {
    await card(w, T.moved.title).getByText(T.moved.gone(moved)).waitFor();
    const to = await card(w, T.moved.title).getByRole("link", { name: T.moved.openThere }).getAttribute("href");
    check(to === `${moved}/#group=${group}&moved`, "the link does not open the group there: " + to);
    for (const title of [T.purchase.openTitle, T.cash.title, T.between.title])
      check(await card(w, title).count() === 0, w.name + " is offered " + title + " on a group that moved");
    check(await w.p.locator("input[name=add]").count() === 0, "a member can be added to a group that moved");
    for (const name of [T.group.leave, T.proposals.approve, T.fund.donate])
      check(await w.p.getByRole("button", { name, exact: true }).count() === 0, w.name + " is offered " + name);
    await owns(w, bruno, 1000);
  };
  await gone(anna);
  await again(bruno);
  await gone(bruno);
  // whom the removal is about reads it as said to them, as before the move
  const removal = card(bruno, T.proposals.title).locator(".proposal").filter({ hasText: T.proposals.removeYou });
  await removal.getByText(T.proposals.removingYou.account(T.amount(1000))).waitFor({ timeout: 3000 });
  const late = await file(bruno, T.moved.title, T.moved.download);
  const brunos = await saveIdentity(bruno);
  const annas = await saveIdentity(anna);

  // who follows its link without an identity there is asked for the one they had
  const follower = await visitor("follower", `${moved}/#group=${group}&moved`);
  await card(follower, T.moved.wereIn).locator("input[name=open-file]").waitFor({ state: "attached" });

  // at the new address before the group: the identity is taken, and the page
  // says what is missing and starts the group from its file
  await follow(bruno, `${moved}/#group=${group}`);
  await card(bruno, T.join.already).getByText(T.moved.memberAlready).waitFor();
  await openIdentity(bruno, brunos);
  // the early file left the group waiting there, and the one with the vote,
  // brought on its page, ends the waiting
  await said(bruno, T.done.identityHere);
  await card(bruno, T.elsewhere.waitingTitle).getByText(T.elsewhere.noneSaid).waitFor();
  // meanwhile nobody is told whom to give their cash to
  const told = () => card(bruno, T.group.leaveTitle).getByText(T.group.youMember("|").split("|")[0], { exact: false });
  await card(bruno, T.group.leaveTitle).waitFor();
  check(await told().count() === 0, "a member of a waiting group is told whom to give their cash to");
  await start(bruno, late);
  await said(bruno, T.done.started);
  await owns(bruno, bruno, 1000);
  await card(bruno, T.elsewhere.waitingTitle).waitFor({ state: "detached" });
  await told().waitFor({ timeout: 8000 });
  check(await card(bruno, T.moved.title).count() === 0, "the group says it moved where it is");

  // who comes after finds it there, and it goes on
  await follow(anna, `${moved}/#group=${group}`);
  await openIdentity(anna, annas);
  await said(anna, T.done.identityHere);
  await deposit(anna, bruno, "5");
  await again(bruno);
  await owns(bruno, bruno, 1500);
  // the server it moved to never heard of who had asked: the request brings
  // what it needs
  await add(anna, asked, T.adding.noIntroduction);
  await owns(anna, carla, 0);

  // its file given again changes nothing
  await start(dora, late);
  await said(dora, T.done.alreadyHere);

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "a group downloaded, voted away, started from its file where it moved, and gone on with there";
}
