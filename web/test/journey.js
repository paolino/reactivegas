// Three people, three browser profiles, one group: election, collection,
// pledge, vote, purchase, refund. Run with a page of a browser that has
// opened the server's address.
async (page) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const problems = [];
  const person = async (name) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 } });
    context.setDefaultTimeout(8000);
    const p = await context.newPage();
    // refusals the page expects show here too: not signed in, not a member, not there
    p.on("console", (m) => m.type() === "error" && !/status of (401|403|404|410|422|429)/.test(m.text()) && problems.push(name + ": " + m.text()));
    p.on("pageerror", (e) => problems.push(name + ": " + e.message));
    await p.goto(url);
    await p.getByRole("button", { name: "Create my identity" }).click();
    await p.getByRole("heading", { name: "Your groups" }).waitFor();
    return { name, p };
  };
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const card = (w, title) => w.p.locator("section").filter({ has: w.p.getByRole("heading", { name: title, exact: true }) });
  const idle = (w) => w.p.locator(".busy").waitFor({ state: "detached" });
  const press = async (w, where, name) => {
    await where.getByRole("button", { name, exact: true }).first().click();
    await idle(w);
  };
  const said = async (w, text) => w.p.getByRole("status").getByText(text).waitFor({ timeout: 5000 });
  const refused = async (w, text) => w.p.getByRole("alert").getByText(text).waitFor({ timeout: 5000 });
  const again = (w) => press(w, card(w, "This group"), "Read again");
  // folded away until it is needed
  const replace = async (w) => {
    const part = card(w, "Your identity").locator("details:not([open]) > summary", { hasText: "If you lost a device" });
    if (await part.count()) await part.click();
    await press(w, card(w, "Your identity"), "Replace my key");
  };
  const row = (w, name) => card(w, "Members").locator("details").filter({ has: w.p.locator(".who", { hasText: name }) });
  const outsider = "You are not a member of this group";
  const reads = async (w) => (await card(w, "Members").count()) + (await card(w, "Your account").count());
  // Follow the group's address: a change of its last part alone loads nothing
  const follow = async (w, link) => {
    await w.p.goto(link);
    await w.p.reload();
    await idle(w);
  };
  // Ask to join the group at this address; give back the request and keep the
  // identifier it is for
  const ask = async (w, link, introducer) => {
    await follow(w, link);
    check((await reads(w)) === 0, w.name + " reads a group before joining");
    if (introducer) await w.p.locator("select[name=introduce]").selectOption(introducer);
    await press(w, card(w, "Join this group"), "Ask to join");
    const asked = card(w, outsider);
    w.id = await asked.locator("code:not(.request)").innerText();
    check((await reads(w)) === 0, w.name + " reads a group before being added");
    return asked.locator("code.request").innerText();
  };
  const add = async (w, request, shown) => {
    await w.p.locator("input[name=add]").fill(request);
    await press(w, card(w, "Members"), "Add");
    await card(w, "Members").getByText(shown).waitFor();
    await press(w, card(w, "Members"), "Add them");
    await said(w, "Added.");
  };
  const create = async (w) => {
    await w.p.locator("select[name=majority]").selectOption("moreThanHalf");
    await w.p.locator("input[name=silence]").fill("14");
    await w.p.locator("input[name=wait]").fill("3");
    await press(w, card(w, "Start a new group"), "Create the group");
    await card(w, "This group").waitFor();
    return w.p.url();
  };

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");

  const link = await create(anna);
  for (const w of [bruno, carla]) {
    const request = await ask(w, link);
    await add(anna, request, "No introduction");
    const r = row(anna, w.id.slice(0, 10));
    await r.locator("summary").click();
    await r.locator("input").fill(w.name);
    await press(anna, r, "Save");
    await press(w, card(w, outsider), "Read again");
    check((await reads(w)) === 2, w.name + " does not read the group once added");
  }
  // somebody who asked and was not added reads nothing
  const dora = await person("dora");
  await ask(dora, link);
  await press(dora, card(dora, outsider), "Read again");
  check((await reads(dora)) === 0, "a stranger reads the group");

  // election: one admin decides alone, then two decide together
  await press(anna, row(anna, "bruno"), "Propose as admin");
  await press(anna, card(anna, "Proposals"), "Approve");
  await said(anna, "Approved.");
  await again(bruno);
  const carlaAtBruno = row(bruno, carla.id.slice(0, 10));
  await carlaAtBruno.locator("summary").click();
  await press(bruno, carlaAtBruno, "Propose as admin");
  await again(anna);
  await press(anna, card(anna, "Proposals"), "Approve");

  // collection
  for (const [id, amount] of [[bruno.id, "50"], [carla.id, "100,50"]]) {
    await anna.p.locator("select[name=cash-member]").selectOption(id);
    await anna.p.locator("input[name=cash]").fill(amount);
    await press(anna, card(anna, "Record cash"), "They gave me cash");
    await said(anna, "Deposit recorded.");
  }

  // pledge
  await anna.p.locator("input[name=purchase]").fill("oil");
  await press(anna, card(anna, "Open a purchase"), "Open");
  await again(bruno);
  await bruno.p.locator("input[name=pledge-oil]").fill("900");
  await press(bruno, card(bruno, "oil"), "Pledge");
  await refused(bruno, "does not hold enough");
  await bruno.p.locator("input[name=pledge-oil]").fill("20");
  await press(bruno, card(bruno, "oil"), "Pledge");
  await again(carla);
  await carla.p.locator("input[name=pledge-oil]").fill("30");
  await press(carla, card(carla, "oil"), "Pledge");
  await again(anna);
  await press(anna, card(anna, "oil"), "Accept");
  await press(anna, card(anna, "oil"), "Accept");

  // vote and purchase
  await press(anna, card(anna, "oil"), "Ask the admins to vote");
  await again(bruno);
  await press(bruno, card(bruno, "oil"), "Vote yes");
  await again(carla);
  await press(carla, card(carla, "oil"), "Vote yes");
  await again(anna);
  await press(anna, card(anna, "oil"), "Pay the supplier");
  await said(anna, "Paid from your cash.");

  // refund
  await again(bruno);
  await bruno.p.locator("input[name=purchase]").fill("wine");
  await press(bruno, card(bruno, "Open a purchase"), "Open");
  await again(carla);
  await carla.p.locator("input[name=pledge-wine]").fill("10");
  await press(carla, card(carla, "wine"), "Pledge");
  await again(bruno);
  await press(bruno, card(bruno, "wine"), "Accept");
  await press(bruno, card(bruno, "wine"), "Ask the admins to vote");
  for (const w of [anna, carla]) {
    await again(w);
    await press(w, card(w, "wine"), "Vote no");
  }
  await again(bruno);
  await press(bruno, card(bruno, "wine"), "Close it and return the pledges");
  // a browser with all that Bruno's had: refused once he replaces his key
  const lost = { name: "lost", p: await (await browser.newContext({ storageState: await bruno.p.context().storageState() })).newPage() };
  lost.p.setDefaultTimeout(8000);
  await lost.p.goto(link);
  await replace(bruno);
  await said(bruno, "on any device");
  await lost.p.locator("input[name=donate]").fill("9");
  await press(lost, card(lost, "Common fund"), "Record a donation");
  await refused(lost, "not the ones in use");
  await lost.p.context().close();
  // two tabs at once: one has read the history, the other replaces the key
  // before the first goes on. What the slow one keeps is not written over it.
  const slow = { name: "slow", p: await bruno.p.context().newPage() };
  await slow.p.goto(link);
  await idle(slow);
  let read, go;
  const hasRead = new Promise((r) => (read = r)), goOn = new Promise((r) => (go = r));
  await slow.p.route("**/kel/*", async (route) => {
    const response = await route.fetch();
    read();
    await goOn;
    await route.fulfill({ response });
  }, { times: 1 });
  await card(slow, "Your identity").getByText("If you lost a device").click();
  await card(slow, "Your identity").getByRole("button", { name: "Replace my key" }).click();
  await hasRead;
  await replace(bruno);
  await said(bruno, "on any device");
  go();
  await slow.p.getByRole("alert").waitFor();
  await slow.p.close();
  await bruno.p.reload();
  await idle(bruno);
  await replace(bruno);
  await said(bruno, "on any device");
  await bruno.p.locator("input[name=donate]").fill("5");
  await press(bruno, card(bruno, "Common fund"), "Record a donation");
  await said(bruno, "Added to the common fund.");
  await again(carla);

  const balance = (w) => card(w, "Your account").locator(".big").innerText();
  const result = { bruno: await balance(bruno), carla: await balance(carla), anna: await balance(anna), problems };
  const want = { bruno: "30.00", carla: "70.50", anna: "0.00" };
  if (problems.length) throw new Error(JSON.stringify(problems));
  for (const k of Object.keys(want)) if (result[k] !== want[k]) throw new Error(JSON.stringify(result));
  // a second group: bruno asks to join it as the one anna knows in the first
  const choir = new URLSearchParams(new URL(link).hash.slice(1)).get("group");
  await anna.p.locator(`input[name="name-group ${choir}"]`).fill("choir");
  await press(anna, card(anna, "This group"), "Save");
  await press(anna, card(anna, "This group"), "Another group");
  const club = await create(anna);
  await add(anna, await ask(bruno, club, choir), "This is bruno, as you know them in the group choir (checked).");
  await row(anna, "bruno").waitFor();
  await press(bruno, card(bruno, outsider), "Read again");
  // a removed member reads it no more
  await add(anna, await ask(carla, club), "No introduction");
  const gone = row(anna, carla.id.slice(0, 10));
  await press(carla, card(carla, outsider), "Read again");
  check((await reads(carla)) === 2, "carla does not read the second group");
  await gone.locator("summary").click();
  await press(anna, gone, "Propose to remove");
  await press(anna, card(anna, "Proposals"), "Approve");
  await said(anna, "Approved.");
  await press(carla, card(carla, "This group"), "Read again");
  await card(carla, outsider).waitFor();
  check((await reads(carla)) === 0, "a removed member reads the group");
  // a new key is in every group
  await replace(bruno);
  await said(bruno, "on any device");
  await card(bruno, "Your groups").getByText("you are a member").nth(1).waitFor();
  check((await bruno.p.getByRole("alert").count()) === 0, "replacing the key left something undone");
  await follow(bruno, link);
  await bruno.p.locator("input[name=donate]").fill("1");
  await press(bruno, card(bruno, "Common fund"), "Record a donation");
  await said(bruno, "Added to the common fund.");
  // a server with no room: the request is kept, and sent again later
  const emma = await person("emma");
  await follow(emma, link);
  const refusal = (status, error, detail) => (route) =>
    route.fulfill({ status, contentType: "application/json", body: JSON.stringify({ error, detail }) });
  await emma.p.route("**/kel", refusal(429, "tooManyWaiting", ""), { times: 1 });
  await press(emma, card(emma, "Join this group"), "Ask to join");
  await refused(emma, "Try again another day");
  await press(emma, card(emma, outsider), "Send it again");
  await card(emma, outsider).locator("code.request").waitFor();
  // a group that moved says where it went
  await anna.p.route("**/groups/*", refusal(410, "movedAway", "https://gas.example.org"));
  await press(anna, card(anna, "This group"), "Read again");
  await refused(anna, "This group has moved to https://gas.example.org");
  if (problems.length) throw new Error(JSON.stringify(problems));
  for (const w of [anna, bruno, carla, dora, emma]) await w.p.context().close();
  return result;
}
