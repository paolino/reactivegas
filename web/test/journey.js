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
    p.on("console", (m) => m.type() === "error" && !m.text().includes("422") && problems.push(name + ": " + m.text()));
    p.on("pageerror", (e) => problems.push(name + ": " + e.message));
    await p.goto(url);
    await p.getByRole("button", { name: "Create my identity" }).click();
    await p.getByText("Give this identifier").waitFor();
    const id = await p.locator("code").first().innerText();
    return { name, p, id };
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

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");

  await anna.p.locator("select[name=majority]").selectOption("moreThanHalf");
  await anna.p.locator("input[name=silence]").fill("14");
  await anna.p.locator("input[name=wait]").fill("3");
  await press(anna, card(anna, "Start a new group"), "Create the group");
  const link = anna.p.url();
  for (const w of [bruno, carla]) {
    await anna.p.locator("input[name=add]").fill(w.id);
    await press(anna, card(anna, "Members"), "Add");
    const r = row(anna, w.id.slice(0, 10));
    await r.locator("summary").click();
    await r.locator("input").fill(w.name);
    await press(anna, r, "Save");
    await w.p.goto(link);
    await w.p.reload();
    await idle(w);
  }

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
  for (const w of [anna, bruno, carla]) await w.p.context().close();
  return result;
}
