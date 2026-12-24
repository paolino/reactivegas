// Three people, three browser profiles, one group: election, collection,
// pledge, vote, purchase, refund. Run with a page of a browser that has
// opened the server's address.
async (page, T) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const problems = [];
  const person = async (name) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: T.code });
    context.setDefaultTimeout(8000);
    const p = await context.newPage();
    p.on("console", (m) => m.type() === "error" && !m.text().includes("422") && problems.push(name + ": " + m.text()));
    p.on("pageerror", (e) => problems.push(name + ": " + e.message));
    await p.goto(url);
    await p.getByRole("button", { name: T.join.button }).click();
    await p.getByText(T.entrance.give).waitFor();
    // the page knows at once that there is no copy of the new identity
    await p.getByText(T.identity.copyNotThere).waitFor();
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
  // In another language no English is left, identifiers aside
  const noEnglish = async (w) => {
    if (T.code === "en") return;
    const shown = await w.p.locator("main").evaluate((main) => {
      const copy = main.cloneNode(true);
      copy.querySelectorAll("code, select[name=language]").forEach((e) => e.remove());
      document.body.append(copy);
      copy.querySelectorAll("details").forEach((e) => (e.open = true));
      const text = copy.innerText;
      copy.remove();
      return text;
    });
    const left = shown.match(/(^|\s)(the|you|your|is|are|of|and|members?|group|pledged?|vote|admins?|cash|purchase)(?=[\s.,:]|$)/i);
    if (left) problems.push(w.name + " reads English: " + shown.slice(Math.max(0, left.index - 40), left.index + 40));
  };
  const again = (w) => press(w, card(w, T.group.title), T.group.readAgain);
  // folded away until it is needed
  const replace = async (w) => {
    const part = card(w, T.identity.title).locator("details:not([open]) > summary", { hasText: T.identity.lost });
    if (await part.count()) await part.click();
    await press(w, card(w, T.identity.title), T.identity.replace);
  };
  const row = (w, name) => card(w, T.members.title).locator("details").filter({ has: w.p.locator(".who", { hasText: name }) });

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");

  await anna.p.locator("select[name=majority]").selectOption("moreThanHalf");
  await anna.p.locator("input[name=silence]").fill("14");
  await anna.p.locator("input[name=wait]").fill("3");
  await press(anna, card(anna, T.entrance.startTitle), T.entrance.create);
  const link = anna.p.url();
  for (const w of [bruno, carla]) {
    await anna.p.locator("input[name=add]").fill(w.id);
    await press(anna, card(anna, T.members.title), T.members.add);
    const r = row(anna, w.id.slice(0, 10));
    await r.locator("summary").click();
    await r.locator("input").fill(w.name);
    await press(anna, r, T.members.save);
    await w.p.goto(link);
    await w.p.reload();
    await idle(w);
  }

  // election: one admin decides alone, then two decide together
  await press(anna, row(anna, "bruno"), T.members.grant);
  await press(anna, card(anna, T.proposals.title), T.proposals.approve);
  await said(anna, T.done.approved);
  await again(bruno);
  const carlaAtBruno = row(bruno, carla.id.slice(0, 10));
  await carlaAtBruno.locator("summary").click();
  await press(bruno, carlaAtBruno, T.members.grant);
  await again(anna);
  await press(anna, card(anna, T.proposals.title), T.proposals.approve);

  // collection
  for (const [id, amount] of [[bruno.id, "50"], [carla.id, "100,50"]]) {
    await anna.p.locator("select[name=cash-member]").selectOption(id);
    await anna.p.locator("input[name=cash]").fill(amount);
    await press(anna, card(anna, T.cash.title), T.cash.deposit);
    await said(anna, T.done.deposited);
  }

  // pledge
  await anna.p.locator("input[name=purchase]").fill("oil");
  await press(anna, card(anna, T.purchase.openTitle), T.purchase.open);
  await again(bruno);
  await bruno.p.locator("input[name=pledge-oil]").fill("900");
  await press(bruno, card(bruno, "oil"), T.purchase.pledge);
  await refused(bruno, T.refusals.balanceTooLow);
  await bruno.p.locator("input[name=pledge-oil]").fill("20");
  await press(bruno, card(bruno, "oil"), T.purchase.pledge);
  await again(carla);
  await carla.p.locator("input[name=pledge-oil]").fill("30");
  await press(carla, card(carla, "oil"), T.purchase.pledge);
  await again(anna);
  await press(anna, card(anna, "oil"), T.purchase.accept);
  await press(anna, card(anna, "oil"), T.purchase.accept);

  // vote and purchase
  await press(anna, card(anna, "oil"), T.purchase.ask);
  await again(bruno);
  await press(bruno, card(bruno, "oil"), T.vote.yes);
  await again(carla);
  await press(carla, card(carla, "oil"), T.vote.yes);
  await again(anna);
  await press(anna, card(anna, "oil"), T.purchase.pay);
  await said(anna, T.done.paid);

  // refund
  await again(bruno);
  await bruno.p.locator("input[name=purchase]").fill("wine");
  await press(bruno, card(bruno, T.purchase.openTitle), T.purchase.open);
  await again(carla);
  await carla.p.locator("input[name=pledge-wine]").fill("10");
  await press(carla, card(carla, "wine"), T.purchase.pledge);
  await again(bruno);
  await press(bruno, card(bruno, "wine"), T.purchase.accept);
  await press(bruno, card(bruno, "wine"), T.purchase.ask);
  for (const w of [anna, carla]) {
    await again(w);
    await press(w, card(w, "wine"), T.vote.no);
  }
  await again(bruno);
  await press(bruno, card(bruno, "wine"), T.purchase.close);
  // a browser with all that Bruno's had: refused once he replaces his key
  const lost = { name: "lost", p: await (await browser.newContext({ storageState: await bruno.p.context().storageState(), locale: T.code })).newPage() };
  lost.p.setDefaultTimeout(8000);
  await lost.p.goto(link);
  await replace(bruno);
  await said(bruno, T.done.keyReplaced);
  await lost.p.locator("input[name=donate]").fill("9");
  await press(lost, card(lost, T.fund.title), T.fund.donate);
  await refused(lost, T.refusals.wrongKeys);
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
  await card(slow, T.identity.title).getByText(T.identity.lost).click();
  await card(slow, T.identity.title).getByRole("button", { name: T.identity.replace }).click();
  await hasRead;
  await replace(bruno);
  await said(bruno, T.done.keyReplaced);
  go();
  await slow.p.getByRole("alert").waitFor();
  await slow.p.close();
  await bruno.p.reload();
  await idle(bruno);
  await replace(bruno);
  await said(bruno, T.done.keyReplaced);
  await bruno.p.locator("input[name=donate]").fill("5");
  await press(bruno, card(bruno, T.fund.title), T.fund.donate);
  await said(bruno, T.done.donated);
  await again(carla);

  const balance = (w) => card(w, T.account.title).locator(".big").innerText();
  const result = { bruno: await balance(bruno), carla: await balance(carla), anna: await balance(anna), problems };
  const want = { bruno: T.amount(3000), carla: T.amount(7050), anna: T.amount(0) };
  for (const w of [anna, bruno, carla]) await noEnglish(w);
  if (problems.length) throw new Error(JSON.stringify(problems));
  for (const k of Object.keys(want)) if (result[k] !== want[k]) throw new Error(JSON.stringify(result));
  for (const w of [anna, bruno, carla]) await w.p.context().close();
  return result;
}
