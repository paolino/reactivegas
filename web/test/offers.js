// A button is there when the rules accept it from this person now; where the
// reason is not plain, a sentence says what is missing in its place. Every
// button looked at here is also put to the rules the page runs (rules.wasm),
// without recording anything, so that the two cannot come to disagree unseen.
// Run with a page of a browser that has opened the server's address.
async (page, loader) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const problems = [];
  const contexts = [];

  const card = (w, title) => w.p.locator("section").filter({ has: w.p.getByRole("heading", { name: title, exact: true }) });
  const button = (w, title, name) => card(w, title).getByRole("button", { name, exact: true });
  const idle = (w) => w.p.locator(".busy").waitFor({ state: "detached" });
  const press = async (w, title, name, nth = 0) => {
    await button(w, title, name).nth(nth).click();
    await idle(w);
  };
  const said = (w, text) => w.p.getByRole("status").getByText(text).waitFor();
  const again = (w) => press(w, "This group", "Read again");
  const row = (w, id) => card(w, "Members").locator("details").filter({ has: w.p.locator("code", { hasText: id }) });
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const same = (got, want, what) => check(got === want, `${what}: ${got}, not ${want}`);
  const says = async (w, title, text, what) => same(await card(w, title).getByText(text).count(), 1, what);

  const person = async (name) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 } });
    contexts.push(context);
    context.setDefaultTimeout(8000);
    const p = await context.newPage();
    p.on("console", (m) => m.type() === "error" && !/422|409/.test(m.text()) && problems.push(name + ": " + m.text()));
    p.on("pageerror", (e) => problems.push(name + ": " + e.message));
    await p.goto(url);
    await p.getByRole("button", { name: "Create my identity" }).click();
    await p.getByText("Give this identifier").waitFor();
    const id = await p.locator("code").first().innerText();
    return { name, p, id };
  };

  const groupOf = async (admin, ...others) => {
    await admin.p.locator("select[name=majority]").selectOption("moreThanHalf");
    await admin.p.locator("input[name=silence]").fill("14");
    await admin.p.locator("input[name=wait]").fill("3");
    await press(admin, "Start a new group", "Create the group");
    for (const w of others) {
      await admin.p.locator("input[name=add]").fill(w.id);
      await press(admin, "Members", "Add");
      await w.p.goto(admin.p.url());
      await w.p.reload();
      await idle(w);
    }
  };

  // The rules, asked as the page asks them: its own loader of rules.wasm,
  // handed to a browser that has the page
  await page.route(url + "/rules-for-the-test.js", (route) => route.fulfill({ contentType: "text/javascript", body: loader }));
  const rules = async (question) => JSON.parse(await page.evaluate(async (q) => {
    const { askImpl } = await import("/rules-for-the-test.js");
    return new Promise((done, fail) => askImpl(q)((e) => () => fail(e))((a) => () => done(a))());
  }, JSON.stringify(question)));
  const json = async (address) => (await fetch(url + address)).json();

  // Sign payloads as this person, one on top of the other, on the group as it
  // is now; nothing is sent
  const signed = async (w, payloads) => {
    const me = await w.p.evaluate(() => JSON.parse(localStorage.getItem("identity")));
    const group = new URLSearchParams(new URL(w.p.url()).hash.slice(1)).get("group");
    const index = await json("/groups/" + group);
    const histories = {};
    for (const k of index.kels) histories[k.prefix] = await json("/kel/" + k.prefix);
    const events = [];
    let head = index.head;
    const now = Math.floor(Date.now() / 1000);
    for (const payload of payloads) {
      const made = await rules({
        ask: "sign", history: histories[me.identity], secrets: me.secrets,
        time: now, place: { group, head }, tried: [], payload,
      });
      check(made.ok, "not signed: " + JSON.stringify(made));
      events.push(made.ok.event);
      histories[me.identity] = [...histories[me.identity], made.ok.event];
      head = made.ok.signed;
    }
    return { events, seen: await rules({ ask: "see", group, head, histories, now }) };
  };
  const send = async (w, payload) => {
    const { events, seen } = await signed(w, [payload]);
    check(seen.ok, "refused: " + seen.detail);
    const answer = await fetch(url + "/actions", { method: "POST", body: JSON.stringify(events[0]) });
    check(answer.ok, "not recorded: " + (await answer.text()));
  };
  // The button is there exactly when the rules would take what it sends
  const offered = async (w, title, name, ...payloads) => {
    const { seen } = await signed(w, payloads);
    const there = (await button(w, title, name).count()) > 0;
    same(there, !!seen.ok, `${w.name}, ${title}, ${name} (the rules: ${seen.ok ? "accepted" : seen.detail})`);
    return there;
  };
  const app = (data) => ({ t: "app", data });

  const waiting = "Accept or refuse the waiting pledges first.";
  const negative = "the common fund is negative";
  const lastAdmin = "You are the only admin";
  const posts = async (w, act) => {
    let sent = 0;
    const count = (request) => request.method() === "POST" && sent++;
    w.p.on("request", count);
    await act();
    await idle(w);
    w.p.off("request", count);
    return sent;
  };

  const ada = await person("ada"), bo = await person("bo"), cy = await person("cy");
  await groupOf(ada, bo, cy);
  const leave = { t: "leave" };

  // the only admin, with others in the group, cannot leave, and is told why
  check(!(await offered(ada, "This group", "Leave the group", leave)), "the only admin may leave");
  await says(ada, "This group", lastAdmin, "why the only admin cannot leave");
  await again(bo);
  check(await offered(bo, "This group", "Leave the group", leave), "a member may not leave");
  await row(ada, bo.id).locator("summary").click();
  await press(ada, "Members", "Propose as admin");
  await press(ada, "Proposals", "Approve");
  check(await offered(ada, "This group", "Leave the group", leave), "one of two admins may not leave");

  const cash = async (w, from, amount) => {
    await w.p.locator("select[name=cash-member]").selectOption(from.id);
    await w.p.locator("input[name=cash]").fill(amount);
    await press(w, "Record cash", "They gave me cash");
  };
  const open = async (w, name) => {
    await w.p.locator("input[name=purchase]").fill(name);
    await press(w, "Open a purchase", "Open");
  };
  const pledge = async (w, name, amount) => {
    await again(w);
    await w.p.locator(`input[name=pledge-${name}]`).fill(amount);
    await press(w, name, "Pledge");
  };
  await again(bo);
  await cash(bo, ada, "30");
  await again(ada);
  await cash(ada, cy, "20");
  await cash(ada, bo, "10");
  for (const name of ["rice", "oil"]) await open(ada, name);
  await pledge(cy, "rice", "5");
  await again(ada);
  await press(ada, "rice", "Accept");
  await pledge(ada, "rice", "5");

  // while a pledge waits, the buyer can neither cancel nor pay
  const fail = app({ t: "failPurchase", purchase: "rice" });
  const pay = [app({ t: "grantPermission", purchase: "rice" }), app({ t: "closePurchase", purchase: "rice" })];
  check(!(await offered(ada, "rice", "Cancel the purchase", fail)), "cancel with a pledge waiting");
  await says(ada, "rice", waiting, "why it cannot be cancelled");

  // two admins ask at once: both questions are shown, each with its votes, and
  // a third is not offered
  await again(bo);
  await press(ada, "rice", "Ask the admins to vote");
  await send(bo, app({ t: "askMoney", question: "purchase-rice-2", target: { t: "purchase", purchase: "rice" } }));
  await again(ada);
  same(await button(ada, "rice", "Vote yes").count(), 2, "questions shown on the purchase");
  same(await button(ada, "rice", "Ask the admins to vote").count(), 0, "a third question offered");
  await press(ada, "rice", "Vote yes", 0);
  await again(bo);
  await press(bo, "rice", "Vote yes", 0);
  await press(bo, "rice", "Vote no", 0);
  await again(ada);
  await press(ada, "rice", "Vote no");
  same(await button(ada, "rice", "Vote yes").count(), 0, "questions left open");

  check(!(await offered(ada, "rice", "Pay the supplier", ...pay)), "pay with a pledge waiting");
  await says(ada, "rice", waiting, "why it cannot be paid");

  // the page has not seen the latest pledge: nothing is sent, not even half
  await press(ada, "rice", "Accept");
  check(await offered(ada, "rice", "Pay the supplier", ...pay), "pay with nothing waiting");
  await pledge(bo, "rice", "5");
  same(await posts(ada, () => button(ada, "rice", "Pay the supplier").click()), 0, "actions sent with a pledge waiting");
  await ada.p.getByRole("alert").getByText("Nothing was sent").waitFor();
  await says(ada, "rice", waiting, "why nothing was sent");
  await press(ada, "rice", "Refuse");
  await pledge(cy, "oil", "1");
  await open(ada, "tea");

  // an admin who holds cash leaves: the common fund goes negative
  await again(ada);
  await again(bo);
  await press(bo, "This group", "Leave the group");
  await said(bo, "You left the group.");
  same(await posts(ada, () => button(ada, "rice", "Pay the supplier").click()), 0, "actions sent with the fund negative");
  await ada.p.getByRole("alert").getByText("Nothing was sent").waitFor();
  check(!(await offered(ada, "rice", "Pay the supplier", ...pay)), "pay with the fund negative");
  await says(ada, "rice", negative, "why it cannot be paid");
  const accept = app({ t: "acceptPledge", member: cy.id, purchase: "oil" });
  check(!(await offered(ada, "oil", "Accept", accept)), "accept with the fund negative");
  await says(ada, "oil", negative, "why the pledge cannot be accepted");
  check(await offered(ada, "oil", "Refuse", app({ t: "refusePledge", member: cy.id, purchase: "oil" })), "refuse");
  await ada.p.locator("select[name=cash-member]").selectOption(cy.id);
  check(!(await offered(ada, "Record cash", "I gave them cash back", app({ t: "withdraw", member: cy.id, amount: 100 }))), "cash back with the fund negative");
  await says(ada, "Record cash", negative, "why no cash goes back");
  await again(cy);
  check(!(await offered(cy, "tea", "Pledge", app({ t: "pledge", member: cy.id, purchase: "tea", amount: 100 }))), "pledge with the fund negative");
  await says(cy, "tea", negative, "why no pledge");
  await ada.p.locator("input[name=donate]").fill("40");
  await press(ada, "Common fund", "Record a donation");
  check(await offered(ada, "rice", "Pay the supplier", ...pay), "pay after a donation");
  check(await offered(ada, "oil", "Accept", accept), "accept after a donation");

  // a share needs enough for every member; an empty account cannot pledge
  const dee = await person("dee"), eli = await person("eli");
  await groupOf(dee, eli);
  await dee.p.locator("input[name=share]").fill("3");
  await press(dee, "Common fund", "Ask the admins to vote");
  await press(dee, "Common fund", "Vote yes");
  const shareOut = app({ t: "shareOut", amount: 300 });
  check(!(await offered(dee, "Common fund", "Return it now", shareOut)), "share with an empty fund");
  await says(dee, "Common fund", "holds less than 6.00", "why it cannot be returned");
  await dee.p.locator("input[name=donate]").fill("6");
  await press(dee, "Common fund", "Record a donation");
  check(await offered(dee, "Common fund", "Return it now", shareOut), "share with the fund just enough");
  await open(dee, "salt");
  await again(eli);
  check(!(await offered(eli, "salt", "Pledge", app({ t: "pledge", member: eli.id, purchase: "salt", amount: 1 }))), "pledge from nothing");
  await says(eli, "salt", "Your account is empty", "why nothing can be pledged");

  check(problems.length === 0, problems.join("\n"));
  for (const context of contexts) await context.close();
  return "what the page offers is what the rules accept";
};
