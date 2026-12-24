// A button is there when the rules accept it from this person now; where the
// reason is not plain, a sentence says what is missing in its place. Every
// button looked at here is also put to the rules the page runs (rules.wasm),
// without recording anything, so that the two cannot come to disagree unseen.
// Run with a page of a browser that has opened the server's address.
async (page, loader, sweeping) => {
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

  const { signed, sweep } = await sweeping(page, url, loader);
  const json = async (address) => (await fetch(url + address)).json();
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
  // whoever opens the group without being in it is offered nothing
  const outsider = await person("out"), stranger = (await person("str")).id;
  await outsider.p.goto(ada.p.url());
  await idle(outsider);
  same(await sweep(outsider, "somebody who is not a member", stranger), 0, "buttons for an outsider");
  const nobody = { p: await (await browser.newContext({ viewport: { width: 390, height: 844 } })).newPage() };
  contexts.push(nobody.p.context());
  await nobody.p.goto(ada.p.url());
  await idle(nobody);
  same(await sweep(nobody, "somebody with no identity", stranger), 0, "buttons for nobody");
  check((await sweep(cy, "a member who is no admin", stranger)) > 0, "a member is offered nothing");
  check((await sweep(ada, "an admin", stranger)) > 0, "an admin is offered nothing");
  await again(ada);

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
  await sweep(ada, "an admin with a negative fund", stranger);
  await sweep(cy, "a member with a negative fund", stranger);
  same(await sweep(bo, "a former member", stranger), 0, "buttons for a former member");
  await again(ada);
  await again(cy);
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

  // somebody who left with a pledge waiting is offered nothing about it
  const fay = await person("fay"), gus = await person("gus");
  await groupOf(fay, gus);
  // nobody has anything yet: no cash can be given back
  check((await sweep(fay, "an admin whose members have nothing", stranger)) > 0, "nothing offered");
  await says(fay, "Record cash", "No other member has money", "why no cash goes back");
  await cash(fay, gus, "20");
  await open(fay, "rice");
  await pledge(gus, "rice", "10");
  await press(gus, "This group", "Leave the group");
  await gus.p.reload();
  await idle(gus);
  same(await sweep(gus, "a former member with a pledge waiting", stranger), 0, "buttons for a former member");

  // the only member has nobody to take cash from or give it to
  const ida = await person("ida");
  await groupOf(ida);
  await ida.p.locator("input[name=donate]").fill("5");
  await press(ida, "Common fund", "Record a donation");
  await open(ida, "salt");
  check((await sweep(ida, "the only member", stranger)) > 0, "the only member is offered nothing");
  await says(ida, "Record cash", "nobody else to take cash from", "why no cash is recorded");

  // paying is two actions: the group is looked at again before each, also when
  // somebody signed in the meantime
  const pia = await person("pia"), quin = await person("quin"), rob = await person("rob");
  await groupOf(pia, quin, rob);
  await cash(pia, quin, "50");
  await cash(pia, rob, "10");
  const agreed = async (name) => {
    await again(pia);
    await open(pia, name);
    await pledge(quin, name, "5");
    await again(pia);
    await press(pia, name, "Accept");
    await press(pia, name, "Ask the admins to vote");
    await press(pia, name, "Vote yes");
  };
  // press Pay, and let something else be signed while the given step is on its way
  const payWhile = async (name, step, meanwhile) => {
    let sent = 0;
    await pia.p.route(url + "/actions", async (route) => {
      sent++;
      if (sent === step) await meanwhile();
      await route.continue();
    });
    await button(pia, name, "Pay the supplier").click();
    await pia.p.getByRole("alert").or(pia.p.getByRole("status").getByText("Paid from your cash.")).waitFor();
    await idle(pia);
    await pia.p.unroute(url + "/actions");
    return sent;
  };
  await agreed("rice");
  await open(pia, "oil");
  same(await payWhile("rice", 1, () => pledge(rob, "rice", "1")).catch(async (e) => e.message), 1, "actions sent when a pledge arrived before the first");
  await pia.p.getByRole("alert").getByText("Nothing was sent").waitFor();
  await says(pia, "rice", waiting, "why nothing was sent");
  await press(pia, "rice", "Refuse");
  same(await payWhile("rice", 1, () => pledge(rob, "oil", "1")), 3, "actions sent when another purchase moved");
  await said(pia, "Paid from your cash.");
  await agreed("jam");
  same(await payWhile("jam", 2, () => pledge(rob, "jam", "1")), 2, "actions sent when a pledge arrived between the two");
  await pia.p.getByRole("alert").getByText("The supplier was not paid").waitFor();
  await says(pia, "jam", waiting, "why the supplier was not paid");
  await press(pia, "jam", "Refuse");
  await press(pia, "jam", "Pay the supplier");
  await said(pia, "Paid from your cash.");

  check(problems.length === 0, problems.join("\n"));
  for (const context of contexts) await context.close();
  return "what the page offers is what the rules accept";
};
