// A button is there when the rules accept it from this person now; where the
// reason is not plain, a sentence says what is missing in its place. Every
// button looked at here is also put to the rules the page runs (rules.wasm),
// without recording anything, so that the two cannot come to disagree unseen.
// Run with a page of a browser that has opened the server's address.
async (page, loader, sweeping, people, T) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const problems = [];
  const { fromProducer, openIt, card, again, idle, person, create, ask, join, close } = people(browser, url, T, problems);
  const button = (w, title, name) => card(w, title).getByRole("button", { name, exact: true });
  const press = async (w, title, name, nth = 0) => {
    await button(w, title, name).nth(nth).click();
    await idle(w);
  };
  const said = (w, text) => w.p.getByRole("status").getByText(text).waitFor();
  // what is paid is part of the answer
  const paying = T.purchase.toClose;
  const paid = new RegExp("^" + T.done.closed("\n")("").split("\n")[0]);
  // everything came as pledged: what is left is to press the last button
  const ready = async (w, name) => {
    await press(w, name, paying);
    await press(w, name, T.purchase.allAsPledged);
  };
  const row = (w, id) => card(w, T.members.title).locator("details:has(> summary .who)").filter({ has: w.p.locator("code", { hasText: id }) });
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const same = (got, want, what) => check(got === want, `${what}: ${got}, not ${want}`);
  // said once on each screen that needs it, and on one at least
  const says = async (w, title, text, what) => {
    const screens = await card(w, title).getByText(text).evaluateAll((all) => all.map((one) => one.closest("[data-thing]")?.dataset.thing ?? ""));
    check(screens.length > 0 && new Set(screens).size === screens.length, `${what}: said ${screens.length} times, on "${screens.join('", "')}"`);
  };

  const groupOf = async (admin, ...others) => {
    await create(admin);
    await join(admin, ...others);
  };
  // Somebody who asks to join the group of this admin, and is not added: a box
  // for a new member can be filled with them
  const strangerTo = async (admin) => {
    const stranger = await person("str");
    await ask(stranger, admin.p.url());
    return stranger;
  };

  const { signed, sweep } = await sweeping(page, url, loader, T);
  const send = async (w, payload) => {
    const { events, seen } = await signed(w, [payload]);
    check(seen.ok, "refused: " + seen.detail);
    const answer = await fetch(url + "/actions", { method: "POST", headers: { "Reactivegas-Reads": "9" }, body: JSON.stringify(events[0]) });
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

  const waiting = T.missing.pledgesWaiting;
  const negative = T.missing.fundNegative;
  const lastAdmin = T.missing.lastAdmin;
  const posts = async (w, act) => {
    let sent = 0;
    const count = (request) => request.method() === "POST" && request.url().endsWith("/actions") && sent++;
    w.p.on("request", count);
    await act();
    await idle(w);
    w.p.off("request", count);
    return sent;
  };

  const cash = async (w, from, amount) => {
    await w.p.locator("select[name=cash-member]").selectOption(from.id);
    await w.p.locator("input[name=cash]").fill(amount);
    await press(w, T.cash.title, T.cash.deposit);
  };
  // a member gives to the common fund, out of their own account
  const gives = async (w, amount) => {
    await again(w);
    await w.p.locator("input[name=donate]").fill(amount);
    await press(w, T.fund.title, T.fund.donate);
    await said(w, T.done.donated(T.amount(Number(amount) * 100)));
  };
  const open = async (w, name) => {
    await w.p.locator("input[name=purchase]").fill(name);
    await fromProducer(w);
    await openIt(w);
    await idle(w);
  };
  const pledge = async (w, name, amount) => {
    await again(w);
    await w.p.locator(`input[name=pledge-${name}]`).fill(amount);
    await press(w, name, T.purchase.pledge);
  };

  // These groups have nothing to do with each other: they go on side by side
  const threeWithAFund = async () => {
    const ada = await person("ada"), bo = await person("bo"), cy = await person("cy");
    await groupOf(ada, bo, cy);
    const leave = { t: "leave" };

    // the only admin, with others in the group, cannot leave, and is told why
    check(!(await offered(ada, T.group.leaveTitle, T.group.leave, leave)), "the only admin may leave");
    await says(ada, T.group.leaveTitle, lastAdmin, "why the only admin cannot leave");
    await again(bo);
    check(await offered(bo, T.group.leaveTitle, T.group.leave, leave), "a member may not leave");
    await row(ada, bo.id).locator("> summary").click();
    await press(ada, T.members.title, T.members.grant);
    // the only admin is not told to wait for the others
    same(await ada.p.getByRole("status").getByText(/others|altri/).count(), 0, "the only admin told to wait for the others");
    await press(ada, T.proposals.title, T.proposals.approve);
    check(await offered(ada, T.group.leaveTitle, T.group.leave, leave), "one of two admins may not leave");

    await again(bo);
    await cash(bo, ada, "30");
    await again(ada);
    await cash(ada, cy, "20");
    await cash(ada, bo, "10");
    for (const name of ["rice", "oil"]) await open(ada, name);
    // what the buyer pledges waits for nobody, what the others do waits for them
    await pledge(ada, "rice", "5");
    same(await button(ada, "rice", T.purchase.accept).count(), 0, "the buyer's own pledge waits");
    await pledge(cy, "rice", "5");
    // whoever opens the group without being in it is offered nothing
    const outsider = await person("out"), stranger = await strangerTo(ada);
    await outsider.p.goto(ada.p.url());
    await idle(outsider);
    same(await sweep(outsider, "somebody who is not a member", stranger), 0, "buttons for an outsider");
    const nobody = { p: await (await browser.newContext({ viewport: { width: 390, height: 844 }, locale: T.code })).newPage() };
    await nobody.p.goto(ada.p.url());
    await idle(nobody);
    same(await sweep(nobody, "somebody with no identity", stranger), 0, "buttons for nobody");
    // a sweep records nothing, so two of them do not disturb each other
    const [members, admins] = await Promise.all([
      sweep(cy, "a member who is no admin", stranger), sweep(ada, "an admin", stranger),
    ]);
    check(members > 0, "a member is offered nothing");
    check(admins > 0, "an admin is offered nothing");
    await again(ada);

    // while a pledge waits, the buyer can neither cancel nor pay
    const fail = app({ t: "failPurchase", purchase: "rice" });
    const pay = [app({ t: "grantPermission", purchase: "rice" }), app({ t: "settle", purchase: "rice", spent: [ada, cy].map((w) => ({ member: w.id, amount: 500 })) })];
    check(!(await offered(ada, "rice", T.purchase.cancel, fail)), "cancel with a pledge waiting");
    await says(ada, "rice", T.missing.cancelWaiting, "why it cannot be cancelled");

    // two admins ask at once: both questions are shown, each with its votes, and
    // a third is not offered
    await again(bo);
    await press(ada, "rice", T.purchase.ask);
    await send(bo, app({ t: "askMoney", question: "purchase-rice-2", target: { t: "purchase", purchase: "rice" } }));
    await again(ada);
    same(await button(ada, "rice", T.vote.yes).count(), 2, "questions shown on the purchase");
    same(await button(ada, "rice", T.purchase.ask).count(), 0, "a third question offered");
    await press(ada, "rice", T.vote.no, 0);
    await again(bo);
    await press(bo, "rice", T.vote.no, 0);
    // the question closed last is the one that counts: a yes, after that no
    await press(bo, "rice", T.vote.yes, 0);
    await again(ada);
    await press(ada, "rice", T.vote.yes);
    same(await button(ada, "rice", T.vote.yes).count(), 0, "questions left open");

    check(!(await offered(ada, "rice", paying, ...pay)), "pay with a pledge waiting");
    await says(ada, "rice", waiting, "why it cannot be paid");

    // the page has not seen the latest pledge: nothing is sent, not even half
    await press(ada, "rice", T.purchase.accept);
    check(await offered(ada, "rice", paying, ...pay), "pay with nothing waiting");
    await pledge(bo, "rice", "5");
    await ready(ada, "rice");
    same(await posts(ada, () => button(ada, "rice", T.purchase.closeNow).click()), 0, "actions sent with a pledge waiting");
    await ada.p.getByRole("alert").getByText(T.problem.nothingSent("")).waitFor();
    await says(ada, "rice", waiting, "why nothing was sent");
    await press(ada, "rice", T.purchase.refuse);
    await pledge(cy, "oil", "1");
    await open(ada, "tea");

    // an admin who holds cash leaves: the common fund goes negative
    await again(ada);
    await again(bo);
    // leaving says first where the money goes, and asks
    same(await posts(bo, () => button(bo, T.group.leaveTitle, T.group.leave).click()), 0, "left without being asked");
    await says(bo, T.group.leaveTitle, T.group.leaving(T.amount(1000)), "what becomes of the account");
    await says(bo, T.group.leaveTitle, T.group.leavingCash(T.amount(3000)), "what becomes of the cash held");
    await press(bo, T.group.leaveTitle, T.group.stay);
    same(await button(bo, T.group.leaveTitle, T.group.leaveNow).count(), 0, "still asking after staying");
    await press(bo, T.group.leaveTitle, T.group.leave);
    const confirm = () => button(bo, T.group.leaveTitle, T.group.leaveNow);
    const index = (url) => /^\/groups\/[^/]+(\/news)?$/.test(url.pathname);
    const actions = (url) => url.pathname === "/actions";
    const down = (route) => route.fulfill({ status: 503, body: "" });
    // the server says somebody signed in between, and then the group cannot be
    // read: nothing is left to confirm on figures that could not be checked
    await bo.p.route(actions, (route) => route.fulfill({ status: 409, body: JSON.stringify({ error: "prevNotHead", detail: "" }) }));
    await bo.p.route(index, down);
    same(await posts(bo, () => confirm().click()), 1, "actions sent when the group cannot be read again");
    await bo.p.getByRole("alert").waitFor();
    same(await confirm().count(), 0, "a confirmation left on figures that could not be checked");
    await bo.p.unroute(actions);
    await bo.p.unroute(index);
    await press(bo, T.group.leaveTitle, T.group.leave);
    // the server fails on what was sent and then cannot be read: nothing says
    // that the action was not recorded
    await bo.p.route(actions, (route) => route.fulfill({ status: 502, body: "" }));
    await bo.p.route(index, down);
    same(await posts(bo, () => confirm().click()), 1, "actions sent when the server fails");
    await bo.p.getByRole("alert").getByText(T.refusals.notKnown).waitFor().catch(async () => {
      throw new Error("after a failure nobody can check, the page says: " + (await bo.p.getByRole("alert").allInnerTexts()).join(" "));
    });
    await bo.p.unroute(actions);
    await bo.p.unroute(index);
    await again(bo);
    if ((await confirm().count()) === 0) await press(bo, T.group.leaveTitle, T.group.leave);
    // cash is recorded for bo after the warning was read: what was confirmed is
    // not what would happen, so it is asked again, with the figures it was checked
    // against: one reading of the group answers, no later one does
    await again(ada);
    await cash(ada, bo, "5");
    let reads = 0;
    await bo.p.route(index, (route) => (reads++ ? down(route) : route.continue()));
    same(await posts(bo, () => confirm().click()), 1, "actions sent when what leaving does had changed");
    await bo.p.getByRole("alert").getByText(T.group.leaveChanged).waitFor();
    await says(bo, T.group.leaveTitle, T.group.leaving(T.amount(1500)), "the account as it is now");
    await bo.p.unroute(index);
    await press(bo, T.group.leaveTitle, T.group.leaveNow);
    await said(bo, T.done.left + " " + T.done.leftFund(T.amount(1500)));
    // asked again, nothing tells who left that the server lost actions
    await press(bo, T.account.outside, T.group.readAgain);
    const readBefore = T.lost.before("\u0000").split("\u0000")[0];
    same(await card(bo, T.account.outside).getByText(readBefore).count(), 0, "told of lost actions after leaving");
    await ready(ada, "rice");
    same(await posts(ada, () => button(ada, "rice", T.purchase.closeNow).click()), 0, "actions sent with the fund negative");
    await ada.p.getByRole("alert").getByText(T.problem.nothingSent("")).waitFor();
    check(!(await offered(ada, "rice", paying, ...pay)), "pay with the fund negative");
    await says(ada, "rice", negative, "why it cannot be paid");
    const accept = app({ t: "acceptPledge", member: cy.id, purchase: "oil" });
    check(!(await offered(ada, "oil", T.purchase.accept, accept)), "accept with the fund negative");
    await says(ada, "oil", negative, "why the pledge cannot be accepted");
    check(await offered(ada, "oil", T.purchase.refuse, app({ t: "refusePledge", member: cy.id, purchase: "oil" })), "refuse");
    await ada.p.locator("select[name=cash-member]").selectOption(cy.id);
    check(!(await offered(ada, T.cash.title, T.cash.withdraw, app({ t: "withdraw", member: cy.id, amount: 100 }))), "cash back with the fund negative");
    await says(ada, T.cash.title, negative, "why no cash goes back");
    await again(cy);
    check(!(await offered(cy, "tea", T.purchase.pledge, app({ t: "pledge", member: cy.id, purchase: "tea", amount: 100 }))), "pledge with the fund negative");
    await says(cy, "tea", negative, "why no pledge");
    await Promise.all([
      sweep(ada, "an admin with a negative fund", stranger), sweep(cy, "a member with a negative fund", stranger),
    ]);
    same(await sweep(bo, "a former member", stranger), 0, "buttons for a former member");
    await again(ada);
    await again(cy);
    await cash(ada, cy, "40");
    await gives(cy, "40");
    await again(ada);
    check(await offered(ada, "rice", paying, ...pay), "pay after a donation");
    check(await offered(ada, "oil", T.purchase.accept, accept), "accept after a donation");

    await nobody.p.context().close();
  };

  // the fund is shared out when there is something in it and somebody bought; an
  // empty account cannot pledge
  const aShare = async () => {
    const dee = await person("dee"), eli = await person("eli");
    await groupOf(dee, eli);
    const askIt = app({ t: "askSharing", question: "share-1" });
    check(!(await offered(dee, T.fund.title, T.fund.askSharing, askIt)), "share out what nobody bought from");
    await says(dee, T.fund.title, T.fund.nothingToShare, "why it is not shared out");
    await cash(dee, eli, "10");
    await open(dee, "oats");
    await pledge(eli, "oats", "4");
    await again(dee);
    await press(dee, "oats", T.purchase.accept);
    await press(dee, "oats", T.purchase.ask);
    await press(dee, "oats", T.vote.yes);
    await ready(dee, "oats");
    await press(dee, "oats", T.purchase.closeNow);
    // somebody bought, and the fund is empty
    await again(dee);
    check(!(await offered(dee, T.fund.title, T.fund.askSharing, askIt)), "share out an empty fund");
    await says(dee, T.fund.title, T.fund.nothingToShare, "why an empty fund is not shared out");
    await gives(eli, "6");
    await again(dee);
    check(await offered(dee, T.fund.title, T.fund.askSharing, askIt), "share out what there is");
    await press(dee, T.fund.title, T.fund.askSharing);
    const payIt = app({ t: "paySharing", question: "share-1" });
    check(!(await offered(dee, T.fund.title, T.fund.shareOut, payIt)), "shared out before the vote");
    await press(dee, T.fund.title, T.vote.yes);
    check(await offered(dee, T.fund.title, T.fund.shareOut, payIt), "shared out after the vote");
    await press(dee, T.fund.title, T.fund.shareOut);
    await said(dee, T.done.shared);
    await gives(eli, "6");
    await again(dee);
    await open(dee, "salt");
    await again(eli);
    check(!(await offered(eli, "salt", T.purchase.pledge, app({ t: "pledge", member: eli.id, purchase: "salt", amount: 1 }))), "pledge from nothing");
    same(await card(eli, "salt").getByText(T.missing.emptyAccount).count(), 1, "why nothing can be pledged");
  };

  // somebody who left with a pledge waiting is offered nothing about it
  const leftWhileWaiting = async () => {
    const fay = await person("fay"), gus = await person("gus");
    await groupOf(fay, gus);
    const faysStranger = await strangerTo(fay);
    // nobody has anything yet: no cash can be given back
    check((await sweep(fay, "an admin whose members have nothing", faysStranger)) > 0, "nothing offered");
    await says(fay, T.cash.title, T.missing.nothingHeld, "why no cash goes back");
    await cash(fay, gus, "20");
    await open(fay, "rice");
    await pledge(gus, "rice", "10");
    await press(gus, T.group.leaveTitle, T.group.leave);
    await press(gus, T.group.leaveTitle, T.group.leaveNow);
    await gus.p.reload();
    await idle(gus);
    same(await sweep(gus, "a former member with a pledge waiting", faysStranger), 0, "buttons for a former member");
    // who leaves with the group's cash and an open purchase reads it before, and after
    await again(fay);
    await says(fay, T.group.leaveTitle, T.group.leavingPurchases("rice"), "the purchases that end with her, before asking to leave");
    await press(fay, T.group.leaveTitle, T.group.leave);
    await press(fay, T.group.leaveTitle, T.group.leaveNow);
    await said(fay, T.done.leftCash(T.amount(2000)) + " " + T.done.leftPurchases("rice"));
  };

  // the only member has nobody to take cash from or give it to
  const alone = async () => {
    const ida = await person("ida");
    await groupOf(ida);
    const idasStranger = await strangerTo(ida);

    await open(ida, "salt");
    check((await sweep(ida, "the only member", idasStranger)) > 0, "the only member is offered nothing");
    await says(ida, T.cash.title, T.missing.nobodyElse, "why no cash is recorded");
  };

  // paying is two actions: the group is looked at again before each, also when
  // somebody signed in the meantime
  const payingInTwo = async () => {
    const pia = await person("pia"), quin = await person("quin"), rob = await person("rob");
    await groupOf(pia, quin, rob);
    await cash(pia, quin, "50");
    await cash(pia, rob, "10");
    const agreed = async (name) => {
      await again(pia);
      await open(pia, name);
      await pledge(quin, name, "5");
      await again(pia);
      await press(pia, name, T.purchase.accept);
      await press(pia, name, T.purchase.ask);
      await press(pia, name, T.vote.yes);
    };
    // press Pay, and let something else be signed while the given step is on its way
    const payWhile = async (name, step, meanwhile) => {
      let sent = 0;
      await ready(pia, name);
      await pia.p.route(url + "/actions", async (route) => {
        sent++;
        if (sent === step) await meanwhile();
        await route.continue();
      });
      await button(pia, name, T.purchase.closeNow).click();
      // what somebody else does in the meantime is in this wait too
      await pia.p.getByRole("alert").or(pia.p.getByRole("status").getByText(paid)).waitFor({ timeout: 30000 });
      await idle(pia);
      await pia.p.unroute(url + "/actions");
      return sent;
    };
    await agreed("rice");
    await open(pia, "oil");
    same(await payWhile("rice", 1, () => pledge(rob, "rice", "1")).catch(async (e) => e.message), 1, "actions sent when a pledge arrived before the first");
    await pia.p.getByRole("alert").getByText(T.problem.nothingSent("")).waitFor();
    await says(pia, "rice", waiting, "why nothing was sent");
    await press(pia, "rice", T.purchase.refuse);
    same(await payWhile("rice", 1, () => pledge(rob, "oil", "1")), 3, "actions sent when another purchase moved");
    await said(pia, paid);
    await agreed("jam");
    same(await payWhile("jam", 2, () => pledge(rob, "jam", "1")), 2, "actions sent when a pledge arrived between the two");
    await pia.p.getByRole("alert").getByText(T.problem.notPaid("")).waitFor();
    await says(pia, "jam", waiting, "why the supplier was not paid");
    await press(pia, "jam", T.purchase.refuse);
    await ready(pia, "jam");
    await press(pia, "jam", T.purchase.closeNow);
    await said(pia, paid);

    // leaving says what else goes with it, also to an admin who holds nothing
    await row(pia, quin.id).locator("> summary").click();
    await press(pia, T.members.title, T.members.grant);
    await press(pia, T.proposals.title, T.proposals.approve);
    await again(quin);
    await open(quin, "figs");
    await press(quin, T.group.leaveTitle, T.group.leave);
    await says(quin, T.group.leaveTitle, T.group.leavingPurchases("figs"), "what becomes of the purchases");
    await press(quin, T.group.leaveTitle, T.group.stay);
    // and to one who paid a supplier from their own pocket
    await pledge(rob, "figs", "5");
    await again(quin);
    await press(quin, "figs", T.purchase.accept);
    await press(quin, "figs", T.purchase.ask);
    await press(quin, "figs", T.vote.yes);
    await again(pia);
    await press(pia, "figs", T.vote.yes);
    await again(quin);
    await ready(quin, "figs");
    await press(quin, "figs", T.purchase.closeNow);
    await press(quin, T.group.leaveTitle, T.group.leave);
    await says(quin, T.group.leaveTitle, T.group.leavingOwed(T.amount(500)), "what becomes of what the group owes");
  };

  await Promise.all([threeWithAFund(), aShare(), leftWhileWaiting(), alone(), payingInTwo()]);

  check(problems.length === 0, problems.join("\n"));
  await close();
  return "what the page offers is what the rules accept";
};
