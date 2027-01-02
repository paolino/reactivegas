// What the command line can do with the money, the page can finish, and the page
// offers only what will be accepted. Run with a page of a browser that has
// opened the server's address.
// `past` runs the command line as of five minutes ago, in a folder of its own.
async (page, past, loader, sweeping, people, T) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const problems = [];
  const { settled, fromProducer, openIt, card, again, idle, person, create, ask, join, close, somebody } = people(browser, url, T, problems);
  const press = async (w, where, name) => {
    await where.getByRole("button", { name, exact: true }).first().click();
    await idle(w);
  };
  const said = async (w, text) => w.p.getByRole("status").getByText(text).waitFor({ timeout: 5000 });

    const row = (w, id) => card(w, T.members.title).locator("details:has(> summary .who)").filter({ has: w.p.locator("code", { hasText: id }) });
  const balance = (w) => card(w, T.account.title).locator(".big").innerText();
  const fund = (w) => card(w, T.fund.title).locator(".big").innerText();
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const same = (got, want, what) => check(got === want, `${what}: ${got}, not ${want}`);

  const { sweep } = await sweeping(page, url, loader, T);

  // A group made in the page: its first admin adds the others, who open it
  const groupOf = async (admin, ...others) => {
    const link = await create(admin);
    await join(admin, ...others);
    return link;
  };

  // A group whose only admin will have been silent long enough in a minute:
  // silence must be more than five minutes, so its admin signs in the past.
  const gone = "gone-" + T.code;
  const bea = await person("bea"), ciro = await person("ciro");
  await past(gone, "join", "--server", url);
  const made = await past(gone, "group", "create", "--majority", "more-than-1/2", "--silence", "6m", "--wait", "6m");
  await past(gone, "producer", "propose", "Cascina", "Cheese and jam");
  const orphans = made.trim().split("\n").pop();
  const dora = await person("dora");
  const orphaned = `${url}/#group=${orphans}`;
  for (const w of [bea, ciro, dora]) {
    await ask(w, orphaned);
    await past(gone, "group", "add", w.id, "--yes");
  }
  // an admin who will be silent too, and here to see what a silent admin sees,
  // with a purchase of her own and something to do on it
  await past(gone, "group", "make-admin", dora.id);

  await past(gone, "money", "deposit", bea.id, "5");
  await past(gone, "purchase", "open", "jam", "--from", "Cascina", "--until", "2099-12-31");
  // counted from the last thing the admin signed: others ask to join between
  const silentFrom = Date.now() + 70000;

  // a share of the common fund, asked, voted and paid: by one admin, then two
  const dina = await person("dina"), elio = await person("elio");
  const dinas = await groupOf(dina, elio);
  const commonFund = (w) => card(w, T.fund.title);
  // what is there is given by a member, out of their account
  await dina.p.locator("select[name=cash-member]").selectOption(elio.id);
  await dina.p.locator("input[name=cash]").fill("30");
  await press(dina, card(dina, T.cash.title), T.cash.deposit);
  await said(dina, somebody(T.done.deposited(T.amount(3000))));
  // it goes back whole, by what each spent: who bought nothing gets nothing
  const buys = async (name, parts) => {
    await again(dina);
    await dina.p.locator("input[name=purchase]").fill(name);
    await fromProducer(dina);
    await openIt(dina);
    await idle(dina);
    for (const [w, amount] of parts) {
      await again(w);
      await w.p.locator(`input[name=pledge-${name}]`).fill(amount);
      await press(w, card(w, name), T.purchase.pledge);
    }
    await again(dina);
    for (const [w] of parts) if (w !== dina) await press(dina, card(dina, name), T.purchase.accept);
    await press(dina, card(dina, name), T.purchase.ask);
    await press(dina, card(dina, name), T.vote.yes);
  };
  const paid = async (name) => {
    await press(dina, card(dina, name), T.purchase.toClose);
    await press(dina, card(dina, name), T.purchase.allAsPledged);
    await press(dina, card(dina, name), T.purchase.closeNow);
  };
  const gives = async (amount) => {
    await again(elio);
    await elio.p.locator("input[name=donate]").fill(amount);
    await press(elio, commonFund(elio), T.fund.donate);
    await said(elio, T.done.donated(T.amount(100 * Number(amount))));
    await again(dina);
  };
  await gives("6");
  await commonFund(dina).getByText(T.fund.nothingBought(T.amount(600)), { exact: true }).waitFor();
  await buys("oats", [[elio, "10"]]);
  await paid("oats");
  await again(dina);
  await commonFund(dina).getByText(T.fund.sharedNow, { exact: true }).waitFor();
  same(await commonFund(dina).locator("li", { hasText: T.amount(600) }).filter({ hasText: T.amount(1000) }).count(), 1, "elio's part, and what elio spent");
  await press(dina, commonFund(dina), T.fund.askSharing);
  await press(dina, commonFund(dina), T.vote.yes);
  await press(dina, commonFund(dina), T.fund.shareOut);
  await said(dina, T.done.shared);
  await again(elio);
  same(await balance(dina), T.amount(0), "dina after the first share");
  same(await balance(elio), T.amount(2000), "elio after the first share");
  same(await fund(elio), T.amount(0), "the fund after the first share");

  await again(dina);
  await row(dina, elio.id).locator("> summary").click();
  await press(dina, row(dina, elio.id), T.members.grant);
  await press(dina, card(dina, T.proposals.title), T.proposals.approve);
  await again(elio);
  await elio.p.locator("select[name=cash-member]").selectOption(dina.id);
  await elio.p.locator("input[name=cash]").fill("5");
  await press(elio, card(elio, T.cash.title), T.cash.deposit);
  await buys("barley", [[dina, "5"], [elio, "10"]]);
  await again(elio);
  await press(elio, card(elio, "barley"), T.vote.yes);
  await again(dina);
  await paid("barley");
  await gives("3");
  await press(dina, commonFund(dina), T.fund.askSharing);
  await press(dina, commonFund(dina), T.vote.yes);
  check((await commonFund(dina).getByRole("button", { name: T.fund.shareOut }).count()) === 0, "shared out on one vote of two admins");
  await again(elio);
  await press(elio, commonFund(elio), T.vote.yes);
  await press(elio, commonFund(elio), T.fund.shareOut);
  await said(elio, T.done.shared);
  await again(dina);
  same(await balance(dina), T.amount(100), "dina after the second share");
  same(await balance(elio), T.amount(900), "elio after the second share");
  same(await fund(dina), T.amount(0), "the fund after the second share");

  // electing: one's own proposal is approved only when nobody else is there
  await dina.p.waitForTimeout(Math.max(0, silentFrom - Date.now()));
  const here = async (w) => {
    await w.p.goto(`${url}/#group=${orphans}`);
    await w.p.reload();
    await idle(w);
    await press(w, card(w, T.account.presentTitle), T.account.present);
  };
  const approve = (w) => card(w, T.proposals.title).getByRole("button", { name: T.proposals.approve });
  await here(bea);
  await row(bea, bea.id).locator("> summary").click();
  await press(bea, row(bea, bea.id), T.members.elect);
  same(await approve(bea).count(), 1, "Approve, with nobody else there");
  // signing makes the signer present: a silent member can put themselves
  // forward, and a silent admin can neither put anybody forward nor approve
  const look = async (w) => {
    await w.p.goto(`${url}/#group=${orphans}`);
    await w.p.reload();
    await idle(w);
  };
  await look(ciro);
  await row(ciro, ciro.id).locator("> summary").click();
  same(await row(ciro, ciro.id).getByRole("button", { name: T.members.elect }).count(), 1, "a silent member proposing themselves");
  await look(dora);
  same(await card(dora, T.members.title).locator("button", { hasText: T.members.elect }).count(), 0, "a silent admin offered an election");
  same(await approve(dora).count(), 0, "a silent admin offered an approval");
  const stranger = await person("str");
  await ask(stranger, orphaned);
  check((await sweep(dora, "a silent admin", stranger)) > 0, "a silent admin is offered nothing");
  await sweep(ciro, "a silent member", stranger);
  await look(dora);
  await look(ciro);
  await here(ciro);
  await again(bea);
  same(await approve(bea).count(), 0, "Approve on one's own, with another member there");
  await press(ciro, card(ciro, T.proposals.title), T.proposals.approve);
  await card(ciro, T.proposals.title).getByText(T.proposals.takesEffect("").split("  ")[0]).waitFor();

  // copy says it copied only when it did: the clipboard is there, absent (as
  // on plain http from another computer) or refusing
  const copyRequest = async (w) => {
    // the way by hand is folded away
    await w.p.locator("details").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await press(w, card(w, T.invite.waiting), T.groups.copyRequest);
  };
  const fede = await person("fede");
  // only Chromium lets a test read the clipboard back: elsewhere it is what
  // the browser took from the page
  const readsBack = fede.p.context().browser().browserType().name() === "chromium";
  if (readsBack) await fede.p.context().grantPermissions(["clipboard-read", "clipboard-write"], { origin: url });
  const request = await ask(fede, dinas);
  await fede.p.evaluate(() => {
    const write = navigator.clipboard.writeText.bind(navigator.clipboard);
    navigator.clipboard.writeText = (text) => write(text).then(() => void (window.taken = text));
  });
  await copyRequest(fede);
  await said(fede, T.done.requestCopied);
  same(await fede.p.evaluate(() => window.taken), request, "what the clipboard took");
  if (readsBack) {
    // the journeys of one language share a browser, and it has one clipboard:
    // another of them may have copied since, and then this one copies again
    const read = () => fede.p.evaluate(() => navigator.clipboard.readText());
    let there = await read();
    for (let more = 5; there !== request && more > 0; more--) {
      await copyRequest(fede);
      there = await read();
    }
    same(there, request, "the clipboard");
  }
  for (const [how, clipboard] of [
    ["absent", () => Object.defineProperty(navigator, "clipboard", { value: undefined })],
    ["refusing", () => (navigator.clipboard.writeText = () => Promise.reject(new Error("no")))],
  ]) {
    const w = await person(how);
    await ask(w, dinas);
    await w.p.evaluate(clipboard);
    await copyRequest(w);
    await w.p.getByRole("alert").getByText(T.problem.cannotCopy).waitFor({ timeout: 5000 });
    same(await w.p.getByText(T.done.requestCopied).count(), 0, "said copied, clipboard " + how);
  }

  // only its member changes a pledge already accepted, and the buyer accepts it again
  const gina = await person("gina"), hugo = await person("hugo");
  await groupOf(gina, hugo);
  const deposit = async (amount) => {
    await gina.p.locator("select[name=cash-member]").selectOption(hugo.id);
    await gina.p.locator("input[name=cash]").fill(amount);
    await press(gina, card(gina, T.cash.title), T.cash.deposit);
  };
  const open = async (name) => {
    await gina.p.locator("input[name=purchase]").fill(name);
    await fromProducer(gina);
    await openIt(gina);
    await idle(gina);
    await again(hugo);
  };
  const pledge = async (name, amount) => {
    await hugo.p.locator(`input[name=pledge-${name}]`).fill(amount);
    await press(hugo, card(hugo, name), T.purchase.pledge);
    await again(gina);
    await press(gina, card(gina, name), T.purchase.accept);
  };
  await deposit("50");
  await open("rice");
  await pledge("rice", "20");
  same(await card(gina, "rice").getByRole("button", { name: T.purchase.changeThis }).count(), 0, "the buyer can change an accepted pledge");
  await again(hugo);
  // the page says what happens then
  await card(hugo, "rice").getByText(T.purchase.acceptedAgain("|").split("|")[0]).waitFor();
  await hugo.p.locator("input[name=change-rice]").fill("15");
  await press(hugo, card(hugo, "rice"), T.purchase.changeMine);
  await said(hugo, T.done.yoursChanged(T.amount(1500)));
  await again(hugo);
  same(await balance(hugo), T.amount(3500), "hugo after the pledge was changed");
  await again(gina);
  await press(gina, card(gina, "rice"), T.purchase.accept);

  // after a no the vote can be asked again, as on the command line, and the
  // purchase it passes can be paid
  await open("beans");
  await pledge("beans", "5");
  const beans = () => card(gina, "beans");
  await press(gina, beans(), T.purchase.ask);
  await press(gina, beans(), T.vote.no);
  await beans().getByText(T.purchase.votedNo).waitFor();
  await press(gina, beans(), T.purchase.ask);
  await beans().getByText(T.purchase.voting).waitFor();
  await press(gina, beans(), T.vote.yes);
  await beans().getByText(T.purchase.votedYes).waitFor();
  // it came to less than was pledged: the rest is on hugo's account at once
  await press(gina, beans(), T.purchase.toClose);
  same(await gina.p.locator(`input[name="part-beans-${hugo.id}"]`).inputValue(), "", "what was spent is written already");
  await press(gina, beans(), T.purchase.closeNow);
  await gina.p.getByRole("alert").getByText(T.problem.figureMissing("|").split("|")[0]).waitFor();
  await gina.p.locator(`input[name="part-beans-${hugo.id}"]`).fill("5.01");
  await press(gina, beans(), T.purchase.closeNow);
  await gina.p.getByRole("alert").getByText(T.refusals.moreThanPledged).waitFor();
  await gina.p.locator(`input[name="part-beans-${hugo.id}"]`).fill("3.40");
  await beans().getByText(T.purchase.spentSoFar(T.amount(340))(T.amount(160))).waitFor();
  await press(gina, beans(), T.purchase.closeNow);
  await said(gina, settled(340, 160));
  await again(hugo);
  same(await balance(hugo), T.amount(3160), "hugo after the purchase came to less");

  check(problems.length === 0, JSON.stringify(problems));
  await close();
  return "a share of the common fund returned by one admin and by two; an election approved by the others; Copy told the truth; an accepted pledge changed by the buyer; a purchase voted again after a no";
}
