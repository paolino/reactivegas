// What the command line can do with the money, the page can finish, and the page
// offers only what will be accepted. Run with a page of a browser that has
// opened the server's address.
// `past` runs the command line as of five minutes ago, in a folder of its own.
async (page, past, loader, sweeping) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const problems = [];
  const contexts = [];

  const card = (w, title) => w.p.locator("section").filter({ has: w.p.getByRole("heading", { name: title, exact: true }) });
  const idle = (w) => w.p.locator(".busy").waitFor({ state: "detached" });
  const press = async (w, where, name) => {
    await where.getByRole("button", { name, exact: true }).first().click();
    await idle(w);
  };
  const said = async (w, text) => w.p.getByRole("status").getByText(text).waitFor({ timeout: 5000 });
  const again = (w) => press(w, card(w, "This group"), "Read again");
  const row = (w, id) => card(w, "Members").locator("details").filter({ has: w.p.locator("code", { hasText: id }) });
  const balance = (w) => card(w, "Your account").locator(".big").innerText();
  const fund = (w) => card(w, "Common fund").locator(".big").innerText();
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const same = (got, want, what) => check(got === want, `${what}: ${got}, not ${want}`);

  const person = async (name) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 } });
    contexts.push(context);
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

  const { sweep } = await sweeping(page, url, loader);

  // A group made in the page: its first admin adds the others, who open it
  const groupOf = async (admin, ...others) => {
    await admin.p.locator("select[name=majority]").selectOption("moreThanHalf");
    await admin.p.locator("input[name=silence]").fill("14");
    await admin.p.locator("input[name=wait]").fill("3");
    await press(admin, card(admin, "Start a new group"), "Create the group");
    for (const w of others) {
      await admin.p.locator("input[name=add]").fill(w.id);
      await press(admin, card(admin, "Members"), "Add");
      await w.p.goto(admin.p.url());
      await w.p.reload();
      await idle(w);
    }
  };

  // A group whose only admin will have been silent long enough in a minute:
  // silence must be more than five minutes, so its admin signs in the past.
  const bea = await person("bea"), ciro = await person("ciro");
  past("gone", "join", "--server", url);
  const made = past("gone", "group", "create", "--majority", "more-than-1/2", "--silence", "6m", "--wait", "6m");
  const silentFrom = Date.now() + 70000;
  const orphans = made.trim().split("\n").pop();
  const dora = await person("dora");
  for (const w of [bea, ciro, dora]) past("gone", "group", "add", w.id);
  // an admin who will be silent too, and here to see what a silent admin sees,
  // with a purchase of her own and something to do on it
  past("gone", "group", "make-admin", dora.id);
  past("gone", "money", "donate", "5");
  past("gone", "money", "deposit", bea.id, "5");
  past("gone", "purchase", "open", "jam");

  // a share of the common fund, asked, voted and paid: by one admin, then two
  const dina = await person("dina"), elio = await person("elio");
  await groupOf(dina, elio);
  const commonFund = (w) => card(w, "Common fund");
  await dina.p.locator("input[name=donate]").fill("10");
  await press(dina, commonFund(dina), "Record a donation");
  await dina.p.locator("input[name=share]").fill("2");
  await press(dina, commonFund(dina), "Ask the admins to vote");
  await press(dina, commonFund(dina), "Vote yes");
  await press(dina, commonFund(dina), "Return it now");
  await said(dina, "Returned to every member.");
  await again(elio);
  same(await balance(dina), "2.00", "dina after the first share");
  same(await balance(elio), "2.00", "elio after the first share");
  same(await fund(elio), "6.00", "the fund after the first share");

  await again(dina);
  await row(dina, elio.id).locator("summary").click();
  await press(dina, row(dina, elio.id), "Propose as admin");
  await press(dina, card(dina, "Proposals"), "Approve");
  await dina.p.locator("input[name=share]").fill("3");
  await press(dina, commonFund(dina), "Ask the admins to vote");
  await press(dina, commonFund(dina), "Vote yes");
  check((await commonFund(dina).getByRole("button", { name: "Return it now" }).count()) === 0, "paid on one vote of two admins");
  await again(elio);
  await press(elio, commonFund(elio), "Vote yes");
  await press(elio, commonFund(elio), "Return it now");
  await said(elio, "Returned to every member.");
  await again(dina);
  same(await balance(dina), "5.00", "dina after the second share");
  same(await balance(elio), "5.00", "elio after the second share");
  same(await fund(dina), "0.00", "the fund after the second share");

  // electing: one's own proposal is approved only when nobody else is there
  await dina.p.waitForTimeout(Math.max(0, silentFrom - Date.now()));
  const here = async (w) => {
    await w.p.goto(`${url}/#group=${orphans}`);
    await w.p.reload();
    await idle(w);
    await press(w, card(w, "Your account"), "I am here");
  };
  const approve = (w) => card(w, "Proposals").getByRole("button", { name: "Approve" });
  await here(bea);
  await row(bea, bea.id).locator("summary").click();
  await press(bea, row(bea, bea.id), "Propose as the new admin");
  same(await approve(bea).count(), 1, "Approve, with nobody else there");
  // signing makes the signer present: a silent member can put themselves
  // forward, and a silent admin can neither put anybody forward nor approve
  const look = async (w) => {
    await w.p.goto(`${url}/#group=${orphans}`);
    await w.p.reload();
    await idle(w);
  };
  await look(ciro);
  await row(ciro, ciro.id).locator("summary").click();
  same(await row(ciro, ciro.id).getByRole("button", { name: "Propose as the new admin" }).count(), 1, "a silent member proposing themselves");
  await look(dora);
  same(await card(dora, "Members").locator("button", { hasText: "Propose as the new admin" }).count(), 0, "a silent admin offered an election");
  same(await approve(dora).count(), 0, "a silent admin offered an approval");
  const stranger = (await person("str")).id;
  check((await sweep(dora, "a silent admin", stranger)) > 0, "a silent admin is offered nothing");
  await sweep(ciro, "a silent member", stranger);
  await look(dora);
  await look(ciro);
  await here(ciro);
  await again(bea);
  same(await approve(bea).count(), 0, "Approve on one's own, with another member there");
  await press(ciro, card(ciro, "Proposals"), "Approve");
  await card(ciro, "Proposals").getByText("Takes effect in").waitFor();

  // copy says it copied only when it did: the clipboard is there, absent (as
  // on plain http from another computer) or refusing
  const identifier = (w) => press(w, card(w, "You"), "Copy");
  const fede = await person("fede");
  await fede.p.context().grantPermissions(["clipboard-read", "clipboard-write"], { origin: url });
  await identifier(fede);
  await said(fede, "Identifier copied.");
  same(await fede.p.evaluate(() => navigator.clipboard.readText()), fede.id, "the clipboard");
  for (const [how, clipboard] of [
    ["absent", () => Object.defineProperty(navigator, "clipboard", { value: undefined })],
    ["refusing", () => (navigator.clipboard.writeText = () => Promise.reject(new Error("no")))],
  ]) {
    const w = await person(how);
    await w.p.evaluate(clipboard);
    await identifier(w);
    await w.p.getByRole("alert").getByText("select the text").waitFor({ timeout: 5000 });
    same(await w.p.getByText("copied.").count(), 0, "said copied, clipboard " + how);
  }

  // the buyer corrects a pledge already accepted, as with `purchase change --member`
  const gina = await person("gina"), hugo = await person("hugo");
  await groupOf(gina, hugo);
  const deposit = async (amount) => {
    await gina.p.locator("select[name=cash-member]").selectOption(hugo.id);
    await gina.p.locator("input[name=cash]").fill(amount);
    await press(gina, card(gina, "Record cash"), "They gave me cash");
  };
  const open = async (name) => {
    await gina.p.locator("input[name=purchase]").fill(name);
    await press(gina, card(gina, "Open a purchase"), "Open");
    await again(hugo);
  };
  const pledge = async (name, amount) => {
    await hugo.p.locator(`input[name=pledge-${name}]`).fill(amount);
    await press(hugo, card(hugo, name), "Pledge");
    await again(gina);
    await press(gina, card(gina, name), "Accept");
  };
  await deposit("50");
  await open("rice");
  await pledge("rice", "20");
  await card(gina, "rice").getByRole("textbox", { name: "New amount" }).fill("15");
  await press(gina, card(gina, "rice"), "Change this pledge");
  await said(gina, "Pledge changed.");
  await again(hugo);
  same(await balance(hugo), "35.00", "hugo after the pledge was changed");
  same(await card(hugo, "rice").getByRole("button", { name: "Change this pledge" }).count(), 0, "a member changes an accepted pledge");

  // after a no the vote can be asked again, as on the command line, and the
  // purchase it passes can be paid
  await open("beans");
  await pledge("beans", "5");
  const beans = () => card(gina, "beans");
  await press(gina, beans(), "Ask the admins to vote");
  await press(gina, beans(), "Vote no");
  await beans().getByText("The vote said no.").waitFor();
  await press(gina, beans(), "Ask the admins to vote");
  await beans().getByText("The admins are voting.").waitFor();
  await press(gina, beans(), "Vote yes");
  await beans().getByText("The vote said yes.").waitFor();
  await press(gina, beans(), "Pay the supplier");
  await said(gina, "Paid from your cash.");

  check(problems.length === 0, JSON.stringify(problems));
  for (const c of contexts) await c.close();
  return "a share of the common fund returned by one admin and by two; an election approved by the others; Copy told the truth; an accepted pledge changed by the buyer; a purchase voted again after a no";
}
