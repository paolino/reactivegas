// A season with a purchase paid, one cancelled, a withdrawal, a donation and
// a removal: each member finds on their page what moved their account, latest
// first, and it adds up; everybody finds the purchases that are over. Run with
// a page of a browser that has opened the server's address.
async (page, people, T) => {
  const problems = [];
  const { settle, settled, card, again, press, said, person, create, join, close, somebody } =
    people(page.context().browser(), page.url(), T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const same = (got, want, what) => check(JSON.stringify(got) === JSON.stringify(want), what + ": " + JSON.stringify(got) + " instead of " + JSON.stringify(want));
  const signed = (cents) => (cents > 0 ? "+" : "") + T.amount(cents);
    const row = (w, name) => card(w, T.members.title).locator("details:has(> summary .who)").filter({ has: w.p.locator(".who", { hasText: name }) });
  const call = async (w, who, name) => {
    const r = row(w, who.id.slice(0, 10));
    await r.locator("> summary").click();
    await r.locator("input").fill(name);
    await r.getByRole("button", { name: T.members.save, exact: true }).click();
    await row(w, name).waitFor();
  };
  // What each line of a card says, the folded ones too
  const lines = (w, title, part) => card(w, title).locator("li " + part).allTextContents();
  const narrow = async (w) =>
    check((await w.p.evaluate(() => document.documentElement.scrollWidth)) <= 390, w.name + " scrolls sideways");

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  await create(anna);
  await join(anna, bruno, carla);
  await call(anna, bruno, "bruno");
  await call(anna, carla, "carla");
  await again(bruno);
  await card(bruno, T.past.title).getByText(T.past.nothing).waitFor();
  await card(bruno, T.past.overTitle).getByText(T.past.noneOver).waitFor();

  const cash = async (who, amount, button, done) => {
    await anna.p.locator("select[name=cash-member]").selectOption(who.id);
    await anna.p.locator("input[name=cash]").fill(amount);
    await press(anna, T.cash.title, button);
    await said(anna, somebody((name) => done(T.amount(Math.round(parseFloat(amount.replace(",", ".")) * 100)))(name)));
  };
  const purchase = async (name, amount) => {
    await anna.p.locator("input[name=purchase]").fill(name);
    await press(anna, T.purchase.openTitle, T.purchase.open);
    await again(bruno);
    await bruno.p.locator(`input[name=pledge-${name}]`).fill(amount);
    await press(bruno, name, T.purchase.pledge);
    await again(anna);
    await press(anna, name, T.purchase.accept);
  };

  await cash(bruno, "30", T.cash.deposit, T.done.deposited);
  await cash(carla, "10", T.cash.deposit, T.done.deposited);
  await purchase("oil", "25");
  // the only admin's yes decides
  await press(anna, "oil", T.purchase.ask);
  await press(anna, "oil", T.vote.yes);
  // a piece that came to less than was pledged for it
  await settle(anna, "oil", { [bruno.id]: "23.40" });
  await said(anna, settled(2340, 160));
  await purchase("flour", "2");
  // who pledged changes what was accepted, and it waits for the buyer again
  await again(bruno);
  await bruno.p.locator("input[name=change-flour]").fill("3");
  await press(bruno, "flour", T.purchase.changeMine);
  await said(bruno, T.done.yoursChanged(T.amount(300)));
  await again(anna);
  await press(anna, "flour", T.purchase.accept);
  await press(anna, "flour", T.purchase.cancel);
  await said(anna, T.done.cancelled);
  await cash(bruno, "1", T.cash.withdraw, T.done.withdrawn);
  await cash(bruno, "1", T.cash.deposit, T.done.deposited);
  await cash(bruno, "1", T.cash.deposit, T.done.deposited);
  await again(carla);
  await carla.p.locator("input[name=donate]").fill("3");
  await press(carla, T.fund.title, T.fund.donate);
  await said(carla, T.done.donated(T.amount(300)));
  await again(anna);
  // carla's line may still be open from when the name was given
  const gone = row(anna, "carla");
  if ((await gone.getAttribute("open")) === null) await gone.locator("> summary").click();
  await gone.getByRole("button", { name: T.members.remove, exact: true }).click();
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);

  // the cash anna holds: what came in and out of her hands, and what is left
  await again(anna);
  same(await lines(anna, T.past.heldTitle, ".amount"), [100, 100, -100, -2340, 1000, 3000].map(signed), "the cash anna received and gave");
  same(await lines(anna, T.past.heldTitle, ".after"), [1760, 1660, 1560, 1660, 4000, 3000].map((c) => T.past.after(T.amount(c))), "the cash anna held after each");
  same((await lines(anna, T.past.heldTitle, ".what")).slice(3, 4), [T.past.cashPaid("oil")], "what the cash paid for");

  // bruno's own, latest first: the last five show, the older ones are folded
  await again(bruno);
  await call(bruno, anna, "anna");
  same(await lines(bruno, T.past.title, ".amount"), [100, 100, -100, 300, -100, -200, 160, -2500, 3000].map(signed), "bruno's amounts");
  same(await lines(bruno, T.past.title, ".after"), [760, 660, 560, 660, 360, 460, 660, 500, 3000].map((c) => T.past.after(T.amount(c))), "bruno's account after each");
  same((await lines(bruno, T.past.title, ".what")).slice(2, 9), [
    T.past.withdrawal("anna"),
    T.past.cancelledBy("flour")("anna"),
    T.past.changed("flour")(T.you.them),
    T.past.pledge("flour"),
    T.past.restBack("oil"),
    T.past.pledgePaid("oil"),
    T.past.deposit("anna"),
  ], "what moved bruno's account");
  check((await card(bruno, T.past.title).locator("li:visible").count()) === 5, "the older ones are not folded");
  await card(bruno, T.past.title).locator("summary").click();
  check((await card(bruno, T.past.title).locator("li:visible").count()) === 9, "the older ones do not open");
  same(await card(bruno, T.account.title).locator(".big").innerText(), T.amount(760), "bruno's account");

  // the purchases that are over, for everybody alike
  const over = card(bruno, T.past.overTitle).locator("li");
  same(await over.count(), 2, "purchases over");
  const flour = await over.nth(0).innerText(), oil = await over.nth(1).innerText();
  // the page speaks to who reads it
  const me = T.members.you;
  for (const part of ["flour", T.past.byBuyer("anna"), T.past.returned(me)(T.amount(300))])
    check(flour.includes(part), "flour lacks " + part + ": " + flour);
  for (const part of ["oil", me + ": " + T.amount(2340) + T.past.rest(T.amount(2500))(T.amount(160))])
    check(oil.includes(part), "oil lacks " + part + ": " + oil);
  await narrow(bruno);

  // the admin has no account of their own to speak of, and finds the fund's
  await card(anna, T.past.title).getByText(T.past.nothing).waitFor();
  same(await over.count(), await card(anna, T.past.overTitle).locator("li").count(), "the same purchases over");
  await card(anna, T.fund.title).locator("summary", { hasText: T.past.fundTitle }).click();
  same(await lines(anna, T.fund.title, ".amount"), [700, 300].map(signed), "the common fund's amounts");
  same((await lines(anna, T.fund.title, ".what")), [T.past.accountOfRemoved("carla"), T.past.donation("carla")], "what moved the common fund");
  await narrow(anna);

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "what moved the money adds up";
}
