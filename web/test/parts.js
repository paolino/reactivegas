// A group in five parts, one in view at a time: the bar goes from one to
// another, and says where something waits for the person who reads. Everybody
// here sees the page as it is on a phone. Run with a page of a browser that has
// opened the server, and the words of the page.
async (page, people, T) => {
  const problems = [];
  const { card, again, idle, press, said, person, ask, answer, close, byHand, propose, somebody } =
    people(page.context().browser(), page.url(), T, problems, { parted: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("parts: " + what);
  };
  const bar = (w) => w.p.getByRole("navigation", { name: T.parts.title, exact: true });
  // What a part is called: with how many things wait there, if any do
  const called = (part, waiting = 0) => (waiting ? part + ", " + T.parts.waiting(waiting) : part);
  const go = async (w, part, waiting) => {
    await bar(w).getByRole("button", { name: called(part, waiting), exact: true }).click();
    check((await bar(w).locator("[aria-current=page]").innerText()).startsWith(part), part + " is not said to be in view");
    check((await w.p.evaluate(() => scrollY)) === 0, part + " does not begin at its top");
  };
  // Exactly these cards are in view
  const cards = async (w, ...titles) => {
    for (const title of titles) await card(w, title).waitFor();
    const seen = await w.p.locator("section:visible > h2").allInnerTexts();
    check(JSON.stringify([...seen].sort()) === JSON.stringify([...titles].sort()), `${w.name} sees ${seen.join(", ")}`);
  };
  const { purchases, producers, money, group, you } = T.parts;

  // Anna starts a group and is in it, before its purchases
  const anna = await person("anna"), bruno = await person("bruno");
  check((await bar(anna).count()) === 0, "there is a bar before there is a group");
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await bar(anna).waitFor();
  const link = anna.p.url();
  // alone, she is shown first how to call the others
  await cards(anna, T.invite.alone, T.purchase.openTitle, T.supply.askFor, T.past.overTitle);

  // A purchase is from a producer: the page leads to where one is proposed
  await press(anna, T.supply.askFor, T.supply.goPropose);
  await cards(anna, T.supply.producers, T.supply.propose);
  await propose(anna, "Cascina");

  // She adds Bruno
  const request = await ask(bruno, link);
  await go(anna, group);
  await byHand(anna);
  await anna.p.locator("input[name=add]").fill(request);
  await press(anna, T.members.title, T.members.add);
  await press(anna, T.members.title, T.adding.add);
  await said(anna, T.done.added);
  await cards(anna, T.members.title, T.proposals.title, T.supply.saidGroup, T.rules.title, T.group.title);

  // records his cash, and opens a purchase
  await go(anna, money);
  await cards(anna, T.account.title, T.cash.title, T.fund.title, T.past.title);
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("50");
  await press(anna, T.cash.title, T.cash.deposit);
  await said(anna, somebody((name) => T.done.deposited(T.amount(5000))(name)));
  await go(anna, purchases);
  await anna.p.locator("input[name=purchase]").fill("flour");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await said(anna, T.done.opened);

  // Bruno opens nothing and records no cash. What he has is on top, and leads
  // to his money
  await press(bruno, T.invite.waiting, T.group.readAgain);
  await cards(bruno, "flour", T.supply.askFor, T.past.overTitle);
  await bruno.p.getByRole("button", { name: T.parts.yourMoney }).click();
  await cards(bruno, T.account.title, T.fund.title, T.past.title);
  await go(bruno, purchases);
  await bruno.p.locator("input[name=pledge-flour]").fill("20");
  await press(bruno, "flour", T.purchase.pledge);
  await said(bruno, T.done.pledged(T.amount(2000)));
  // his own name waits for him to say it, and nobody else's
  await go(bruno, you, 1);
  await cards(bruno, T.called.title, T.identity.title, T.groups.title, T.kept.cardTitle, T.group.leaveTitle, T.language);

  // His pledge waits for Anna: the bar says so in every part, and the purchase
  // comes first, until she accepts it
  await again(anna);
  await go(anna, money);
  await go(anna, purchases, 1);
  await anna.p.getByRole("heading", { name: T.parts.needsYou, exact: true }).waitFor();
  await press(anna, "flour", T.purchase.accept);
  await said(anna, somebody((name) => T.done.pledgeAccepted(T.amount(2000))(name)));

  // She asks for the vote, which waits for her too
  await press(anna, "flour", T.purchase.ask);
  await bar(anna).getByRole("button", { name: called(purchases, 1), exact: true }).waitFor();
  await press(anna, "flour", T.vote.yes);
  await said(anna, T.done.votedYes);

  // A proposal waits in the part of the group
  await go(anna, group);
  await card(anna, T.members.title).locator("details").filter({ hasText: bruno.id.slice(0, 8) }).locator("summary").click();
  await press(anna, T.members.title, T.members.grant);
  await bar(anna).getByRole("button", { name: called(group, 1), exact: true }).waitFor();
  check((await anna.p.locator("section:visible > h2").first().innerText()) === T.proposals.title, "what waits is not first");
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);
  await bar(anna).getByRole("button", { name: group, exact: true }).waitFor();

  // Nothing is wider than a phone, and the bar covers no last line
  for (const w of [anna, bruno]) for (const part of [producers, money, group, you, purchases]) {
    await bar(w).getByRole("button", { name: new RegExp("^" + part) }).click();
    const [over, hidden] = await w.p.evaluate(() => {
      scrollTo(0, document.body.scrollHeight);
      const last = [...document.querySelectorAll("section")].filter((s) => s.offsetParent).pop();
      return [document.documentElement.scrollWidth - innerWidth, last.getBoundingClientRect().bottom - document.querySelector("nav").getBoundingClientRect().top];
    });
    check(over <= 0, part + " is wider than the phone");
    check(hidden <= 0, "the bar covers the end of " + part);
  }

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "five parts, and what waits in each";
}
