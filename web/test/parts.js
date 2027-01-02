// A group in five parts, one in view at a time: the bar goes from one to
// another, and says where something waits for the person who reads. A part
// begins with a list, each line of it opens one thing alone, and what waits
// comes first and says why. With more room the two stand side by side. Everybody
// here sees the page as it is on a phone. Run with a page of a browser that has
// opened the server, and the words of the page.
async (page, people, T) => {
  const problems = [];
  const { openIt, card, again, idle, press, said, person, door, follow, ask, answer, close, byHand, propose, somebody, line, back } =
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
  // Exactly these lines, in this order; the first ones wait for who reads
  const lists = async (w, ...names) => {
    const shown = w.p.locator(".lines > button:visible b");
    await shown.first().waitFor();
    const seen = await shown.allInnerTexts();
    check(JSON.stringify(seen) === JSON.stringify(names), `${w.name} has the lines ${seen.join(", ")}`);
  };
  const waitingFor = (w, name, why) =>
    w.p.locator(".needs .lines > button:visible").filter({ has: w.p.locator("b").getByText(name, { exact: true }) }).getByText(why).waitFor();
  const { purchases, producers, money, group, you } = T.parts;

  // Anna starts a group and is in it, before its purchases
  const anna = await person("anna"), bruno = await person("bruno");
  check((await bar(anna).count()) === 0, "there is a bar before there is a group");
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await bar(anna).waitFor();
  const link = anna.p.url();
  // alone, she is shown first how to call the others
  await cards(anna, T.invite.alone);
  await lists(anna, T.supply.askFor, T.purchase.openTitle, T.past.overTitle);

  // A purchase is from a producer: the page leads to where one is proposed
  await line(anna, T.supply.askFor);
  await cards(anna, T.supply.askFor);
  await press(anna, T.supply.askFor, T.opinions.goWrite);
  await cards(anna, T.supply.producers);
  await line(anna, T.opinions.write);
  await cards(anna, T.opinions.write);
  await propose(anna, "Cascina");
  // done, it is there alone, to say what one thinks; a line of the list opens it
  await cards(anna, "Cascina");
  await back(anna);
  await cards(anna, T.supply.producers);
  await line(anna, "Cascina");
  await cards(anna, "Cascina");
  await back(anna);
  await cards(anna, T.supply.producers);

  // She adds Bruno
  const request = await ask(bruno, link);
  await go(anna, group);
  await lists(anna, T.members.title, T.proposals.title, T.supply.saidGroup, T.rules.title, T.group.title, T.kept.cardTitle);
  await line(anna, T.members.title);
  await byHand(anna);
  await anna.p.locator("input[name=add]").fill(request);
  await press(anna, T.members.title, T.members.add);
  await press(anna, T.members.title, T.adding.add);
  await said(anna, T.done.added);
  await cards(anna, T.members.title);
  for (const name of [T.proposals.title, T.supply.saidGroup, T.rules.title, T.group.title]) {
    await back(anna);
    await line(anna, name);
    await cards(anna, name);
  }

  // records his cash, and opens a purchase
  await go(anna, money);
  await cards(anna, T.account.title);
  await lists(anna, T.cash.title, T.between.title, T.fund.title, T.past.title, T.past.heldTitle);
  await line(anna, T.cash.title);
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("50");
  await press(anna, T.cash.title, T.cash.deposit);
  await said(anna, somebody((name) => T.done.deposited(T.amount(5000))(name)));
  await go(anna, purchases);
  await line(anna, T.purchase.openTitle);
  await anna.p.locator("input[name=purchase]").fill("flour");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  // it is on show at once, and said to be open
  await said(anna, T.done.opened);
  await cards(anna, "flour");

  // Bruno opens nothing and records no cash. What he has is on top, and leads
  // to his money
  // a page that has heard already has no button for it any more
  await press(bruno, T.invite.waiting, T.group.readAgain).catch(() => {});
  await lists(bruno, "flour", T.supply.askFor, T.past.overTitle);
  await bruno.p.getByRole("button", { name: T.parts.yourMoney }).click();
  await cards(bruno, T.account.title);
  await lists(bruno, T.fund.title, T.past.title);
  await go(bruno, purchases);
  await line(bruno, "flour");
  await line(bruno, T.why.yourPledge);
  await bruno.p.locator("input[name=pledge-flour]").fill("20");
  await press(bruno, "flour", T.purchase.pledge);
  await said(bruno, T.done.pledged(T.amount(2000)));
  // his own name waits for him to say it, and nobody else's
  await go(bruno, you, 1);
  await waitingFor(bruno, T.called.title, T.why.nameless);
  const his = [T.called.title, T.reach.title, T.identity.title, T.alerts.title, T.language, T.called.officialTitle, T.help.explained, T.group.leaveTitle];
  await lists(bruno, ...his);
  // who goes by keyboard, or listens, goes on from the title of what opened,
  // and back in the list from the line it was
  const at = (w) => w.p.evaluate(() => document.activeElement?.querySelector("b")?.textContent ?? document.activeElement?.textContent);
  for (const name of his) {
    await line(bruno, name);
    await cards(bruno, name);
    check((await at(bruno)) === name, `${name} opened, one goes on from ${await at(bruno)}`);
    await back(bruno);
    check((await at(bruno)) === name, `back from ${name}, one goes on from ${await at(bruno)}`);
  }
  // A password on show is not left there by who goes elsewhere
  await line(bruno, T.identity.title);
  await door(bruno.p, T.first.file);
  await bruno.p.locator("input[name=identity-password]").fill("parola della nonna");
  await bruno.p.getByRole("button", { name: T.identity.show, exact: true }).first().click();
  check((await bruno.p.locator("input[name=identity-password]").getAttribute("type")) === "text", "a password cannot be read");
  await go(bruno, money);
  await go(bruno, you, 1);
  await line(bruno, T.identity.title);
  await door(bruno.p, T.first.file);
  const left = bruno.p.locator("input[name=identity-password]");
  check((await left.inputValue()) === "" && (await left.getAttribute("type")) === "password", "a password is still there after going elsewhere");
  await go(bruno, purchases);

  // His pledge waits for Anna: the bar says so in every part, and the purchase
  // comes first, until she accepts it
  await again(anna);
  await go(anna, money);
  await go(anna, purchases, 1);
  await anna.p.getByRole("heading", { name: T.parts.needsYou, exact: true }).waitFor();
  await waitingFor(anna, "flour", T.why.pledges(1));
  await line(anna, "flour");
  // opened, it still says why it waits
  await card(anna, "flour").getByText(T.why.pledges(1), { exact: true }).waitFor();
  await press(anna, "flour", T.purchase.accept);
  await said(anna, somebody((name) => T.done.pledgeAccepted(T.amount(2000))(name)));

  // She asks for the vote, which waits for her too
  await press(anna, "flour", T.purchase.ask);
  await bar(anna).getByRole("button", { name: called(purchases, 1), exact: true }).waitFor();
  await back(anna);
  await waitingFor(anna, "flour", T.why.vote);
  await line(anna, "flour");
  await press(anna, "flour", T.vote.yes);
  await said(anna, T.done.votedYes);

  // A proposal waits in the part of the group
  await go(anna, group);
  await line(anna, T.members.title);
  await card(anna, T.members.title).locator("details:has(> summary .who)").filter({ hasText: bruno.id.slice(0, 8) }).locator("> summary").click();
  await press(anna, T.members.title, T.members.grant);
  await bar(anna).getByRole("button", { name: called(group, 1), exact: true }).waitFor();
  await back(anna);
  await waitingFor(anna, T.proposals.title, T.parts.waiting(1));
  check((await anna.p.locator(".lines > button:visible b").first().innerText()) === T.proposals.title, "what waits is not first");
  await line(anna, T.proposals.title);
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);
  await bar(anna).getByRole("button", { name: group, exact: true }).waitFor();

  // An answer that comes late takes nobody away from where they went meanwhile
  await go(anna, purchases);
  await line(anna, T.purchase.openTitle);
  await anna.p.locator("input[name=purchase]").fill("oil");
  await anna.p.locator("select[name=purchase-producer]").selectOption({ index: 1 });
  await openIt(anna, { sign: false });
  let letGo;
  const held = new Promise((done) => (letGo = done));
  const hold = async (route) => {
    if (route.request().method() === "POST") await held;
    await route.continue();
  };
  await anna.p.route("**/groups/**", hold);
  await anna.p.locator("main").getByRole("button", { name: T.purchase.open, exact: true }).locator("visible=true").click();
  await bar(anna).getByRole("button", { name: money, exact: true }).click();
  letGo();
  await said(anna, T.done.opened);
  await cards(anna, T.account.title);
  await anna.p.unroute("**/groups/**", hold);

  // Carla gave her name when she asked: the group hears it as she comes in, and
  // it is asked for nowhere else
  const carla = await person("carla");
  await follow(carla, link);
  await carla.p.locator("input[name=your-name]").fill("Carla");
  await press(carla, T.invite.invited, T.invite.ask);
  const hers = await card(carla, T.invite.waiting).locator("code.request").textContent();
  await go(anna, group);
  await line(anna, T.members.title);
  await byHand(anna);
  await anna.p.locator("input[name=add]").fill(hers);
  await press(anna, T.members.title, T.members.add);
  await press(anna, T.members.title, T.adding.add);
  await said(anna, T.done.added);
  await press(carla, T.invite.waiting, T.group.readAgain).catch(() => {});
  await go(carla, you);
  await lists(carla, ...his);
  await line(carla, T.called.title);
  await card(carla, T.called.title).getByText(T.called.now("Carla"), { exact: true }).waitFor();

  // Nothing is wider than a phone, and the bar covers no last line
  for (const w of [anna, bruno]) for (const part of [producers, money, group, you, purchases]) {
    await bar(w).getByRole("button", { name: new RegExp("^" + part) }).click();
    const [over, hidden] = await w.p.evaluate(() => {
      scrollTo(0, document.body.scrollHeight);
      const last = [...document.querySelectorAll("section, .lines")].filter((s) => s.offsetParent).pop();
      return [document.documentElement.scrollWidth - innerWidth, last.getBoundingClientRect().bottom - document.querySelector("nav").getBoundingClientRect().top];
    });
    check(over <= 0, part + " is wider than the phone");
    check(hidden <= 0, "the bar covers the end of " + part);
  }

  // Where there is room, on a tablet upright or on its side and on a computer,
  // what is opened stands beside its list, and nothing is wider than the screen
  for (const [width, height] of [[768, 1024], [1024, 768], [1440, 900], [1920, 1080], [2560, 1300]]) {
    await anna.p.setViewportSize({ width, height });
    const at = width + " by " + height;
    for (const [part, waiting] of [[purchases], [producers], [money], [group], [you, 1]]) {
      await go(anna, part, waiting);
      await anna.p.locator(".pick:visible").getByText(T.parts.pick, { exact: true }).waitFor();
      const name = await anna.p.locator(".lines > button:visible b").first().innerText();
      await line(anna, name);
      const [over, list, one, used, aside] = await anna.p.evaluate(() => {
        const shown = (what) => [...document.querySelectorAll(what)].find((e) => e.getClientRects().length).getBoundingClientRect();
        const list = shown(".lines"), one = shown('[data-part] [data-thing]:not([data-thing=""]):not([hidden]) section');
        // the parts, the list and what is open stand in the middle: the same is
        // left on one side and on the other
        const nav = document.querySelector("nav").getBoundingClientRect(), main = document.querySelector("main").getBoundingClientRect();
        const left = nav.width < innerWidth / 2 ? nav.left : main.left, room = document.body.getBoundingClientRect().right;
        return [document.documentElement.scrollWidth - innerWidth, [list.left, list.right], [one.left, one.right], (one.right - list.left) / innerWidth, left - (room - main.right)];
      });
      check(Math.abs(aside) <= 2, `on ${at} ${part} is ${Math.round(aside)} pixels out of the middle`);
      check(over <= 0, part + " is wider than a screen of " + at);
      check(list[1] <= one[0], `on ${at} in ${part} the list ends at ${list[1]} and what is opened begins at ${one[0]}`);
      if (width < 1500) check(used > 0.7, `on ${at} in ${part} only ${Math.round(used * 100)}% of the width is used`);
    }
  }

  // Who leaves does it under You, and is told there and then what became of it
  await bar(bruno).getByRole("button", { name: new RegExp("^" + you + "($|, )") }).click();
  if (!(await bruno.p.locator(".lines > button:visible b").first().isVisible())) await back(bruno);
  await line(bruno, T.group.leaveTitle);
  await press(bruno, T.group.leaveTitle, T.group.leave);
  await card(bruno, T.group.leaveTitle).getByRole("button", { name: T.group.leaveNow, exact: true }).waitFor();
  // who goes elsewhere and comes back is asked again: the money said before may
  // have been given back meanwhile
  await back(bruno);
  await line(bruno, T.group.leaveTitle);
  check((await card(bruno, T.group.leaveTitle).getByRole("button", { name: T.group.leaveNow, exact: true }).count()) === 0, "the money said before is still there after coming back");
  await press(bruno, T.group.leaveTitle, T.group.leave);
  await press(bruno, T.group.leaveTitle, T.group.leaveNow);
  await said(bruno, T.done.left);
  await card(bruno, T.account.outside).waitFor();

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "five parts, and what waits in each";
}
