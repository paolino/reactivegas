// A question about a purchase is asked and answered where the purchase is, by
// everybody in the group, and stays when the purchase is over: who has a part in
// it finds it waiting until they have read it. And members say how they can be
// reached, if they want to. Everybody sees the page as it is on a phone. Run
// with a page of a browser that has opened the server, and the words of the page.
async (page, people, T) => {
  const problems = [];
  const { card, again, idle, press, said, person, ask, answer, close, byHand, propose, line, back } =
    people(page.context().browser(), page.url(), T, problems, { parted: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("talking: " + what);
  };
  const bar = (w) => w.p.getByRole("navigation", { name: T.parts.title, exact: true });
  const go = (w, part, waiting = 0) =>
    bar(w).getByRole("button", { name: waiting ? part + ", " + T.parts.waiting(waiting) : part, exact: true }).click();
  const entry = (w, name) => w.p.locator(".lines > button:visible").filter({ has: w.p.locator("b").getByText(name, { exact: true }) });
  const { purchases, group, you } = T.parts;
  const talked = (w) => w.p.locator(".turn:visible");
  const write = async (w, text) => {
    await w.p.locator("textarea:visible").fill(text);
    await w.p.getByRole("button", { name: T.talk.send, exact: true }).locator("visible=true").click();
    await said(w, T.talk.done);
  };

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await bar(anna).waitFor();
  const link = anna.p.url();
  await go(anna, T.parts.producers);
  await line(anna, T.opinions.write);
  await propose(anna, "Cascina");
  for (const w of [bruno, carla]) {
    const request = await ask(w, link);
    await go(anna, group);
    await line(anna, T.members.title);
    await byHand(anna);
    await anna.p.locator("input[name=add]").fill(request);
    await press(anna, T.members.title, T.members.add);
    await press(anna, T.members.title, T.adding.add);
    await said(anna, T.done.added);
    // a page that has heard already has no button for it any more
    await press(w, T.invite.waiting, T.group.readAgain).catch(() => {});
    await bar(w).waitFor();
  }
  await go(anna, purchases);
  await line(anna, T.purchase.openTitle);
  await anna.p.locator("input[name=purchase]").fill("flour");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await said(anna, T.done.opened);

  // Anna says how she is reached: nothing is chosen for her, and what she
  // writes is a link only if it is what it says
  await go(anna, you, 1);
  await line(anna, T.reach.title);
  const reach = card(anna, T.reach.title);
  check((await reach.locator("button[aria-pressed=true]").count()) === 0, "a kind of contact is chosen already");
  check((await reach.locator("input").count()) === 0, "a contact is asked for before its kind");
  await reach.getByText(T.reach.stays, { exact: true }).waitFor();
  const contact = async (kind, value, other) => {
    await reach.getByRole("button", { name: kind, exact: true }).click();
    if (other) await anna.p.locator("input[name=reach-other]").fill(other);
    await anna.p.locator("input[name=reach-value]").fill(value);
    await press(anna, T.reach.title, T.reach.add);
    await said(anna, T.reach.told);
  };
  await contact(T.reach.phone, "+39 000 000 0000");
  await contact("Telegram", "@anna_gas");
  await contact(T.reach.other, "javascript:alert(1)", "Telegram ");
  await contact("Signal", "anna.01");
  await press(anna, T.reach.title, T.reach.remove("Signal"));
  await said(anna, T.reach.taken);

  // Bruno asks before he orders anything. Anna opened the purchase: it waits
  // for her, and says why; for Carla, who has no part in it, it does not
  await again(bruno);
  await go(bruno, purchases);
  await line(bruno, "flour");
  await line(bruno, T.talk.title);
  await card(bruno, "flour").getByText(T.talk.none, { exact: true }).waitFor();
  await card(bruno, "flour").getByText(T.talk.stays, { exact: true }).waitFor();
  const hrefs = await card(bruno, "flour").locator(".ways a").evaluateAll((all) => all.map((a) => a.href));
  check(JSON.stringify(hrefs) === JSON.stringify(["tel:+390000000000", "https://t.me/anna_gas"]), "how Anna is reached: " + hrefs);
  await write(bruno, "Is it stone ground?\n<b>And</b> how much is a sack?");
  check((await talked(bruno).count()) === 1 && (await talked(bruno).innerText()).includes("<b>And</b>"), "what Bruno wrote is not as he wrote it");
  check((await bruno.p.locator("p.new:visible").count()) === 0, "what one wrote is new to oneself");
  // Too long is said before anything is signed, and what was written stays
  const long = "a".repeat(2001);
  await bruno.p.locator("textarea:visible").fill(long);
  await bruno.p.getByRole("button", { name: T.talk.send, exact: true }).locator("visible=true").click();
  await bruno.p.getByText(T.talk.tooLong, { exact: true }).locator("visible=true").waitFor();
  check((await bruno.p.locator("textarea:visible").inputValue()) === long, "what was too long is gone");
  await bruno.p.locator("textarea:visible").fill("");

  // A page left open while the server was replaced reads less than the server:
  // it is told to reload, neither signs nor reads there, and nothing is
  // recorded. One from before pages said how far they read says nothing of it
  const readsLess = async (w, at, says, told) => {
    const less = (route) => {
      const { "reactivegas-reads": here, ...headers } = route.request().headers();
      check(here === "9", "the page does not say how far it reads");
      return route.continue({ headers: says === undefined ? headers : { ...headers, "reactivegas-reads": says } });
    };
    await w.p.route(at, less);
    await w.p.locator("textarea:visible").fill("Lost?");
    await w.p.getByRole("button", { name: T.talk.send, exact: true }).locator("visible=true").click();
    await w.p.getByRole("alert").getByText(told).waitFor();
    check((await w.p.locator("textarea:visible").inputValue()) === "Lost?", "what was refused is gone from where it was written");
    await w.p.unroute(at, less);
    await again(w);
    await go(w, purchases);
    await line(w, "flour");
    await line(w, T.talk.title);
    check((await talked(w).count()) === 1, "who reads less than the server had something recorded");
  };
  await readsLess(bruno, "**/sessions", undefined, T.refusals.badQuery);
  await readsLess(bruno, "**/actions", undefined, T.refusals.notAGroupAction);
  await readsLess(bruno, "**/actions", "0", T.aged.why);
  // the browser notes each refusal by itself
  for (let i = problems.length; i--; ) if (/^bruno: .*status of 400/.test(problems[i])) problems.splice(i, 1);
  await again(carla);
  check((await bar(carla).getByRole("button", { name: purchases, exact: true }).count()) === 1, "a question waits for who has no part in the purchase");
  await entry(carla, "flour").click();
  await entry(carla, T.talk.title).getByText(T.talk.new(1), { exact: true }).waitFor();
  await again(anna);
  await go(anna, purchases, 1);
  await anna.p.locator(".needs").getByText(T.talk.waiting(1)).waitFor();
  await line(anna, "flour");
  await anna.p.locator("p.why:visible").getByText(T.talk.waiting(1), { exact: true }).waitFor();
  await line(anna, T.talk.title);
  await anna.p.locator("p.new:visible").waitFor();
  await talked(anna).getByText("Is it stone ground?").waitFor();
  await write(anna, "It is. Ten kilos.");
  // read, it does not wait any more, nor when the page is opened again; what one
  // wrote oneself never does
  await again(anna);
  await bar(anna).getByRole("button", { name: purchases, exact: true }).waitFor();
  check((await anna.p.locator("p.new:visible").count()) === 0, "what was read is said to be new");
  // Bruno has the answer waiting: he asked
  await again(bruno);
  await go(bruno, purchases, 1);
  await line(bruno, "flour");
  await line(bruno, T.talk.title);
  check((await talked(bruno).count()) === 2, "Bruno does not read the answer");

  // The purchase is stopped, and what was said of it stays: also when another of
  // the same name is opened, which begins with nothing said
  await line(anna, "flour");
  await line(anna, T.why.stop);
  await card(anna, "flour").locator("button.danger:visible").click();
  await said(anna, T.done.cancelled);
  await go(anna, purchases);
  await line(anna, T.purchase.openTitle);
  await anna.p.locator("input[name=purchase]").fill("flour");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await said(anna, T.done.opened);
  await line(anna, T.talk.title);
  await card(anna, "flour").getByText(T.talk.none, { exact: true }).locator("visible=true").waitFor();
  await again(carla);
  await go(carla, purchases);
  await line(carla, T.past.overTitle);
  await line(carla, T.talk.title);
  check((await talked(carla).count()) === 2, "what was said of a purchase that is over is not all there");
  await write(carla, "Pity, I wanted some.");
  // Anna had bought it: she finds it waiting among those that are over
  await again(anna);
  await go(anna, purchases, 1);
  await anna.p.locator(".needs").getByText(T.talk.over("flour"), { exact: true }).waitFor();
  await line(anna, T.past.overTitle);
  await line(anna, T.talk.title);
  await talked(anna).getByText("Pity, I wanted some.").waitFor();
  await back(anna);
  await card(anna, T.past.overTitle).waitFor();
  await bar(anna).getByRole("button", { name: purchases, exact: true }).waitFor();

  // The contacts are beside each member's name
  await go(carla, group);
  await line(carla, T.members.title);
  const row = card(carla, T.members.title).locator("details:has(> summary .who)").filter({ has: carla.p.locator(".ways") });
  check((await row.count()) === 1, "one member said how they are reached, and it is not one that is shown");
  await row.locator("> summary").click();
  await row.getByText("+39 000 000 0000").waitFor();
  check((await row.locator(".ways li").count()) === 3, "not all of Anna's contacts, or one she took away");

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "asked, answered, and found again; and how one is reached";
}
