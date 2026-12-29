// The two days of a purchase: until when one orders, asked of whoever opens it
// and moved later by them alone, and when the goods arrive, if it is known. The
// page's clock is moved to after the last day. Run with a page of a browser
// that has opened the server, and the words of the page.
async (page, people, T) => {
  const problems = [];
  const { card, idle, press, said, person, create, join, again, propose, line, back, openIt, sayDays, close } =
    people(page.context().browser(), page.url(), T, problems, { arriving: true, parted: true });
  const D = T.days, S = T.supply, short = { timeout: 8000 };
  const check = (ok, what) => {
    if (!ok) throw new Error("closing: " + what);
  };
  const go = async (w, part) => {
    await w.p.getByRole("navigation", { name: T.parts.title, exact: true }).getByRole("button", { name: new RegExp("^" + part + "($|, )") }).click();
    await idle(w);
  };
  const seen = (w, text) => w.p.getByText(text, { exact: false }).locator("visible=true").first();
  const shows = (w, text) => seen(w, text).waitFor(short);
  const alert = (w, text) => w.p.getByRole("alert").getByText(text, { exact: false }).waitFor(short);
  const button = (w, name) => w.p.locator("main").getByRole("button", { name, exact: true }).locator("visible=true").first();
  const push = async (w, name) => {
    await button(w, name).click(short);
    await idle(w);
  };
  // A day as the calendar's field has it, and as the page writes it
  const day = (n) => {
    const d = new Date();
    d.setDate(d.getDate() + n);
    return [d.getFullYear(), d.getMonth() + 1, d.getDate()].map((x) => String(x).padStart(2, "0")).join("-");
  };
  // The year is said only of another year than the reader's: `on` days from now
  // and the browser writes it, which has its own commas
  const written = (n, on = 0) => page.evaluate(([day, code, year]) => new Date(day + "T12:00:00").toLocaleDateString(code, {
    weekday: "long", day: "numeric", month: "long", ...year,
  }), [day(n), T.code === "en" ? "en-GB" : T.code, day(n).slice(0, 4) === day(on).slice(0, 4) ? {} : { year: "numeric" }]);
  // The button above says where it goes back to
  const outside = async (w, title) => {
    const says = await w.p.locator("header .back").innerText();
    check(says.includes(title), "the way back is called " + says);
  };
  const calendar = (w) => w.p.locator("input[type=date]:visible");

  const anna = await person("anna"), bruno = await person("bruno");
  await create(anna, { producer: null });
  await go(anna, T.parts.group);
  await line(anna, T.members.title);
  await join(anna, bruno);
  // another admin, to record the cash of the one who buys
  const row = card(anna, T.members.title).locator("details").filter({ has: anna.p.locator("code", { hasText: bruno.id }) });
  await row.locator("summary").click();
  await row.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(anna);
  await go(anna, T.parts.group);
  await line(anna, T.proposals.title);
  await press(anna, T.proposals.title, T.proposals.approve);
  await go(anna, T.parts.producers);
  await line(anna, S.propose);
  await propose(anna, "Mulino");
  await again(bruno);
  await go(bruno, T.parts.producers);
  await bruno.p.locator('[data-opens="vote/Mulino"]:visible').first().click();
  await press(bruno, "Mulino", S.yes);
  // an offer, as an AI writes it
  await again(anna);
  await go(anna, T.parts.producers);
  await line(anna, "Mulino");
  const unfold = async (what) => card(anna, "Mulino").locator("summary").filter({ hasText: what }).first().click();
  await unfold(S.addOffer);
  await unfold(S.withAi);
  await anna.p.locator('textarea[name="offer-paste Mulino"]').fill(JSON.stringify({ note: "", terms: {}, goods: [{ code: "f", title: "Farina", measure: "gram", price: 150, per: 1000, tax: 400 }] }));
  await press(anna, "Mulino", S.readPaste);
  await anna.p.locator('input[name="offer-name Mulino"]').fill("Inverno");
  await press(anna, "Mulino", S.signOffer);
  await said(anna, S.offerAdded);
  await go(anna, T.parts.money);
  await line(anna, T.cash.title);
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("50");
  await press(anna, T.cash.title, T.cash.deposit);

  // One question at a time, and none is skipped
  await go(anna, T.parts.purchases);
  await line(anna, T.purchase.openTitle);
  await push(anna, T.start.next);
  await alert(anna, T.problem.purchaseName);
  const whatOf = async () => {
    await anna.p.locator("input[name=purchase]").fill("flour");
    await anna.p.locator("select[name=purchase-producer]").selectOption("Mulino");
    await anna.p.locator("select[name=purchase-offer]").selectOption("Inverno");
    await push(anna, T.start.next);
    await shows(anna, D.askLast);
  };
  await whatOf();
  // What was answered is not kept when the page is read again: it asks from
  // the first question, and not the second about a purchase without a name
  const fromTheFirst = async () => {
    await anna.p.reload();
    await anna.p.locator("input[name=purchase]:visible").waitFor();
    check((await seen(anna, D.askLast).count()) + (await seen(anna, D.askArrival).count()) === 0, "a question about a purchase nobody named");
    await whatOf();
  };
  await fromTheFirst();
  await push(anna, D.within(3));
  await push(anna, T.start.next);
  await shows(anna, D.askArrival);
  await fromTheFirst();
  check((await seen(anna, D.askArrival).count()) === 0, "two questions on one screen");
  check((await anna.p.locator("[aria-pressed=true]:visible").count()) === 0 && (await calendar(anna).inputValue()) === "", "a day is chosen in advance");
  await push(anna, T.start.next);
  await alert(anna, D.choose);
  await calendar(anna).fill(day(-1));
  await push(anna, T.start.next);
  await alert(anna, D.gone);
  await push(anna, D.within(3));
  check((await calendar(anna).inputValue()) === day(3), "the calendar does not show the day chosen");
  await outside(anna, T.purchase.openTitle);
  await push(anna, T.start.next);
  await shows(anna, D.askArrival);
  await outside(anna, D.lastTitle);
  await shows(anna, D.until(await written(3))(true));
  await push(anna, T.purchase.open);
  await alert(anna, D.chooseArrival);
  // the way back is the question before, with what was answered
  await back(anna);
  await shows(anna, D.askLast);
  check((await calendar(anna).inputValue()) === day(3), "the day is forgotten on the way back");
  await push(anna, T.start.next);
  await push(anna, D.notKnown);
  await push(anna, T.purchase.open);
  await said(anna, T.done.opened);
  await shows(anna, D.until(await written(3))(true));
  await shows(anna, D.arrivalUnknown);

  // Nor is the second question asked about a request once the page was read
  // again: the offer and the name chosen for it are gone
  await again(bruno);
  await go(bruno, T.parts.purchases);
  await line(bruno, S.askFor);
  await bruno.p.locator("input[name=request]").fill("jam");
  await bruno.p.locator("select[name=request-producer]").selectOption("Mulino");
  await press(bruno, S.askFor, S.askIt);
  await go(bruno, T.parts.money);
  await line(bruno, T.cash.title);
  await bruno.p.locator("select[name=cash-member]").selectOption(anna.id);
  await bruno.p.locator("input[name=cash]").fill("50");
  await press(bruno, T.cash.title, T.cash.deposit);
  await again(anna);
  await go(anna, T.parts.purchases);
  await line(anna, "jam");
  await anna.p.locator('select[name="open-offer jam"]').selectOption("Inverno");
  await anna.p.locator('input[name="open jam"]').fill("winter jam");
  await push(anna, S.openForIt);
  await shows(anna, D.askLast);
  await anna.p.reload();
  await button(anna, S.openForIt).waitFor(short);
  check((await seen(anna, D.askLast).count()) + (await seen(anna, D.askLastPledges).count()) === 0, "the day is asked of a request whose offer is forgotten");
  // left as it is, it is called like the request
  await push(anna, S.openForIt);
  await shows(anna, D.askLastPledges);

  // The buyer orders too, and it is accepted as it is signed
  await go(anna, T.parts.purchases);
  await line(anna, "flour");
  await line(anna, S.yourOrder);
  await anna.p.locator("input[name^='take flour']").or(anna.p.locator("main section input:visible")).first().fill("1");
  await anna.p.locator("main button.strong:visible").first().click();
  await said(anna, S.orderedPledged(T.amount(156)));
  await back(anna);
  await line(anna, S.overview);
  // nobody takes an accepted order out from there, not even their own: it is
  // changed where it is written
  await shows(anna, T.amount(156));
  check((await anna.p.getByText(S.takeOut(T.amount(156))).count()) === 0, "an accepted order can be taken out");
  await back(anna);

  // Everybody reads the days; only who opened it says them again
  await again(bruno);
  await go(bruno, T.parts.purchases);
  await line(bruno, "flour");
  await shows(bruno, D.until(await written(3))(true));
  check((await seen(bruno, D.lastTitle).count()) === 0, "a member can move the last day");
  await line(bruno, S.yourOrder);
  await bruno.p.locator("input[name^='take flour']").or(bruno.p.locator("main section input:visible")).first().fill("2");
  await bruno.p.locator("main button.strong:visible").first().click();
  await said(bruno, S.orderedPledged(T.amount(312)));

  await line(anna, D.arrivalTitle);
  await push(anna, D.say);
  await alert(anna, D.chooseArrival);
  await calendar(anna).fill(day(9));
  await push(anna, D.say);
  await said(anna, D.arrivalSaid);
  await shows(anna, D.arrives(await written(9)));

  await line(anna, D.lastTitle);
  await shows(anna, D.nowLast(await written(3)));
  check((await button(anna, D.within(3)).count()) === 0, "a day that is not later is offered");
  await calendar(anna).fill(day(2));
  await push(anna, D.say);
  await alert(anna, D.notLater);
  await push(anna, D.within(7));
  await push(anna, D.say);
  await said(anna, D.lastSaid);
  await shows(anna, D.until(await written(7))(true));

  // After the last day there is no field to order with, for the buyer neither:
  // what was ordered is there to read, and who opened it is told what to do
  await again(bruno);
  await go(bruno, T.parts.purchases);
  await bruno.p.clock.setSystemTime(Date.now() + 9 * 86400000);
  await line(bruno, "flour");
  await shows(bruno, D.over(await written(7, 9)));
  await shows(bruno, D.arrives(await written(9, 9)));
  await line(bruno, S.yourOrder);
  await shows(bruno, D.over(await written(7, 9)));
  await shows(bruno, "2 kg");
  check((await bruno.p.locator("main input:visible").count()) === 0, "one can order after the last day");
  await go(anna, T.parts.purchases);
  await anna.p.clock.setSystemTime(Date.now() + 9 * 86400000);
  await line(anna, "flour");
  await shows(anna, D.youMove);
  // what the buyer ordered stands like everybody's
  await line(anna, S.overview);
  await shows(anna, T.amount(156));
  check((await anna.p.getByText(S.takeOut(T.amount(156))).count()) + (await anna.p.locator("main summary:visible", { hasText: T.amount(156) }).count()) === 0, "the buyer can take their own order out after the last day");
  await back(anna);
  check((await seen(anna, T.purchase.collecting).count()) === 0, "a purchase that is over still collects");

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "ordered until the last day, moved later once, and closed after it";
}
