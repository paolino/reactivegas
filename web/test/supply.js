// Whom a group buys from, and what: the members put a producer on their list,
// one writes down what it offers from an AI's answer and by hand, another asks
// for something, a third joins, the admin opens the purchase, each orders and
// pledges what it comes to, and the buyer reads all the orders together.
// On a phone, one part of the page at a time. SHOTS names a folder for a
// picture of every step. Run with a page of a browser that has opened the
// server, and the words of the page.
async (page, people, T, folder) => {
  const problems = [];
  const S = T.supply;
  const { card, again, idle, press, said, person, create, ask, add, admitted, close, propose } =
    people(page.context().browser(), page.url(), T, problems, { parted: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("supply: " + what);
  };
  let shots = 0;
  // Nothing is wider than the phone; and a picture for who wants to look
  const seen = async (w, what) => {
    const over = await w.p.evaluate(() => document.documentElement.scrollWidth - innerWidth);
    check(over <= 0, what + " is wider than the phone");
    if (folder) await w.p.screenshot({ path: `${folder}/${T.code}-${String(++shots).padStart(2, "0")}-${what.replaceAll(" ", "-")}.png`, fullPage: true });
  };
  const bar = (w) => w.p.getByRole("navigation", { name: T.parts.title, exact: true });
  const go = async (w, part) => {
    await bar(w).getByRole("button", { name: new RegExp("^" + part + "($|, )") }).click();
    await idle(w);
  };
  const waits = (w, part, n) => bar(w).getByRole("button", { name: part + ", " + T.parts.waiting(n), exact: true }).waitFor();
  const shows = (w, title, text) => card(w, title).getByText(text, { exact: false }).first().waitFor();
  const alert = (w, text) => w.p.getByRole("alert").getByText(text, { exact: false }).waitFor();
  // Open what is folded under this title inside a card
  const unfold = async (w, title, name) => {
    const fold = card(w, title).locator("details", { has: w.p.locator("summary", { hasText: name }) }).last();
    if (!(await fold.evaluate((d) => d.open))) await fold.locator("> summary").click();
    return fold;
  };
  const type = (w, name, text) => w.p.locator(`[name="${name}"]`).fill(text);
  const { purchases, producers, money } = T.parts;

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");

  // Alone, Anna is told that a purchase needs a producer, and led there
  const link = await create(anna, { producer: null });
  await go(anna, purchases);
  await shows(anna, T.purchase.openTitle, S.needsProducer);
  await seen(anna, "no producer yet");
  await press(anna, T.purchase.openTitle, S.goPropose);
  await press(anna, S.propose, S.proposeIt);
  await alert(anna, S.problem.name);
  // her own yes is all the yes there are: it is on the list at once
  await propose(anna, "Cascina Verde", "Verdure, a 5 km. Ci siamo stati.");
  await said(anna, S.proposed);
  await shows(anna, S.producers, S.listed);

  // Bruno and Carla come in; Anna records Bruno's cash, and Carla has none
  await go(anna, T.parts.group);
  for (const w of [bruno, carla]) {
    await add(anna, await ask(w, link), T.adding.noIntroduction);
    await admitted(w);
  }
  await go(anna, money);
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await type(anna, "cash", "50");
  await press(anna, T.cash.title, T.cash.deposit);

  // Bruno, who is no admin, proposes a producer: two of the three decide
  await again(bruno);
  await go(bruno, producers);
  await propose(bruno, "Iris", "Pasta e farine biologiche");
  await shows(bruno, "Iris", S.voteToList);
  await shows(bruno, "Iris", S.missing(1));
  await again(anna);
  await waits(anna, producers, 1);
  await go(anna, producers);
  await seen(anna, "a vote on a producer");
  // what is said has a name, and decides nothing
  await unfold(anna, "Iris", S.say);
  await type(anna, "say producer Iris", "La pasta tiene la cottura.");
  await press(anna, "Iris", S.sayIt);
  await said(anna, S.sayDone);
  await shows(anna, "Iris", "La pasta tiene la cottura.");
  await waits(anna, producers, 1);
  await press(anna, "Iris", S.yes);
  await said(anna, S.voted);
  await card(anna, "Iris").waitFor({ state: "detached" });

  // Carla writes down what Iris offers, from the answer of an AI
  await again(carla);
  await go(carla, producers);
  await unfold(carla, S.producers, "Iris");
  await unfold(carla, S.producers, S.addOffer);
  await unfold(carla, S.producers, S.withAi);
  const copy = card(carla, S.producers).getByRole("button", { name: S.copyForAi, exact: true });
  check((await copy.count()) === 1, "the instructions for the AI are not there to be copied");
  await seen(carla, "adding an offer");
  await press(carla, S.producers, S.readPaste);
  await alert(carla, S.problem.paste);
  // the example in the instructions is an offer the page takes
  const told = await (await carla.p.request.get(new URL(page.url()).origin + "/offer-for-ai.txt")).text();
  await type(carla, "offer-paste Iris", told.slice(told.indexOf("\n{") + 1, told.indexOf("\n}\n") + 2));
  await press(carla, S.producers, S.readPaste);
  await shows(carla, S.producers, "Oranges, Tarocco");
  await press(carla, S.producers, S.startAgain);
  await unfold(carla, S.producers, S.withAi);
  const offer = {
    note: "Listino di gennaio",
    until: "2027-02-28",
    terms: { minBoxes: 2, transport: 2500 },
    goods: [
      { code: "1204", title: "Spaghetti 500 g", measure: "piece", price: 100, per: 1, tax: 400, box: 12 },
      { code: "2001", title: "Farina di grano duro", measure: "gram", price: 150, per: 1000, tax: 400, box: 5000 },
    ],
  };
  // a list whose days have gone by is said to be so before it is signed
  await type(carla, "offer-paste Iris", JSON.stringify({ ...offer, until: "2020-01-31" }));
  await press(carla, S.producers, S.readPaste);
  await shows(carla, S.producers, S.daysOver);
  await press(carla, S.producers, S.startAgain);
  await unfold(carla, S.producers, S.withAi);
  // a long price list: looked through by name, and signing it is never far
  const long = Array.from({ length: 600 }, (_, n) => ({ code: "c" + n, title: "Cosa numero " + n, measure: "piece", price: 100, per: 1, tax: 400 }));
  await type(carla, "offer-paste Iris", JSON.stringify({ ...offer, goods: long }));
  await press(carla, S.producers, S.readPaste);
  await shows(carla, S.producers, S.howMany(600));
  check((await carla.p.locator("li.good:visible").count()) < 60, "a list of 600 is shown whole");
  await type(carla, "find new Iris", "numero 577");
  await shows(carla, S.producers, "Cosa numero 577");
  check((await carla.p.locator("li.good:visible").count()) === 1, "looking for one thing shows others");
  await press(carla, S.producers, S.startAgain);
  await unfold(carla, S.producers, S.withAi);
  await type(carla, "offer-paste Iris", "Ecco: " + JSON.stringify({ ...offer, goods: [{ ...offer.goods[0], price: 1.5 }] }));
  await press(carla, S.producers, S.readPaste);
  await alert(carla, S.notRead("|").split("|")[0]);
  await type(carla, "offer-paste Iris", "Ecco l'offerta:\n```json\n" + JSON.stringify(offer, null, 2) + "\n```\nControlla i prezzi.");
  await press(carla, S.producers, S.readPaste);
  await shows(carla, S.producers, S.understood);
  // the price as people pay it, tax and all
  await shows(carla, S.producers, T.amount(104) + ", " + S.boxOf("12"));
  await shows(carla, S.producers, T.amount(156) + " / kg");
  await shows(carla, S.producers, S.howMany(2));
  // and one more by hand
  await unfold(carla, S.producers, S.byHand);
  await type(carla, "good-title Iris", "Olio extravergine 1 l");
  await press(carla, S.producers, S.addGood);
  await alert(carla, S.problem.price);
  await type(carla, "good-price Iris", "10");
  await carla.p.locator('select[name="good-per Iris"]').selectOption("piece");
  await type(carla, "good-tax Iris", "4");
  await press(carla, S.producers, S.addGood);
  await shows(carla, S.producers, "Olio extravergine 1 l");
  await seen(carla, "an offer to check");
  await press(carla, S.producers, S.signOffer);
  await alert(carla, S.problem.offerName);
  await type(carla, "offer-name Iris", "Iris inverno");
  await press(carla, S.producers, S.signOffer);
  await said(carla, S.offerAdded);
  await seen(carla, "the offer added");

  // Bruno asks for it, saying how much he wants
  await again(bruno);
  await go(bruno, purchases);
  await type(bruno, "request", "Pasta per gennaio");
  await press(bruno, S.askFor, S.askIt);
  await alert(bruno, S.problem.producer);
  await bruno.p.locator("select[name=request-producer]").selectOption("Iris");
  await bruno.p.locator("select[name=request-offer]").selectOption("Iris inverno");
  await type(bruno, "request-wish 1204", "6");
  await type(bruno, "request-wish 2001", "2,5");
  await type(bruno, "request-text", "La finiamo a metà mese");
  await seen(bruno, "asking");
  await press(bruno, S.askFor, S.askIt);
  await said(bruno, S.asked);
  check((await bruno.p.locator("input[name=request]").inputValue()) === "", "the request asked stays in its box");

  // Carla wants some too, changes her mind about how much, and Anna opens it
  await again(carla);
  await go(carla, purchases);
  await shows(carla, "Pasta per gennaio", T.code === "it" ? "Farina di grano duro 2,5 kg" : "Farina di grano duro 2.5 kg");
  await type(carla, "wish Pasta per gennaio 1204", "x");
  await press(carla, "Pasta per gennaio", S.joinIt);
  await alert(carla, S.problem.quantity("Spaghetti 500 g"));
  await type(carla, "wish Pasta per gennaio 1204", "9");
  await press(carla, "Pasta per gennaio", S.joinIt);
  await said(carla, S.joined);
  await shows(carla, "Pasta per gennaio", S.alsoWant(2));
  await again(anna);
  await go(anna, purchases);
  await seen(anna, "a request to pick up");
  check((await card(anna, "Pasta per gennaio").locator('[name="open Pasta per gennaio"]').inputValue()) === "Pasta per gennaio", "the purchase is not called like the request");
  await press(anna, "Pasta per gennaio", S.openForIt);
  await said(anna, T.done.opened);
  await shows(anna, "Pasta per gennaio", S.fromBy("Iris")("Iris inverno"));

  // Bruno orders what he asked for, and pledges what it comes to: 6 at 1.04
  // and two and a half kilos at 1.56
  await again(bruno);
  await go(bruno, purchases);
  const title = "Pasta per gennaio";
  await press(bruno, title, S.asAsked);
  await shows(bruno, title, S.total(T.amount(1014)));
  await seen(bruno, "an order");
  await press(bruno, title, S.orderAndPledge(T.amount(1014)));
  await said(bruno, S.orderedPledged(T.amount(1014)));
  // more of it: the pledge follows
  await type(bruno, `take ${title} 1204`, "8");
  await press(bruno, title, S.orderAndChange(T.amount(1222)));
  await said(bruno, S.orderedPledged(T.amount(1222)));
  check((await card(bruno, title).getByRole("button", { name: S.orderAndChange(T.amount(1222)) }).count()) === 0, "an order already there is offered again");

  // Carla's account is empty: she can order, and is told why not more
  await again(carla);
  await go(carla, purchases);
  await type(carla, `take ${title} 1204`, "9");
  await shows(carla, title, S.short(T.amount(0))(T.amount(936)));
  await press(carla, title, S.orderOnly);
  await said(carla, S.ordered);

  // Anna reads them together: 17 packs are a box and five more
  await again(anna);
  await go(anna, purchases);
  await unfold(anna, title, S.overview);
  await shows(anna, title, S.boxes("1") + ", " + S.toFill("5")("7"));
  await shows(anna, title, S.pledgedInstead(T.amount(0)));
  await seen(anna, "all the orders");
  await press(anna, title, S.stop);
  await said(anna, S.stopped);
  await again(carla);
  await go(carla, purchases);
  await shows(carla, title, S.ordersClosed);
  check((await carla.p.locator(`[name="take ${title} 1204"]`).count()) === 0, "a closed order can be written");

  // accepted, voted and paid as every purchase
  await press(anna, title, T.purchase.accept);
  await press(anna, title, T.purchase.ask);
  await press(anna, title, T.vote.yes);
  await press(anna, title, T.purchase.pay(T.amount(1222)));
  await said(anna, T.done.paid(T.amount(1222)));
  check((await card(anna, title).count()) === 0, "a paid purchase, or its request, is still there");

  // the same offer again, without a request
  await type(anna, "purchase", "Pasta di febbraio");
  await press(anna, T.purchase.openTitle, T.purchase.open, 0, true);
  await alert(anna, S.problem.producer);
  await anna.p.locator("select[name=purchase-producer]").selectOption("Iris");
  await anna.p.locator("select[name=purchase-offer]").selectOption("Iris inverno");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await said(anna, T.done.opened);
  await seen(anna, "opened by an offer");
  // and one from a producer with nothing written down: amounts, as ever
  await type(anna, "purchase", "Verdura");
  await anna.p.locator("select[name=purchase-producer]").selectOption("Cascina Verde");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await again(bruno);
  await type(bruno, "pledge-Verdura", "5");
  await press(bruno, "Verdura", T.purchase.pledge);
  await said(bruno, T.done.pledged);

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "from a producer on the list to an order that is paid";
}
