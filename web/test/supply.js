// Whom a group buys from, and what, under the rules where the members put a
// producer on a list, which groups are on until they take the newest:
// one writes down what it offers from an AI's answer and by hand, another asks
// for something, a third joins, the admin opens the purchase, each orders what
// their account holds, and the buyer reads all the orders together.
// On a phone, one part of the page at a time. SHOTS names a folder for a
// picture of every step. Run with a page of a browser that has opened the
// server, and the words of the page.
async (page, people, T, folder) => {
  const problems = [];
  const S = T.supply;
  const { onRules, card, again, idle, press, said, person, create, ask, add, admitted, close, propose, line, back } =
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
  // nobody has said a name: each is shown by the first of their identifier
  const short = (w) => w.id.slice(0, 10);
  const shows = (w, title, text) => card(w, title).getByText(text, { exact: false }).locator("visible=true").first().waitFor();
  const alert = (w, text) => w.p.getByRole("alert").getByText(text, { exact: false }).waitFor();
  // Open what is folded under this title inside a card
  const unfold = async (w, title, name) => {
    const fold = card(w, title).locator("details", { has: w.p.locator("summary", { hasText: name }) }).last();
    if (!(await fold.evaluate((d) => d.open))) await fold.locator("> summary").click();
    return fold;
  };
  // The vote on a producer stands above the list, whose lines have its name too
  const vote = (w, name) => w.p.locator(`.lines > button[data-opens="vote/${name}"]:visible`).first().click();
  // What is typed of a quantity is kept under its form and its good, two things
  const of = (stem, code) => JSON.stringify([stem, code]);
  const type = (w, name, text) => w.p.locator(`[name=${JSON.stringify(name)}]`).fill(text);
  const { purchases, producers, money } = T.parts;

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");

  // Alone, Anna is told that a purchase needs a producer, and led there
  await onRules(anna, 4);
  const link = await create(anna, { producer: null });
  await go(anna, purchases);
  await line(anna, T.purchase.openTitle);
  await shows(anna, T.purchase.openTitle, S.needsProducer);
  await seen(anna, "no producer yet");
  await press(anna, T.purchase.openTitle, S.goPropose);
  await line(anna, S.propose);
  await press(anna, S.propose, S.proposeIt);
  await alert(anna, S.problem.name);
  // her own yes is all the yes there are: it is on the list at once
  await propose(anna, "Cascina Verde", "Verdure, a 5 km. Ci siamo stati.");
  await said(anna, S.ended.listed("Cascina Verde")("1")("0"));
  await shows(anna, S.producers, S.listed);
  // one whose name is that of Iris and of an offer of theirs, one after the other
  await line(anna, S.propose);
  await propose(anna, "Iris Iris inverno", "Altri, dallo stesso nome.");
  await said(anna, S.ended.listed("Iris Iris inverno")("1")("0"));

  // Bruno and Carla come in; Anna records Bruno's cash, and Carla has none
  await go(anna, T.parts.group);
  await line(anna, T.members.title);
  for (const w of [bruno, carla]) {
    await add(anna, await ask(w, link), T.adding.noIntroduction);
    await admitted(w);
  }
  await go(anna, money);
  await line(anna, T.cash.title);
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await type(anna, "cash", "50");
  await press(anna, T.cash.title, T.cash.deposit);

  // Bruno, who is no admin, proposes a producer: two of the three decide
  await again(bruno);
  await go(bruno, producers);
  await line(bruno, S.propose);
  await propose(bruno, "Iris", "Pasta e farine biologiche");
  await vote(bruno, "Iris");
  await shows(bruno, "Iris", S.voteToList);
  await shows(bruno, "Iris", S.missing(1));
  await again(anna);
  await waits(anna, producers, 1);
  await go(anna, producers);
  await seen(anna, "what waits in the producers");
  await vote(anna, "Iris");
  await seen(anna, "a vote on a producer");
  // what is said has a name, and decides nothing
  await unfold(anna, "Iris", S.say);
  await type(anna, "say producer Iris", "La pasta tiene la cottura.");
  await press(anna, "Iris", S.sayIt);
  await said(anna, S.sayDone);
  await shows(anna, "Iris", "La pasta tiene la cottura.");
  await waits(anna, producers, 1);
  await press(anna, "Iris", S.yes);
  await said(anna, S.ended.listed("Iris")("2")("0"));
  await anna.p.locator('[data-thing="vote/Iris"]').waitFor({ state: "detached" });

  // Carla writes down what Iris offers, from the answer of an AI
  await again(carla);
  await go(carla, producers);
  await line(carla, "Iris");
  await unfold(carla, "Iris", S.addOffer);
  await unfold(carla, "Iris", S.withAi);
  const copy = card(carla, "Iris").getByRole("button", { name: S.copyForAi, exact: true });
  check((await copy.count()) === 1, "the instructions for the AI are not there to be copied");
  await seen(carla, "adding an offer");
  await press(carla, "Iris", S.readPaste);
  await alert(carla, S.problem.paste);
  // the example in the instructions is an offer the page takes
  const told = await (await carla.p.request.get(new URL(page.url()).origin + "/offer-for-ai.txt")).text();
  await type(carla, "offer-paste Iris", told.slice(told.indexOf("\n{") + 1, told.indexOf("\n}\n") + 2));
  await press(carla, "Iris", S.readPaste);
  await shows(carla, "Iris", "Oranges, Tarocco");
  await press(carla, "Iris", S.startAgain);
  await unfold(carla, "Iris", S.withAi);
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
  await press(carla, "Iris", S.readPaste);
  await shows(carla, "Iris", S.daysOver);
  await press(carla, "Iris", S.startAgain);
  await unfold(carla, "Iris", S.withAi);
  // a long price list: looked through by name, and signing it is never far
  const long = Array.from({ length: 600 }, (_, n) => ({ code: "c" + n, title: "Cosa numero " + n, measure: "piece", price: 100, per: 1, tax: 400 }));
  await type(carla, "offer-paste Iris", JSON.stringify({ ...offer, goods: long }));
  await press(carla, "Iris", S.readPaste);
  await shows(carla, "Iris", S.howMany(600));
  check((await carla.p.locator("li.good:visible").count()) < 60, "a list of 600 is shown whole");
  await type(carla, "find new Iris", "numero 577");
  await shows(carla, "Iris", "Cosa numero 577");
  check((await carla.p.locator("li.good:visible").count()) === 1, "looking for one thing shows others");
  await press(carla, "Iris", S.startAgain);
  await unfold(carla, "Iris", S.withAi);
  await type(carla, "offer-paste Iris", "Ecco: " + JSON.stringify({ ...offer, goods: [{ ...offer.goods[0], price: 1.5 }] }));
  await press(carla, "Iris", S.readPaste);
  await alert(carla, S.notRead);
  await type(carla, "offer-paste Iris", "Ecco l'offerta:\n```json\n" + JSON.stringify(offer, null, 2) + "\n```\nControlla i prezzi.");
  await press(carla, "Iris", S.readPaste);
  await shows(carla, "Iris", S.understood);
  // the price as people pay it, tax and all
  await shows(carla, "Iris", T.amount(104) + ", " + S.boxOf("12"));
  await shows(carla, "Iris", T.amount(156) + " / kg");
  await shows(carla, "Iris", S.howMany(2));
  // and one more by hand
  await unfold(carla, "Iris", S.byHand);
  await type(carla, "good-title Iris", "Olio extravergine 1 l");
  await press(carla, "Iris", S.addGood);
  await alert(carla, S.problem.price);
  await type(carla, "good-price Iris", "10");
  await carla.p.locator('select[name="good-per Iris"]').selectOption("piece");
  await type(carla, "good-tax Iris", "4");
  // the price written is the one without the tax
  await carla.p.locator('select[name="good-taxin Iris"]').selectOption("out");
  await press(carla, "Iris", S.addGood);
  await shows(carla, "Iris", "Olio extravergine 1 l");
  await seen(carla, "an offer to check");
  await press(carla, "Iris", S.signOffer);
  await alert(carla, S.problem.offerName);
  await type(carla, "offer-name Iris", "Iris inverno");
  await press(carla, "Iris", S.signOffer);
  await said(carla, S.offerAdded);
  await seen(carla, "the offer added");
  // it opens alone, with all that is in it
  await line(carla, "Iris inverno");
  await shows(carla, "Iris inverno", "Spaghetti 500 g");
  await shows(carla, "Iris inverno", "Listino di gennaio");
  await seen(carla, "an offer to read");
  await back(carla);
  await shows(carla, "Iris", S.offers);
  // and the one whose name is made of theirs stands apart from both
  const apart = async (w, title) => {
    const seen = await w.p.locator("section:visible > h2").allInnerTexts();
    check(seen.length === 1 && seen[0] === title, `${title} is opened, and there are ${seen.join(", ")}`);
  };
  await apart(carla, "Iris");
  await back(carla);
  await line(carla, "Iris Iris inverno");
  await apart(carla, "Iris Iris inverno");
  await shows(carla, "Iris Iris inverno", "Altri, dallo stesso nome.");
  check((await card(carla, "Iris Iris inverno").getByText("Spaghetti 500 g").count()) === 0, "a producer shows the offer of another");
  await back(carla);
  await line(carla, "Iris");
  await line(carla, "Iris inverno");
  await apart(carla, "Iris inverno");
  await back(carla);

  // Bruno asks for it, saying how much he wants
  await again(bruno);
  await go(bruno, purchases);
  await line(bruno, S.askFor);
  await type(bruno, "request", "Pasta per gennaio");
  await press(bruno, S.askFor, S.askIt);
  await alert(bruno, S.problem.producer);
  await bruno.p.locator("select[name=request-producer]").selectOption("Iris");
  await bruno.p.locator("select[name=request-offer]").selectOption("Iris inverno");
  await type(bruno, of("request-wish", "1204"), "6");
  await type(bruno, of("request-wish", "2001"), "2,5");
  await type(bruno, "request-text", "La finiamo a metà mese");
  await seen(bruno, "asking");
  await press(bruno, S.askFor, S.askIt);
  await said(bruno, S.asked);
  check((await bruno.p.locator("input[name=request]").inputValue()) === "", "the request asked stays in its box");

  // Carla wants some too, changes her mind about how much, and Anna opens it
  await again(carla);
  await go(carla, purchases);
  await line(carla, "Pasta per gennaio");
  await shows(carla, "Pasta per gennaio", T.code === "it" ? "Farina di grano duro 2,5 kg" : "Farina di grano duro 2.5 kg");
  await type(carla, of("wish Pasta per gennaio", "1204"), "x");
  await press(carla, "Pasta per gennaio", S.joinIt);
  await alert(carla, S.problem.quantity("Spaghetti 500 g"));
  await type(carla, of("wish Pasta per gennaio", "1204"), "9");
  await press(carla, "Pasta per gennaio", S.joinIt);
  await said(carla, S.joined);
  await shows(carla, "Pasta per gennaio", S.alsoWant(2));
  // Bruno is told whose wishes would go if he took it back, and Carla is not
  const withIt = S.takeBackOthers("|").split("|")[0];
  check((await card(carla, "Pasta per gennaio").getByText(withIt).count()) === 0, "who did not ask is told of taking it back");
  await again(bruno);
  await go(bruno, purchases);
  await line(bruno, "Pasta per gennaio");
  await shows(bruno, "Pasta per gennaio", withIt);
  await again(anna);
  await go(anna, purchases);
  await line(anna, "Pasta per gennaio");
  await seen(anna, "a request to pick up");
  check((await card(anna, "Pasta per gennaio").locator('[name="open Pasta per gennaio"]').inputValue()) === "Pasta per gennaio", "the purchase is not called like the request");
  await press(anna, "Pasta per gennaio", S.openForIt);
  await said(anna, T.done.opened);
  await shows(anna, "Pasta per gennaio", S.fromBy("Iris")("Iris inverno"));
  // Carla, who was reading the request, is taken to what came of it, and told
  await said(carla, T.changed.requestOpened("Pasta per gennaio"));
  await shows(carla, "Pasta per gennaio", S.fromBy("Iris")("Iris inverno"));

  // The purchase, and what is opened in it: the reader's order, or all of them
  const open = async (w, which) => {
    await go(w, purchases);
    await line(w, "Pasta per gennaio");
    if (which) await line(w, which);
  };
  // Bruno orders what he asked for, and pledges what it comes to: 6 at 1.04
  // and two and a half kilos at 1.56
  await again(bruno);
  await open(bruno);
  const title = "Pasta per gennaio";
  const kilos = T.code === "it" ? "2,5 kg" : "2.5 kg";
  const absent = async (w, name, why) => check((await card(w, title).getByRole("button", { name, exact: true }).count()) === 0, why);
  // it is in the fields already, and waits for him
  await shows(bruno, title, T.why.wished);
  await line(bruno, S.yourOrder);
  await shows(bruno, title, S.total(T.amount(1014)));
  await seen(bruno, "an order");
  await press(bruno, title, S.orderAndPledge(T.amount(1014)));
  await said(bruno, S.orderedPledged(T.amount(1014)));
  // she has not said a name
  await shows(bruno, title, S.waitsFor(short(anna)));
  // more of it: the pledge is the order's, and there is no other
  await type(bruno, of(`take ${title}`, "1204"), "8");
  // the price of an order does not hold the delivery, and the page says so there
  await shows(bruno, title, S.besides(T.amount(2500)));
  await press(bruno, title, S.orderAndChange(T.amount(1222)));
  await said(bruno, S.orderedPledged(T.amount(1222)));
  await absent(bruno, S.orderAndChange(T.amount(1222)), "an order already there is offered again");
  for (const name of [T.purchase.pledge, T.purchase.changeMine]) await absent(bruno, name, "money can be pledged beside the order");
  // more than he has: he is told, and there is no button
  await type(bruno, of(`take ${title}`, "1204"), "99");
  await shows(bruno, title, S.cannotOrder(T.amount(5000))(T.amount(10686)));
  await absent(bruno, S.orderAndChange(T.amount(10686)), "more than the account holds can be ordered");
  await seen(bruno, "more than he has");
  await type(bruno, of(`take ${title}`, "1204"), "8");

  // Bruno asks an assistant: it is given the group and his part of it, and
  // nobody's name. What it answers waits to be signed, each thing by itself
  const A = T.assistant;
  const assistant = (w) => go(w, T.parts.assistant);
  await assistant(bruno);
  const holds = (w) => w.p.evaluate(() => {
    Object.defineProperty(navigator, "clipboard", { value: { writeText: async (text) => void (window.copied = text) }, configurable: true });
  });
  await holds(bruno);
  const given = async (button, w = bruno) => {
    await press(w, A.title, button);
    await said(w, A.copied);
    const text = await w.p.evaluate(() => window.copied);
    return { text, group: JSON.parse(text.slice(text.lastIndexOf("\n{") + 1)) };
  };
  const plain = await given(A.copy);
  const buying = plain.group.purchases.find((p) => p.purchase === title);
  const his = plain.group.you.who;
  check(/^member-\d$/.test(his) && plain.group.you.account + plain.group.you.inPurchases === 5000, "the assistant is not told what he has: " + JSON.stringify(plain.group.you));
  check(buying.orders.find((o) => o.member === his).lines.map((l) => l.code + "=" + l.quantity).join() === "1204=8,2001=2500", "the assistant is not given the order there is: " + JSON.stringify(buying));
  check(plain.group.offers.some((o) => o.offer === buying.offer && o.goods.length === 3), "the assistant is not given what can be bought");
  check([anna, bruno, carla].every((w) => !plain.text.includes(w.id) && !JSON.stringify(plain.group).toLowerCase().includes(w.name)), "the assistant is given the members' names");
  await seen(bruno, "the assistant");
  const named = await given(A.copyWithNames);
  check(Object.keys(named.group.names).length === named.group.members.length && !named.text.includes(anna.id), "the names are not there when he chose to give them");
  const answers = async (text, w = bruno) => {
    await assistant(w);
    await type(w, "assistant answer", text);
    await press(w, A.title, A.read);
  };
  const wants = (lines, purchase = title) => ({ t: "order", purchase, lines });
  const steps = (...some) => "Ecco cosa ho preparato.\n```json\n" + JSON.stringify({ steps: some }, null, 2) + "\n```";
  const one = A.toSign(1);
  const does = (text) => shows(bruno, one, text);
  await answers("Two packs of spaghetti, then.");
  await alert(bruno, A.unreadable);
  await answers(steps({ t: "deposit", member: "Nobody Atall", amount: 1000 }));
  await alert(bruno, A.noMember("Nobody Atall"));
  await answers(steps({ t: "order", purchase: title, lines: [{ code: "1204", quantity: 1, price: 0 }] }));
  await alert(bruno, A.unreadable);
  // what cannot be done says why, and has no button to sign it
  for (const [step, why] of [[wants([{ code: "9999", quantity: 1 }]), S.unknownCodes("9999")], [wants([], "Flour"), A.notOpen("Flour")], [{ t: "cancelPurchase", purchase: title }, A.notForYou]]) {
    await answers(steps(step));
    await does(why);
    check((await card(bruno, one).getByRole("button", { name: A.goThere, exact: true }).count()) === 0, "what cannot be done has a form");
    await press(bruno, one, A.leaveOut);
    await said(bruno, A.leftOut);
  }
  // two things: each has its form, and they wait for him also after the page was
  // closed. The button that does what was prepared is marked
  const half = T.code === "it" ? "1,5" : "1.5";
  const marked = (w) => w.p.locator("button.suggested:visible");
  const named_ = (w, key) => w.p.locator(`[name=${JSON.stringify(key)}]:visible`);
  const box = (code) => named_(bruno, of(`take ${title}`, code));
  await answers(steps(wants([{ code: "2001", quantity: 1500 }]), { t: "say", about: { t: "purchase", name: title }, text: "Meno spaghetti" }));
  await shows(bruno, A.toSign(2), A.order(title)(T.amount(234)));
  await shows(bruno, A.toSign(2), A.filled);
  check((await box("2001").inputValue()) === half && (await box("1204").inputValue()) === "", "the order is not in the boxes: " + (await box("2001").inputValue()));
  await marked(bruno).waitFor();
  await seen(bruno, "the order his assistant filled in");
  await again(bruno);
  await go(bruno, T.parts.money);
  await shows(bruno, A.toSign(2), A.order(title)(T.amount(234)));
  await press(bruno, A.toSign(2), A.goThere);
  await marked(bruno).click();
  // signed, the next one is open
  await does(A.say(title));
  check((await named_(bruno, "say purchase 1 " + title).inputValue()) === "Meno spaghetti", "the message is not in its place");
  await marked(bruno).click();
  await said(bruno, T.talk.done);
  check((await card(bruno, one).count()) === 0, "what is signed is still prepared");
  // what was prepared can be changed, and it is still the same thing
  await answers(steps(wants([{ code: "1204", quantity: 3 }])));
  await marked(bruno).waitFor();
  check((await box("1204").inputValue()) === "3" && (await box("2001").inputValue()) === "", "the order is not in the boxes");
  await box("1204").fill("8");
  await box("2001").fill(half);
  await marked(bruno).waitFor();
  await press(bruno, one, A.leaveOut);
  // or the assistant gives him a link, which opens what it prepared
  const byLink = { steps: [{ t: "app", data: wants([{ code: "1204", quantity: 8 }, { code: "2001", quantity: 2500 }]) }] };
  const group = new URLSearchParams(new URL(bruno.p.url()).hash.slice(1)).get("group");
  await bruno.p.goto("about:blank");
  await bruno.p.goto(new URL(page.url()).origin + "/#group=" + group + "&draft=" + encodeURIComponent(JSON.stringify(byLink)));
  await does(A.order(title)(T.amount(1222)));
  check(!bruno.p.url().includes("draft="), "the draft stays in the address");
  await marked(bruno).click();
  await card(bruno, one).waitFor({ state: "detached" });

  // for an admin it prepares also what only admins do: it is read and signed in
  // the same way, and with no yes it changes nothing
  await again(anna);
  await assistant(anna);
  await holds(anna);
  await answers(steps({ t: "proposeAdmin", member: carla.id }, { t: "proposeRules", silenceDays: 11 }), anna);
  await shows(anna, A.toSign(2), A.propose);
  await shows(anna, A.toSign(2), T.proposals.grant(short(carla)));
  await seen(anna, "what an admin signs");
  await marked(anna).click();
  await shows(anna, one, A.propose);
  check((await named_(anna, "silence").inputValue()) === "11", "the rules are not in their form");
  await marked(anna).waitFor();
  await seen(anna, "the rules filled in");
  await press(anna, one, A.leaveOut);
  await said(anna, A.leftOut);
  await assistant(anna);
  const open_ = (await given(A.copy, anna)).group.proposals;
  check(open_.length === 1 && open_[0].by === (await given(A.copy, anna)).group.you.who, "the assistant is not told what is proposed: " + JSON.stringify(open_));
  await answers(steps({ t: "withdrawProposal", proposal: open_[0].proposal }), anna);
  await shows(anna, one, A.withdrawProposal);
  await marked(anna).click();
  await card(anna, one).waitFor({ state: "detached" });
  await assistant(anna);
  check((await given(A.copy, anna)).group.proposals.length === 0, "what was withdrawn is still open");
  // every form of a group is filled, and its own button signs it
  const inDays = (n) => new Date(Date.now() + n * 86400000).toISOString().slice(0, 10);
  const maker = buying.producer;
  for (const [step, fields] of [
    [{ t: "deposit", member: bruno.id, amount: 1200 }, { "cash-member": bruno.id, cash: T.amount(1200).replace(/\s€$/, "") }],
    [{ t: "openPurchase", purchase: "Torta", producer: maker, closes: inDays(5), arrives: inDays(9) }, {}],
    [{ t: "closeOn", purchase: title, closes: inDays(40) }, {}],
    [{ t: "arriveOn", purchase: title, arrives: inDays(12) }, {}],
    [{ t: "stopOrders", purchase: title }, {}],
    [{ t: "proposeRemoval", member: carla.id }, {}],
    [{ t: "writeProducer", name: "Orto", about: "verdura", entries: [{ title: "Telefono", text: "055" }] }, { producer: "Orto", "producer-about": "verdura\nTelefono: 055" }],
    [{ t: "writeOffer", producer: maker, name: "Primavera", note: "fresca", goods: [{ code: "x", title: "Farro", measure: "gram", price: 300, per: 1000, tax: 400 }] }, { ["offer-name " + maker]: "Primavera", ["offer-note " + maker]: "fresca" }],
    [{ t: "request", request: "Farro", producer: maker, text: "per tutti", wish: { text: "due chili", lines: [] } }, { request: "Farro", "request-producer": maker, "request-text": "per tutti", "request-wish": "due chili" }],
    [{ t: "say", about: { t: "group" }, text: "Ciao" }, { "say group ": "Ciao" }],
    [{ t: "callMe", name: "Annina" }, { "own-name": "Annina" }],
    [{ t: "callGroup", name: "Noi" }, { "group-name": "Noi" }],
    [{ t: "addContact", kind: "email", value: "a@example.org" }, { "reach-value": "a@example.org" }],
  ]) {
    await answers(steps(step), anna);
    await shows(anna, one, A.filled);
    await marked(anna).waitFor().catch(() => { throw new Error("no button does " + step.t); });
    for (const [key, value] of Object.entries(fields)) {
      const there = await named_(anna, key).inputValue();
      check(there === value, step.t + ": " + key + " is " + there);
    }
    await press(anna, one, A.leaveOut);
  }
  // what the rules of this group have not is said, and so is a day that is earlier
  for (const [step, why] of [[{ t: "think", producer: maker, wouldBuy: true, why: "buona pasta" }, A.olderRules], [{ t: "closeOn", purchase: title, closes: inDays(1) }, T.days.onlyLater]]) {
    await answers(steps(step), anna);
    await shows(anna, one, why);
    await press(anna, one, A.leaveOut);
  }
  // what nobody else can do is shown where it is
  await answers(steps({ t: "look", page: "leave" }), anna);
  await card(anna, T.group.leaveTitle).waitFor();
  check((await card(anna, one).count()) === 0, "a page to look at waits to be signed");

  // or he talks with one of his own in the page, with his key. Who answers for
  // the maker here is this test: the key goes there and nowhere else
  const O = A.own, asked = [], other = Object.keys(named.group.names).find((k) => k !== his);
  let fails = { error: { message: "User not found.", code: 401 } };
  await bruno.p.route("https://openrouter.ai/**", async (route) => {
    const q = route.request();
    asked.push({ url: q.url(), key: q.headers().authorization, body: q.postDataJSON() });
    const open = { "access-control-allow-origin": "*" };
    if (fails) return route.fulfill({ status: 401, headers: open, json: fails });
    if (q.url().endsWith("/key")) return route.fulfill({ headers: open, json: { data: { label: "his" } } });
    if (q.url().includes("/models?")) return route.fulfill({ headers: open, json: { data: [["one/a", "0.00002"], ["one/b", "0"], ["two/a:batch", "0"], ["two/a", "0"]].map(([id, price]) => ({ id, name: "Model " + id, pricing: { prompt: price, completion: "0" } })) } });
    if (q.url().endsWith("/model/far/exotic")) return route.fulfill({ headers: open, json: { data: { id: "far/exotic", name: "Exotic", pricing: { prompt: "0", completion: "0" } } } });
    if (q.url().includes("/model/")) return route.fulfill({ status: 404, headers: open, json: { error: { message: "Model not found", code: 404 } } });
    const turns = q.postDataJSON().messages.slice(1);
    const text = turns.length === 1 ? "Lo scrivo a tutto il gruppo, o solo a " + other + "?" : steps({ t: "say", about: { t: "group" }, text: "Porto io il furgone" });
    return route.fulfill({ headers: open, json: { choices: [{ finish_reason: "stop", message: { content: text } }] } });
  });
  const here = bruno.p.locator("[data-part=assistant]");
  const tap = (name) => here.getByRole("button", { name, exact: true }).click();
  await assistant(bruno);
  await here.locator("summary", { hasText: O.title }).click();
  await tap(O.check);
  await alert(bruno, O.noKey);
  await type(bruno, "own key", "his-key");
  await seen(bruno, "one's own assistant");
  await tap(O.check);
  await alert(bruno, O.refused("key") + " " + O.itSaid("User not found."));
  fails = null;
  await tap(O.check);
  // one from each maker, with what an answer costs
  const models = bruno.p.locator("select[name='own model']");
  await models.waitFor();
  check((await models.locator("option").allInnerTexts()).slice(1).join() === "Model one/a: " + O.costs("12.0") + ",Model two/a: " + O.free, "the models are " + (await models.innerText()));
  await seen(bruno, "the models to choose from");
  await tap(O.begin);
  await alert(bruno, O.noModel);
  await type(bruno, "own other model", "far/nothing");
  await tap(O.begin);
  await alert(bruno, O.refused("model") + " " + O.itSaid("Model not found"));
  await type(bruno, "own other model", "https://openrouter.ai/far/exotic?tab=apps");
  await tap(O.begin);
  await said(bruno, O.begun);
  await type(bruno, "own line", "Scrivi che porto io il furgone");
  await tap(O.send);
  // the number it has for him is his name when he reads it
  await here.getByText("Lo scrivo a tutto il gruppo, o solo a " + named.group.names[other] + "?", { exact: true }).waitFor();
  await type(bruno, "own line", "A tutti");
  await seen(bruno, "the talk with the assistant");
  await tap(O.send);
  await does(A.sayGroup);
  await does("Porto io il furgone");
  await here.getByText("Ecco cosa ho preparato.", { exact: true }).waitFor();
  await seen(bruno, "what it prepared, and the talk");
  await tap(A.goThere);
  await marked(bruno).click();
  await card(bruno, one).waitFor({ state: "detached" });
  await assistant(bruno);
  const last = asked.at(-1);
  check(last.key === "Bearer his-key" && last.body.model === "far/exotic" && last.body.messages.length === 4, "the assistant is not asked as he chose: " + JSON.stringify(last.body.messages));
  check([anna, bruno, carla].every((w) => !last.body.messages[0].content.includes(w.id)), "the assistant is given who they are");
  // another model goes on with the same talk
  await here.locator("summary", { hasText: O.which }).click();
  await tap(O.another);
  await models.selectOption("two/a");
  await tap(O.beginWithNames);
  await said(bruno, O.begun);
  await here.getByText("Ecco cosa ho preparato.", { exact: true }).waitFor();
  // the key waits on the device, and goes when he says so
  await again(bruno);
  await assistant(bruno);
  await here.locator("summary", { hasText: O.which }).click();
  await tap(O.forget);
  await said(bruno, O.forgotten);
  check(!(await bruno.p.evaluate(() => JSON.stringify({ ...localStorage }).includes("his-key"))), "the key is still on the device");
  await bruno.p.unroute("https://openrouter.ai/**");

  // Carla's account is empty: she cannot order, and is told why
  await again(carla);
  await open(carla, S.yourOrder);
  await type(carla, of(`take ${title}`, "1204"), "9");
  await shows(carla, title, S.cannotOrder(T.amount(0))(T.amount(936)));
  // what she wrote is there also when the page is read again, with what it comes to
  await carla.p.reload();
  await shows(carla, title, S.cannotOrder(T.amount(0))(T.amount(936)));
  check((await carla.p.locator(`[name=${JSON.stringify(of(`take ${title}`, "1204"))}]`).inputValue()) === "9", "what she wrote is gone");
  await absent(carla, S.orderAndPledge(T.amount(936)), "who has no money can order");
  await absent(carla, S.order, "who has no money can order");
  await seen(carla, "no money for an order");
  await type(carla, of(`take ${title}`, "1204"), "");
  // Anna records what Carla gave her
  await again(anna);
  await go(anna, money);
  await line(anna, T.cash.title);
  await anna.p.locator("select[name=cash-member]").selectOption(carla.id);
  await type(anna, "cash", "20");
  await press(anna, T.cash.title, T.cash.deposit);
  await again(carla);
  await open(carla, S.yourOrder);
  await type(carla, of(`take ${title}`, "1204"), "9");
  await press(carla, title, S.orderAndPledge(T.amount(936)));
  await said(carla, S.orderedPledged(T.amount(936)));

  // Nothing is accepted: there is nothing to ask the producer for. Anna reads
  // what each one wants beside the button that accepts it
  await again(anna);
  await waits(anna, purchases, 1);
  await go(anna, purchases);
  await open(anna);
  await absent(anna, S.copyList, "orders nobody has accepted can be copied for the producer");
  const order = (w) => card(anna, title).locator(".row", { hasText: T.purchase.waiting(short(w))("|").split("|")[0] }).first();
  const theirs = (w, name) => order(w).getByRole("button", { name, exact: true });
  await order(bruno).getByText("8 × Spaghetti 500 g", { exact: true }).waitFor();
  await seen(anna, "orders to accept");
  await theirs(bruno, T.purchase.accept).click();
  await said(anna, T.done.pledgeAccepted(T.amount(1222))(short(bruno)));
  // Bruno's is asked for; Carla's is not, and is said to be left out
  await line(anna, S.overview);
  await shows(anna, title, S.firstBox("4"));
  await shows(anna, title, S.leftOut(short(carla)));
  await shows(anna, title, S.against.ordered(T.amount(2158))(T.amount(2075)));
  await shows(anna, title, S.against.notCovered(T.amount(1175)));
  // Anna's browser keeps what it copies where it can be read here
  await anna.p.evaluate(() => {
    window.copies = [];
    Object.defineProperty(navigator, "clipboard", { configurable: true, value: { writeText: (t) => (window.copies.push(t), Promise.resolve()) } });
  });
  const copied = async (name, said1) => {
    await press(anna, title, name);
    await said(anna, said1);
    return anna.p.evaluate(() => window.copies.at(-1));
  };
  check((await copied(S.copyList, S.listCopied)) === `1204  Spaghetti 500 g: 8\n2001  Farina di grano duro: ${kilos}`, "the producer is asked for something else");
  check((await copied(S.copyShares, S.sharesCopied)) === `${title}\n${short(bruno)}: 8 × Spaghetti 500 g, Farina di grano duro ${kilos}`, "who takes what is something else");
  await seen(anna, "all the orders");

  // Bruno wants less after that: his money follows, and Anna accepts it again
  await again(bruno);
  await open(bruno, S.yourOrder);
  await shows(bruno, title, S.acceptedBy(short(anna)));
  await seen(bruno, "an accepted order");
  await type(bruno, of(`take ${title}`, "1204"), "7");
  await press(bruno, title, S.orderAndChange(T.amount(1118)));
  await said(bruno, S.orderedPledged(T.amount(1118)));
  await shows(bruno, title, S.waitsFor(short(anna)));
  // then nothing at all: his money is his again, with nobody else's hand
  await type(bruno, of(`take ${title}`, "1204"), "0");
  await type(bruno, of(`take ${title}`, "2001"), "0");
  await press(bruno, title, S.removeOrder);
  await said(bruno, S.orderBack);
  await seen(bruno, "an order taken away");
  await go(bruno, money);
  await bruno.p.getByText(T.amount(5000), { exact: true }).locator("visible=true").first().waitFor();
  await open(bruno, S.yourOrder);
  await type(bruno, of(`take ${title}`, "1204"), "8");
  await type(bruno, of(`take ${title}`, "2001"), kilos.slice(0, 3));
  await press(bruno, title, S.orderAndPledge(T.amount(1222)));
  await said(bruno, S.orderedPledged(T.amount(1222)));
  await again(carla);
  await open(carla, S.yourOrder);
  await type(carla, of(`take ${title}`, "1204"), "10");
  await press(carla, title, S.orderAndChange(T.amount(1040)));
  await said(carla, S.orderedPledged(T.amount(1040)));
  await again(anna);
  await open(anna);
  await theirs(bruno, T.purchase.accept).click();
  await said(anna, T.done.pledgeAccepted(T.amount(1222))(short(bruno)));
  // Carla orders something else that comes to the same: Anna answers the order
  // she reads, never another
  await order(carla).getByText("10 × Spaghetti 500 g", { exact: true }).waitFor();
  await type(carla, of(`take ${title}`, "1204"), "0");
  await type(carla, of(`take ${title}`, "Olio extravergine 1 l"), "1");
  await press(carla, title, S.orderAndChange(T.amount(1040)));
  await said(carla, S.orderedPledged(T.amount(1040)));
  await theirs(carla, T.purchase.accept).click();
  await alert(anna, T.changed.orderNow(short(carla)));
  await order(carla).getByText("1 × Olio extravergine 1 l", { exact: true }).waitFor();
  // it is refused, and goes with its money
  await theirs(carla, T.purchase.refuse).click();
  await said(anna, T.done.pledgeRefused(T.amount(1040))(short(carla)));
  await absent(anna, T.purchase.accept, "a refused order waits still");
  await again(carla);
  await open(carla, S.yourOrder);
  await shows(carla, title, S.refusedBy(short(anna)));
  // an accepted one is touched by nobody but who ordered
  await line(anna, S.overview);
  check((await card(anna, title).locator("button", { hasText: S.takeOut(T.amount(1222)) }).count()) === 0, "an accepted order can be taken out");
  // Bruno orders more, and writes yet another quantity without pressing
  await again(bruno);
  await open(bruno, S.yourOrder);
  await type(bruno, of(`take ${title}`, "1204"), "9");
  await press(bruno, title, S.orderAndChange(T.amount(1326)));
  await said(bruno, S.orderedPledged(T.amount(1326)));
  await type(bruno, of(`take ${title}`, "1204"), "10");
  await shows(bruno, title, S.total(T.amount(1430)));
  await again(anna);
  await open(anna);
  await theirs(bruno, T.purchase.refuse).click();
  await said(anna, T.done.pledgeRefused(T.amount(1326))(short(bruno)));
  // what the button said was over an order that is not there: nothing is signed.
  // The page looks for news by itself, and may have put the button right already
  const stale = card(bruno, title).getByRole("button", { name: S.orderAndChange(T.amount(1430)), exact: true });
  if (await stale.click({ timeout: 2000 }).then(() => true, () => false)) await alert(bruno, T.changed.yourOrderNow);
  else check((await stale.count()) === 0, "the button over an order that is gone is there and takes no press");
  await shows(bruno, title, S.refusedBy(short(anna)));
  await type(bruno, of(`take ${title}`, "1204"), "9");
  await type(bruno, of(`take ${title}`, "2001"), kilos.slice(0, 3));
  await press(bruno, title, S.orderAndPledge(T.amount(1326)));
  await said(bruno, S.orderedPledged(T.amount(1326)));
  await again(anna);
  await open(anna);
  await press(anna, title, T.purchase.accept);
  await said(anna, T.done.pledgeAccepted(T.amount(1326))(short(bruno)));

  await line(anna, S.overview);
  await press(anna, title, S.stop);
  await said(anna, S.stopped);
  // a later last day does not open them again, and everybody is told both
  await back(anna);
  await line(anna, T.days.lastTitle);
  await shows(anna, title, T.days.staysClosed);
  await card(anna, title).getByRole("button", { name: T.days.within(14), exact: true }).click();
  await press(anna, title, T.days.say);
  await said(anna, T.days.lastSaidClosed);
  const both = T.days.dayIfReopened("\u0000").split("\u0000")[0];
  await card(anna, title).getByText(both).waitFor();
  await again(carla);
  await open(carla, S.yourOrder);
  await shows(carla, title, S.ordersClosed(short(anna)));
  check((await carla.p.locator(`[name=${JSON.stringify(of(`take ${title}`, "1204"))}]`).count()) === 0, "a closed order can be written");
  // who has no order is offered nothing that does nothing
  await absent(anna, S.order, "ordering is offered when no orders are taken");

  // voted and paid as every purchase
  await press(anna, title, T.purchase.ask);
  // the proposals of the group are others: they say where this vote is
  await go(anna, T.parts.group);
  await line(anna, T.proposals.title);
  await shows(anna, T.proposals.title, T.proposals.none);
  await shows(anna, T.proposals.title, T.proposals.elsewhere);
  check((await card(anna, T.proposals.title).getByRole("button", { name: producers, exact: true }).count()) === 0, "a vote is said where there is none");
  await press(anna, T.proposals.title, purchases);
  await open(anna);
  await press(anna, title, T.vote.yes);
  await seen(anna, "before paying");
  // an order changed after she read it, and before she pays, is not paid for
  await line(anna, S.overview);
  await press(anna, title, S.take);
  await said(anna, S.taking);
  await again(bruno);
  await open(bruno, S.yourOrder);
  await type(bruno, of(`take ${title}`, "1204"), "10");
  await again(anna);
  await open(anna);
  await press(anna, title, T.purchase.toClose);
  await press(anna, title, T.purchase.allAsPledged);
  // her page looks for news as soon as it is there, then not for a while
  await anna.p.waitForTimeout(2500);
  await press(bruno, title, S.orderAndChange(T.amount(1430)));
  await said(bruno, S.orderedPledged(T.amount(1430)));
  // on a slow machine her page has heard of it already, and does not offer to pay
  const pays = card(anna, title).getByRole("button", { name: T.purchase.closeNow, exact: true });
  if (await pays.click({ timeout: 3000 }).then(() => true, () => false)) await alert(anna, T.changed.total(T.amount(0))(T.amount(1326)));
  else check((await pays.count()) === 0, "what cannot be paid any more is offered and does nothing");
  await again(anna);
  await open(anna);
  await press(anna, title, T.purchase.accept);
  await said(anna, T.done.pledgeAccepted(T.amount(1430))(short(bruno)));
  // the producer has said when it comes
  const comes = new Date(Date.now() + 9 * 86400000).toLocaleDateString("sv");
  await line(anna, T.days.arrivalTitle);
  await anna.p.locator("input[type=date]:visible").fill(comes);
  await press(anna, title, T.days.say);
  await said(anna, T.days.arrivalSaid);
  const day = await anna.p.evaluate(([day, code]) => new Date(day + "T12:00:00").toLocaleDateString(code, {
    weekday: "long", day: "numeric", month: "long", ...(day.slice(0, 4) === String(new Date().getFullYear()) ? {} : { year: "numeric" }),
  }), [comes, T.code === "en" ? "en-GB" : T.code]);
  // the list says it too: two purchases can have the same name
  const inShort = new Date(comes + "T12:00:00").toLocaleDateString(T.code === "en" ? "en-GB" : T.code, { day: "numeric", month: "short" });
  await go(anna, purchases);
  await anna.p.getByText(T.days.arrivesShort(inShort)).locator("visible=true").first().waitFor();
  await open(anna);
  const itsPlace = anna.p.url();
  // one packet was missing: what it costs is not paid, and goes back
  await press(anna, title, T.purchase.toClose);
  await seen(anna, "closing, with nothing written");
  // it starts with nothing written also when the browser goes back and forward
  const part = anna.p.locator(`[name=${JSON.stringify(`part-${title}-${bruno.id}`)}]:visible`);
  await press(anna, title, T.purchase.allAsPledged);
  check((await part.inputValue()) !== "", "the button writes nothing");
  await anna.p.goBack();
  await shows(anna, title, T.purchase.toClose);
  await anna.p.goForward();
  await part.waitFor();
  check((await part.inputValue()) === "", "an old figure is written when the closing is opened again");
  await type(anna, `part-${title}-${bruno.id}`, "13");
  await shows(anna, title, T.purchase.spentSoFar(T.amount(1300))(T.amount(130)));
  await seen(anna, "closing, with what the part came to");
  await press(anna, title, T.purchase.closeNow);
  await said(anna, T.done.closed(T.amount(1300))(T.amount(130)));
  check((await card(anna, title).count()) === 0, "a paid purchase, or its request, is still there");
  // when the goods arrive, who takes what is there for everybody: first for who
  // has paid, and the day to come for them
  await shows(anna, T.past.overTitle, "10 × Spaghetti 500 g");
  await shows(anna, T.past.overTitle, T.days.arrival(day));
  await seen(anna, "who takes what");
  await back(anna);
  await shows(anna, T.past.overTitle, "10 × Spaghetti 500 g");
  // a link to the purchase goes on showing it
  await bruno.p.goto(itsPlace);
  await bruno.p.reload();
  await idle(bruno);
  await shows(bruno, T.past.overTitle, T.days.arrival(day));
  // what is too long is said to be, whatever was written
  await go(bruno, T.parts.you);
  await line(bruno, T.called.title);
  await type(bruno, "own-name", "è".repeat(81));
  await press(bruno, T.called.title, T.called.save);
  await alert(bruno, T.problem.tooLong);
  await type(bruno, "own-name", "è".repeat(80));
  await press(bruno, T.called.title, T.called.save);
  await said(bruno, T.done.called);
  await again(bruno);
  await go(bruno, purchases);
  await line(bruno, T.past.overTitle);
  await shows(bruno, T.past.overTitle, "10 × Spaghetti 500 g");

  // the same offer again, without a request
  await back(anna);
  await line(anna, T.purchase.openTitle);
  await type(anna, "purchase", "Pasta di febbraio");
  await press(anna, T.purchase.openTitle, T.start.next);
  await alert(anna, S.problem.producer);
  await anna.p.locator("select[name=purchase-producer]").selectOption("Iris");
  await anna.p.locator("select[name=purchase-offer]").selectOption("Iris inverno");
  await shows(anna, T.purchase.openTitle, S.orderPledges);
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await said(anna, T.done.opened);
  await seen(anna, "opened by an offer");
  // it is cancelled while Bruno writes what he wants: he is told that nothing was sent
  const second = "Pasta di febbraio";
  // who starts another from the same producer is told of it
  await back(anna);
  await line(anna, T.purchase.openTitle);
  await anna.p.locator("select[name=purchase-producer]").selectOption("Iris");
  await shows(anna, T.purchase.openTitle, S.alreadyFrom(second));
  await back(anna);
  await line(anna, second);
  await again(bruno);
  await go(bruno, purchases);
  await line(bruno, second);
  await line(bruno, S.yourOrder);
  await type(bruno, of(`take ${second}`, "1204"), "3");
  await line(anna, T.why.stop);
  await press(anna, second, T.purchase.cancel);
  await said(anna, T.done.cancelled);
  await said(bruno, T.changed.overMeanwhile(second));
  await back(anna);
  // and one from a producer with nothing written down: amounts, as ever
  await back(anna);
  await line(anna, T.purchase.openTitle);
  await type(anna, "purchase", "Verdura");
  await anna.p.locator("select[name=purchase-producer]").selectOption("Cascina Verde");
  await shows(anna, T.purchase.openTitle, S.withoutOffer);
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await again(bruno);
  await go(bruno, purchases);
  await line(bruno, "Verdura");
  await line(bruno, T.why.yourPledge);
  await type(bruno, "pledge-Verdura", "5");
  await press(bruno, "Verdura", T.purchase.pledge);
  await said(bruno, T.done.pledged(T.amount(500)));

  // What is over, cancelled or paid, is opened once more with a press: its name, its
  // producer and their latest offer are written already
  await go(anna, purchases);
  await line(anna, T.past.overTitle);
  const ended = card(anna, T.past.overTitle).locator("li");
  check((await ended.getByRole("button", { name: S.openAgain, exact: true }).count()) === 2, "not every purchase that is over can be opened again");
  await seen(anna, "open it again");
  await ended.filter({ hasText: second }).getByRole("button", { name: S.openAgain, exact: true }).click();
  await shows(anna, T.purchase.openTitle, S.orderPledges);
  check((await anna.p.locator("input[name=purchase]").inputValue()) === second, "the name is to be written again");
  check((await anna.p.locator("select[name=purchase-producer]").inputValue()) === "Iris", "the producer is to be chosen again");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await said(anna, T.done.opened);
  // who ordered the last time is told what, and orders it again only with their own press
  await again(bruno);
  await go(bruno, purchases);
  await line(bruno, second);
  await line(bruno, S.yourOrder);
  await shows(bruno, second, S.lastTime("Pasta per gennaio")("|").split("|")[0]);
  check((await bruno.p.locator(`[name=${JSON.stringify(of(`take ${second}`, "1204"))}]`).inputValue()) === "", "last time's order is written before it is asked");
  await seen(bruno, "the same as the last time");
  await press(bruno, second, S.sameAgain);
  check((await bruno.p.locator(`[name=${JSON.stringify(of(`take ${second}`, "1204"))}]`).inputValue()) !== "", "last time's order is not written");
  await again(anna);
  await go(anna, purchases);
  await line(anna, T.past.overTitle);
  check((await ended.filter({ hasText: second }).getByRole("button", { name: S.openAgain, exact: true }).count()) === 0, "a purchase that is open can be opened again");

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "from a producer on the list to an order that is paid";
}
