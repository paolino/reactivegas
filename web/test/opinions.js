// Whom a group buys from, where members say what they think and nobody votes
// one onto a list. Bruno writes a mill down, Carla would rather not buy from it,
// and Anna reads that when she opens a purchase from it all the same. The mill
// changes its name: Carla proposes it, the two admins vote, and what pointed to
// the mill still does. Then a joke is written down, and one admin takes it off.
// On a phone. SHOTS names a folder for a picture of every step. Run with a page
// of a browser that has opened the server, and the words of the page.
async (page, people, T, folder) => {
  const problems = [];
  const S = T.supply, O = T.opinions;
  const { card, again, idle, press, said, person, create, ask, add, admitted, close, propose, promote, line, back, openIt } =
    people(page.context().browser(), page.url(), T, problems, { parted: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("opinions: " + what);
  };
  let shots = 0;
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
  const short = (w) => w.id.slice(0, 10);
  const shows = (w, title, text) => card(w, title).getByText(text, { exact: false }).locator("visible=true").first().waitFor();
  const absent = async (w, title, text, why) => check((await card(w, title).getByText(text, { exact: true }).locator("visible=true").count()) === 0, why);
  const alert = (w, text) => w.p.getByRole("alert").getByText(text, { exact: false }).waitFor();
  const type = (w, name, text) => w.p.locator(`[name=${JSON.stringify(name)}]`).fill(text);
  const open = async (w, name) => {
    await again(w);
    await go(w, producers);
    await line(w, name);
  };
  const vote = (w, producer) => w.p.locator(`.lines > button[data-opens="vote/${producer}"]:visible`).first().click();
  const { purchases, producers } = T.parts;

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  const link = await create(anna, { producer: null });
  await go(anna, purchases);
  await line(anna, T.purchase.openTitle);
  await shows(anna, T.purchase.openTitle, O.needed);
  await press(anna, T.purchase.openTitle, O.goWrite);
  // the form itself, with nothing to press again
  await shows(anna, O.write, O.writeIt);
  await go(anna, T.parts.group);
  await line(anna, T.members.title);
  for (const w of [bruno, carla]) {
    await add(anna, await ask(w, link), T.adding.noIntroduction);
    await admitted(w);
  }

  // Bruno, who is no admin, writes one down: it is there for everybody at once
  await again(bruno);
  await go(bruno, producers);
  await line(bruno, O.write);
  await press(bruno, O.write, O.writeIt);
  await alert(bruno, S.problem.name);
  await type(bruno, "producer-about", "Farina macinata a pietra");
  await seen(bruno, "writing one down");
  await propose(bruno, "Mulino", "Farina macinata a pietra");
  await said(bruno, O.written);
  await shows(bruno, "Mulino", "Farina macinata a pietra");
  await shows(bruno, "Mulino", O.nobodyYet);
  await type(bruno, "think 1", "La farina tiene bene la lievitazione");
  await seen(bruno, "saying what one thinks");
  await press(bruno, "Mulino", O.yes);
  await said(bruno, O.thought(true));
  await shows(bruno, "Mulino", O.youYes + ". La farina tiene bene la lievitazione");

  // Carla begins to write the same one down, and is told that it is there
  await again(carla);
  await go(carla, producers);
  await line(carla, O.write);
  await type(carla, "producer-name", "Mulin");
  await absent(carla, O.write, O.alreadyThere, "a part of a name is taken for the whole");
  await type(carla, "producer-name", " mulino");
  await shows(carla, O.write, O.alreadyThere);
  await seen(carla, "one that is there already");
  await line(carla, "Mulino");

  // She would rather not buy from it, and changes nothing of what the group can do
  await shows(carla, "Mulino", "Farina macinata a pietra");
  await type(carla, "think 1", "Consegna quando vuole");
  await press(carla, "Mulino", O.no);
  await said(carla, O.thought(false));
  await back(carla);
  await shows(carla, S.producers, O.wouldBuy(1) + ", " + O.wouldNot(1));
  check((await bar(carla).getByRole("button", { name: producers, exact: true }).count()) === 1, "an opinion waits for somebody");
  await seen(carla, "the producers");

  // Bruno writes down what it sells
  await open(bruno, "Mulino");
  const unfold = (w, title, what) => card(w, title).locator("summary").filter({ hasText: what }).locator("visible=true").first().click();
  await unfold(bruno, "Mulino", S.addOffer);
  await unfold(bruno, "Mulino", S.withAi);
  await type(bruno, "offer-paste 1", JSON.stringify({ note: "", terms: {}, goods: [{ code: "f", title: "Farina", measure: "gram", price: 150, per: 1000, tax: 400 }] }));
  await press(bruno, "Mulino", S.readPaste);
  await type(bruno, "offer-name 1", "Inverno");
  await press(bruno, "Mulino", S.signOffer);
  await said(bruno, S.offerAdded);

  // Anna opens a purchase from it, and reads there what the others think
  await again(anna);
  await go(anna, purchases);
  await line(anna, T.purchase.openTitle);
  await anna.p.locator("input[name=purchase]").fill("farina");
  await anna.p.locator("select[name=purchase-producer]").selectOption({ label: "Mulino" });
  await shows(anna, T.purchase.openTitle, O.wouldBuy(1) + ", " + O.wouldNot(1));
  await unfold(anna, T.purchase.openTitle, O.opinions);
  await shows(anna, T.purchase.openTitle, "Consegna quando vuole");
  await seen(anna, "opening a purchase");
  await openIt(anna);
  await said(anna, T.done.opened);
  await again(anna);
  await go(anna, purchases);
  await line(anna, "farina");
  // the latest offer is chosen already
  await shows(anna, "farina", S.fromBy("Mulino")("Inverno"));
  await shows(anna, "farina", O.wouldNot(1));

  // While it is open nobody takes the mill off
  await open(anna, "Mulino");
  await line(anna, O.remove);
  await shows(anna, "Mulino", O.inUse);
  check((await card(anna, "Mulino").getByRole("button", { name: O.removeIt, exact: true }).count()) === 0, "a producer somebody is buying from can be taken off");

  // Bruno becomes an admin too
  await go(anna, T.parts.group);
  await line(anna, T.members.title);
  const row = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ has: anna.p.locator("code", { hasText: bruno.id }) });
  await row.locator("> summary").click();
  await row.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(anna);
  await go(anna, T.parts.group);
  await line(anna, T.proposals.title);
  await press(anna, T.proposals.title, T.proposals.approve);

  // Carla proposes what is written of it to change, its name too
  await open(carla, "Mulino");
  check((await card(carla, "Mulino").getByText(O.remove, { exact: true }).locator("visible=true").count()) === 0, "who is no admin can take one off");
  await line(carla, O.change);
  await press(carla, O.change, O.propose);
  await alert(carla, O.problem.same);
  await type(carla, "record 1 name", "Mulino Nuovo");
  await type(carla, "record 1 title 0", "Consegna");
  await press(carla, O.change, O.propose);
  await alert(carla, O.problem.half);
  await type(carla, "record 1 text 0", "Ogni giovedì");
  await seen(carla, "proposing a change");
  await press(carla, O.change, O.propose);
  await said(carla, O.proposed);
  await shows(carla, "Mulino", O.calledSo("Mulino Nuovo"));
  await shows(carla, "Mulino", O.adminsOnly);
  check((await card(carla, "Mulino").getByRole("button", { name: S.yes, exact: true }).count()) === 0, "who is no admin can vote on a change");
  // it is for the admins, and for each of them
  await again(anna);
  await waits(anna, producers, 1);
  await go(anna, producers);
  await vote(anna, "1");
  await shows(anna, "Mulino", O.calledSo("Mulino Nuovo"));
  await shows(anna, "Mulino", "Ogni giovedì");
  await seen(anna, "voting on a change");
  await press(anna, "Mulino", S.yes);
  await said(anna, S.voted);
  await again(bruno);
  await waits(bruno, producers, 1);
  await go(bruno, producers);
  await vote(bruno, "1");
  await press(bruno, "Mulino", S.yes);
  await said(bruno, O.changed("Mulino Nuovo")("2")("0"));

  // It has its new name everywhere, and what was thought was thought before
  await open(carla, "Mulino Nuovo");
  await shows(carla, "Mulino Nuovo", "Ogni giovedì");
  await shows(carla, "Mulino Nuovo", O.before);
  await shows(carla, "Mulino Nuovo", O.changed("Mulino Nuovo")("2")("0"));
  await seen(carla, "after the change");
  await line(carla, "Inverno");
  await shows(carla, "Inverno", "Farina");
  await go(carla, purchases);
  await line(carla, "farina");
  await shows(carla, "farina", S.fromBy("Mulino Nuovo")("Inverno"));
  // she takes back what she had said
  await open(carla, "Mulino Nuovo");
  await unfold(carla, "Mulino Nuovo", O.yours);
  check((await carla.p.locator('[name="think 1"]').inputValue()) === "Consegna quando vuole", "what she had said is not there to be changed");
  await press(carla, "Mulino Nuovo", O.unsay);
  await said(carla, O.unsaid);
  await absent(carla, "Mulino Nuovo", O.wouldNot(1), "what was taken back is still there");

  // A joke, and another with the name of the mill: two that are called the same
  // are told apart. An admin takes one off alone, and the other stays
  await go(carla, producers);
  await line(carla, O.write);
  await propose(carla, "Mulino Nuovo", "Uno scherzo");
  await said(carla, O.written);
  await open(bruno, "Mulino Nuovo (2)");
  await line(bruno, O.remove);
  await shows(bruno, "Mulino Nuovo (2)", O.removeThink);
  await seen(bruno, "taking one off");
  await press(bruno, "Mulino Nuovo (2)", O.removeIt);
  await said(bruno, O.removed);
  await open(anna, "Mulino Nuovo");
  await shows(anna, "Mulino Nuovo", "Farina macinata a pietra");

  // what an assistant prepares fills these forms too, each with its own button
  // marked, and who may not do a thing is told so
  const A = T.assistant, one = A.toSign(1);
  const prepare = async (w, step) => {
    await go(w, T.parts.assistant);
    await type(w, "assistant answer", JSON.stringify({ steps: [step] }));
    await press(w, A.title, A.read);
  };
  for (const [w, step, fields] of [
    [carla, { t: "think", producer: "1", wouldBuy: true, why: "buona" }, { "think 1": "buona" }],
    [carla, { t: "writeProducer", name: "Orto", about: "verdura", entries: [{ title: "Telefono", text: "055" }] }, { "producer-name": "Orto", "producer-title 0": "Telefono", "producer-text 0": "055" }],
    [carla, { t: "changeProducer", producer: "1", name: "Mulino Vecchio", about: "farina", entries: [] }, { "record 1 name": "Mulino Vecchio", "record 1 text 0": "" }],
  ]) {
    await prepare(w, step);
    await shows(w, one, A.filled);
    await w.p.locator("button.suggested:visible").waitFor().catch(() => { throw new Error("no button does " + step.t); });
    for (const [key, value] of Object.entries(fields)) {
      const there = await w.p.locator(`[name=${JSON.stringify(key)}]:visible`).inputValue();
      check(there === value, step.t + ": " + key + " is " + there);
    }
    await press(w, one, A.leaveOut);
  }
  for (const [w, why] of [[carla, A.onlyAdmins], [anna, O.inUse]]) {
    await prepare(w, { t: "removeProducer", producer: "1" });
    await shows(w, one, why);
    await press(w, one, A.leaveOut);
  }
  // one is written down with the button marked, and an admin takes it off so
  const marked = (w) => w.p.locator("button.suggested:visible").click();
  await prepare(carla, { t: "writeProducer", name: "Orto", about: "verdura", entries: [] });
  await marked(carla);
  await said(carla, O.written);
  await open(anna, "Orto");
  await prepare(anna, { t: "removeProducer", producer: "3" });
  await shows(anna, one, O.removeThink);
  await marked(anna);
  await said(anna, O.removed);

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "members say what they think of a producer, the admins change what is written, and one takes a joke off";
}
