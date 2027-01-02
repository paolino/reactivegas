// What a person is told when somebody else was quicker than they, and at the end
// of a season: a button signs only what it showed, a refusal is explained from
// the group as it is, cash past what an admin holds is asked twice, and a vote
// that cannot pass, a fund nobody can share out yet, quiet admins and somebody coming back
// say what they are. Run with a page of a browser that has opened the server,
// the command line as of a while ago, the words of the page, and those of the
// page in English, which the command line speaks. Every place that says too
// little is gathered.
async (page, past, people, T, E) => {
  const problems = [], failed = [];
  const url = page.url();
  const { card, idle, press, said, follow, person, create, ask, add, admitted, join, choose: pick, close, byHand, propose: putOnTheList, somebody } =
    people(page.context().browser(), url, T, problems);
  const must = async (what, look) => {
    try {
      await look();
    } catch (e) {
      failed.push(what + ": " + e.message.split("\n")[0]);
    }
  };
  const short = { timeout: 3000 };
  const shows = (w, title, text) => card(w, title).getByText(text).first().waitFor(short);
  const told = (w, text) => w.p.getByRole("alert").getByText(text).waitFor(short);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const id = (w) => (typeof w === "string" ? w : w.id).slice(0, 10);
  const last = (text) => text.trim().split("\n").pop();
  const row = async (w, who) => {
    const found = card(w, T.members.title).locator("details:has(> summary .who)").filter({ hasText: who.id });
    if ((await found.getAttribute("open")) === null) await found.locator("> summary").click();
    return found;
  };
  const propose = async (admin, who, what) => {
    await (await row(admin, who)).getByRole("button", { name: what, exact: true }).click();
    await idle(admin);
  };
  const proposal = (w, what) => card(w, T.proposals.title).locator(".proposal").filter({ hasText: what });
  const approve = async (w, what) => {
    await proposal(w, what).getByRole("button", { name: T.proposals.approve, exact: true }).click();
    await idle(w);
  };

  // -- A group whose only admin, on the command line, will stop counting -----
  const q = "quicker-q-" + T.code;
  await past(q, "join", "--server", url);
  const hushed = last(await past(q, "group", "create", "--majority", "more-than-1/2", "--silence", "6m", "--wait", "6m"));
  await past(q, "producer", "propose", "Cascina", "Cheese and jam");
  const dan = await person("dan");
  await ask(dan, `${url}#group=${hushed}`);
  await past(q, "group", "add", dan.id, "--yes");
  // -- And one whose founder will stop counting, with two admins who go on ---
  const r = "quicker-r-" + T.code;
  await past(r, "join", "--server", url);
  const made = await past(r, "group", "create", "--majority", "more-than-1/2", "--silence", "6m", "--wait", "6m");
  await past(r, "producer", "propose", "Cascina", "Cheese and jam");
  const half = last(made);
  await must("the command line does not say an election would never take effect", async () =>
    check(made.includes(E.settings.electionNever.split(": ")[0]), "it says: " + made.replace(/\n/g, " | ")));
  const founder = (await past(r, "whoami")).trim();
  const fay = await person("fay"), gus = await person("gus");
  for (const w of [fay, gus]) await ask(w, `${url}#group=${half}`);
  for (const w of [fay, gus]) await past(r, "group", "add", w.id, "--yes");
  await past(r, "group", "make-admin", fay.id);
  await past(r, "group", "make-admin", gus.id);
  await follow(fay, `${url}#group=${half}`);
  await approve(fay, T.proposals.grant(id(gus)));
  // over by the time the other group has been through
  const lapsed = Date.now() + 68000;

  // -- A group of three admins, where a purchase needs all of them -----------
  const anna = await person("anna"), bruno = await person("bruno"),
    elena = await person("elena"), carla = await person("carla");
  const step = (name) => press(anna, T.entrance.startTitle, name);
  await step(T.start.begin);
  await step(T.start.next);
  await pick(anna.p, T.settings.needs, T.settings.everyone);
  await step(T.start.next);
  await pick(anna.p, T.settings.silence, T.settings.other);
  // from the question about silence to the one about waiting, typing both
  const periods = async (silence, wait) => {
    await anna.p.locator("input[name=silence]").fill(silence);
    await step(T.start.next);
    await pick(anna.p, T.settings.wait, T.settings.other);
    await anna.p.locator("input[name=wait]").fill(wait);
  };
  await must("periods that stop every election are chosen without a word", async () => {
    await periods("3", "3");
    await anna.p.getByText(T.settings.electionNever).waitFor(short);
  });
  await step(T.start.back);
  await must("periods that let an election pass are warned of", async () => {
    await periods("4", "3");
    await anna.p.getByText(T.settings.electionNever).waitFor({ state: "detached", ...short });
  });
  // with what was chosen, the time the periods leave, when it is asked for
  const left = async (time) => {
    await step(T.start.next);
    await card(anna, T.entrance.startTitle).locator("summary").filter({ hasText: T.settings.allStop }).click(short);
    await anna.p.getByText(T.settings.electionTime(time)).waitFor(short);
    await step(T.start.back);
    await step(T.start.back);
  };
  await must("the time the periods leave to approve an election is not said", async () => {
    await left(T.hour(23) + T.and + T.minute(55));
    await periods("30", "3");
    await left(T.day(26) + T.and + T.hour(23));
    await periods("3", "3");
    await step(T.start.next);
    await anna.p.getByText(T.settings.electionNever).waitFor(short);
    check((await anna.p.locator("summary").filter({ hasText: T.settings.allStop }).count()) === 0, "a time is said beside it");
    await step(T.start.back);
    await step(T.start.back);
  });
  await periods("14", "3");
  await step(T.start.next);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await card(anna, T.group.title).waitFor();
  await putOnTheList(anna, "Cascina");
  anna.id = await anna.p.locator("code.mine").innerText();
  const home = anna.p.url();
  await join(anna, bruno, elena, carla);
  const read = (w) => follow(w, home);
  await read(anna);
  await propose(anna, bruno, T.members.grant);
  await approve(anna, T.proposals.grant(id(bruno)));
  await propose(anna, elena, T.members.grant);
  await read(bruno);
  await approve(bruno, T.proposals.grant(id(elena)));
  const choose = async (admin, member, amount) => {
    await admin.p.locator("select[name=cash-member]").selectOption(member.id);
    await admin.p.locator("input[name=cash]").fill(amount);
  };
  const deposit = async (admin, member, amount) => {
    await read(admin);
    await choose(admin, member, amount);
    await press(admin, T.cash.title, T.cash.deposit);
  };
  await deposit(anna, bruno, "20");
  await deposit(anna, carla, "20");
  await deposit(anna, elena, "20");
  await deposit(bruno, anna, "20");
  const pledge = async (w, name, amount) => {
    await read(w);
    await card(w, name).locator("input[name^=pledge]").fill(amount);
    await press(w, name, T.purchase.pledge);
  };
  const change = async (w, name, amount) => {
    await card(w, name).locator("input[name^=change]").fill(amount);
    await press(w, name, T.purchase.changeMine);
  };
  await read(anna);
  await card(anna, T.purchase.openTitle).locator("input[name=purchase]").fill("oil");
  await press(anna, T.purchase.openTitle, T.purchase.open);

  // a pledge raised under the buyer
  await pledge(bruno, "oil", "5.05");
  await read(anna);
  await change(bruno, "oil", "7.05");
  await press(anna, "oil", T.purchase.accept);
  await must("accepting a pledge changed meanwhile does not say what changed", () =>
    told(anna, T.changed.pledge(id(bruno))(T.amount(505))(T.amount(705))));
  await must("a pledge changed under the buyer is accepted", () =>
    shows(anna, "oil", T.purchase.waiting(id(bruno))(T.amount(705))));
  if (await card(anna, "oil").getByRole("button", { name: T.purchase.accept, exact: true }).count())
    await press(anna, "oil", T.purchase.accept);

  // a pledge withdrawn under the buyer
  await pledge(carla, "oil", "3");
  await read(anna);
  await change(carla, "oil", "0");
  await press(anna, "oil", T.purchase.refuse);
  await must("refusing a pledge withdrawn meanwhile answers something else", () =>
    told(anna, T.changed.notWaiting(id(carla))));

  // a member changes a pledge the buyer has just accepted
  await pledge(carla, "oil", "4");
  await read(anna);
  await press(anna, "oil", T.purchase.accept);
  await change(carla, "oil", "6");
  await must("changing a pledge just accepted answers something else", () =>
    told(carla, T.changed.acceptedMeanwhile(id(anna))(T.amount(400))));

  // what is pledged changes under a voter, who votes on doing the purchase
  await read(anna);
  await press(anna, "oil", T.purchase.ask);
  await read(elena);
  await read(carla);
  await change(carla, "oil", "5");
  await press(elena, "oil", T.vote.yes);
  await must("a vote is not taken because a pledge changed meanwhile", () => said(elena, T.done.votedYes));

  // two admins open a purchase from the same producer: the second is told of the
  // first, what they wrote stays, and they can want another all the same
  await read(anna);
  await read(bruno);
  const opening = (w) => card(w, T.purchase.openTitle).locator("input[name=purchase]");
  await opening(anna).fill("barley");
  await opening(bruno).fill("rye");
  // his page hears nothing by itself in between, however long hers takes
  const deaf = (route) => route.abort();
  await bruno.p.route("**/groups/**", deaf);
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await bruno.p.unroute("**/groups/**", deaf);
  await press(bruno, T.purchase.openTitle, T.purchase.open);
  // a page that looked for news by itself in between knew of the first already,
  // and opens the second without a word
  const knew = await said(bruno, T.done.opened, 2000).then(() => true, () => false);
  if (!knew) {
    await must("a purchase opened meanwhile from the same producer is not said", () =>
      told(bruno, T.changed.openedMeanwhile("barley")(id(anna))));
    await must("what was written of a purchase is lost when another was opened", async () =>
      check((await opening(bruno).inputValue()) === "rye", "it is gone"));
    await must("a second purchase from the same producer is refused also when it is wanted", async () => {
      await press(bruno, T.purchase.openTitle, T.purchase.open);
      await said(bruno, T.done.opened);
    });
  }

  // two yes and one no, on a purchase of its own: the no is not a no of the
  // group, and the page says so
  await read(anna);
  await card(anna, T.purchase.openTitle).locator("input[name=purchase]").fill("flour");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await pledge(bruno, "flour", "3");
  await read(anna);
  await press(anna, "flour", T.purchase.accept);
  await press(anna, "flour", T.purchase.ask);
  await press(anna, "flour", T.vote.yes);
  await read(bruno);
  await press(bruno, "flour", T.vote.yes);
  await read(elena);
  await press(elena, "flour", T.vote.no);
  await read(anna);
  await must("a vote that one no holds does not say whose", () => shows(anna, "flour", T.vote.onlyIfChanged(id(elena))));
  await must("the buyer is not told they can cancel", () => shows(anna, "flour", T.vote.youCanCancel));
  await read(carla);
  await must("a member is not told the buyer can cancel", () => shows(carla, "flour", T.vote.buyerCanCancel(id(anna))));

  // two admins close the same purchase
  await press(anna, "flour", T.vote.no);
  await read(bruno);
  await press(bruno, "flour", T.vote.no);
  await read(anna);
  await read(bruno);
  await must("after a no, giving everything back is not what is offered first", async () => {
    const first = card(anna, "flour").locator("button.strong").filter({ hasText: T.why.stop });
    if ((await first.count()) !== 1) throw new Error("no such button");
  });
  await press(anna, "flour", T.purchase.close);
  await press(bruno, "flour", T.purchase.close);
  await must("closing a purchase already closed answers something else", () =>
    told(bruno, T.changed.closedBy("flour")(id(anna))));

  // the group's cash has its own place, which says what each admin holds, and
  // that whoever receives it records it
  const handed = async (from, amount) => {
    await bruno.p.locator("select[name=between-from]").selectOption(from.id);
    await bruno.p.locator("input[name=between-cash]").fill(amount);
  };
  await read(bruno);
  await must("what each admin holds is not said", () => shows(bruno, T.between.title, id(anna) + ": " + T.amount(6000)));
  await must("what the group's cash is made of is not said", async () => {
    const figures = (await card(bruno, T.between.title).getByText(T.between.madeOf({ all: "§", accounts: "", aside: "", fund: "" }).split("§")[0]).innerText()).match(/-?[\d.,]+(?=\s€)/g).map((x) => Number(x.replace(/[.,]/g, "")));
    check(figures.length === 4 && figures[0] === figures[1] + figures[2] + figures[3] && figures[0] >= 6000, "the figures do not add up: " + figures);
  });
  await must("who records cash given is not said", () => shows(bruno, T.between.title, T.between.gave));
  await must("the group's cash is taken where members' own is recorded", async () => {
    await choose(bruno, anna, "10");
    await shows(bruno, T.cash.title, T.cash.theirOwn(id(anna))(T.between.title));
    check(await card(bruno, T.cash.title).getByRole("button", { name: T.cash.collect, exact: true }).count() === 0, "the button is there");
  });
  await must("nobody is chosen, and cash is taken over all the same", async () =>
    check(await card(bruno, T.between.title).getByRole("button", { name: T.cash.collect, exact: true }).isDisabled(), "the button can be pressed"));

  // cash taken over: what the admin holds changes under the one who takes it
  await read(bruno);
  await handed(anna, "10");
  await deposit(anna, carla, "1");
  await press(bruno, T.between.title, T.cash.collect);
  await must("cash that changed meanwhile is taken over", () =>
    told(bruno, T.changed.holds(id(anna))(T.amount(6000))(T.amount(6100))));

  // no more than is held goes through at once, from the one to the other
  await read(bruno);
  await handed(anna, "10");
  await press(bruno, T.between.title, T.cash.collect);
  await must("cash handed over is not said to be recorded", () =>
    said(bruno, somebody((who) => T.done.collected(T.amount(1000))(who))));
  await must("cash handed over does not leave the one who gave it", () =>
    shows(bruno, T.between.title, id(anna) + ": " + T.amount(5100)));
  await must("cash handed over does not reach the one who took it", () =>
    shows(bruno, T.between.title, T.account.youHold(T.amount(3000))));
  await must("cash handed over reads as a member's deposit", () =>
    shows(bruno, T.past.heldTitle, T.past.cashHandedBy(id(anna))));

  // and more than the admin holds is said, and asked again
  await read(bruno);
  await handed(anna, "999");
  await press(bruno, T.between.title, T.cash.collect);
  const over = T.cash.over(id(anna))(T.amount(5100))(T.amount(99900));
  await must("cash past what an admin holds is taken without a word", () => shows(bruno, T.between.title, over));
  await must("cash past what an admin holds is recorded before it is confirmed", () =>
    shows(bruno, T.between.title, T.cash.collect).then(() => read(bruno)).then(() =>
      shows(bruno, T.members.title, T.members.holds(T.amount(5100)))));
  await must("it cannot be confirmed", async () => {
    await handed(anna, "999");
    await press(bruno, T.between.title, T.cash.collect);
    await press(bruno, T.between.title, T.cash.anyway);
    await said(bruno, somebody((who) => T.done.collected(T.amount(99900))(who)));
  });

  // whoever is left with less than nothing paid it from their own pocket
  await read(anna);
  await must("cash below nothing is called money in one's hands", () =>
    shows(anna, T.account.title, T.account.youOwed(T.amount(94800))));
  await must("below nothing an admin is said to hold cash", () =>
    shows(anna, T.between.title, T.account.youOwed(T.amount(94800))));
  await read(bruno);
  await must("another admin's own money is called the group's", () =>
    shows(bruno, T.between.title, id(anna) + ": " + T.between.pocket(T.amount(94800))));

  // where nobody has bought anything the common fund cannot be shared out
  await read(bruno);
  await deposit(anna, carla, "10");
  await read(carla);
  await card(carla, T.fund.title).locator("input[name=donate]").fill("10");
  await press(carla, T.fund.title, T.fund.donate);
  await said(carla, T.done.donated(T.amount(1000)));
  await read(bruno);
  await must("a fund that cannot be shared out is not said to be so", () =>
    shows(bruno, T.fund.title, T.fund.nothingBought(T.amount(1000))));

  // the notes of somebody who is no admin any more come back as a donation
  await read(anna);
  await propose(anna, bruno, T.members.revoke);
  await read(elena);
  await must("ending a role does not say how the cash comes back", () =>
    proposal(elena, T.proposals.revoke(id(bruno))).getByText(T.proposals.byDonation).waitFor(short));
  await read(anna);
  await propose(anna, bruno, T.members.remove);
  await read(elena);
  await must("a removal does not say how the cash comes back", () =>
    proposal(elena, T.proposals.remove(id(bruno))).getByText(T.proposals.byDonation).waitFor(short));

  // somebody who left, added again by their identifier, is shown first
  await read(carla);
  await press(carla, T.group.leaveTitle, T.group.leave);
  await press(carla, T.group.leaveTitle, T.group.leaveNow);
  await read(anna);
  await byHand(anna);
  await anna.p.locator("input[name=add]").fill(carla.id);
  await press(anna, T.members.title, T.members.add);
  await must("an identifier alone is added without being shown", async () => {
    await shows(anna, T.members.title, T.adding.bare);
    await press(anna, T.members.title, T.adding.add);
    await said(anna, T.done.added);
  });

  // -- Every admin silent: a member is told they can choose one -------------
  // Who was chosen is checked where time can be moved: ReadingSpec
  await new Promise((done) => setTimeout(done, Math.max(0, lapsed - Date.now())));
  const there = `${url}#group=${hushed}`;
  await follow(dan, there);
  await must("a member is not told they can choose an admin", () => shows(dan, T.account.title, T.account.chooseAdmin));
  // -- One admin silent, one yes and one no: the silent one can still do it --
  const rice = async (w) => follow(w, `${url}#group=${half}`);
  await rice(fay);
  await card(fay, T.purchase.openTitle).locator("input[name=purchase]").fill("rice");
  await press(fay, T.purchase.openTitle, T.purchase.open);
  await press(fay, "rice", T.purchase.ask);
  await press(fay, "rice", T.vote.yes);
  await rice(gus);
  await press(gus, "rice", T.vote.no);
  await rice(fay);
  await must("a silent admin who can still say yes is not said", () =>
    shows(fay, "rice", T.vote.silentCanReturn(id(founder))));
  await must("a vote that can still pass is said to hang on a no", async () =>
    check((await card(fay, "rice").getByText(T.vote.onlyIfChanged(id(gus))).count()) === 0, "it is said"));
  await must("the command line does not say a silent admin can still say yes", async () => {
    const shown = await past(r, "group", "show");
    check(shown.includes(E.vote.silentCanReturn(E.you.listed)), "it says: " + shown.replace(/\n/g, " | "));
  });

  if (failed.length) throw new Error(T.code + ": " + failed.length + " places\n - " + failed.join("\n - "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "who was quicker, and the season's end, are said";
}
