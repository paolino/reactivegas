// What a person is told of who decides: what a removal does to the money before
// anybody approves it, what a vote and a deadline still wait for, a proposal
// that stopped or changed nothing, rules that changed, and who was removed and
// who left. Run with a page of a browser that has opened the server, the command
// line as of a while ago and as of now, the words of the page, and those of the
// page in English, which the command line speaks. Every place that says too
// little is gathered.
async (page, past, cli, people, T, E) => {
  const problems = [], failed = [];
  const url = page.url();
  const { card, idle, press, said, follow, person, create, ask, add, admitted, join, close } =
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
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const none = async (locator, what) => check((await locator.count()) === 0, what + " is there");
  // a figure and its sign are kept together on the page
  const plain = (text) => text.replace(/\u00a0/g, " ");
  const has = (text, want) => check(plain(text).includes(plain(want)), "it does not say «" + want + "»: " + text.replace(/\n/g, " | "));
  // what a sentence says around the part that varies
  const around = (sentence) => sentence("§").split("§");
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
  // another can name it, as something that ends with whoever proposed it
  const proposal = (w, what) => card(w, T.proposals.title).locator(".proposal").filter({ has: w.p.locator("p, strong, h3").filter({ hasText: what }).filter({ hasNotText: T.proposals.endWith("§")("§").split("§")[1] }) });
  const approve = async (w, what) => {
    await proposal(w, what).getByRole("button", { name: T.proposals.approve, exact: true }).click();
    await idle(w);
  };

  // -- A group whose founder, on the command line, will stop counting --------
  const q = "decides-q-" + T.code;
  await past(q, "join", "--server", url);
  const hushed = last(await past(q, "group", "create", "--majority", "more-than-1/2", "--silence", "6m", "--wait", "6m"));
  await past(q, "producer", "propose", "Cascina", "Cheese and jam");
  const founder = (await past(q, "whoami")).trim();
  const early = await person("early"), member = await person("member"), idler = await person("idler");
  for (const w of [early, member, idler]) await ask(w, `${url}#group=${hushed}`);
  for (const w of [early, member, idler]) await past(q, "group", "add", w.id, "--yes");
  await past(q, "group", "make-admin", early.id);
  // six minutes of silence, counted from what was signed almost five minutes
  // ago: it is over by the time the other group has been through
  const lapsed = Date.now() + 68000;
  // -- A group of three admins ------------------------------------------------
  const anna = await person("anna"), bruno = await person("bruno"),
    carla = await person("carla"), dan = await person("dan");
  await create(anna);
  const oil = anna.p.url(), gid = anna.id;
  await join(anna, bruno, carla, dan);
  const newcomer = async (name) => {
    const home = "decides-" + name + "-" + T.code;
    const request = last(await cli(home, "join", "--server", url, "--group", gid));
    const who = { home, id: (await cli(home, "whoami")).trim() };
    await follow(anna, oil);
    await add(anna, request, T.adding.noIntroduction);
    return who;
  };
  const hugo = await newcomer("hugo"), rita = await newcomer("rita"), eve = await newcomer("eve");
  await follow(anna, oil);
  await propose(anna, bruno, T.members.grant);
  await approve(anna, T.proposals.grant(id(bruno)));
  await propose(anna, hugo, T.members.grant);
  await follow(bruno, oil);
  await approve(bruno, T.proposals.grant(id(hugo)));
  const deposit = async (admin, member, amount) => {
    await follow(admin, oil);
    await admin.p.locator("select[name=cash-member]").selectOption(member.id);
    await admin.p.locator("input[name=cash]").fill(amount);
    await press(admin, T.cash.title, T.cash.deposit);
  };
  await deposit(anna, carla, "50");
  await deposit(anna, dan, "30");
  await deposit(anna, hugo, "10");
  await deposit(anna, eve, "10");
  await deposit(anna, bruno, "10");
  await deposit(bruno, anna, "40");
  const open = async (w, name) => {
    await follow(w, oil);
    await card(w, T.purchase.openTitle).locator("input[name=purchase]").fill(name);
    await press(w, T.purchase.openTitle, T.purchase.open);
  };
  const pledge = async (w, name, amount) => {
    await follow(w, oil);
    await card(w, name).locator("input[name^=pledge]").fill(amount);
    await press(w, name, T.purchase.pledge);
  };
  await open(anna, "beans");
  await open(bruno, "oil");
  await pledge(carla, "beans", "5");
  await pledge(anna, "oil", "10");
  await pledge(bruno, "beans", "3");
  await cli(hugo.home, "purchase", "pledge", "beans", "1");

  // the vote, with every admin counted
  await follow(anna, oil);
  await press(anna, "beans", T.purchase.accept);
  await press(anna, "beans", T.purchase.ask);
  await press(anna, "beans", T.vote.yes);
  await follow(carla, oil);
  await must("a vote does not say how many yes it still lacks", () => shows(carla, "beans", T.vote.missing(1)));
  await must("a vote does not name the two who can still vote", async () => {
    const line = await card(carla, "beans").getByText(around(T.vote.stillToVote)[0]).innerText(short);
    has(line, id(bruno));
    has(line, id(hugo));
  });
  await must("the command line does not say what a vote lacks", async () => {
    const shown = await cli(hugo.home, "group", "show");
    has(shown, E.vote.missing(1));
    has(shown, around(E.vote.stillToVote)[0]);
  });

  // a vote asked by mistake: who asked takes it back, and it decides nothing
  await open(bruno, "rice");
  await press(bruno, "rice", T.purchase.ask);
  await follow(anna, oil);
  await must("an admin who did not ask is offered to take the vote back", () =>
    none(card(anna, "rice").getByRole("button", { name: T.vote.takeBack, exact: true }), "the button"));
  await follow(bruno, oil);
  await press(bruno, "rice", T.vote.no);
  await must("nothing says what taking a vote back does", () => shows(bruno, "rice", T.vote.whatTakingBack));
  await press(bruno, "rice", T.vote.takeBack);
  await must("the page does not say that the vote is taken back", () => said(bruno, T.done.voteTakenBack));
  await must("the purchase cannot be put to the vote again", () =>
    card(bruno, "rice").getByRole("button", { name: T.purchase.ask, exact: true }).waitFor(short));
  await must("a vote taken back is shown as a no", () => none(card(bruno, "rice").getByText(T.purchase.votedNo), "the no"));
  await follow(anna, oil);
  await must("another admin does not see the purchase as it was", () =>
    card(anna, "rice").getByRole("button", { name: T.purchase.ask, exact: true }).waitFor(short));
  await must("who took the vote back is not named to the others", () => shows(anna, "rice", T.purchase.voteTaken(id(bruno))));
  await must("who took the vote back is not told so", () => shows(bruno, "rice", T.purchase.voteTakenYou));
  await must("a vote taken back lets another admin cancel the purchase", () =>
    none(card(anna, "rice").getByRole("button", { name: T.why.stop }), "the way to it"));
  await must("the command line lets another admin cancel it", async () => {
    let answer;
    try {
      answer = await cli(hugo.home, "purchase", "cancel", "rice");
    } catch (e) {
      answer = e.message;
    }
    check(!answer.includes("is cancelled"), "it is cancelled");
  });

  // what a removal does, said before anybody approves it
  await follow(bruno, oil);
  await propose(bruno, anna, T.members.remove);
  await must("who proposes a removal is not told whose", () => said(bruno, T.done.proposedThis(T.proposals.remove(id(anna)))));
  const removal = T.proposals.remove(id(anna));
  await follow(carla, oil);
  const consequences = (words) => [
    words.proposals.removing.account(id(anna))(words.amount(3000)),
    words.proposals.removing.cash(id(anna))(words.amount(11000)),
    words.proposals.removing.purchases(id(anna))("beans"),
    words.proposals.removing.pledged(id(anna))("oil " + words.amount(1000)),
  ];
  for (const [i, what] of ["the account", "the cash", "the purchases", "the pledges"].entries())
    await must("approving a removal does not say what becomes of " + what, () =>
      proposal(carla, removal).getByText(consequences(T)[i]).waitFor(short));
  await must("the command line says nothing of what a removal does", async () => {
    const shown = await cli(hugo.home, "group", "show");
    for (const sentence of consequences(E)) has(shown, sentence);
  });
  await follow(anna, oil);
  await must("the person to be removed is not told what it does to their money", async () => {
    for (const sentence of [
      T.proposals.removingYou.account(T.amount(3000)),
      T.proposals.removingYou.cash(T.amount(11000)),
      T.proposals.removingYou.purchases("beans"),
      T.proposals.removingYou.pledged("oil " + T.amount(1000)),
    ])
      await proposal(anna, T.proposals.removeYou).getByText(sentence).waitFor(short);
  });

  // with three admins the one concerned has no say: nothing to press, nobody
  // waiting for them, and one sentence that says so
  await must("the admin concerned is offered Approve", () =>
    none(proposal(anna, T.proposals.removeYou).getByRole("button", { name: T.proposals.approve, exact: true }), "the button"));
  await must("the admin concerned is not told that the others decide", () =>
    proposal(anna, T.proposals.removeYou).getByText(T.proposals.aboutYou).waitFor(short));
  await follow(bruno, oil);
  await must("a proposal says it waits for the admin concerned", () =>
    proposal(bruno, removal).getByText(T.proposals.waitsFor(1)(id(hugo)), { exact: true }).waitFor(short));
  await propose(bruno, hugo, T.members.revoke);
  const shown = await cli(hugo.home, "group", "show");
  await must("the command line does not tell the admin concerned that the others decide", async () =>
    has(shown, E.proposals.aboutYou));
  await must("the command line lets the admin concerned approve", async () => {
    const which = shown.split("\n").find((line) => line.includes("end your admin role")).trim().split(" ")[0];
    let answer;
    try {
      answer = await cli(hugo.home, "group", "approve", which);
    } catch (e) {
      answer = e.message;
    }
    has(answer, E.proposals.aboutYou);
  });

  // ending an admin's role says what becomes of the cash and the purchases,
  // and nothing of the account and the pledges, which stay theirs
  await propose(bruno, anna, T.members.revoke);
  const ending = T.proposals.revoke(id(anna));
  await follow(carla, oil);
  const ended = (words) => [
    words.proposals.revoking.cash(id(anna))(words.amount(11000)),
    words.proposals.removing.purchases(id(anna))("beans"),
    // her yes stays there, and the vote is counted on those who are left
    words.proposals.ballotsStay(id(anna))("beans"),
  ];
  for (const [i, what] of ["the cash", "the purchases", "the votes still open"].entries())
    await must("approving the end of a role does not say what becomes of " + what, () =>
      proposal(carla, ending).getByText(ended(T)[i]).waitFor(short));
  await must("approving the end of a role speaks of what stays theirs", async () => {
    const said = await proposal(carla, ending).innerText();
    for (const sentence of [T.proposals.removing.account(id(anna))(T.amount(3000)), T.proposals.removing.pledged(id(anna))("oil " + T.amount(1000))])
      check(!said.includes(sentence), "it says: " + sentence);
  });
  await must("the command line says nothing of what the end of a role does", async () => {
    const shown = await cli(hugo.home, "group", "show");
    for (const sentence of ended(E)) has(shown, sentence);
  });
  await follow(anna, oil);
  await must("the admin whose role would end is not told what it does", async () => {
    for (const sentence of [T.proposals.revokingYou.cash(T.amount(11000)), T.proposals.removingYou.purchases("beans"), T.proposals.ballotsStayYou("beans")])
      await proposal(anna, T.proposals.revokeYou).getByText(sentence).waitFor(short);
  });

  // leaving says the pledges stay
  await follow(bruno, oil);
  await press(bruno, T.group.leaveTitle, T.group.leave);
  await must("leaving does not say that pledges in others' purchases stay", () =>
    shows(bruno, T.group.leaveTitle, T.group.leavingPledged("beans " + T.amount(300))));
  await must("leaving does not say who can reopen the orders", () =>
    shows(bruno, T.group.leaveTitle, T.group.leavingPledgedHow(id(anna))));
  await press(bruno, T.group.leaveTitle, T.group.stay);

  // the rules change: said once to who reads
  await cli(hugo.home, "group", "change-rules", "--majority", "more-than-1/2", "--silence", "30d", "--wait", "3d");
  const rules = T.proposals.configure("§").split("§")[0];
  for (const admin of [anna, bruno]) {
    await follow(admin, oil);
    await approve(admin, rules);
  }
  await follow(carla, oil);
  await must("nothing says the rules changed", () => shows(carla, T.rules.title, T.rules.changed));
  await must("the command line does not say the rules changed", async () =>
    has(await cli(rita.home, "group", "show"), E.rules.changed));
  await follow(anna, oil);
  // an admin changes them on the page; who is no admin only reads them
  const questions = (w) => card(w, T.rules.title).getByRole("group", { name: T.settings.silence, exact: true });
  await must("an admin is not asked the three questions", async () => {
    await card(anna, T.rules.title).getByText(T.rules.change, { exact: true }).click(short);
    await shows(anna, T.rules.title, T.rules.voted);
    await questions(anna).waitFor(short);
  });
  await must("a member who is no admin is offered a change of the rules", async () => {
    await none(card(carla, T.rules.title).getByText(T.rules.change), "the sentence");
    await none(questions(carla), "the question");
  });
  await pledge(carla, "oil", "2");
  await must("the rules are still said to have changed after signing", () =>
    none(card(carla, T.rules.title).getByText(T.rules.changed), "the sentence"));

  // a proposal made by mistake is withdrawn by whoever made it, and by nobody
  // else, and the others read that it was
  await propose(anna, carla, T.members.grant);
  await follow(bruno, oil);
  await must("somebody else can withdraw a proposal", async () => {
    await proposal(bruno, T.proposals.grant(id(carla))).waitFor(short);
    await none(proposal(bruno, T.proposals.grant(id(carla))).getByRole("button", { name: T.supply.withdraw, exact: true }), "the button");
  });
  await must("whoever made a proposal cannot withdraw it", async () => {
    await proposal(anna, T.proposals.grant(id(carla))).getByRole("button", { name: T.supply.withdraw, exact: true }).click(short);
    await shows(anna, T.proposals.title, T.proposals.stopped(T.proposals.grant(id(carla)))(T.you.them)(T.proposals.withdrawnYou));
  });
  await follow(bruno, oil);
  await must("a proposal that was withdrawn just vanishes", async () => {
    await shows(bruno, T.proposals.title, T.proposals.stopped(T.proposals.grant(id(carla)))(id(anna))(T.proposals.withdrawn(id(anna))));
    await none(proposal(bruno, T.proposals.grant(id(carla))), "the proposal");
  });

  // a proposal whose proposer leaves stops
  await cli(hugo.home, "group", "make-admin", carla.id);
  await follow(anna, oil);
  await must("what ends with somebody who is removed is not said", async () =>
    has(await (await row(anna, hugo)).textContent(), T.proposals.endWith(id(hugo))(T.proposals.grant(id(carla)))));
  const goodbye = await cli(hugo.home, "group", "leave", "--yes");
  await must("leaving on the command line does not say that pledges stay", async () =>
    has(goodbye, E.group.leavingPledged("beans " + E.amount(100))));
  await follow(carla, oil);
  await must("a proposal whose proposer left just vanishes", () =>
    shows(carla, T.proposals.title,
      T.proposals.stopped(T.proposals.grantYou)(id(hugo))(T.proposals.notMember(id(hugo)))));
  await must("the command line does not say that a proposal stopped", async () =>
    has(await cli(rita.home, "group", "show"),
      "Stopped: make " + id(carla) + " an admin, proposed by " + id(hugo) + "."));

  // one who left is said to have left, one removed to have been removed
  await follow(anna, oil);
  await propose(anna, eve, T.members.remove);
  await follow(bruno, oil);
  await approve(bruno, T.proposals.remove(id(eve)));
  await follow(carla, oil);
  await unfoldFund(carla);
  await must("the one who left is not said to have left", () =>
    shows(carla, T.fund.title, T.past.accountOfGone(id(hugo))));
  await must("the one removed is not said to have been removed", () =>
    shows(carla, T.fund.title, T.past.accountOfRemoved(id(eve))));
  await must("the command line does not tell removal from leaving", async () => {
    const fund = await cli(rita.home, "money", "history", "--fund");
    has(fund, "the account of " + id(eve) + ", who was removed from the group");
    has(fund, "the account of " + id(hugo) + ", who left the group");
  });

  // a proposal about somebody gone says so, and says that approving did nothing
  await follow(bruno, oil);
  await propose(bruno, dan, T.members.remove);
  const moot = T.proposals.remove(id(dan));
  const counted = async () => {
    const button = anna.p.locator("nav button").filter({ hasText: T.parts.group });
    return (await button.locator(".count").count()) ? Number(await button.locator(".count").innerText()) : 0;
  };
  await follow(anna, oil);
  await proposal(anna, moot).waitFor(short);
  const waited = await counted();
  await follow(dan, oil);
  await press(dan, T.group.leaveTitle, T.group.leave);
  await press(dan, T.group.leaveTitle, T.group.leaveNow);
  await follow(anna, oil);
  await must("a proposal about somebody gone does not say so", () =>
    proposal(anna, moot).getByText(T.proposals.mootGone(id(dan))).waitFor(short));
  await must("what can change nothing is counted among what waits", async () => {
    const now = await counted();
    check(now === waited - 1, waited + " before, " + now + " after");
  });
  await approve(anna, moot);
  await must("a proposal that changed nothing just vanishes", () =>
    shows(anna, T.proposals.title,
      T.proposals.nothingChanged(moot)(T.proposals.notMember(id(dan)))));

  // -- The founder of the first group has been silent long enough ------------
  await new Promise((done) => setTimeout(done, Math.max(0, lapsed - Date.now())));
  for (const w of [early, member, idler]) await follow(w, `${url}#group=${hushed}`);

  await must("an ordinary member is not told they are silent when members have a say", () =>
    shows(idler, T.account.presentTitle, T.account.silent));
  await propose(member, member, T.members.elect);
  await approve(member, T.proposals.electYou);
  await must("a choice that takes effect later also says it waits for somebody", async () => {
    const said = await proposal(member, T.proposals.electYou).innerText();
    has(said, around(T.proposals.takesEffect)[1]);
    check(!said.includes(T.proposals.waitsFor(1)("").slice(0, 12)), "it says: " + said.replace(/\n/g, " | "));
  });
  await follow(early, `${url}#group=${hushed}`);
  await press(early, T.account.presentTitle, T.account.present);
  await follow(member, `${url}#group=${hushed}`);
  await must("a choice that stopped just vanishes", () =>
    shows(member, T.proposals.title,
      T.proposals.stopped(T.proposals.electYou)(T.you.them)(T.proposals.adminCounts(id(early)))));
  await follow(idler, `${url}#group=${hushed}`);
  await must("an ordinary member is told to press to count in votes they have no part in", () =>
    none(card(idler, T.account.presentTitle).getByText(T.account.silent), "the sentence"));

  // a vote says what it lacks
  await card(early, T.purchase.openTitle).locator("input[name=purchase]").fill("jam");
  await press(early, T.purchase.openTitle, T.purchase.open);
  await press(early, "jam", T.purchase.ask);
  await follow(idler, `${url}#group=${hushed}`);
  await must("a vote does not say how many yes are missing", () => shows(idler, "jam", T.vote.missing(1)));
  await must("a vote does not say who can still vote", () => shows(idler, "jam", T.vote.stillToVote(id(early))));
  await must("a vote does not say who is silent and not counted", () =>
    shows(idler, "jam", T.vote.notCounted(id(founder))));

  if (failed.length) throw new Error(T.code + ": " + failed.length + " places\n - " + failed.join("\n - "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "who decides, and what waits, is said";

  async function unfoldFund(w) {
    await card(w, T.fund.title).locator("details:not([open])")
      .evaluateAll((all) => all.forEach((d) => (d.open = true)));
  }
}
