// What stops somebody who has nothing but the page, on a phone: the answer to
// a button low on the page, two buttons that said nothing, words nobody
// explained, an only admin told what cannot be done, and leaving. Every place
// is tried, and all that fail are told together. Run with a page of a browser
// that has opened the server's address, and one of a server that gives groups
// on request.
async (page, asking, allow, people, T) => {
  const problems = [];
  const open = page.url();
  const { card, again, idle, press, said, visitor, person, follow, choose, answer, create, ask, add, admitted, close, byHand } =
    people(page.context().browser(), new URL(open).origin, T, problems);
  const failed = [];
  const must = async (what, check) => {
    try {
      await check();
    } catch (e) {
      failed.push(what + " (" + String(e.message).split("\n")[0].slice(0, 120) + ")");
    }
  };
  const shows = (w, title, text) => card(w, title).getByText(text, { exact: true }).first().waitFor({ timeout: 2000 });
  const gone = async (locator, what) => {
    if (await locator.count()) throw new Error(what);
  };

  // Before anything is known: what restores or restarts stays closed
  const newcomer = await visitor("newcomer");
  await must("the first screen asks for a saved copy's password", async () => {
    if (await newcomer.p.locator("input[name=open-password]").isVisible()) throw new Error("open");
  });
  await must("the first screen asks for a group's file", async () => {
    if (await card(newcomer, T.moved.startTitle).getByRole("button", { name: T.moved.start }).isVisible())
      throw new Error("open");
  });

  // The yes has not been said
  const early = await visitor("early", asking);
  await early.p.getByRole("button", { name: T.join.button }).click();
  await early.p.getByRole("heading", { name: T.letter.title, exact: true }).waitFor();
  await press(early, T.letter.title, T.letter.lookAgain);
  await must("looking again before the yes says nothing", () =>
    early.p.getByRole("status").getByText(T.letter.notYet).waitFor({ timeout: 3000 }));

  const anna = await person("anna");
  await must("a question does not open its explanation", async () => {
    for (const line of [T.settings.needsShort, T.settings.silenceShort, T.settings.waitShort])
      await card(anna, T.entrance.startTitle).getByText(line).click({ timeout: 3000 });
  });
  for (const [what, text] of [
    ["majority", T.settings.needsHelp],
    ["silence", T.settings.silenceHelp],
    ["wait", T.settings.waitHelp],
  ])
    await must("nothing says what the " + what + " setting changes", () => shows(anna, T.entrance.startTitle, text));
  const link = await create(anna);

  await must("the founder's identifier is written twice", async () => {
    await shows(anna, T.group.title, T.group.sameIdentifier);
    if ((await card(anna, T.group.title).locator("code", { hasText: anna.id }).count()) !== 1)
      throw new Error("twice");
  });
  await must("the only admin is not told who records her cash", async () => {
    await shows(anna, T.account.title, T.account.anotherRecords);
    await shows(anna, T.account.title, T.account.secondAdmin);
    await gone(card(anna, T.cash.title).getByText(T.account.anotherRecords), "said twice");
  });
  await must("nothing says what the common fund is", () => shows(anna, T.fund.title, T.fund.whose));

  // The answer to a button low on the page is on the screen
  const onScreen = async (w, answer) => {
    await answer.waitFor({ timeout: 3000 });
    const seen = await answer.evaluate((e) => {
      const box = e.getBoundingClientRect();
      const there = document.elementFromPoint(box.left + box.width / 2, box.top + box.height / 2);
      return { top: Math.round(box.top), bottom: Math.round(box.bottom), height: innerHeight, on: e.contains(there) };
    });
    if (seen.top < 0 || seen.bottom > seen.height || !seen.on) throw new Error(JSON.stringify(seen));
  };
  const low = async (amount) => {
    const fund = card(anna, T.fund.title);
    await fund.locator("input[name=donate]").fill(amount);
    const button = fund.getByRole("button", { name: T.fund.donate });
    await button.evaluate((e) => e.scrollIntoView({ block: "center" }));
    await button.click();
    await idle(anna);
  };
  await low("abc");
  await must("a refusal is off the screen", () => onScreen(anna, anna.p.getByRole("alert").getByText(T.problem.amount)));
  await low("1");
  await must("what went well is off the screen", () => onScreen(anna, anna.p.getByRole("status").getByText(T.done.donated)));
  // and it does not stay over what is read next
  await must("the answer stays over the page after scrolling on", async () => {
    await anna.p.evaluate(() => scrollBy(0, 300));
    // a browser tells of a scroll when it next draws, which can take a while
    await anna.p.locator(".answers.passed").waitFor({ timeout: 5000 }).catch(() => {});
    const bottom = await anna.p.getByRole("status").evaluate((e) => Math.round(e.getBoundingClientRect().bottom));
    if (bottom > 0) throw new Error("its end is " + bottom + " down the screen");
  });
  // however much there is to say
  await low("1");
  await must("the answers take more than a third of the screen", async () => {
    const taken = await anna.p.locator(".answers").evaluate((answers) => {
      const long = "a long sentence about what did not go well. ".repeat(12);
      const added = ["trouble", "said"].map((kind) => {
        const one = document.createElement("p");
        one.className = kind;
        one.textContent = long;
        return answers.appendChild(one);
      });
      const height = answers.getBoundingClientRect().height;
      added.forEach((one) => one.remove());
      return [Math.round(height), innerHeight];
    });
    if (taken[0] > taken[1] / 3) throw new Error(taken.join(" of "));
  });

  // Somebody asks, is added, and has no money yet
  const bruno = await person("bruno");
  const brunos = await ask(bruno, link);
  await must("who asks is not told what they will be asked", () => shows(bruno, T.invite.waiting, T.groups.willBeAsked));
  await add(anna, brunos, T.adding.noIntroduction);
  await admitted(bruno);
  await must("an empty account does not say how money gets there", () => shows(bruno, T.account.title, T.account.putMoney));

  // a purchase is called by its name everywhere, so it has one
  await card(anna, T.purchase.openTitle).locator("input").fill("  ");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await must("a purchase with no name is opened", () =>
    anna.p.getByRole("alert").getByText(T.problem.purchaseName).waitFor());
  const box = card(anna, T.purchase.openTitle).locator("input");
  const holds = async (name) => {
    const value = await box.inputValue();
    if (value !== name) throw new Error("the box has «" + value + "»");
  };
  await box.fill("oil");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  // its card says the name: the box is ready for the next one
  await must("the name of the purchase just opened stays in its box", () => holds(""));
  // a name the server refuses stays, to be changed
  await box.fill("oil");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await must("a name that is refused is taken away", async () => {
    await anna.p.getByRole("alert").waitFor({ timeout: 2000 });
    await holds("oil");
  });
  await box.fill("");
  await must("the only admin is told to give cash to an admin", () =>
    anna.p.getByText(T.missing.emptyAccountOnlyAdmin, { exact: true }).waitFor({ timeout: 2000 }));
  await must("nothing says why her name is not among those who give cash", () =>
    shows(anna, T.cash.title, T.account.anotherRecords));

  // She makes a second admin: her own proposal waits for her own approval
  const row = card(anna, T.members.title).locator("details").filter({ hasText: bruno.id });
  await row.locator("summary").click();
  await row.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(anna);
  await must("nothing says her own approval counts", () => shows(anna, T.proposals.title, T.proposals.yoursCounts));
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);
  await must("an admin with another admin is not told to give them the cash", () =>
    anna.p.getByText(T.missing.emptyAccountAdmin, { exact: true }).waitFor({ timeout: 2000 }));

  // Another member's account is short: the one who reads can record more of it
  const short = () => anna.p.getByRole("alert").getByText(T.refusals.memberBalanceTooLow).waitFor({ timeout: 3000 });
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("10");
  await press(anna, T.cash.title, T.cash.deposit);
  await anna.p.locator("input[name=cash]").fill("500");
  await press(anna, T.cash.title, T.cash.withdraw);
  await must("giving back more than a member has sends the admin to another admin", short);
  await again(bruno);
  await card(bruno, "oil").locator("input[name^=pledge]").fill("5");
  await press(bruno, "oil", T.purchase.pledge);
  await again(anna);
  await press(anna, "oil", T.purchase.accept);
  await card(anna, "oil").locator("summary").click();
  await card(anna, "oil").locator("input[name^=accepted]").fill("500");
  await press(anna, "oil", T.purchase.changeThis);
  await must("raising a pledge past a member's account sends the buyer to another admin", short);

  // Somebody leaves with nothing on their account
  const carla = await person("carla");
  await add(anna, await ask(carla, link), T.adding.noIntroduction);
  await admitted(carla);
  await press(carla, T.group.title, T.group.copyIdentifier);
  await press(carla, T.group.leaveTitle, T.group.leave);
  await must("the answer to the last button stays when the next is pressed", () =>
    gone(carla.p.getByRole("status"), "still there"));
  await must("an empty account is said to go to the common fund", async () => {
    await shows(carla, T.group.leaveTitle, T.group.leavingNothing);
    await gone(card(carla, T.group.leaveTitle).getByText(T.group.leaving(T.amount(0))), "said");
  });
  await press(carla, T.group.leaveTitle, T.group.leaveNow);
  await said(carla, T.done.left);
  await must("who has left is shown a request to come back", async () => {
    await shows(carla, T.account.outside, T.groups.notAdded);
    await gone(carla.p.locator("code.request"), "a request");
    await card(carla, T.account.outside).getByRole("button", { name: T.group.copyIdentifier }).waitFor({ timeout: 2000 });
  });

  // and comes back by the identifier that screen gives to copy
  await must("who has left cannot be added again by their identifier", async () => {
    await byHand(anna);
    await anna.p.locator("input[name=add]").fill(carla.id);
    await press(anna, T.members.title, T.members.add);
    await press(anna, T.members.title, T.adding.add);
    await said(anna, T.done.added);
    await press(carla, T.account.outside, T.group.readAgain);
    await card(carla, T.members.title).waitFor({ timeout: 4000 });
  });

  // Opened on another phone before any admin has added: the request can be sent
  // from there too
  const ida = await person("ida");
  await ask(ida, link);
  const [saved] = await (async () => {
    for (const name of ["identity-password", "identity-again"])
      await card(ida, T.identity.title).locator(`input[name=${name}]`).fill("parola della nonna");
    return Promise.all([ida.p.waitForEvent("download"), press(ida, T.identity.title, T.identity.saveFile)]);
  })();
  const tablet = await visitor("tablet", link);
  const bring = card(tablet, T.join.already);
  await bring.locator("details:not([open]) > summary").evaluateAll((titles) => titles.forEach((title) => title.click()));
  await bring.locator("input[name=open-file]").setInputFiles(await saved.path());
  await bring.locator("input[name=open-password]").fill("parola della nonna");
  await press(tablet, T.join.already, T.identity.openFile);
  await card(tablet, T.account.outside).waitFor();
  await must("who waits cannot send their request from the other phone", async () => {
    await tablet.p.evaluate(() =>
      Object.defineProperty(navigator, "share", { value: async (d) => void (window.passed = d.url), configurable: true }));
    await card(tablet, T.account.outside).getByRole("button", { name: T.groups.askAgain, exact: true }).click({ timeout: 3000 });
    await tablet.p.waitForFunction(() => window.passed, null, { timeout: 4000 });
    // opened as from a message: a reload would be after the link was taken
    const passed = await tablet.p.evaluate(() => window.passed);
    await anna.p.goto("about:blank");
    await anna.p.goto(passed);
    await press(anna, T.adding.who, T.adding.add);
    await said(anna, T.done.added);
    await press(tablet, T.account.outside, T.group.readAgain);
    await card(tablet, T.members.title).waitFor({ timeout: 4000 });
  });

  // A phone closed while the group was being made: the server has it, and the
  // page never heard
  const unheard = async (name) => unheardBy(await person(name));
  const unheardBy = async (w) => {
    let recorded;
    const made = new Promise((done) => (recorded = done));
    await w.p.route("**/actions", async (route) => {
      await route.fetch();
      recorded();
    });
    await answer(w);
    await card(w, T.entrance.startTitle).getByRole("button", { name: T.entrance.create, exact: true }).click();
    await made;
    await w.p.unroute("**/actions");
    await again(w);
    return w;
  };
  // Other rules than were asked the first time
  const createOther = async (w) => {
    await answer(w);
    await choose(w.p, T.settings.needs, T.settings.everyone);
    await press(w, T.entrance.startTitle, T.entrance.create);
  };

  const fred = await unheard("fred");
  await must("a create that never heard back cannot be finished", async () => {
    await createOther(fred);
    const word = fred.p.getByRole("status");
    await word.getByText(T.done.groupThere).waitFor({ timeout: 4000 });
    const told = await word.innerText();
    const rule = (fraction, strict) => T.settings.aPurchaseNeeds(T.settings.threshold(strict)(fraction));
    if (!told.includes(rule("1/2", true))) throw new Error("the rules in force are not said: " + told);
    await card(fred, T.members.title).waitFor({ timeout: 4000 });
  });
  await must("no other group can be started after it", async () => {
    const first = await fred.p.locator("code.mine").innerText();
    await press(fred, T.group.leaveTitle, T.group.another);
    await createOther(fred);
    await card(fred, T.members.title).waitFor({ timeout: 4000 });
    const second = await fred.p.locator("code.mine").innerText();
    if (second === first) throw new Error("the same group");
  });

  // Who left that group before trying again can start another
  const gia = await unheard("gia");
  await gia.p.getByRole("button", { name: T.entrance.open, exact: true }).first().click();
  await card(gia, T.members.title).waitFor();
  const theirs = gia.p.url();
  const hugo = await person("hugo");
  await add(gia, await ask(hugo, theirs), T.adding.noIntroduction);
  await admitted(hugo);
  const hugos = card(gia, T.members.title).locator("details").filter({ hasText: hugo.id });
  await again(gia);
  await hugos.locator("summary").click();
  await hugos.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(gia);
  await press(gia, T.proposals.title, T.proposals.approve);
  await press(gia, T.group.leaveTitle, T.group.leave);
  await press(gia, T.group.leaveTitle, T.group.leaveNow);
  await said(gia, T.done.left);
  await must("who founded it and left is offered a request for it", () =>
    gone(card(gia, T.account.outside).getByRole("button", { name: T.groups.askAgain, exact: true }), "offered"));
  await press(gia, T.account.outside, T.group.another);
  // this browser has shown them the group: the next create is another one
  await must("who founded it and left cannot start another", async () => {
    await createOther(gia);
    await card(gia, T.members.title).waitFor({ timeout: 4000 });
  });

  // Who left it from another phone, before this one ever showed it, is told so
  // once and then starts another
  const ugo = await unheard("ugo");
  for (const name of ["identity-password", "identity-again"])
    await card(ugo, T.identity.title).locator(`input[name=${name}]`).fill("parola dello zio");
  const [taken] = await Promise.all([ugo.p.waitForEvent("download"), press(ugo, T.identity.title, T.identity.saveFile)]);
  const phone = await visitor("phone");
  const fold = card(phone, T.join.already);
  await fold.locator("details:not([open]) > summary").evaluateAll((titles) => titles.forEach((title) => title.click()));
  await fold.locator("input[name=open-file]").setInputFiles(await taken.path());
  await fold.locator("input[name=open-password]").fill("parola dello zio");
  await press(phone, T.join.already, T.identity.openFile);
  if (!(await card(phone, T.members.title).count()))
    await phone.p.getByRole("button", { name: T.entrance.open, exact: true }).first().click();
  await card(phone, T.members.title).waitFor();
  const vera = await person("vera");
  await add(phone, await ask(vera, phone.p.url()), T.adding.noIntroduction);
  await admitted(vera);
  const veras = card(phone, T.members.title).locator("details").filter({ hasText: vera.id });
  await again(phone);
  await veras.locator("summary").click();
  await veras.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(phone);
  await press(phone, T.proposals.title, T.proposals.approve);
  await press(phone, T.group.leaveTitle, T.group.leave);
  await press(phone, T.group.leaveTitle, T.group.leaveNow);
  await said(phone, T.done.left);
  await must("who left on another phone cannot start another here", async () => {
    await createOther(ugo);
    await ugo.p.getByRole("alert").getByText(T.problem.groupNotYours).waitFor({ timeout: 4000 });
    await createOther(ugo);
    await card(ugo, T.members.title).waitFor({ timeout: 4000 });
  });

  // Where groups are given on request, the group made has used the permission:
  // the next one is asked for with a new identifier
  const ivo = await visitor("ivo", asking);
  await ivo.p.getByRole("button", { name: T.join.button }).click();
  const identifier = card(ivo, T.letter.title).locator("code");
  const used = await identifier.innerText();
  allow(used);
  await press(ivo, T.letter.title, T.letter.lookAgain);
  await unheardBy(ivo);
  await must("after it, the letter still names the identifier that made the group", async () => {
    await ivo.p.getByRole("status").getByText(T.done.groupThere).waitFor({ timeout: 4000 });
    await identifier.waitFor({ timeout: 4000 });
    if ((await identifier.innerText()) === used) throw new Error("the used identifier");
  });

  // The tab is closed, so that nothing of the page runs on, and the address is
  // opened again in the same browser
  const reopen = async (w, at) => {
    const context = w.p.context();
    await w.p.close();
    w.p = await context.newPage();
    await w.p.goto(at);
    await idle(w);
  };

  // Closed again while the group that had been made was still being brought
  // here: the same button gives the same group
  const olga = await unheard("olga");
  let listed;
  const listing = new Promise((done) => (listed = done));
  await olga.p.route("**/lists/**", () => listed());
  await answer(olga);
  await card(olga, T.entrance.startTitle).getByRole("button", { name: T.entrance.create, exact: true }).click();
  await listing;
  await reopen(olga, open);
  await must("closed before the group showed, the next create starts a second one", async () => {
    await createOther(olga);
    await olga.p.getByRole("status").getByText(T.done.groupThere).waitFor({ timeout: 4000 });
    await card(olga, T.members.title).waitFor({ timeout: 4000 });
  });

  // Where groups are given on request: who opened the group at its own address
  // after a create that never heard back, and then left it, asks for another
  // with an identifier that has made none
  const lea = await visitor("lea", asking);
  await lea.p.getByRole("button", { name: T.join.button }).click();
  const first = card(lea, T.letter.title).locator("code");
  const spent = await first.innerText();
  allow(spent);
  await press(lea, T.letter.title, T.letter.lookAgain);
  let recorded;
  const sent = new Promise((done) => (recorded = done));
  await lea.p.route("**/actions", async (route) => {
    await route.fetch();
    recorded();
  });
  await answer(lea);
  await card(lea, T.entrance.startTitle).getByRole("button", { name: T.entrance.create, exact: true }).click();
  await sent;
  const direct = new URL(asking).origin + "/#group=" + spent;
  await reopen(lea, direct);
  await card(lea, T.members.title).waitFor();
  const mina = await visitor("mina", direct);
  await add(lea, await ask(mina, direct), T.adding.noIntroduction);
  await admitted(mina);
  const minas = card(lea, T.members.title).locator("details").filter({ hasText: mina.id });
  await again(lea);
  await minas.locator("summary").click();
  await minas.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(lea);
  await press(lea, T.proposals.title, T.proposals.approve);
  await press(lea, T.group.leaveTitle, T.group.leave);
  await press(lea, T.group.leaveTitle, T.group.leaveNow);
  await said(lea, T.done.left);
  await must("a founder who opened the group directly and left is left with its identifier", async () => {
    await press(lea, T.account.outside, T.group.another);
    const hers = card(lea, T.letter.title).locator("code");
    await hers.waitFor({ timeout: 4000 });
    if ((await hers.innerText()) === spent) throw new Error("the spent identifier");
  });

  // Two phones of one person, each asking before it knew of the other's request:
  // the one that was let in is the one used
  const kate = await person("kate");
  for (const name of ["identity-password", "identity-again"])
    await card(kate, T.identity.title).locator(`input[name=${name}]`).fill("parola della zia");
  const [kept] = await Promise.all([kate.p.waitForEvent("download"), press(kate, T.identity.title, T.identity.saveFile)]);
  const second = await visitor("second", link);
  const open2 = card(second, T.join.already);
  await open2.locator("details:not([open]) > summary").evaluateAll((titles) => titles.forEach((title) => title.click()));
  await open2.locator("input[name=open-file]").setInputFiles(await kept.path());
  await open2.locator("input[name=open-password]").fill("parola della zia");
  await press(second, T.join.already, T.identity.openFile);
  const kates = await ask(kate, link);
  await second.p.route(/\/lists(\/|$)/, (route) => route.fulfill({ status: 503, body: "" }));
  await ask(second, link);
  await second.p.unroute(/\/lists(\/|$)/);
  await add(anna, kates, T.adding.noIntroduction);
  await must("with two places in a group, the page does not use the one that was let in", async () => {
    await again(second);
    await card(second, T.members.title).waitFor({ timeout: 4000 });
    const rows = await card(second, T.groups.title).locator(".row").count();
    if (rows !== 1) throw new Error("the group is listed " + rows + " times");
  });

  if (failed.length) throw new Error(T.code + ": " + failed.length + " places\n - " + failed.join("\n - "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "the newcomer's places";
}
