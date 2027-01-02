// What stops somebody who has nothing but the page, on a phone: the answer to
// a button low on the page, two buttons that said nothing, words nobody
// explained, an only admin told what cannot be done, and leaving. Every place
// is tried, and all that fail are told together. Run with a page of a browser
// that has opened the server's address, and one of a server that gives groups
// on request.
async (page, asking, allow, people, T) => {
  const problems = [];
  const open = page.url();
  const { toGroups, openGroup, unshut, fromProducer, card, again, idle, press, said, visitor, person, follow, choose, answer, create, ask, add, admitted, close, byHand, onlyHere, keep } =
    people(page.context().browser(), new URL(open).origin, T, problems);
  const failed = [];
  const must = async (what, check) => {
    try {
      await check();
    } catch (e) {
      failed.push(what + " (" + String(e.stack).replace(/\n\s*/g, " ").slice(0, 900) + ")");
    }
  };
  const shows = (w, title, text) => card(w, title).getByText(text, { exact: true }).first().waitFor({ timeout: 8000 });
  const gone = async (locator, what) => {
    if (await locator.count()) throw new Error(what);
  };

  // Before anything is known: what restores or restarts stays closed
  const newcomer = await visitor("newcomer");
  await must("the first screen asks for a saved copy's password", async () => {
    if (await newcomer.p.locator("[data-thing]:not([hidden]) input[name=open-password]").isVisible()) throw new Error("open");
  });
  await must("the first screen asks for a group's file", async () => {
    if (await newcomer.p.locator("[data-thing]:not([hidden])").getByRole("button", { name: T.moved.start }).isVisible())
      throw new Error("open");
  });

  // The yes has not been said
  const early = await visitor("early", asking);
  await early.p.getByRole("button", { name: T.join.button }).click();
  await onlyHere(early.p);
  await early.p.getByRole("heading", { name: T.letter.title, exact: true }).waitFor();
  await press(early, T.letter.title, T.letter.lookAgain);
  await must("looking again before the yes says nothing", () =>
    early.p.getByRole("status").getByText(T.letter.notYet).waitFor({ timeout: 8000 }));

  const anna = await person("anna");
  const explained = async (w, question) => {
    const [line, text] = {
      [T.settings.needs]: [T.settings.needsShort, T.settings.needsHelp],
      [T.settings.silence]: [T.settings.silenceShort, T.settings.silenceHelp],
      [T.settings.wait]: [T.settings.waitShort, T.settings.waitHelp],
    }[question];
    await must("a question does not open its explanation", () => card(w, T.entrance.startTitle)
      .locator("summary").filter({ hasText: T.settings.counted }).click({ timeout: 8000 }));
    await must("nothing says what the setting changes: " + question, async () => {
      await shows(w, T.entrance.startTitle, line);
      await shows(w, T.entrance.startTitle, text);
    });
  };
  const link = await create(anna, { at: explained });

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
    await answer.waitFor({ timeout: 8000 });
    // while no press is taken, the page says there is nothing under a point
    await w.p.locator("body[style*='pointer-events']").waitFor({ state: "detached" });
    const seen = await answer.evaluate((e) => {
      const box = e.getBoundingClientRect();
      const there = document.elementFromPoint(box.left + box.width / 2, box.top + box.height / 2);
      return { top: Math.round(box.top), bottom: Math.round(box.bottom), height: innerHeight, on: e.contains(there) };
    });
    if (seen.top < 0 || seen.bottom > seen.height || !seen.on) throw new Error(JSON.stringify(seen));
  };
  const low = async (text) => {
    const board = card(anna, T.supply.saidGroup);
    if ((await board.locator("details").getAttribute("open")) === null) await board.locator("summary").click();
    await board.locator("textarea").fill(text);
    const button = board.getByRole("button", { name: T.supply.sayIt });
    await button.evaluate((e) => e.scrollIntoView({ block: "center" }));
    await button.click();
    await idle(anna);
  };
  await low(" ");
  await must("a refusal is off the screen", () => onScreen(anna, anna.p.getByRole("alert").getByText(T.supply.problem.something)));
  await low("Buongiorno");
  await must("what went well is off the screen", () => onScreen(anna, anna.p.getByRole("status").getByText(T.supply.sayDone)));
  // it stays in its place, under the title, until it is closed
  await must("the answer has no place of its own after scrolling on, or cannot be closed", async () => {
    await anna.p.evaluate(() => scrollBy(0, 300));
    await onScreen(anna, anna.p.getByRole("status").getByText(T.supply.sayDone));
    const [title, at] = await anna.p.evaluate(() =>
      [".top", ".answers"].map((name) => Math.round(document.querySelector(name).getBoundingClientRect().top)));
    if (title !== 0 || at < 40 || at > 100) throw new Error("the title is at " + title + " and the answer at " + at);
    await anna.p.locator(".told").getByRole("button", { name: T.parts.close, exact: true }).click();
    await anna.p.getByRole("status").getByText(T.supply.sayDone).waitFor({ state: "detached" });
  });
  // however much there is to say
  await low("Buonasera");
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
  await must("a member is not told who adds somebody", () => card(bruno, T.members.title).getByText(T.invite.whoAdds("|").split("|")[0]).first().waitFor({ timeout: 8000 }));
  await must("a member is not told who opens a purchase", () => bruno.p.getByText(T.parts.whoOpens("|").split("|")[0]).first().waitFor({ timeout: 8000 }));

  // a purchase is called by its name everywhere, so it has one
  await card(anna, T.purchase.openTitle).locator("input[name=purchase]").fill("  ");
  await fromProducer(anna);
  await press(anna, T.purchase.openTitle, T.start.next);
  await must("a purchase with no name is opened", () =>
    anna.p.getByRole("alert").getByText(T.problem.purchaseName).waitFor());
  const box = card(anna, T.purchase.openTitle).locator("input[name=purchase]");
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
    await anna.p.getByRole("alert").waitFor({ timeout: 8000 });
    await holds("oil");
  });
  await box.fill("");
  await must("the only admin is told to give cash to an admin", () =>
    card(anna, "oil").getByText(T.missing.emptyAccountOnlyAdmin, { exact: true }).waitFor({ timeout: 8000 }));
  await must("nothing says why her name is not among those who give cash", () =>
    shows(anna, T.cash.title, T.account.anotherRecords));

  // She makes a second admin: her own proposal waits for her own approval
  const row = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ hasText: bruno.id });
  await row.locator("> summary").click();
  await row.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(anna);
  await must("nothing says her own approval counts", () => shows(anna, T.proposals.title, T.proposals.yoursCounts));
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);
  await must("an admin with another admin is not told to give them the cash", () =>
    card(anna, "oil").getByText(T.missing.emptyAccountAdmin, { exact: true }).waitFor({ timeout: 8000 }));

  // Another member's account is short: the one who reads can record more of it
  const short = () => anna.p.getByRole("alert").getByText(T.refusals.memberBalanceTooLow).waitFor({ timeout: 8000 });
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("10");
  await press(anna, T.cash.title, T.cash.deposit);
  // nobody is still chosen for the cash of the next one
  await anna.p.locator("input[name=cash]").fill("500");
  await press(anna, T.cash.title, T.cash.withdraw);
  await must("cash of nobody is not stopped with a word", () => anna.p.getByRole("alert").getByText(T.problem.whoseCash).waitFor({ timeout: 8000 }));
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await press(anna, T.cash.title, T.cash.withdraw);
  await must("giving back more than a member has sends the admin to another admin", short);
  await again(bruno);
  await card(bruno, "oil").locator("input[name^=pledge]").fill("5");
  await press(bruno, "oil", T.purchase.pledge);
  await again(anna);
  await press(anna, "oil", T.purchase.accept);

  // Somebody leaves with nothing on their account
  const carla = await person("carla");
  await add(anna, await ask(carla, link), T.adding.noIntroduction);
  await admitted(carla);
  await must("each reads what they are in the group", async () => {
    await card(carla, T.group.leaveTitle).getByText(T.group.youMember("|").split("|")[0], { exact: false }).waitFor({ timeout: 8000 });
    await gone(card(carla, T.group.leaveTitle).getByText(T.group.youAdmin), "a member reads they are an admin");
  });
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
    await card(carla, T.account.outside).getByRole("button", { name: T.group.copyIdentifier }).waitFor({ timeout: 8000 });
  });

  // once the phone has sent the request, nothing still says to send something
  const outside = () => card(carla, T.account.outside);
  const hasGone = async () => {
    await outside().getByRole("button", { name: T.invite.sendAgain, exact: true }).waitFor({ timeout: 4000 });
    await gone(outside().getByText(T.groups.notAdded, { exact: true }), "still says to send the identifier");
    await gone(outside().getByRole("button", { name: T.groups.askAgain, exact: true }), "still offered as not sent");
  };
  // with no way of its own to send, the device copies it: that is said where it
  // was pressed
  await must("a request to come back is copied and nothing says so", async () => {
    await press(carla, T.account.outside, T.groups.askAgain);
    await shows(carla, T.account.outside, T.invite.pasteToAny);
    await outside().getByRole("button", { name: T.invite.copyAgain, exact: true }).waitFor({ timeout: 4000 });
  });
  await must("after a request to come back has left, the page still says to send something", async () => {
    await carla.p.evaluate(() =>
      Object.defineProperty(navigator, "share", { value: async () => {}, configurable: true }));
    await press(carla, T.account.outside, T.invite.copyAgain);
    await hasGone();
  });
  await must("after a reload, a request to come back that has left is forgotten", async () => {
    await carla.p.reload();
    await hasGone();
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
  await must("who is out again is told that a request of before is still on its way", async () => {
    await press(carla, T.group.leaveTitle, T.group.leave);
    await press(carla, T.group.leaveTitle, T.group.leaveNow);
    await said(carla, T.done.left);
    await shows(carla, T.account.outside, T.groups.notAdded);
    await outside().getByRole("button", { name: T.groups.askAgain, exact: true }).waitFor({ timeout: 4000 });
  });

  // let in and put out again while the group was never opened: the list of
  // groups has read the yes, so the request of before is history
  await must("a request of before is shown as waiting, though the list of groups has read a yes since", async () => {
    await carla.p.evaluate(() =>
      Object.defineProperty(navigator, "share", { value: async () => {}, configurable: true }));
    await press(carla, T.account.outside, T.groups.askAgain);
    await hasGone();
    await toGroups(carla);
    await byHand(anna);
    await anna.p.locator("input[name=add]").fill(carla.id);
    await press(anna, T.members.title, T.members.add);
    await press(anna, T.members.title, T.adding.add);
    await said(anna, T.done.added);
    const listed = (standing) =>
      card(carla, T.groups.title).getByText(standing, { exact: true }).waitFor({ timeout: 8000 });
    await carla.p.reload();
    await listed(T.groups.member);
    const theirs = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ hasText: carla.id.slice(0, 10) });
    await theirs.locator("> summary").click();
    await theirs.getByRole("button", { name: T.members.remove, exact: true }).click();
    await idle(anna);
    // the other admin's yes is what is waited for
    await again(bruno);
    await press(bruno, T.proposals.title, T.proposals.approve);
    await said(bruno, T.done.approved);
    await carla.p.reload();
    await listed(T.groups.notMember);
    await openGroup(carla);
    await shows(carla, T.account.outside, T.groups.notAdded);
    await outside().getByRole("button", { name: T.groups.askAgain, exact: true }).waitFor({ timeout: 4000 });
  });

  // a group one is in no more is taken off the list, and stays off it
  await must("a group one has left cannot be taken off one's list", async () => {
    await press(carla, T.account.outside, T.groups.putAway);
    await said(carla, T.done.putAway);
    await card(carla, T.groups.title).getByText(T.groups.none).waitFor({ timeout: 4000 });
    await carla.p.reload();
    await card(carla, T.groups.title).getByText(T.groups.none).waitFor({ timeout: 8000 });
  });

  // Opened on another phone before any admin has added: the request can be sent
  // from there too
  const ida = await person("ida");
  await ask(ida, link);
  const [saved] = await (async () => {
    await keep(ida, T.first.file);
    for (const name of ["identity-password", "identity-again"])
      await card(ida, T.identity.title).locator(`input[name=${name}]`).fill("parola della nonna");
    return Promise.all([ida.p.waitForEvent("download"), press(ida, T.identity.title, T.identity.saveFile)]);
  })();
  const tablet = await visitor("tablet", link);
  const bring = card(tablet, T.join.already);
  await bring.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  await bring.locator("input[name=open-file]").setInputFiles(await saved.path());
  await bring.locator("input[name=file-password]").fill("parola della nonna");
  await press(tablet, T.join.already, T.identity.openFile);
  await card(tablet, T.account.outside).waitFor();
  await must("who waits cannot send their request from the other phone", async () => {
    await tablet.p.evaluate(() =>
      Object.defineProperty(navigator, "share", { value: async (d) => void (window.passed = d.url), configurable: true }));
    await card(tablet, T.account.outside).getByRole("button", { name: T.groups.askAgain, exact: true }).click({ timeout: 8000 });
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
  await must("a member who asks to join again is not told they are one", async () => {
    await toGroups(tablet);
    await unshut(tablet, T.groups.askTitle);
    await tablet.p.locator("input[name=join-group]").fill(anna.id);
    await press(tablet, T.groups.askTitle, T.groups.ask);
    await tablet.p.getByRole("status").getByText(T.done.memberThere).waitFor({ timeout: 4000 });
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
    // reload first: with the interception gone the held request goes on, and the page would hear of the group
    await again(w);
    await w.p.unroute("**/actions");
    return w;
  };
  // Other rules than were asked the first time
  const createOther = async (w) => {
    await answer(w, { needs: T.settings.everyone });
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
    await toGroups(fred);
    await createOther(fred);
    await card(fred, T.members.title).waitFor({ timeout: 4000 });
    const second = await fred.p.locator("code.mine").innerText();
    if (second === first) throw new Error("the same group");
  });

  // Said also when the list of one's groups cannot then be brought up to date
  const pia = await unheard("pia");
  await pia.p.route("**/lists/**", (route) => route.abort());
  await must("with the list out of reach, that the group was made before is not said", async () => {
    await createOther(pia);
    const unlisted = T.problem.notSynced("\u0000").split("\u0000")[0];
    await pia.p.getByRole("alert").getByText(unlisted).waitFor({ timeout: 4000 });
    await pia.p.getByRole("status").getByText(T.done.groupThere).waitFor({ timeout: 4000 });
  });
  await pia.p.unroute("**/lists/**");
  // the browser's own words for the requests cut here
  for (let i = problems.length - 1; i >= 0; i--)
    if (problems[i].startsWith("pia: ") && problems[i].includes("net::ERR_FAILED")) problems.splice(i, 1);

  // Who left that group before trying again can start another
  const gia = await unheard("gia");
  await openGroup(gia);
  await card(gia, T.members.title).waitFor();
  const theirs = gia.p.url();
  const hugo = await person("hugo");
  await add(gia, await ask(hugo, theirs), T.adding.noIntroduction);
  await admitted(hugo);
  const hugos = card(gia, T.members.title).locator("details:has(> summary .who)").filter({ hasText: hugo.id });
  await again(gia);
  await hugos.locator("> summary").click();
  await hugos.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(gia);
  await press(gia, T.proposals.title, T.proposals.approve);
  await press(gia, T.group.leaveTitle, T.group.leave);
  await press(gia, T.group.leaveTitle, T.group.leaveNow);
  await said(gia, T.done.left);
  await must("who founded it and left is offered a request for it", () =>
    gone(card(gia, T.account.outside).getByRole("button", { name: T.groups.askAgain, exact: true }), "offered"));
  await toGroups(gia);
  // this browser has shown them the group: the next create is another one
  await must("who founded it and left cannot start another", async () => {
    await createOther(gia);
    await card(gia, T.members.title).waitFor({ timeout: 4000 });
  });

  // Who left it from another phone, before this one ever showed it, is told so
  // once and then starts another
  const ugo = await unheard("ugo");
  await keep(ugo, T.first.file);
  for (const name of ["identity-password", "identity-again"])
    await card(ugo, T.identity.title).locator(`input[name=${name}]`).fill("parola dello zio");
  const [taken] = await Promise.all([ugo.p.waitForEvent("download"), press(ugo, T.identity.title, T.identity.saveFile)]);
  const phone = await visitor("phone");
  const fold = card(phone, T.join.already);
  await fold.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  await fold.locator("input[name=open-file]").setInputFiles(await taken.path());
  await fold.locator("input[name=file-password]").fill("parola dello zio");
  await press(phone, T.join.already, T.identity.openFile);
  if (!(await card(phone, T.members.title).count()))
    await openGroup(phone);
  await card(phone, T.members.title).waitFor();
  const vera = await person("vera");
  await add(phone, await ask(vera, phone.p.url()), T.adding.noIntroduction);
  await admitted(vera);
  const veras = card(phone, T.members.title).locator("details:has(> summary .who)").filter({ hasText: vera.id });
  await again(phone);
  await veras.locator("> summary").click();
  await veras.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(phone);
  await press(phone, T.proposals.title, T.proposals.approve);
  await press(phone, T.group.leaveTitle, T.group.leave);
  await press(phone, T.group.leaveTitle, T.group.leaveNow);
  await said(phone, T.done.left);
  await must("who left on another phone cannot start another here", async () => {
    await createOther(ugo);
    await ugo.p.getByRole("alert").getByText(T.problem.groupNotYours).waitFor({ timeout: 4000 });
    // what was answered is still there: one press creates it
    await press(ugo, T.entrance.startTitle, T.entrance.create);
    await card(ugo, T.members.title).waitFor({ timeout: 4000 });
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

  // Where groups are given on request, the group made has used the permission:
  // the next one is asked for with a new identifier
  const ivo = await visitor("ivo", asking);
  await ivo.p.getByRole("button", { name: T.join.button }).click();
  await onlyHere(ivo.p);
  const identifier = card(ivo, T.letter.title).locator("code");
  const used = await identifier.innerText();
  await allow(used);
  await press(ivo, T.letter.title, T.letter.lookAgain);
  await unheardBy(ivo);
  await must("after it, the letter still names the identifier that made the group", async () => {
    await ivo.p.getByRole("status").getByText(T.done.groupThere).waitFor({ timeout: 4000 });
    await unshut(ivo, T.letter.title);
    await identifier.waitFor({ timeout: 4000 });
    if ((await identifier.innerText()) === used) throw new Error("the used identifier");
  });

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

  // Where groups are given on request: made, never heard of here, and left from
  // a phone. The permission is used, and the letter asks with another identifier
  const nino = await visitor("nino", asking);
  await nino.p.getByRole("button", { name: T.join.button }).click();
  await onlyHere(nino.p);
  const letters = card(nino, T.letter.title).locator("code");
  const once = await letters.innerText();
  await allow(once);
  await press(nino, T.letter.title, T.letter.lookAgain);
  let held;
  const holding = new Promise((done) => (held = done));
  await nino.p.route("**/actions", async (route) => {
    await route.fetch();
    held();
  });
  await answer(nino);
  await card(nino, T.entrance.startTitle).getByRole("button", { name: T.entrance.create, exact: true }).click();
  await holding;
  const root = new URL(asking).origin + "/";
  // opened again at the address of another group: the list is brought up to
  // date, and nothing looks at what became of the creation
  await reopen(nino, root + "#group=" + used);
  await keep(nino, T.first.file);
  for (const name of ["identity-password", "identity-again"])
    await card(nino, T.identity.title).locator(`input[name=${name}]`).fill("parola del nonno");
  const [ninos] = await Promise.all([nino.p.waitForEvent("download"), press(nino, T.identity.title, T.identity.saveFile)]);
  const other = await visitor("nino's phone", root);
  const ninoFile = card(other, T.join.already);
  await ninoFile.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  await ninoFile.locator("input[name=open-file]").setInputFiles(await ninos.path());
  await ninoFile.locator("input[name=file-password]").fill("parola del nonno");
  await press(other, T.join.already, T.identity.openFile);
  await reopen(other, root + "#group=" + once);
  await card(other, T.members.title).waitFor();
  const olmo = await visitor("olmo", root + "#group=" + once);
  await add(other, await ask(olmo, root + "#group=" + once), T.adding.noIntroduction);
  await admitted(olmo);
  const olmos = card(other, T.members.title).locator("details:has(> summary .who)").filter({ hasText: olmo.id });
  await again(other);
  await olmos.locator("> summary").click();
  await olmos.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(other);
  await press(other, T.proposals.title, T.proposals.approve);
  await press(other, T.group.leaveTitle, T.group.leave);
  await press(other, T.group.leaveTitle, T.group.leaveNow);
  await said(other, T.done.left);
  await must("after it was left elsewhere, the letter names the identifier already used", async () => {
    await reopen(nino, root);
    await unshut(nino, T.letter.title);
    await card(nino, T.letter.title).locator("code").waitFor({ timeout: 4000 });
    await nino.p.waitForFunction(([title, used]) => {
      const card = [...document.querySelectorAll("section")].find((s) => s.querySelector("h2, h3")?.textContent === title);
      return card && card.querySelector("code").textContent !== used;
    }, [T.letter.title, once], { timeout: 4000 });
  });

  // Where groups are given on request: who opened the group at its own address
  // after a create that never heard back, and then left it, asks for another
  // with an identifier that has made none
  const lea = await visitor("lea", asking);
  await lea.p.getByRole("button", { name: T.join.button }).click();
  await onlyHere(lea.p);
  const first = card(lea, T.letter.title).locator("code");
  const spent = await first.innerText();
  await allow(spent);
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
  const minas = card(lea, T.members.title).locator("details:has(> summary .who)").filter({ hasText: mina.id });
  await again(lea);
  await minas.locator("> summary").click();
  await minas.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(lea);
  await press(lea, T.proposals.title, T.proposals.approve);
  await press(lea, T.group.leaveTitle, T.group.leave);
  await press(lea, T.group.leaveTitle, T.group.leaveNow);
  await said(lea, T.done.left);
  await must("a founder who opened the group directly and left is left with its identifier", async () => {
    await toGroups(lea);
    await unshut(lea, T.letter.title);
    const hers = card(lea, T.letter.title).locator("code");
    await hers.waitFor({ timeout: 4000 });
    if ((await hers.innerText()) === spent) throw new Error("the spent identifier");
  });

  if (failed.length) throw new Error(T.code + ": " + failed.length + " places\n - " + failed.join("\n - "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "the newcomer's places";
}
