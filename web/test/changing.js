// The three rules of a group, asked as three questions: when a group is
// started, with the answers offered and with others; and when the admins change
// one from the page, which the command line then reads. Run with a page of a
// browser that has opened the server, the command line as of a while ago and as
// of now, and the words of the page. Every place that says too little is gathered.
async (page, past, cli, people, T) => {
  const problems = [], failed = [];
  const url = page.url();
  const { toGroups, card, again, idle, press, said, follow, person, create, ask, add, admitted, join, choose, answer, close } =
    people(page.context().browser(), url, T, problems);
  const must = async (what, look) => {
    try {
      await look();
    } catch (e) {
      failed.push(what + ": " + e.message.split("\n")[0]);
    }
  };
  const short = { timeout: 3000 };
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const shows = (w, title, text) => card(w, title).getByText(text).first().waitFor(short);
  const last = (text) => text.trim().split("\n").pop();

  // the rules in force are read; the questions that change them are behind a line
  const form = async (w) => {
    const line = card(w, T.rules.title).locator("details").filter({ has: w.p.getByText(T.rules.change, { exact: true }) }).first();
    if (!(await line.evaluate((d) => d.open))) await line.locator("> summary").first().click(short);
    return card(w, T.rules.title);
  };
  const question = (w, title, name) => card(w, title).getByRole("group", { name, exact: true });
  // the answers of one question that are pressed
  const chosen = (w, title, name) => question(w, title, name).locator("button[aria-pressed=true]").allInnerTexts();
  const isChosen = async (w, title, name, answers) => {
    if (title === T.rules.title) await form(w);
    await question(w, title, name).waitFor(short);
    const got = (await chosen(w, title, name)).join(", ");
    check(got === answers.join(", "), "«" + name + "» has «" + got + "» chosen, not «" + answers.join(", ") + "»");
  };
  const days = (w, title, name) => question(w, title, name).locator("xpath=..").getByLabel(T.settings.days);
  const propose = (w) => card(w, T.rules.title).getByRole("button", { name: T.rules.propose, exact: true });
  // The time for an election comes a moment after the last answer: above the
  // button, it moved the button away from under a press, which was lost
  const places = async (w, title, text, name) => ({
    said: await card(w, title).getByText(text).first().boundingBox(short),
    button: await card(w, title).getByRole("button", { name, exact: true }).boundingBox(short),
  });
  const under = async (w, title, text, name) => {
    const { said, button } = await places(w, title, text, name);
    check(said.y >= button.y + button.height, "it stands above «" + name + "»");
  };
  const over = async (w, title, text, name) => {
    const { said, button } = await places(w, title, text, name);
    check(said.y + said.height <= button.y, "it stands below «" + name + "»");
  };
  const offered = async (w, yes) => {
    await idle(w);
    await form(w);
    check((await propose(w).count()) === (yes ? 1 : 0), yes ? "no change is offered" : "a change is offered");
  };
  const start = T.entrance.startTitle, rules = T.rules.title;
  const threshold = (strict, fraction) => T.settings.aPurchaseNeeds(T.settings.threshold(strict)(fraction));
  const proposal = (w) => card(w, T.proposals.title).locator(".proposal")
    .filter({ hasText: T.proposals.configure("§").split("§")[0] });
  // Approve what waits for this admin's yes, when something does: what the only
  // admin proposes needs no other
  const approve = async (w) => {
    const button = card(w, T.proposals.title).getByRole("button", { name: T.proposals.approve, exact: true });
    if ((await button.count()) === 0) return;
    await button.click(short);
    await idle(w);
  };

  // -- Starting a group with the answers offered -----------------------------
  const anna = await person("anna");
  const next = () => press(anna, start, T.start.next);
  const back = () => press(anna, start, T.start.back);
  const looked = async (w, name) => {
    await must("something is chosen before anybody chooses", async () => {
      await isChosen(w, start, name, []);
      await press(w, start, T.start.next);
      await w.p.getByRole("alert").getByText(T.problem.chooseFirst).waitFor(short);
    });
    await must("the long explanation does not open from the line under its question", async () => {
      const [line, text] = {
        [T.settings.needs]: [T.settings.needsShort, T.settings.needsHelp],
        [T.settings.silence]: [T.settings.silenceShort, T.settings.silenceHelp],
        [T.settings.wait]: [T.settings.waitShort, T.settings.waitHelp],
      }[name];
      check(!(await card(w, start).getByText(text).isVisible()), "it is open already");
      await card(w, start).locator("summary").filter({ hasText: T.settings.counted }).click(short);
      await shows(w, start, line);
      await shows(w, start, text);
    });
  };
  const link = await create(anna, { at: looked });
  const gid = anna.id;
  await must("the rules in force are not the ones chosen", async () => {
    await isChosen(anna, rules, T.settings.needs, [T.settings.moreThanHalf]);
    await isChosen(anna, rules, T.settings.silence, [T.day(14)]);
    await isChosen(anna, rules, T.settings.wait, [T.day(3)]);
    await offered(anna, false);
  });

  // -- Starting one with other answers ---------------------------------------
  await toGroups(anna);
  await press(anna, start, T.start.begin);
  await next();
  for (const [name, answered] of [
    [T.settings.needs, T.settings.everyone], [T.settings.silence, T.day(7)], [T.settings.wait, T.day(7)],
  ]) {
    await must("the answers of the last group are chosen for the next", () => isChosen(anna, start, name, []));
    await choose(card(anna, start), name, answered);
    await next();
  }
  await must("the warning stands where nobody sees it before pressing", () =>
    over(anna, start, T.settings.electionNever, T.entrance.create));
  await back();
  await back();
  await choose(card(anna, start), T.settings.silence, T.settings.other);
  await must("Other with no number of days goes on", async () => {
    await next();
    await anna.p.getByRole("alert").getByText(T.problem.writeDays).waitFor(short);
  });
  await days(anna, start, T.settings.silence).fill("10");
  await next();
  await choose(card(anna, start), T.settings.wait, T.settings.other);
  await days(anna, start, T.settings.wait).fill("2");
  await next();
  await must("the time to approve an election is not said", async () => {
    await card(anna, start).locator("summary").filter({ hasText: T.settings.allStop }).click(short);
    await shows(anna, start, T.settings.electionTime(T.day(7) + T.and + T.hour(23)));
  });
  await must("what comes late moves the button that starts a group", () =>
    under(anna, start, T.settings.electionTime(T.day(7) + T.and + T.hour(23)), T.entrance.create));
  await press(anna, start, T.entrance.create);
  await card(anna, T.group.title).waitFor();
  const alone = anna.p.url();
  await must("the group does not have the periods typed", async () => {
    await shows(anna, rules, T.settings.silentAfter(T.day(10)));
    await shows(anna, rules, T.settings.silentWaits(T.day(2)));
    await isChosen(anna, rules, T.settings.silence, [T.settings.other]);
    check((await days(anna, rules, T.settings.silence).inputValue()) === "10", "the days are not shown");
    await offered(anna, false);
  });

  // -- A change is refused if the rules changed meanwhile ---------------------
  const second = { name: "anna", p: await anna.p.context().newPage() };
  await follow(second, alone);
  await choose(await form(second), T.settings.silence, T.day(30));
  await choose(await form(anna), T.settings.wait, T.settings.other);
  await days(anna, rules, T.settings.wait).fill("10");
  await must("the warning of a change stands where nobody sees it before pressing", () =>
    over(anna, rules, T.settings.electionNever, T.rules.propose));
  await choose(await form(anna), T.settings.wait, T.day(7));
  await must("what comes late moves the button that proposes the change", () =>
    under(anna, rules, T.settings.electionTime(T.day(2) + T.and + T.hour(23)), T.rules.propose));
  await press(anna, rules, T.rules.propose);
  await must("who proposed a change of the rules is warned of it as of somebody else's", () =>
    shows(anna, rules, T.rules.pendingYours));
  await must("the rules do not say whose yes they wait for", () =>
    shows(anna, rules, T.proposals.waitsFor(1)(T.you.them)));
  await approve(anna);
  await must("the change of the only admin is not in force", () =>
    shows(anna, rules, T.settings.silentWaits(T.day(7))));
  await must("a change of rules that changed meanwhile is signed", async () => {
    await press(second, rules, T.rules.propose);
    await second.p.getByRole("alert").getByText(T.changed.rules).waitFor(short);
  });
  await second.p.close();

  // periods in force that leave no time for an election are told to whoever
  // changes another rule and leaves them
  await choose(await form(anna), T.settings.silence, T.day(7));
  await press(anna, rules, T.rules.propose);
  await approve(anna);
  await must("the rules in force leave no election, and who changes another is not told", async () => {
    await shows(anna, rules, T.settings.silentAfter(T.day(7)));
    await shows(anna, rules, T.settings.electionNever);
    await choose(await form(anna), T.settings.needs, T.settings.twoThirds);
    await over(anna, rules, T.settings.electionNever, T.rules.propose);
  });

  // -- Two admins change a rule ----------------------------------------------
  await follow(anna, link);
  const bruno = await person("bruno");
  await join(anna, bruno);
  const row = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ hasText: bruno.id });
  await row.locator("> summary").click();
  await row.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(anna);
  await approve(anna);
  // and somebody who reads the group from the command line
  const home = "changing-" + T.code;
  const request = last(await cli(home, "join", "--server", url, "--group", gid));
  await add(anna, request, T.adding.noIntroduction);
  await follow(bruno, link);
  await must("a member who is no admin is offered the questions", async () => {
    const carla = await person("carla");
    await join(anna, carla);
    check((await question(carla, rules, T.settings.needs).count()) === 0, "a question is there");
  });
  await follow(anna, link);
  await must("a change is offered when nothing differs", async () => {
    await choose(await form(anna), T.settings.needs, T.settings.twoThirds);
    await offered(anna, true);
    await choose(await form(anna), T.settings.needs, T.settings.moreThanHalf);
    await offered(anna, false);
  });
  // periods that leave no time for an election: whoever is asked to approve
  // them reads it too, not only whoever chose them
  await choose(await form(anna), T.settings.silence, T.day(7));
  await choose(await form(anna), T.settings.wait, T.day(7));
  await press(anna, rules, T.rules.propose);
  await said(anna, T.done.proposed);
  await must("whoever approves periods without an election is not told", async () => {
    await follow(bruno, link);
    await shows(bruno, T.proposals.title, T.settings.electionNever);
  });
  await press(anna, T.proposals.title, T.supply.withdraw);
  await idle(anna);

  await choose(await form(anna), T.settings.needs, T.settings.twoThirds);
  await choose(await form(anna), T.settings.wait, T.day(3));
  await choose(await form(anna), T.settings.silence, T.day(30));
  await press(anna, rules, T.rules.propose);
  await said(anna, T.done.proposed);
  await must("the form still shows what is only proposed", async () => {
    await isChosen(anna, rules, T.settings.needs, [T.settings.moreThanHalf]);
    await offered(anna, false);
  });
  await approve(anna);
  await follow(bruno, link);
  await approve(bruno);
  await must("the new rules are not in force", async () => {
    await shows(bruno, rules, threshold(false, "2/3"));
    await isChosen(bruno, rules, T.settings.needs, [T.settings.twoThirds]);
    await isChosen(bruno, rules, T.settings.silence, [T.day(30)]);
    await isChosen(bruno, rules, T.settings.wait, [T.day(3)]);
  });
  await must("the command line reads other rules", async () => {
    const shown = await cli(home, "group", "show");
    for (const want of ["at least 2/3 of the admins who are active or have already voted", "silent after 30 days", "waits 3 days"])
      check(shown.includes(want), "it does not say «" + want + "»: " + shown.replace(/\n/g, " | "));
  });

  // -- Periods that are no whole number of days ------------------------------
  const q = "changing-q-" + T.code;
  await past(q, "join", "--server", url);
  const made = last(await past(q, "group", "create", "--majority", "at-least-3/4", "--silence", "1501m", "--wait", "6m"));
  const dora = await person("dora");
  await ask(dora, `${url}#group=${made}`);
  await past(q, "group", "add", dora.id, "--yes");
  await past(q, "group", "make-admin", dora.id);
  await admitted(dora);
  // the whole of it, to the minute: it is what is signed
  const long = [T.day(1), T.hour(1), T.minute(1)].join(" ");
  await must("a period is shown shorter than it is", async () => {
    await shows(dora, rules, T.settings.silentAfter(long));
    await form(dora);
    await shows(dora, rules, T.settings.now(long));
  });
  await must("rules none of the buttons give are not shown as chosen", async () => {
    await isChosen(dora, rules, T.settings.needs, [T.settings.threshold(false)("3/4")]);
    await isChosen(dora, rules, T.settings.silence, [T.settings.other]);
    await isChosen(dora, rules, T.settings.wait, [T.settings.other]);
    await shows(dora, rules, T.settings.now(T.minute(6)));
    await offered(dora, false);
  });
  // the other admin proposes to change only how long is waited
  const changes = async (wait) => {
    await past(q, "group", "change-rules", "--majority", "at-least-3/4", "--silence", "1501m", "--wait", wait);
    await again(dora);
  };
  await must("rules that changed while an admin was choosing become part of the choice", async () => {
    await changes("7m");
    await choose(await form(dora), T.settings.needs, T.settings.everyone);
    await approve(dora);
    await shows(dora, rules, T.settings.silentWaits(T.minute(7)));
    await shows(dora, rules, T.changed.rules);
    await press(dora, rules, T.rules.propose);
    await dora.p.getByRole("alert").getByText(T.changed.rules).waitFor(short);
    check((await proposal(dora).count()) === 0, "a mixture was proposed");
    // the questions start again from the rules in force
    await shows(dora, rules, T.settings.silentWaits(T.minute(7)));
    await isChosen(dora, rules, T.settings.needs, [T.settings.threshold(false)("3/4")]);
    await offered(dora, false);
    await changes("6m");
    await approve(dora);
    await shows(dora, rules, T.settings.silentWaits(T.minute(6)));
  });
  await must("a period that is not asked about is changed", async () => {
    await choose(await form(dora), T.settings.needs, T.settings.everyone);
    await press(dora, rules, T.rules.propose);
    // a proposal says what it changes, and the rest stays as the rules say it
    const text = await proposal(dora).innerText(short);
    for (const other of [T.settings.silentAfter(long), T.settings.silentWaits(T.minute(6))])
      check(!text.includes(other), "it says «" + other + "»: " + text.replace(/\n/g, " | "));
    await shows(dora, rules, T.settings.silentWaits(T.minute(6)));
  });

  await close();
  check(failed.length === 0, "too little is said:\n  " + failed.join("\n  "));
  check(problems.length === 0, problems.join("; "));
  return "three questions, asked at the start and again to change them";
}
