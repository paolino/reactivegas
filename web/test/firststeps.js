// Where people who have never seen the page stopped: every step is one of
// those places, on a phone, one part of the page at a time. Each step is told
// of by itself, so that one that fails hides no other that does not lean on it.
// Run with a page of a browser that has opened the server, and the words.
async (page, people, T) => {
  const problems = [], failed = [];
  const { card, idle, press, said, visitor, person, answer, close } =
    people(page.context().browser(), page.url(), T, problems, { parted: true });
  const url = page.url().replace(/#.*/, "").replace(/\/$/, "");
  const short = { timeout: 4000 };
  const step = async (what, run) => {
    try {
      await run();
    } catch (e) {
      failed.push(what + " (" + e.message.split("\n")[0].slice(0, 200) + ")");
    }
  };
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };

  // A phone's share menu and clipboard: what they are given is kept
  const phone = async (w) => {
    await w.p.addInitScript(() => {
      window.shared = [];
      window.has = { menu: true, clipboard: true };
      navigator.canShare = () => true;
      const share = async (data) => void window.shared.push(data);
      Object.defineProperty(navigator, "share", { get: () => (window.has.menu ? share : undefined), configurable: true });
      const writeText = async (text) => {
        if (!window.has.clipboard) throw new Error("no clipboard");
        window.shared.push({ url: text });
      };
      Object.defineProperty(navigator, "clipboard", { get: () => ({ writeText }), configurable: true });
    });
    await w.p.goto("about:blank");
    await w.p.goto(url + "/");
    await idle(w);
  };
  const passed = async (w) => {
    await w.p.waitForFunction(() => window.shared.length > 0, null, short);
    return w.p.evaluate(() => window.shared.splice(0).pop().url);
  };
  const newcomer = async (name) => {
    const w = await visitor(name, "about:blank");
    await phone(w);
    return w;
  };
  const bar = (w) => w.p.getByRole("navigation", { name: T.parts.title, exact: true });
  const go = async (w, part) => {
    await bar(w).getByRole("button", { name: new RegExp("^" + part + "($|, )") }).click();
    await idle(w);
  };
  const shows = (w, title, text) => card(w, title).getByText(text, { exact: false }).first().waitFor(short);
  const alert = (w, text) => w.p.getByRole("alert").getByText(text, { exact: false }).waitFor(short);
  const first = (w) => w.p.locator("main section h2:visible").first().innerText(short);
  const reload = async (w) => {
    await w.p.reload();
    await idle(w);
  };
  const tap = async (w, link) => {
    await w.p.goto(link);
    await idle(w);
  };
  const click = async (w, locator) => {
    await locator.click(short);
    await idle(w);
  };

  // What follows may stop short where a step it leans on has failed: what
  // was found until then is told all the same
  const walk = async () => {
  const anna = await newcomer("anna"), bruno = await newcomer("bruno");
  let invitation;

  await step("10: the first page says what it is for, and has two ways in", async () => {
    await anna.p.getByText(T.join.what).waitFor(short);
    await anna.p.getByRole("button", { name: T.join.button, exact: true }).waitFor(short);
    check(!(await anna.p.getByText(T.identity.secret).isVisible()), "the secret is explained before anything else");
    await click(anna, anna.p.locator("summary", { hasText: T.join.invited }));
    await anna.p.locator("input[name=invitation-link]").fill("not a link", short);
    await click(anna, anna.p.getByRole("button", { name: T.join.openLink, exact: true }));
    await alert(anna, T.invite.notWhole);
  });

  await click(anna, anna.p.getByRole("button", { name: T.join.button }));
  await step("10: the words about the secret are under You", async () => {
    await anna.p.getByText(T.identity.secret).waitFor(short);
  });
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await bar(anna).waitFor();

  await step("15: an admin who is alone sees first how to invite the others", async () => {
    check((await first(anna)) === T.invite.alone, "the first card is " + (await first(anna)));
    await card(anna, T.invite.alone).locator("input[name=inviter-name]").fill("Anna", short);
    await press(anna, T.invite.alone, T.invite.somebody);
    invitation = await passed(anna);
  });
  if (!invitation) {
    await go(anna, T.parts.group);
    await card(anna, T.members.title).locator("input[name=inviter-name]").fill("Anna", short);
    await press(anna, T.members.title, T.invite.somebody);
    invitation = await passed(anna);
  }

  const invited = () => bruno.p.getByRole("button", { name: T.invite.askOne("Anna"), exact: true }).or(bruno.p.getByRole("button", { name: T.invite.ask, exact: true }));
  await step("10: an invitation pasted on the first page is opened", async () => {
    await click(bruno, bruno.p.locator("summary", { hasText: T.join.invited }));
    await bruno.p.locator("input[name=invitation-link]").fill(invitation, short);
    await click(bruno, bruno.p.getByRole("button", { name: T.join.openLink, exact: true }));
    await invited().waitFor(short);
  });
  if (!(await invited().isVisible())) await tap(bruno, invitation);

  await step("26: an empty name is asked for once", async () => {
    await bruno.p.evaluate(() => (window.has = { menu: false, clipboard: false }));
    await click(bruno, invited());
    await alert(bruno, T.invite.noName);
  });
  if (await bruno.p.locator("input[name=your-name]").isVisible()) {
    await bruno.p.evaluate(() => (window.has = { menu: false, clipboard: false }));
    await bruno.p.locator("input[name=your-name]").fill("Bruno");
    await click(bruno, invited());
  }

  await step("14: what is still to do is said before waiting", async () => {
    check((await first(bruno)) === T.invite.oneStep, "the first card is " + (await first(bruno)));
    await shows(bruno, T.invite.oneStep, T.invite.sendFirst("Anna"));
  });
  let request;
  await step("14: waiting is said once the request was passed on", async () => {
    await bruno.p.evaluate(() => (window.has.clipboard = true));
    await press(bruno, T.invite.oneStep, T.invite.send);
    await card(bruno, T.invite.waitingFor("Anna")).waitFor(short);
    request = await passed(bruno);
  });
  if (!request) {
    await press(bruno, T.invite.waitingFor("Anna"), T.invite.sendAgain);
    request = await passed(bruno);
  }

  const brunoId = await bruno.p.locator("code.mine").first().innerText(short);
  await tap(anna, request);
  await press(anna, T.adding.who, T.adding.add);
  await said(anna, T.done.added);
  await reload(bruno);

  await step("11: a newcomer reads first that they are in, where, and what to do next", async () => {
    await bar(bruno).waitFor(short);
    check((await first(bruno)) === T.welcome.title, "the first card is " + (await first(bruno)));
    const group = await bruno.p.locator("h1.group-name").innerText();
    await shows(bruno, T.welcome.title, T.welcome.youAreIn(group));
    await shows(bruno, T.welcome.title, T.welcome.giveCash("Anna"));
  });
  await step("11: who signed what is seen is under Money, folded", async () => {
    const warning = bruno.p.getByText(T.unproven.comesFrom("Anna"));
    check(!(await warning.isVisible()), "the warning is the first thing read");
    await go(bruno, T.parts.money);
    await click(bruno, bruno.p.locator("summary", { hasText: T.unproven.fromOne("Anna") }));
    await warning.waitFor(short);
  });

  await step("26: the keyboard's key presses the button of its field", async () => {
    await go(anna, T.parts.group);
    await anna.p.locator("input[name=group-name]").fill("Borgo");
    await anna.p.locator("input[name=group-name]").press("Enter");
    await idle(anna);
    await said(anna, T.done.groupNamed);
  });

  await go(anna, T.parts.group);
  const row = card(anna, T.members.title).locator("details").filter({ has: anna.p.locator("code", { hasText: brunoId }) });
  await row.locator("summary").click();
  await click(anna, row.getByRole("button", { name: T.members.grant, exact: true }));
  await press(anna, T.proposals.title, T.proposals.approve);
  await reload(bruno);
  await step("24: who becomes an admin is told what they can do now", async () => {
    await shows(bruno, T.newAdmin.became, T.newAdmin.can);
    await press(bruno, T.newAdmin.became, T.newAdmin.understood);
    await reload(bruno);
    await bar(bruno).waitFor();
    check((await card(bruno, T.newAdmin.became).count()) === 0, "it is told again");
  });
  };
  try {
    await walk();
  } catch (e) {
    failed.push("stopped (" + e.message.split("\n").slice(0, 3).join(" ").slice(0, 300) + ")");
  }
  if (failed.length || problems.length) throw new Error(JSON.stringify([...failed, ...problems], null, 2));
  await close();
  return "nobody is stuck";
}
