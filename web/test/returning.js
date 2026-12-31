// The browser's back button, which on a phone is the way back from anywhere:
// it goes to the screen before, never out of the page while there is one. Run
// with a page of a browser that has opened the server, and the words.
async (page, people, T) => {
  const problems = [], failed = [];
  const { toGroups, groupLine, card, idle, press, person, visitor, create, choose, follow, close, line, back: outward } =
    people(page.context().browser(), page.url(), T, problems, { parted: true });
  const short = { timeout: 4000 };
  const step = async (what, run) => {
    try {
      await run();
    } catch (e) {
      failed.push(what + " (" + e.message.split("\n").slice(0, 3).join(" ").slice(0, 300) + ")");
    }
  };
  const anna = await person("anna"), p = anna.p;
  const bar = p.getByRole("navigation", { name: T.parts.title, exact: true });
  const go = async (part) => {
    await bar.getByRole("button", { name: new RegExp("^" + part + "($|, )") }).click();
    await idle(anna);
  };
  // what the person does, and all they do: the browser's own two buttons
  const back = () => p.evaluate(() => history.back());
  const onward = () => p.evaluate(() => history.forward());
  const inPart = (part) => p.locator("nav [aria-current=page]").getByText(part, { exact: true }).waitFor(short);
  const asked = (question) => p.getByRole("group", { name: question, exact: true }).waitFor(short);
  const named = () => p.locator("input[name=new-group]").waitFor(short);
  const entrance = () => p.getByRole("heading", { name: T.groups.title, exact: true }).waitFor(short);
  const next = () => press(anna, T.entrance.startTitle, T.start.next);

  // Before the page there is another one: going out of this is seen
  await p.goto("about:blank");
  await p.goto(page.url());
  await idle(anna);
  await entrance();

  await step("the questions about a new group, one back at a time", async () => {
    await press(anna, T.entrance.startTitle, T.start.begin);
    await p.locator("input[name=new-group]").fill("Cascina");
    await next();
    await choose(p, T.settings.needs, T.settings.moreThanHalf);
    await next();
    await asked(T.settings.silence);
    await back();
    await asked(T.settings.needs);
    await back();
    await named();
    if ((await p.locator("input[name=new-group]").inputValue()) !== "Cascina") throw new Error("the name written is gone");
    await back();
    await p.getByRole("button", { name: T.start.begin, exact: true }).waitFor(short);
    await back();
    await entrance();
    await onward();
    await onward();
    await named();
    await onward();
    await asked(T.settings.needs);
  });
  await step("the page's own way back and the browser's agree", async () => {
    await press(anna, T.entrance.startTitle, T.start.back);
    await named();
    // gone back once by the page, and then by the browser
    await back();
    await back();
    await entrance();
  });

  const first = await create(anna, { name: "Cascina", producer: null });
  let second;
  await step("from a group just created, the list of the groups and not its questions", async () => {
    await back();
    await card(anna, T.groups.title).getByText("Cascina").waitFor(short);
    await onward();
    await bar.waitFor(short);
  });
  await step("the parts of a group", async () => {
    await go(T.parts.producers);
    await go(T.parts.group);
    await back();
    await inPart(T.parts.producers);
    await back();
    await inPart(T.parts.purchases);
    await onward();
    await inPart(T.parts.producers);
  });
  await step("what is opened in a part, and what is opened in it", async () => {
    await go(T.parts.you);
    await line(anna, T.identity.title);
    await back();
    await card(anna, T.identity.title).waitFor({ state: "hidden", ...short });
    await onward();
    await card(anna, T.identity.title).waitFor(short);
    // the page's own way back is the same one
    await outward(anna);
    await inPart(T.parts.you);
    await card(anna, T.identity.title).waitFor({ state: "hidden", ...short });
    await go(T.parts.producers);
    await line(anna, T.opinions.write);
    await go(T.parts.money);
    await back();
    await card(anna, T.opinions.write).waitFor(short);
    await back();
    await card(anna, T.supply.producers).waitFor(short);
    await back();
    await inPart(T.parts.you);
    await go(T.parts.producers);
  });
  await step("back twice without waiting", async () => {
    await go(T.parts.group);
    await go(T.parts.you);
    await back();
    await back();
    await inPart(T.parts.producers);
  });
  await step("what the group's page is read again for is no screen", async () => {
    await go(T.parts.money);
    // as a person does it: Playwright's own is a new visit in Firefox
    await Promise.all([p.waitForEvent("load"), p.evaluate(() => location.reload())]);
    await bar.waitFor(short);
    await idle(anna);
    await inPart(T.parts.money);
    await back();
    await inPart(T.parts.producers);
  });
  await step("the page read again shows what was open", async () => {
    const again = () => Promise.all([p.waitForEvent("load"), p.evaluate(() => location.reload())]);
    await go(T.parts.you);
    await line(anna, T.identity.title);
    await again();
    await card(anna, T.identity.title).waitFor(short);
    await idle(anna);
    await outward(anna);
    await inPart(T.parts.you);
    // also the help, beside what it was opened from
    await p.evaluate(() => (location.hash = "#help=guide/money"));
    await p.locator(".manual article").waitFor(short);
    await again();
    await p.locator(".manual article").waitFor(short);
    await back();
    await p.locator(".manual").waitFor({ state: "hidden", ...short });
    await go(T.parts.producers);
  });
  await step("the address says what is open, in another tab too", async () => {
    const tab = async (address) => {
      const other = await p.context().newPage();
      await other.goto(address);
      return {
        other,
        in: (part) => other.locator("nav [aria-current=page]").getByText(part, { exact: true }).waitFor(short),
      };
    };
    const only = p.url().replace(/&view=.*/, "");
    await go(T.parts.you);
    await line(anna, T.identity.title);
    if (p.url() !== only + "&view=you/identity") throw new Error("the address is " + p.url());
    const same = await tab(p.url());
    await same.other.getByRole("heading", { name: T.identity.title, exact: true }).first().waitFor(short);
    await same.in(T.parts.you);
    // a link followed in the page opens it as well
    await same.other.evaluate(() => (location.hash = location.hash.replace(/&view=.*/, "&view=money/moves")));
    await same.in(T.parts.money);
    await same.other.getByRole("heading", { name: T.past.title, exact: true }).first().waitFor(short);
    // the group's own address is that of its first screen
    await same.other.evaluate(() => (location.hash = location.hash.replace(/&view=.*/, "")));
    await same.in(T.parts.purchases);
    await same.other.close();
    // of what is no more, of another part, or cut anywhere, the nearest that
    // there is: a list, never an empty page
    const lists = { [T.parts.purchases]: T.purchase.openTitle, [T.parts.producers]: T.opinions.write, [T.parts.money]: T.past.title, [T.parts.group]: T.members.title, [T.parts.you]: T.identity.title };
    for (const [view, part] of [
      ["&view=purchases/purchase/none", T.parts.purchases], ["&view=purchases/purchase", T.parts.purchases], ["&view=purchases/", T.parts.purchases],
      ["&view=producers/producer", T.parts.producers], ["&view=money/identity", T.parts.money], ["&view=group/nothing", T.parts.group],
      ["&view=group/membe", T.parts.group], ["&view=you/identity%2525", T.parts.you], ["&view=you/identity/x", T.parts.you],
      ["&view=nowhere", T.parts.purchases], ["&view=group/%25", T.parts.purchases], ["&vi", T.parts.purchases], ["&view", T.parts.purchases],
    ]) {
      const odd = await tab(only + view);
      await odd.in(part);
      await odd.other.locator(".lines > button:visible").filter({ has: odd.other.locator("b").getByText(lists[part], { exact: true }) }).waitFor(short)
        .catch(() => { throw new Error("nothing is there for " + view); });
      if (await odd.other.getByRole("alert").first().isVisible()) throw new Error("a complaint for " + view);
      await odd.other.close();
    }
    // the first screen of the group is the group's own address
    await go(T.parts.purchases);
    if (p.url() !== only) throw new Error("the address is " + p.url());
    await go(T.parts.producers);
  });
  await step("a part of the group, after another page", async () => {
    await go(T.parts.money);
    await p.goto("about:blank");
    await p.goBack();
    await idle(anna);
    await inPart(T.parts.money);
  });
  await step("from one group to another and back", async () => {
    await follow(anna, first);
    await go(T.parts.you);
    await line(anna, T.group.leaveTitle);
    await toGroups(anna);
    await entrance();
    await back();
    await inPart(T.parts.you);
    await toGroups(anna);
    second = await create(anna, { name: "Frantoio", producer: null });
    await back();
    await card(anna, T.groups.title).getByText("Frantoio").waitFor(short);
    // the questions are over and passed by. That a group can be started was a
    // screen on the way here, and is one again once the server has said it can
    const begin = p.getByRole("button", { name: T.start.begin, exact: true });
    await p.locator(".lines > button:visible").filter({ has: p.locator("b").getByText(T.entrance.startTitle, { exact: true }) }).waitFor(short);
    await back();
    await begin.waitFor(short);
    await back();
    await begin.waitFor({ state: "detached", ...short });
    await entrance();
    await back();
    await p.getByRole("heading", { level: 1, name: "Cascina", exact: true }).waitFor(short);
    await inPart(T.parts.you);
  });
  // From the last group in view to the list, and into the first one again
  const list = async () => {
    await go(T.parts.you);
    await line(anna, T.group.leaveTitle);
    await toGroups(anna);
    await entrance();
  };
  const open = () => groupLine(anna, "Cascina").click();
  // What the page asks for waits until it is let through, or is lost
  const holding = async (which, end) => {
    let release;
    const held = new Promise((done) => (release = done));
    const wait = async (route) => {
      if (!which(route.request())) return route.fallback();
      await held;
      await end(route).catch(() => {});
    };
    await p.route("**/*", wait);
    return async (settled = () => idle(anna)) => {
      release();
      await settled();
      await p.unroute("**/*", wait);
    };
  };
  await step("back while a group is slow to open, and nothing of it afterwards", async () => {
    await list();
    const go = await holding(() => true, (route) => route.fallback());
    await open();
    await p.getByRole("button", { name: T.start.begin, exact: true }).waitFor({ state: "detached", ...short });
    await back();
    await entrance();
    await go();
    await p.waitForTimeout(500);
    if (await bar.isVisible()) throw new Error("the group left is shown");
  });
  await step("what could not be signed is said also after going back", async () => {
    await open();
    await bar.waitFor(short);
    await idle(anna);
    await go(T.parts.you);
    await line(anna, T.called.title);
    await p.locator("input[name=own-name]").fill("Anna");
    const lose = await holding((r) => r.method() === "POST", (route) => route.fulfill({ status: 502, body: "" }));
    await p.getByRole("button", { name: T.called.save, exact: true }).click();
    await back();
    await back();
    await back();
    await lose();
    await entrance();
    await p.getByRole("alert").waitFor(short);
  });
  await step("what is being signed is waited for, also when a reading left before ends meanwhile", async () => {
    let early = true;
    // only the first thing asked for, so that the list can be read
    const read = await holding(() => early && !(early = false), (route) => route.fallback());
    await open();
    await p.getByRole("button", { name: T.start.begin, exact: true }).waitFor({ state: "detached", ...short });
    await back();
    await entrance();
    await open();
    await bar.waitFor(short);
    await idle(anna);
    await go(T.parts.you);
    await line(anna, T.called.title);
    await p.locator("input[name=own-name]").fill("Anna");
    const sign = await holding((r) => r.method() === "POST", (route) => route.fallback());
    await p.getByRole("button", { name: T.called.save, exact: true }).click();
    await read(() => p.waitForTimeout(700));
    await back();
    await back();
    await back();
    await p.waitForTimeout(500);
    if (!(await bar.isVisible())) throw new Error("the list is shown while a signature is on its way");
    await sign();
    await entrance();
  });
  await step("the name at the top waits too, and how it went is said among the groups", async () => {
    await open();
    await bar.waitFor(short);
    await idle(anna);
    await go(T.parts.you);
    await line(anna, T.called.title);
    await p.locator("input[name=own-name]").fill("Annina");
    const sign = await holding((r) => r.method() === "POST", (route) => route.fallback());
    await p.getByRole("button", { name: T.called.save, exact: true }).click();
    await p.locator("header .to-groups").click();
    await p.waitForTimeout(500);
    if (!(await bar.isVisible())) throw new Error("the list is shown while a signature is on its way");
    await sign();
    await entrance();
    await p.getByRole("status").getByText(T.done.called).waitFor(short);
  });
  await step("a link to another group waits too, and what was refused is said there", async () => {
    const group = (name) => p.getByRole("heading", { level: 1, name, exact: true });
    await open();
    await group("Cascina").waitFor(short);
    await idle(anna);
    await go(T.parts.you);
    await line(anna, T.called.title);
    await p.locator("input[name=own-name]").fill("Anna");
    const lose = await holding((r) => r.method() === "POST", (route) => route.fulfill({ status: 502, body: "" }));
    await p.getByRole("button", { name: T.called.save, exact: true }).click();
    await p.evaluate((hash) => { location.hash = hash; }, new URL(second).hash);
    await p.waitForTimeout(500);
    if (!(await group("Cascina").isVisible())) throw new Error("another group is shown while a signature is on its way");
    await lose(() => p.getByRole("alert").waitFor(short));
    await group("Frantoio").waitFor(short);
    await idle(anna);
    await p.getByRole("alert").waitFor(short);
    await back();
    await group("Cascina").waitFor(short);
    await idle(anna);
    await list();
  });
  await step("the address in view asked for again, and the screens after it", async () => {
    await open();
    await bar.waitFor(short);
    await idle(anna);
    await p.evaluate(() => location.assign(location.href));
    await list();
    if (new URL(p.url()).hash !== "") throw new Error("the list has the address of a group: " + p.url());
  });
  await step("from the page of who runs the server, to the screen before it", async () => {
    await p.evaluate(() => { location.hash = "owner"; });
    await p.getByRole("link", { name: T.owner.toGroups, exact: true }).waitFor(short);
    await back();
    await entrance();
  });
  await step("an invitation pasted on the first page, and back to it", async () => {
    const bruno = await visitor("bruno");
    const line = bruno.p.locator("summary", { hasText: T.join.invited });
    await line.click();
    await bruno.p.locator("input[name=invitation-link]").fill(first);
    await bruno.p.getByRole("button", { name: T.join.openLink, exact: true }).click();
    await card(bruno, T.invite.invited).waitFor(short);
    await bruno.p.evaluate(() => history.back());
    await line.waitFor(short);
    await bruno.p.evaluate(() => history.forward());
    await card(bruno, T.invite.invited).waitFor(short);
  });

  await close();
  if (problems.length) failed.push(...problems);
  if (failed.length) throw new Error("returning: " + failed.join("\n"));
  return "back goes to the screen before";
}
