// The browser's back button, which on a phone is the way back from anywhere:
// it goes to the screen before, never out of the page while there is one. Run
// with a page of a browser that has opened the server, and the words.
async (page, people, T) => {
  const problems = [], failed = [];
  const { card, idle, press, person, visitor, create, choose, follow, close } =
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
  const entrance = () => p.getByRole("button", { name: T.start.begin, exact: true }).waitFor(short);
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
    await entrance();
    await onward();
    await named();
    await onward();
    await asked(T.settings.needs);
  });
  await step("the page's own way back and the browser's agree", async () => {
    await press(anna, T.entrance.startTitle, T.start.back);
    await named();
    // gone back once by the page, once more by the browser
    await back();
    await entrance();
  });

  const first = await create(anna, { name: "Cascina", producer: null });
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
    await back();
    await inPart(T.parts.producers);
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
    await press(anna, T.group.leaveTitle, T.group.another);
    await entrance();
    await back();
    await inPart(T.parts.you);
    await press(anna, T.group.leaveTitle, T.group.another);
    await create(anna, { name: "Frantoio", producer: null });
    await back();
    await card(anna, T.groups.title).getByText("Frantoio").waitFor(short);
    // the questions are over: the next one back is the group before
    await back();
    await p.getByRole("heading", { level: 1, name: "Cascina", exact: true }).waitFor(short);
    await inPart(T.parts.you);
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
