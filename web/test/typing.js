// What somebody is typing stays theirs while the page changes under it: a card,
// a line or a note arriving or going above the field, at their own start or
// because of what another member did. Run with a page of a browser that has
// opened the server, and the words of the page.
async (page, people, T) => {
  const problems = [], failed = [];
  const url = page.url();
  const { fromProducer, card, again, idle, press, said, visitor, person, create, join, close, onlyHere } =
    people(page.context().browser(), url, T, problems);

  // Type, put the cursor between the two, let the page change, type on: the
  // field keeps everything typed and the cursor where it was
  const through = async (w, what, field, change) => {
    await field.fill("");
    await field.click();
    await w.p.keyboard.type("12");
    await w.p.keyboard.press("ArrowLeft");
    await change();
    await w.p.keyboard.type("5");
    const [value, here] = await field.evaluate((e) => [e.value, e === document.activeElement]);
    if (value !== "152" || !here)
      failed.push(what + ": the field has «" + value + "»" + (here ? "" : " and the cursor left it"));
  };

  // Hold what the page asks for at this address until told to let it through
  const holding = async (w, pattern) => {
    let release;
    const held = new Promise((done) => (release = done));
    const wait = async (route) => {
      await held;
      await route.fallback();
    };
    await w.p.route(pattern, wait);
    return async () => {
      release();
      await idle(w);
      await w.p.unroute(pattern, wait);
    };
  };

  // Just after joining: the card to start a group arrives above one's identity
  const typist = await visitor("typist");
  const founding = await holding(typist, "**/new-groups/*");
  await typist.p.getByRole("button", { name: T.join.button }).click();
  await onlyHere(typist.p);
  const password = card(typist, T.identity.title).locator("input[name=identity-password]");
  // in no group yet, the identity is one closed line, opened to type in it
  await card(typist, T.identity.title).locator(":scope > details > summary").click();
  await password.waitFor();
  await through(typist, "a password while the card to start a group arrives", password, async () => {
    await founding();
    await card(typist, T.entrance.startTitle).waitFor();
  });

  // In a group, while what another member did arrives
  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  await create(anna);
  await join(anna, bruno, carla);
  for (const w of [bruno, carla]) {
    await anna.p.locator("select[name=cash-member]").selectOption(w.id);
    await anna.p.locator("input[name=cash]").fill("50");
    await press(anna, T.cash.title, T.cash.deposit);
  }
  for (const name of ["flour", "oil", "wine", "salt", "rice"]) {
    await card(anna, T.purchase.openTitle).locator("input").fill(name);
    await press(anna, T.purchase.openTitle, T.purchase.open);
  }
    await again(bruno);
  await again(carla);
  const pledgeFor = (w, name) => card(w, name).locator(`input[name=pledge-${name}]`);
  const pledge = async (w, name) => {
    await pledgeFor(w, name).fill("1");
    await press(w, name, T.purchase.pledge);
  };
  // bruno pledges for one thing, types in another while the answer is on its
  // way, and meanwhile somebody else does something
  const meanwhile = async (what, own, name, act) => {
    const answer = await holding(bruno, "**/groups/*");
    await pledgeFor(bruno, own).fill("1");
    await card(bruno, own).getByRole("button", { name: T.purchase.pledge, exact: true }).click();
    await through(bruno, what, pledgeFor(bruno, name), async () => {
      await act();
      await answer();
    });
  };

  // a note above the field goes: a third member signs, and what bruno sees no
  // longer comes from anna alone
  const note = bruno.p.getByText(T.unproven.comesFrom("\u0000").split("\u0000")[0]);
  if ((await note.count()) !== 1) failed.push("bruno is not told that all comes from anna");
  await meanwhile("a pledge while a note above it goes", "oil", "wine", () => pledge(carla, "oil"));
  if ((await note.count()) !== 0) failed.push("the note did not go: nothing was tried");

  // a line above everything, and a pledge above the field in its own card
  const noList = (route) => route.fulfill({ status: 503, body: "" });
  await bruno.p.route("**/lists/*", noList);
  await meanwhile("a pledge while another's arrives above it", "rice", "wine", () => pledge(carla, "wine"));
  await bruno.p.unroute("**/lists/*", noList);

  // a purchase above the field is cancelled, and its card goes: the newest is
  // listed first
  await meanwhile("a pledge while a purchase above it is cancelled", "wine", "flour", () =>
    press(anna, "salt", T.purchase.cancel));
  if ((await card(bruno, "salt").count()) !== 0) failed.push("the cancelled purchase is still shown");

  // anna types the next purchase's name while the one before is on its way
  const box = card(anna, T.purchase.openTitle).locator("input");
  const opening = await holding(anna, "**/groups/*");
  await box.fill("jam");
  await fromProducer(anna);
  await card(anna, T.purchase.openTitle).getByRole("button", { name: T.purchase.open, exact: true }).click();
  await box.fill("figs");
  await opening();
  await card(anna, "jam").waitFor();
  const typed = await box.inputValue();
  if (typed !== "figs") failed.push("a name typed while a purchase is opened: the box has «" + typed + "»");

  await close();
  if (problems.length) failed.push(...problems);
  if (failed.length) throw new Error("typing: " + failed.join("\n"));
  return "what is typed stays";
}
