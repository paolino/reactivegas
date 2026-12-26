// The people of the journeys, each in a browser of their own, and how one of
// them comes into a group: they ask to join it, and an admin adds them after
// seeing who asks. `problems` collects what a page should never say.
(browser, url, T, problems, { arriving = false, parted = false } = {}) => {
  const contexts = [];
  const card = (w, title) => w.p.locator("section").filter({ has: w.p.getByRole("heading", { name: title, exact: true }) });
  // For a moment after an answer the page takes no press: a click waits for it
  // by itself, and a journey presses with nothing else
  const idle = (w) => w.p.locator(".busy").waitFor({ state: "detached" });
  // What is said after a press is said to who pressed: it never names them, and
  // the page calls them "me"
  const unnamed = async (w) => {
    for (const text of await w.p.locator("[role=status], [role=alert]").allInnerTexts())
      if (/(^|[^\p{L}])me($|[^\p{L}])/u.test(text)) problems.push(w.name + " is named after a press: " + text);
  };
  const press = async (w, title, name, nth = 0) => {
    await card(w, title).getByRole("button", { name, exact: true }).nth(nth).click();
    await idle(w);
    await unnamed(w);
  };
  // Load the page again, as anybody can, to see what others did
  const again = async (w) => {
    await w.p.reload();
    await idle(w);
  };
  const said = (w, text) => w.p.getByRole("status").getByText(text).waitFor();

  // A browser that has only opened an address: it knows nobody
  const visitor = async (name, at = url) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: T.code, arriving });
    contexts.push(context);
    // The journey moves this clock forward, and a server takes no action from
    // the future: it begins a little in the past
    if (arriving) await context.clock.install({ time: Date.now() - 200000 });
    // The page shows a group in four parts, one at a time. Only the journey
    // about them goes from part to part: the others see all four together
    if (!parted) await context.addInitScript(() => {
      const all = new CSSStyleSheet();
      all.replaceSync("[data-part][hidden] { display: block !important }");
      document.adoptedStyleSheets = [all];
    });
    context.setDefaultTimeout(8000);
    const p = await context.newPage();
    // refusals the page expects show here too, and what WebKit says of the rules
    // still being fetched by a worker when a page was left or loaded again
    p.on("console", (m) =>
      m.type() === "error" && !/\/rules\.wasm due to access control checks\.$/.test(m.text()) && !/status of (401|403|404|409|410|413|422|429|502|503)/.test(m.text()) && problems.push(name + ": " + m.text()));
    // WebKit also reports here whatever was still being read when a page was
    // left or loaded again, which nobody sees
    p.on("pageerror", (e) => / due to access control checks\.$/.test(e.message) || problems.push(name + ": " + e.message));
    await p.goto(at);
    return { name, p };
  };

  // Somebody with an identity and no group yet
  const person = async (name) => {
    const { p } = await visitor(name);
    await p.getByRole("button", { name: T.join.button }).click();
    await p.getByRole("heading", { name: T.groups.title, exact: true }).waitFor();
    // the page knows at once that there is no copy of the new identity
    await p.getByText(T.identity.copyNotThere).waitFor();
    return { name, p };
  };

  // Follow a group's address: a change of its last part alone loads nothing
  const follow = async (w, link) => {
    await w.p.goto(link);
    await w.p.reload();
    await idle(w);
  };

  // Press one of the answers to one of the three questions about a group
  const choose = (within, question, name) =>
    within.getByRole("group", { name: question, exact: true }).getByRole("button", { name, exact: true }).click();

  // The answers most journeys start a group with
  const answer = async (w) => {
    await choose(w.p, T.settings.needs, T.settings.moreThanHalf);
    await choose(w.p, T.settings.silence, T.day(14));
    await choose(w.p, T.settings.wait, T.day(3));
  };

  // Create a group; the answer is its address
  const create = async (w) => {
    await answer(w);
    await press(w, T.entrance.startTitle, T.entrance.create);
    await card(w, T.group.title).waitFor();
    w.id = await w.p.locator("code.mine").innerText();
    return w.p.url();
  };

  // Ask to join the group at this address: the answer is the request, and the
  // identifier it is for is kept
  const ask = async (w, link, introducer) => {
    await follow(w, link);
    if (introducer) {
      await card(w, T.invite.invited).getByText(T.invite.recognised).click();
      await w.p.locator("select[name=introduce]").selectOption(introducer);
    }
    await press(w, T.invite.invited, T.invite.ask);
    const asked = card(w, T.invite.waiting);
    w.id = await asked.locator("code.mine").innerText();
    return asked.locator("code.request").textContent();
  };

  // Pasting a request or an identifier is folded away
  const byHand = async (admin) => {
    const fold = card(admin, T.members.title).locator("details").filter({ has: admin.p.locator("input[name=add]") });
    if (!(await fold.evaluate((d) => d.open))) await fold.locator("summary").click();
  };

  // An admin adds who sent this request, having read what it says of them
  const add = async (admin, request, shown) => {
    await byHand(admin);
    await admin.p.locator("input[name=add]").fill(request);
    await press(admin, T.members.title, T.members.add);
    await card(admin, T.members.title).getByText(shown).waitFor();
    await press(admin, T.members.title, T.adding.add);
    await said(admin, T.done.added);
  };

  // Once added, they read the group
  const admitted = async (w) => {
    await press(w, T.invite.waiting, T.group.readAgain);
    await card(w, T.members.title).waitFor();
  };

  const join = async (admin, ...others) => {
    for (const w of others) {
      await add(admin, await ask(w, admin.p.url()), T.adding.noIntroduction);
      await admitted(w);
    }
  };

  const close = async () => {
    for (const context of contexts) await context.close();
  };

  return { card, again, idle, press, said, visitor, person, follow, create, ask, byHand, add, admitted, join, choose, answer, close };
}
