// The people of the journeys, each in a browser of their own, and how one of
// them comes into a group: they ask to join it, and an admin adds them after
// seeing who asks. `problems` collects what a page should never say.
(browser, url, T, problems, { arriving = false, parted = false, opened = false, lasting = false } = {}) => {
  const contexts = [];
  // who has asked is told first what is left to do, and then that they wait
  const named = (title) => (title === T.invite.waiting ? new RegExp("^(" + T.invite.waiting + "|" + T.invite.oneStep + ")$") : title);
  const card = (w, title) => w.p.locator("section").filter({ has: w.p.getByRole("heading", { name: named(title), exact: true }) });
  // A group is on show: this card of it, or the bar where one part shows at a time
  const there = (w, title) => (parted ? w.p.getByRole("navigation", { name: T.parts.title }) : card(w, title));
  // For a moment after an answer the page takes no press: a click waits for it
  // by itself, and a journey presses with nothing else
  const idle = async (w) => {
    await w.p.locator(".busy").waitFor({ state: "detached" });
    // one thing at a time, and never none: no press leaves an empty page
    if (parted && !opened && (await w.p.evaluate(() => {
      const seen = (what) => [...document.querySelectorAll(what)].some((e) => e.getClientRects().length > 0);
      return seen("nav") && !seen("main section, main .lines");
    }))) problems.push(w.name + " is left on an empty page, under " + (await w.p.locator("header").innerText()));
  };
  // What is said after a press is said to who pressed: it never names them, and
  // it calls them "you", so the name kept for them is never seen
  const unnamed = async (w) => {
    for (const text of await w.p.locator("[role=status], [role=alert]").allInnerTexts())
      if (/(^|[^\p{L}\p{N}_-])me($|[^\p{L}\p{N}_-])/u.test(text)) problems.push(w.name + " is named after a press: " + text);
  };
  const press = async (w, title, name, nth = 0, asIs = false) => {
    // a purchase is from a producer, chosen here unless the journey did
    if (!asIs && title === T.purchase.openTitle && name === T.purchase.open) {
      await fromProducer(w);
      await openIt(w);
    } else {
      await unshut(w, title);
      await card(w, title).getByRole("button", { name, exact: true }).nth(nth).click();
      // from a request, the same two questions come after its button
      if (name === T.supply.openForIt) await sayDays(w, "request/" + title);
    }
    await idle(w);
    await unnamed(w);
  };
  // Choose the first producer on the list for the purchase about to be opened
  const fromProducer = async (w) => {
    const choice = w.p.locator("select[name=purchase-producer]");
    if ((await choice.inputValue()) === "") await choice.selectOption({ index: 1 });
  };
  // A purchase is opened with three questions, one after the other: what it is
  // of, until when one orders, and when the goods arrive
  const asks = (w, thing) => w.p.locator(`[data-thing=${JSON.stringify(thing)}]`);
  const sayDays = async (w, from, { last = T.days.within(7), arrival = T.days.notKnown, sign = true } = {}) => {
    const until = asks(w, from + "/until"), arrives = asks(w, from + "/until/arrives");
    await until.getByRole("button", { name: last, exact: true }).click();
    await until.getByRole("button", { name: T.start.next, exact: true }).click();
    await arrives.getByRole("button", { name: arrival, exact: true }).click();
    if (sign) await arrives.getByRole("button", { name: T.purchase.open, exact: true }).click();
  };
  const openIt = async (w, days) => {
    // the questions after it stand inside it
    await asks(w, "open").getByRole("button", { name: T.start.next, exact: true }).first().click();
    await sayDays(w, "open", days);
  };
  // Open the group anew, as anybody can, to see what others did: read again
  // where it is, the page would show what was open
  const again = async (w) => {
    await w.p.evaluate(() => history.replaceState(null, "", location.href.replace(/&view=[^&]*/, "")));
    await w.p.reload();
    await idle(w);
  };
  // what the page says to a press; where it does not, what it shows instead
  const said = (w, text, limit = 30000) => w.p.getByRole("status").getByText(text).waitFor({ timeout: limit }).catch(async (e) => {
    throw new Error(`${e.message}\nthe page: ${w.p.url()}\n${await w.p.locator("body").innerText()}`);
  });

  // A message about money names somebody: these words, whoever it is
  const somebody = (words) => new RegExp(words("|").split("|").map((s) => s.replace(/[.*+?^${}()|[\]\\]/g, "\\$&")).join(".+"));

  // A browser that has only opened an address: it knows nobody
  const visitor = async (name, at = url) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: T.code, arriving, lasting });
    contexts.push(context);
    // Where some journeys take the group: a server that says which key it has
    await context.route("https://gas.example.org/server", async (route) => route.fulfill({
      headers: { "access-control-allow-origin": "*" }, contentType: "application/json",
      body: await (await fetch(new URL("/server", url))).text(),
    }));
    // The journey moves this clock forward, and a server takes no action from
    // the future: it begins a little in the past
    if (arriving) await context.clock.install({ time: Date.now() - 200000 });
    // The page shows a group in five parts, one at a time, and of a part its
    // list or the one thing that was opened. The journeys about them go as a
    // person does; `opened` ones go from part to part, with everything in a
    // part open; the others see all of the group together
    const together = parted ? (opened ? "[data-thing][hidden]" : "") : "[data-part][hidden], [data-thing][hidden]";
    if (together) await context.addInitScript((together) => {
      const all = new CSSStyleSheet();
      all.replaceSync(together + " { display: block !important }");
      document.adoptedStyleSheets = [all];
    }, together);
    context.setDefaultTimeout(30000);
    const p = await context.newPage();
    // refusals the page expects show here too, and what WebKit says of the rules
    // still being fetched by a worker when a page was left or loaded again
    p.on("console", (m) =>
      m.type() === "error" && !/\/rules\.wasm(\?release=\w+)? due to access control checks\.$/.test(m.text()) && !/status of (401|403|404|409|410|413|422|429|502|503)/.test(m.text()) && problems.push(name + ": " + m.text()));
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
    await onlyHere(p);
    await p.getByRole("heading", { name: T.groups.title, exact: true }).waitFor();
    // the page knows at once that there is no copy of the new identity, which
    // stands in a card still shut
    await p.getByText(T.identity.copyNotThere).waitFor({ state: "attached" });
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

  // Outside a group what can be done is a line each, among one's groups or in
  // the part about oneself: it is opened where it is
  const home = (w) => w.p.getByRole("navigation", { name: "Reactivegas", exact: true });
  const ofHome = [T.identity.title, T.groups.askTitle, T.letter.title, T.entrance.startTitle, T.moved.startTitle];
  const unshut = async (w, title = T.identity.title) => {
    if (!ofHome.includes(title)) return;
    await w.p.locator("main section:visible, main .lines:visible").first().waitFor();
    if ((await card(w, title).first().isVisible()) || !(await home(w).isVisible())) return;
    await home(w).getByRole("button", { name: title === T.identity.title ? T.parts.you : T.groups.title, exact: true }).click();
    if (!(await card(w, title).first().isVisible())) await w.p.locator(".lines > button:visible").filter({ has: w.p.locator("b").getByText(title, { exact: true }) }).click();
  };
  // From anywhere to one's groups, by the one way there is: the top of the page
  const toGroups = async (w) => {
    await w.p.locator("header .to-groups").click();
    await idle(w);
  };
  // The line of a group among one's groups, the first where no name is given
  const groupLine = (w, name = "") => card(w, T.groups.title).locator(".lines > button").filter({ hasText: name }).first();
  const openGroup = async (w, name) => {
    await groupLine(w, name).click();
    await idle(w);
  };

  // What can be done with one's identity is a line each, of which one is open.
  // This one: a name and a password, a file, a lost device, one from elsewhere
  const door = async (p, name) => {
    const line = p.locator(".doors > button").filter({ has: p.locator("b", { hasText: name }) });
    if ((await line.getAttribute("aria-expanded")) !== "true") await line.click();
  };
  const keep = async (w, name) => {
    await unshut(w);
    await door(w.p, name);
  };

  // Press a line of a list, which opens one thing alone
  const line = async (w, name) => {
    await w.p.locator(".lines > button:visible").filter({ has: w.p.locator("b").getByText(name, { exact: true }) }).click();
    await idle(w);
  };
  // And back to the list by the button above
  const back = async (w) => {
    await w.p.locator("header .back").click();
    await idle(w);
  };

  // The first screen of a new identity, passed with it kept only here
  const onlyHere = async (p) => {
    await p.getByRole("button", { name: T.first.here, exact: true }).click();
    await p.getByRole("button", { name: T.first.goOn, exact: true }).click();
  };

  // Start a group as far as the summary: the name, then the three rules, one to
  // a screen, with the answers most journeys give. `at` looks at each rule's
  // screen before it is answered
  const answer = async (w, { name, needs = T.settings.moreThanHalf, silence = T.day(14), wait = T.day(3), at } = {}) => {
    await press(w, T.entrance.startTitle, T.start.begin);
    if (name) await w.p.locator("input[name=new-group]").fill(name);
    await press(w, T.entrance.startTitle, T.start.next);
    for (const [question, chosen] of [[T.settings.needs, needs], [T.settings.silence, silence], [T.settings.wait, wait]]) {
      if (at) await at(w, question);
      await choose(w.p, question, chosen);
      await press(w, T.entrance.startTitle, T.start.next);
    }
  };

  // A new group starts with the newest rules: from here on this browser makes
  // one as an earlier page did
  const onRules = (w, rules) =>
    w.p.evaluate((rules) => {
      const post = Worker.prototype.postMessage;
      Worker.prototype.postMessage = function (question, ...more) {
        return post.call(this, typeof question === "string" ? question.replace(/"rules":\d+/g, `"rules":${rules}`) : question, ...more);
      };
    }, rules);

  // Write a producer down. Under the older rules it is proposed: alone in the
  // group, one's own yes puts it on the list
  const propose = async (w, name, about = "") => {
    if ((await w.p.locator("input[name=producer]").count()) === 0) {
      await w.p.locator("input[name=producer-name]").fill(name);
      await w.p.locator("textarea[name=producer-about]").fill(about);
      return press(w, T.opinions.write, T.opinions.writeIt);
    }
    await w.p.locator("input[name=producer]").fill(name);
    await w.p.locator("textarea[name=producer-about]").fill(about);
    await press(w, T.supply.propose, T.supply.proposeIt);
  };

  // Create a group; the answer is its address. It buys from a producer already,
  // unless the journey is about that
  const create = async (w, { producer = "Cascina", at, name } = {}) => {
    await answer(w, { at, name });
    await press(w, T.entrance.startTitle, T.entrance.create);
    await there(w, T.group.title).waitFor();
    w.id = await w.p.locator("code.mine").innerText();
    if (producer) await propose(w, producer);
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
    await askToJoin(w);
    const asked = card(w, T.invite.waiting);
    w.id = await asked.locator("code.mine").innerText();
    return asked.locator("code.request").textContent();
  };

  // Press to ask, going without a name: that is asked for once
  const askToJoin = async (w) => {
    await press(w, T.invite.invited, T.invite.ask);
    if (await w.p.getByRole("alert").getByText(T.invite.noName).count()) await press(w, T.invite.invited, T.invite.ask);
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

  // Once added, they read the group: a page that has heard already has no button for it any more
  const admitted = async (w) => {
    await press(w, T.invite.waiting, T.group.readAgain).catch(() => {});
    await there(w, T.members.title).waitFor();
  };

  const join = async (admin, ...others) => {
    for (const w of others) {
      await add(admin, await ask(w, admin.p.url()), T.adding.noIntroduction);
      await admitted(w);
    }
  };

  // The only admin makes a member another one
  const promote = async (admin, w) => {
    const row = card(admin, T.members.title).locator("details:has(> summary .who)").filter({ has: admin.p.locator("code", { hasText: w.id }) });
    await row.locator("> summary").click();
    await row.getByRole("button", { name: T.members.grant, exact: true }).click();
    await idle(admin);
    await press(admin, T.proposals.title, T.proposals.approve);
  };

  const close = async () => {
    for (const context of contexts) await context.close();
  };

  // Close a purchase: everything came as pledged, but for the figures given by
  // the member's identifier
  const settle = async (w, title, parts = {}) => {
    await press(w, title, T.purchase.toClose);
    await press(w, title, T.purchase.allAsPledged);
    for (const [who, amount] of Object.entries(parts))
      await card(w, title).locator(`input[name="part-${title}-${who}"]`).fill(amount);
    await press(w, title, T.purchase.closeNow);
  };
  // and what is answered: what was paid, and what went back
  const settled = (paid, back = 0) => T.done.closed(T.amount(paid))(T.amount(back));

  return { onRules, settle, settled, promote, fromProducer, openIt, sayDays, propose, card, again, idle, press, said, visitor, person, follow, create, ask, askToJoin, byHand, add, admitted, join, choose, answer, unshut, toGroups, groupLine, openGroup, keep, door, line, back, onlyHere, close, somebody };
}
