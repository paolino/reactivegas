// Coming into a group by links: a member sends an invitation, who opens it
// writes a name and sends back a request, and an admin who opens that one adds
// them with a press. Everybody here sees the page as on a phone, with a share
// menu that remembers what it was given. Run with a page of a browser that has
// opened the server, and the words of the page.
async (page, people, T) => {
  const problems = [], failed = [];
  const { toGroups, unshut, card, again, idle, press, said, visitor, person, ask, answer, close } =
    people(page.context().browser(), page.url(), T, problems, { arriving: true, parted: true, opened: true });
  const must = async (what, promise) => {
    try {
      await promise();
    } catch (e) {
      failed.push(what + " (" + e.message.split("\n")[0].slice(0, 160) + ")");
    }
  };
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const short = { timeout: 4000 };
  const url = page.url().replace(/#.*/, "").replace(/\/$/, "");

  // A phone's share menu: what it is given is kept, to be read here. `menu`
  // and `clipboard` say what this phone has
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
  // The link last passed on
  const passed = async (w) => {
    await w.p.waitForFunction(() => window.shared.length > 0, null, short);
    return w.p.evaluate(() => window.shared.splice(0).pop().url);
  };
  const bar = (w) => w.p.getByRole("navigation", { name: T.parts.title, exact: true });
  const go = (w, part) => bar(w).getByRole("button", { name: new RegExp("^" + part) }).click();
  // A link tapped where the page is open already: nothing is loaded again
  const tap = async (w, link) => {
    await w.p.goto(link);
    await idle(w);
  };
  const alone = (w) => w.p.getByRole("alert").getByText(T.invite.notWhole).waitFor(short);

  // Anna has a group with a name, and in it Carla who is no admin
  const anna = await person("anna"), carla = await person("carla");
  await phone(anna);
  await phone(carla);
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await bar(anna).waitFor();
  const link = anna.p.url();
  // Carla is added the way of today, which stays folded away
  const byHand = await ask(carla, link);
  await go(anna, T.parts.group);
  anna.id = await anna.p.locator("code.mine").first().innerText();
  const fold = card(anna, T.members.title).locator("details").filter({ has: anna.p.locator("input[name=add]") });
  await must("the way of today is not folded away", () => fold.locator("summary").getByText(T.invite.byHandAdd).click(short));
  await anna.p.locator("input[name=add]").fill(byHand);
  await press(anna, T.members.title, T.members.add);
  await press(anna, T.members.title, T.adding.add);
  await said(anna, T.done.added);
  await again(carla);
  await bar(carla).waitFor();
  await anna.p.locator(`input[name=group-name]`).fill("Borgo");
  await press(anna, T.group.title, T.groups.sayName);
  await said(anna, T.done.groupNamed);

  // She invites somebody: her name goes with the link, and the page says it left
  await must("a member cannot invite somebody", async () => {
    await card(anna, T.members.title).locator("input[name=inviter-name]").fill("Anna", short);
    await press(anna, T.members.title, T.invite.somebody);
    await said(anna, T.invite.sent);
  });
  const invitation = await passed(anna);
  // A server that keeps what links say gives a short one; an older one answers
  // nothing of the kind, and the link goes as it is
  const keeps = await anna.p.evaluate(async () => {
    const answer = await fetch("links/" + "0".repeat(64));
    return (await answer.text()).includes("noLink");
  });
  const isShort = (at) => /#[1-9A-HJ-NP-Za-km-z]{16}$/.test(at);
  await must("an invitation is not as long as it should be", async () =>
    check(isShort(invitation) === keeps && (keeps || /by=Anna/.test(invitation)), "it is " + invitation.slice(0, 90)));

  // Without a share menu the link is copied, and without both it is shown
  await must("without a share menu the link is not copied and said so", async () => {
    await anna.p.evaluate(() => (window.has.menu = false));
    await press(anna, T.members.title, T.invite.somebody);
    await said(anna, T.invite.copied);
    check((await passed(anna)) === invitation, "another link was copied");
  });
  await must("a link that cannot be passed on is not shown to be selected", async () => {
    await anna.p.evaluate(() => (window.has.clipboard = false));
    await press(anna, T.members.title, T.invite.somebody);
    await said(anna, T.invite.select);
    check((await card(anna, T.members.title).locator("textarea").inputValue(short)) === invitation, "another link is shown");
  });
  await anna.p.evaluate(() => (window.has = { menu: true, clipboard: true }));

  // Bruno, who has nothing, opens it: the card says the group and who invites,
  // and nothing about identities comes first
  const bruno = await visitor("bruno", "about:blank");
  await phone(bruno);
  await bruno.p.goto("about:blank");
  await bruno.p.goto(invitation);
  const invited = card(bruno, T.invite.invitedTo("Borgo"));
  await invited.waitFor();
  await must("a short link whose server does not answer is said to be cut, or is lost", async () => {
    if (!keeps) return;
    await bruno.p.context().route("**/links/*", (route) => route.abort());
    await tap(bruno, invitation);
    await bruno.p.getByRole("alert").getByText(T.invite.unheard).waitFor(short);
    check((await bruno.p.evaluate(() => location.href)).split("#")[1] === invitation.split("#")[1], "the address is another");
    await bruno.p.context().unroute("**/links/*");
    // the request stopped above is what the browser complains of
    for (let i = problems.length; i--; ) if (/^bruno: .*(ERR_FAILED|NetworkError|Load failed)/.test(problems[i])) problems.splice(i, 1);
    // the page closed and opened again tries by itself, and so does its button
    await bruno.p.context().route("**/links/*", (route) => route.abort());
    await bruno.p.reload();
    const again = bruno.p.getByRole("button", { name: T.invite.tryAgain, exact: true });
    await again.waitFor();
    check((await bruno.p.evaluate(() => location.href)).split("#")[1] === invitation.split("#")[1], "the address is another once the page is opened again");
    await bruno.p.context().unroute("**/links/*");
    for (let i = problems.length; i--; ) if (/^bruno: .*(ERR_FAILED|NetworkError|Load failed)/.test(problems[i])) problems.splice(i, 1);
    await again.click();
    await invited.waitFor();
  });
  await must("on a line that loses two questions out of three a short link does not open", async () => {
    if (!keeps) return;
    let lost = 0;
    let seen;
    const shown = new Promise((go) => (seen = go));
    await bruno.p.context().route("**/links/*", (route) => (lost++ < 2 ? route.abort() : shown.then(() => route.continue())));
    await bruno.p.goto("about:blank");
    await bruno.p.goto(invitation, { waitUntil: "commit" });
    // while it is asked for, that is what the page says
    await bruno.p.getByRole("heading", { name: T.invite.openingTitle, exact: true }).waitFor();
    seen();
    await invited.waitFor();
    check(lost === 3, "it was asked " + lost + " times");
    await bruno.p.context().unroute("**/links/*");
    for (let i = problems.length; i--; ) if (/^bruno: .*(ERR_FAILED|NetworkError|Load failed)/.test(problems[i])) problems.splice(i, 1);
  });
  await must("an invitation does not name the group and who invites", async () => {
    await invited.getByText(T.invite.invitedBy("Anna")).waitFor(short);
    await invited.getByText(T.invite.unproven).waitFor(short);
    check((await bruno.p.getByRole("heading", { name: T.join.title, exact: true }).count()) === 0, "a card about identities comes first");
  });
  await must("who is invited is offered what is not for them", async () => {
    await card(bruno, T.invite.member).waitFor(short);
    check((await bruno.p.getByRole("heading", { name: T.moved.startTitle, exact: true }).count()) === 0, "a group from its file");
  });
  // one press makes the identity, asks, and passes the request on
  await invited.locator("input[name=your-name]").fill("Bruno");
  await invited.getByRole("button", { name: T.invite.askOne("Anna"), exact: true }).click();
  await idle(bruno);
  const request = await passed(bruno);
  await must("a request is not as long as it should be", async () => check(isShort(request) === keeps, "it is of " + request.length + " letters"));
  const waiting = card(bruno, T.invite.waitingFor("Anna"));
  await must("who asked is not told what happens now", async () => {
    await waiting.getByText(T.invite.waitingFrom("Anna")).waitFor(short);
    await said(bruno, T.invite.sent);
  });
  await must("the request cannot be sent again", async () => {
    await press(bruno, T.invite.waitingFor("Anna"), T.invite.sendAgain);
    check((await passed(bruno)) === request, "another link was sent");
  });
  const brunoId = (await waiting.locator("code.mine").innerText(short)).slice(0, 10);

  // A cut link says so, and so does one tapped where the page is open
  const cut = request.slice(0, Math.floor(request.length * 0.7));
  const dora = await person("dora");
  await must("a cut link opened in an open page is not said to be cut", async () => {
    await tap(dora, cut);
    await alone(dora);
  });
  await must("a cut link is not said to be cut", async () => {
    await dora.p.goto("about:blank");
    await dora.p.goto(cut);
    await alone(dora);
  });

  // An admin's messaging app can open the request in a window of its own,
  // which has no identity: it is not an invitation to who reads it
  const window = await visitor("window", "about:blank");
  await phone(window);
  await window.p.goto("about:blank");
  await window.p.goto(request);
  await must("a request opened where nobody is in the group looks like an invitation", async () => {
    await card(window, T.adding.who).getByText(T.invite.elsewhere).waitFor(short);
    check((await window.p.locator("input[name=your-name]").count()) === 0, "who reads it is asked to join");
    await press(window, T.adding.who, T.invite.send);
    check((await passed(window)) === request, "another link was sent on");
    await press(window, T.adding.who, T.adding.notNow);
    await window.p.locator("input[name=your-name]").waitFor(short);
  });

  // Carla is no admin: she is told so, and can send the request on
  await must("a member who is no admin is not told that only an admin adds", async () => {
    await tap(carla, request);
    await carla.p.getByText(T.invite.onlyAdmin).waitFor(short);
    await carla.p.getByText(T.invite.claims("Bruno")).waitFor(short);
    check((await carla.p.getByRole("button", { name: T.adding.add, exact: true }).count()) === 0, "she is offered to add");
    await press(carla, T.adding.who, T.invite.send);
    check((await passed(carla)) === request, "another link was sent on");
  });

  // What they wrote can be pasted too, with the words around it
  await must("a link pasted where one adds somebody is not read", async () => {
    await go(anna, T.parts.group);
    const paste = async (text) => {
      await anna.p.locator("input[name=add]").fill(text);
      await press(anna, T.members.title, T.members.add);
    };
    if (!(await anna.p.locator("input[name=add]").isVisible())) await card(anna, T.members.title).locator("summary").getByText(T.invite.byHandAdd).click(short);
    await paste("Ciao, ecco: " + invitation + ".");
    await anna.p.getByRole("alert").getByText(T.invite.notARequest).waitFor(short);
    await paste("Ciao, ecco: " + request + ".");
    await card(anna, T.adding.who).getByText(T.invite.claims("Bruno")).waitFor(short);
    await press(anna, T.adding.who, T.adding.notNow);
  });

  // Anna taps the request in the page she has open: it goes to the group part
  // and shows who asks, and adds nobody yet
  const members = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ has: anna.p.locator(".who") });
  await must("the request tapped by an admin does not show who asks", async () => {
    // what was pressed just before ends while the server is asked what the link
    // stands for, and does not take its place
    const slow = (ms) => async (route) => { await new Promise((on) => setTimeout(on, ms)); await route.continue().catch(() => {}); };
    await anna.p.route((url) => !url.pathname.includes("/links/"), slow(700));
    await anna.p.route("**/links/*", slow(2000));
    await go(anna, T.parts.purchases);
    await tap(anna, request);
    await anna.p.waitForTimeout(2100);
    await idle(anna);
    await anna.p.unrouteAll({ behavior: "wait" });
    const asks = card(anna, T.adding.who);
    await asks.getByText(T.invite.claims("Bruno")).waitFor(short);
    check((await asks.locator("code").innerText(short)).startsWith(brunoId), "not the identifier of who asks");
    check((await bar(anna).locator("[aria-current=page]").innerText()).startsWith(T.parts.group), "the group part is not in view");
    check((await members.filter({ hasText: "Bruno" }).count()) === 0, "opening the link added somebody");
    check((await bar(anna).locator("[aria-current=page]").innerText()).includes("1"), "the bar does not count who asks");
    check((await card(anna, T.members.title).locator("textarea").count()) === 0, "the link shown before is still there");
  });
  await must("one press does not add who asks, with the name of the link", async () => {
    await press(anna, T.adding.who, T.adding.add);
    await said(anna, T.done.added);
    await members.filter({ hasText: "Bruno" }).waitFor(short);
    check((await card(anna, T.adding.who).count()) === 0, "who was added is still asking");
  });
  await must("the request of who is in is not said to be done", async () => {
    await anna.p.reload();
    await idle(anna);
    await tap(anna, request);
    await card(anna, T.adding.who).getByText(T.invite.already).waitFor(short);
    check((await anna.p.getByRole("button", { name: T.adding.add, exact: true }).count()) === 0, "offered to add again");
  });

  // Bruno's page opens the group by itself
  await must("the page of who asked does not open the group by itself", async () => {
    await bruno.p.clock.runFor(25000);
    await idle(bruno);
    await bruno.p.getByRole("heading", { level: 1, name: "Borgo", exact: true }).waitFor(short);
    check((await bruno.p.getByText(T.invite.sent, { exact: true }).count()) === 0, "it still says that the request was sent");
  });
  const rows = (w) => card(w, T.members.title).locator("details:has(> summary .who)").filter({ has: w.p.locator(".who") });
  await must("who joined does not read the inviter's name", async () => {
    await go(bruno, T.parts.group);
    // by the name alone: a row also has an identifier, which can spell anything
    await rows(bruno).locator(".who", { hasText: /^Anna$/ }).first().waitFor(short);
    const read = await rows(bruno).locator(".who").allInnerTexts();
    check(read.filter((n) => n.trim() === "Anna").length === 1, "the members are called " + read.join(", "));
  });

  // The name the invitation gave the group gives way to the one it has now
  await must("who came by an invitation does not see the group's new name", async () => {
    await go(anna, T.parts.group);
    await anna.p.locator("input[name=group-name]").fill("Borgo Nuovo");
    await press(anna, T.group.title, T.groups.sayName);
    await said(anna, T.done.groupNamed);
    await again(bruno);
    await bruno.p.getByRole("heading", { level: 1, name: "Borgo Nuovo", exact: true }).waitFor(short);
    await anna.p.locator("input[name=group-name]").fill("Borgo");
    await press(anna, T.group.title, T.groups.sayName);
    await said(anna, T.done.groupNamed);
  });

  // The name he asked with, and hers, which went with her invitation, are heard
  // by the group: nobody is asked for them again
  await must("the name given on the way in is not heard by the group", async () => {
    for (const [w, name] of [[bruno, "Anna"], [anna, "Bruno"]]) {
      await again(w);
      await go(w, T.parts.group);
      await rows(w).locator(".who", { hasText: new RegExp("^" + name + "$") }).first().waitFor(short);
      check((await w.p.locator("input[name=own-name]:visible").count()) === 0, w.name + " is asked what they are called");
    }
  });

  // Another comes by the same name: the admin is told of the first before
  // adding, and then no list calls the two alike
  const same = await visitor("same", "about:blank");
  await phone(same);
  await same.p.goto(invitation);
  await same.p.locator("input[name=your-name]").fill("bruno ");
  await same.p.getByRole("button", { name: T.invite.askOne("Anna"), exact: true }).click();
  await idle(same);
  await must("two who came by one name look the same to the admin", async () => {
    await tap(anna, await passed(same));
    await card(anna, T.adding.who).getByText(T.invite.namesake("bruno")(brunoId)).waitFor(short);
    await press(anna, T.adding.who, T.adding.add);
    await said(anna, T.done.added);
    const called = (await rows(anna).locator(".who").allInnerTexts()).filter((n) => /bruno/i.test(n));
    check(called.length === 2 && called.every((n) => /^bruno \(.{6,}\)$/i.test(n)) && called[0].toLowerCase() !== called[1].toLowerCase(), "the members are " + called.join(", "));
    await go(anna, T.parts.money);
    const choice = (await anna.p.locator("select[name=cash-member] option").allInnerTexts()).filter((n) => /bruno/i.test(n));
    check(choice.length === 2 && choice[0].toLowerCase() !== choice[1].toLowerCase(), "cash is recorded for " + choice.join(", "));
    await go(anna, T.parts.group);
  });

  // A name already kept is not changed, nothing is kept for who is no member,
  // and who is in already keeps what they had
  const names = (w) => w.p.evaluate(() => JSON.parse(localStorage.getItem("names") ?? "{}"));
  const come = async (w, link) => {
    await w.p.goto("about:blank");
    await w.p.goto(link);
    await card(w, T.invite.invited).or(card(w, T.invite.invitedTo("Borgo"))).waitFor();
    await w.p.locator("input[name=your-name]").fill(w.name);
    await w.p.getByRole("button", { name: T.invite.askOne("Anna"), exact: true }).or(w.p.getByRole("button", { name: T.invite.askOne("Mallory"), exact: true })).click();
    await idle(w);
    const request = await w.p.locator("code.request").textContent();
    const fold = card(anna, T.members.title).locator("details").filter({ has: anna.p.locator("input[name=add]") });
    if (!(await fold.evaluate((d) => d.open))) await fold.locator("summary").click();
    await anna.p.locator("input[name=add]").fill(request);
    await press(anna, T.members.title, T.members.add);
    await press(anna, T.members.title, T.adding.add);
    await said(anna, T.done.added);
    await again(w);
    await bar(w).waitFor();
  };
  await go(anna, T.parts.group);
  const eve = await person("eve"), fran = await person("fran");
  await must("a name already kept is changed by an invitation", async () => {
    await eve.p.evaluate((id) => localStorage.setItem("names", JSON.stringify({ [id]: "Fornaia" })), anna.id);
    await come(eve, invitation);
    check((await names(eve))[anna.id] === "Fornaia", "Anna is now " + (await names(eve))[anna.id]);
  });
  await must("a name is kept for who is not a member", async () => {
    const nobody = "A".repeat(44);
    await come(fran, url + "/#group=" + link.split("#group=")[1].split("&")[0] + "&name=Borgo&by=Mallory&from=" + nobody + "&end=1");
    check(!(nobody in (await names(fran))), "nobody is called " + (await names(fran))[nobody]);
  });
  await must("who is a member already takes a name from an invitation", async () => {
    await tap(carla, url + "/#group=" + link.split("#group=")[1].split("&")[0] + "&name=Borgo&by=Mallory&from=" + anna.id + "&end=1");
    check((await names(carla))[anna.id] !== "Mallory", "Anna is now Mallory");
  });

  // Carla, in Borgo, chooses to be recognised by it in one group, and opens the
  // invitation to another before she asks: nothing goes with that one
  const found = async (w) => {
    await answer(w);
    await press(w, T.entrance.startTitle, T.entrance.create);
    await bar(w).waitFor();
    return w.p.url();
  };
  const gino = await person("gino"), ida = await person("ida");
  const first = await found(gino), second = await found(ida);
  await must("who one is recognised by goes with another invitation", async () => {
    const recognised = carla.p.locator("select[name=introduce]");
    const unfold = async () => {
      const line = carla.p.getByText(T.invite.recognised, { exact: true });
      await line.waitFor(short);
      if (!(await recognised.isVisible())) await line.click(short);
    };
    await tap(carla, first);
    await unfold();
    await recognised.selectOption({ index: 1 }, short);
    await tap(carla, second);
    await unfold();
    check((await recognised.inputValue(short)) === "", "it is chosen already");
    // nor with a group asked for by its identifier, once that one is closed
    await recognised.selectOption({ index: 1 }, short);
    await toGroups(carla);
    await unshut(carla, T.groups.askTitle);
    await carla.p.locator("input[name=join-group]").waitFor(short);
    check((await recognised.inputValue(short)) === "", "it is chosen already for a group asked for by its identifier");
  });

  if (failed.length) throw new Error(T.code + ": " + failed.length + " places\n - " + failed.join("\n - "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "into a group by links";
}
