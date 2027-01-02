// What a person is told when the ground moves: a pledge changed after the
// vote, an admin who stopped counting, a proposal or a purchase that waits,
// and a group that moved to another server while another stayed. Run with a
// page of a browser that has opened the first server, the address of the
// second, what allows a group there, the command line as of a while ago, as of
// now and as of later, and the words of the page. Every place that says too little is gathered.
async (page, there, allow, past, cli, later, people, T) => {
  const problems = [], failed = [];
  const url = page.url();
  const { toGroups, settled, card, idle, press, said, visitor, person, follow, create, ask, add, admitted, join, answer, askToJoin, close, propose: putOnTheList, unshut, keep } =
    people(page.context().browser(), url, T, problems);
  const moved = new URL(there).origin;
  const address = new URL(there).host;
  const unfold = (w) => w.p.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  // go on whatever one place says, and tell them all at the end
  const must = async (what, look) => {
    try {
      await look();
    } catch (e) {
      failed.push(what + ": " + e.message.split("\n")[0]);
    }
  };
  const short = { timeout: 3000 };
  const shows = (w, title, text) => card(w, title).getByText(text).first().waitFor(short);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const none = async (locator, what) => check((await locator.count()) === 0, what + " is there");

  // A group whose second admin stops counting a minute from now: the command
  // line signs five minutes in the past, and silence is six minutes
  const quiet = "quiet-" + T.code;
  await past(quiet, "join", "--server", url);
  const made = await past(quiet, "group", "create", "--majority", "more-than-1/2", "--silence", "6m", "--wait", "6m");
  await past(quiet, "producer", "propose", "Cascina", "Cheese and jam");
  const hush = made.trim().split("\n").pop();
  const dino = await person("dino");
  await ask(dino, `${url}#group=${hush}`);
  await past(quiet, "group", "add", dino.id, "--yes");
  await past(quiet, "group", "make-admin", dino.id);

  // Anna founds two groups: Bruno is in both, and admin of the first
  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  const coffee = await create(anna);
  const coffeeId = anna.id;
  await join(anna, bruno);
  await toGroups(anna);
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await card(anna, T.group.title).waitFor();
  await putOnTheList(anna, "Cascina");
  anna.id = await anna.p.locator("code.mine").innerText();
  const oil = anna.p.url(), oilId = anna.id;
  await anna.p.locator(`input[name=group-name]`).fill("Oil");
  await press(anna, T.group.title, T.groups.sayName);
  await said(anna, T.done.groupNamed);
  await must("nothing at the top says which group this is", () =>
    anna.p.getByRole("heading", { level: 1, name: "Oil", exact: true }).first().waitFor(short));

  // on a phone the request does not fill the screen
  await follow(carla, oil);
  await askToJoin(carla);
  const asked = card(carla, T.invite.waiting);
  await must("the request fills the screen", async () => {
    await asked.getByText(T.invite.byHandSend).click();
    const height = await asked.locator("code.request").evaluate((e) => e.getBoundingClientRect().height);
    check(height < 844 / 4, "it is " + Math.round(height) + " pixels high");
  });
  carla.id = await asked.locator("code.mine").innerText();
  await add(anna, await asked.locator("code.request").textContent(), T.adding.noIntroduction);
  await admitted(carla);
  await follow(bruno, oil);
  await askToJoin(bruno);
  bruno.id = await card(bruno, T.invite.waiting).locator("code.mine").innerText();
  await add(anna, await card(bruno, T.invite.waiting).locator("code.request").textContent(), T.adding.noIntroduction);
  await admitted(bruno);

  const grant = async (admin, who) => {
    const row = card(admin, T.members.title).locator("details:has(> summary .who)").filter({ hasText: who });
    await row.locator("> summary").click();
    await row.getByRole("button", { name: T.members.grant, exact: true }).click();
    await idle(admin);
  };
  await grant(anna, bruno.id);
  await press(anna, T.proposals.title, T.proposals.approve);
  const deposit = async (admin, member, amount) => {
    await admin.p.locator("select[name=cash-member]").selectOption(member);
    await admin.p.locator("input[name=cash]").fill(amount);
    await press(admin, T.cash.title, T.cash.deposit);
  };
  await deposit(anna, carla.id, "50");

  // a proposal says whose approval it waits for
  await follow(anna, oil);
  await follow(carla, oil);
  await grant(anna, carla.id);
  await must("a proposal does not say whom it waits for", () =>
    shows(anna, T.proposals.title, T.proposals.waitsFor(1)(bruno.id.slice(0, 10))));
  await follow(bruno, oil);
  await press(bruno, T.proposals.title, T.proposals.approve);
  await follow(anna, oil);

  // a purchase: voted, then a pledge changed by who made it, and accepted again
  const open = async (w, name) => {
    await card(w, T.purchase.openTitle).locator("input[name=purchase]").fill(name);
    await press(w, T.purchase.openTitle, T.purchase.open);
  };
  const pledge = async (w, name, amount) => {
    await follow(w, oil);
    await card(w, name).locator("input[name^=pledge]").fill(amount);
    await press(w, name, T.purchase.pledge);
  };
  await open(anna, "beans");
  await pledge(carla, "beans", "20");
  await follow(anna, oil);
  await must("nothing says why the purchase cannot be cancelled", () =>
    shows(anna, "beans", T.missing.cancelWaiting));
  await press(anna, "beans", T.purchase.accept);
  await press(anna, "beans", T.purchase.ask);
  await press(anna, "beans", T.vote.yes);
  await follow(bruno, oil);
  await must("an admin is not told who pays or cancels the purchase", () =>
    shows(bruno, "beans", T.purchase.onlyOpener(oilId.slice(0, 10))));
  await press(bruno, "beans", T.vote.yes);
  await follow(anna, oil);
  await follow(carla, oil);
  await must("a member is not told what a pledge is", () => shows(carla, "beans", T.purchase.acceptedAgain(oilId.slice(0, 10))));
  await card(carla, "beans").locator("input[name^=change]").fill("23");
  await press(carla, "beans", T.purchase.changeMine);
  await follow(anna, oil);
  await must("nothing says why the purchase cannot be paid", () =>
    shows(anna, "beans", T.missing.pledgesWaiting));
  await press(anna, "beans", T.purchase.accept);
  await press(anna, "beans", T.purchase.toClose);
  await must("nothing says to wait for the bill", () => shows(anna, "beans", T.purchase.billInHand));
  await press(anna, "beans", T.purchase.allAsPledged);
  await must("closing does not say what is spent", () =>
    shows(anna, "beans", T.purchase.spentSoFar(T.amount(2300))(T.amount(0))));
  await press(anna, "beans", T.purchase.closeNow);
  await must("the answer of the payment shows no amount", () =>
    anna.p.getByRole("status").getByText(settled(2300)).waitFor(short));

  // saving the identity says the password is not kept
  check(T.done.savedToFile !== undefined, "no words");
  await must("saving to a file does not say what the copy needs", async () =>
    check(T.done.savedToFile.includes(T.identity.leaveCopy), "it does not name the button"));
  await must("who is silent is told to do what no button says", async () =>
    check(T.account.silent.includes(T.account.present), "it does not name the button"));

  // the second admin of the other group has stopped counting: a vote passes
  // on one yes, and the purchase says so
  const otto = await person("otto");
  await ask(otto, `${url}#group=${hush}`);
  await cli(quiet, "group", "add", otto.id, "--yes");
  await cli(quiet, "purchase", "open", "jam", "--from", "Cascina", "--until", "2099-12-31");
  await cli(quiet, "purchase", "ask", "jam");
  await cli(quiet, "purchase", "vote", "jam", "yes");
  await otto.p.clock.setSystemTime(Date.now() + 400000);
  await admitted(otto);
  await must("nothing says the vote passed without the silent admin", () =>
    shows(otto, "jam", T.purchase.votedWithout(dino.id.slice(0, 10))));
  // the command line says it too, in the sentence of the page in English
  await must("the command line does not say the vote passed without the silent admin", async () => {
    const shown = await later(quiet, "group", "show");
    const want = "The vote passed without " + dino.id.slice(0, 10) + ", silent for too long to count.";
    check(shown.includes(want), "it shows: " + shown.replace(/\n/g, " | "));
  });

  // the second group, of oil, moves to another server: the first stays
  const file = async (w, title, name) => {
    const [download] = await Promise.all([
      w.p.waitForEvent("download"),
      card(w, title).getByRole("button", { name, exact: true }).click(),
    ]);
    await idle(w);
    const chunks = [];
    for await (const chunk of await download.createReadStream()) chunks.push(chunk);
    return Buffer.concat(chunks);
  };
  const password = "six words for a file of mine";
  const saveIdentity = async (w) => {
    await keep(w, T.first.file);
    await w.p.locator("input[name=identity-password]").fill(password);
    await w.p.locator("input[name=identity-again]").fill(password);
    return file(w, T.identity.title, T.identity.saveFile);
  };
  const given = (name, buffer) => ({ name, mimeType: "application/json", buffer });
  const openIdentity = async (w, bytes) => {
    await card(w, T.join.already).waitFor();
    await unfold(w);
    await w.p.locator("input[name=open-file]").setInputFiles(given("identity.json", bytes));
    await w.p.locator("input[name=file-password]").fill(password);
    await press(w, T.join.already, T.identity.openFile);
  };
  // Carla's file from before her key was replaced, and one from after
  await follow(carla, oil);
  const stale = await saveIdentity(carla);
  await keep(carla, T.identity.replace);
  await press(carla, T.identity.title, T.identity.replaceNow);
  const fresh = await saveIdentity(carla);

  const move = async (admin, link, ...others) => {
    await follow(admin, link);
    await card(admin, T.group.title).locator("summary").getByText(T.moved.moveTitle).click();
    await admin.p.locator("input[name=move]").fill(moved);
    await press(admin, T.group.title, T.moved.propose);
    await press(admin, T.group.title, T.moved.confirm);
    for (const other of others) {
      await follow(other, link);
      await press(other, T.proposals.title, T.proposals.approve);
    }
  };
  await move(anna, oil, bruno, carla);
  await follow(anna, oil);
  await card(anna, T.moved.title).waitFor();
  await must("a moved group still says to share its address with newcomers", () =>
    none(card(anna, T.group.title).getByText(T.group.share), "the sentence"));
  await must("the link comes before the step it depends on", async () => {
    const step = await card(anna, T.moved.title).getByText(T.moved.takeIdentity).boundingBox();
    const link = await card(anna, T.moved.title).getByRole("link", { name: T.moved.openThere }).boundingBox();
    check(step.y < link.y, "the link is above the step");
  });
  const late = await file(anna, T.moved.title, T.moved.download);
  const annas = await saveIdentity(anna);

  // at the new server, before and after the group is started there
  await allow(oilId);
  const annaThere = await visitor("anna there", `${moved}/#group=${oilId}`);
  await openIdentity(annaThere, annas);
  await must("a group not yet on a server is said to have replaced keys", async () => {
    await card(annaThere, T.moved.notHereTitle).waitFor(short);
  });
  await unfold(annaThere);
  await annaThere.p.locator("input[name=group-file]").setInputFiles(given("group.json", late));
  await press(annaThere, T.moved.startTitle, T.moved.start);
  await said(annaThere, T.done.started);
  await follow(annaThere, `${moved}/#group=${oilId}`);
  await card(annaThere, T.account.title).waitFor();

  // the group that did not move is still where it was, and the page says so
  await must("the other group is not given its link", async () => {
    await toGroups(annaThere);
    const link = card(annaThere, T.groups.title).locator(`a[href="${new URL(url).origin}/#group=${coffeeId}"]`);
    await link.waitFor(short);
  });
  await follow(annaThere, `${moved}/#group=${coffeeId}`);
  await must("the other group, opened here, is not said to be elsewhere", async () => {
    await card(annaThere, T.moved.notHereTitle).waitFor(short);
    await card(annaThere, T.moved.notHereTitle).locator(`a[href="${new URL(url).origin}/#group=${coffeeId}"]`).waitFor(short);
    await none(annaThere.p.getByText(T.refusals.wrongKeys), "that the keys were replaced");
  });

  // an identity file from before the key was replaced
  const carlaThere = await visitor("carla there", `${moved}/#group=${oilId}`);
  await openIdentity(carlaThere, stale);
  await must("an old identity file is said to need the group started", () =>
    carlaThere.p.getByRole("alert").getByText(T.refusals.oldKeys).waitFor(short));
  const carlaAgain = await visitor("carla again", `${moved}/#group=${oilId}`);
  await openIdentity(carlaAgain, fresh);
  await must("the newer file does not open the group", () => card(carlaAgain, T.account.title).waitFor(short));

  // An identity file can name any address: only a web one becomes a link
  const forger = await person("forger");
  const named = [
    ["Fscript", "javascript:alert(document.domain)//"],
    ["Fdata", "data:text/html,<script>alert(1)</script>"],
    ["Fweb", "https://elsewhere.example"],
  ];
  await forger.p.evaluate((named) => named.forEach(([name, server], order) => {
    const id = name.padEnd(44, "A");
    localStorage.setItem("group:" + id,
      JSON.stringify({ order, entry: { server, group: id, identity: id, tag: "0".repeat(32) } }));
  }), named);
  const forged = await saveIdentity(forger);
  const reader = await visitor("reader of a forged file", url);
  await openIdentity(reader, forged);
  const links = () => reader.p.locator("a").evaluateAll((all) => all.map((a) => a.getAttribute("href")));
  const safe = async (where) => {
    const bad = (await links()).filter((href) => !/^(https?|mailto):/i.test(href));
    check(bad.length === 0, where + " links to " + bad.join(" and "));
  };
  await must("an address of a file that is no web address is a link in the list", async () => {
    const groups = card(reader, T.groups.title);
    await groups.locator(`a[href="https://elsewhere.example/#group=${"Fweb".padEnd(44, "A")}"]`).waitFor(short);
    check((await groups.locator(".who, .lines b").count()) === 3, "the three groups are not listed");
    await safe("the list of groups");
  });
  for (const [name] of named.slice(0, 2)) {
    await follow(reader, `${url}#group=${name.padEnd(44, "A")}`);
    await must("an address of a file that is no web address is a link on the group's page", async () => {
      await card(reader, T.moved.notHereTitle).waitFor(short);
      await safe("the page of " + name);
    });
  }

  if (failed.length) throw new Error(T.code + ": " + failed.length + " places\n - " + failed.join("\n - "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "what is told when the ground moves";
}
