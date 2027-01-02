// The identity a group is asked for with, until the group is there: another one
// opened beside it, its key replaced, its yes taken back, the page closed
// before the end. `allow` and `disallow` do what the owner does; `own` is a
// server of this journey's own, which can forget who is in no group.
async (first, allow, disallow, T, own) => {
  const browser = first.context().browser();
  const address = first.url();
  const password = "sette barche al molo";
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const opened = async (at = address) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: T.code });
    const page = await context.newPage();
    page.setDefaultTimeout(30000);
    await page.goto(at);
    return page;
  };
  const button = (p, name) => p.getByRole("button", { name, exact: true });
  const heading = (p, name) => p.getByRole("heading", { name, exact: true });
  const press = (p, name) => button(p, name).click();
  const said = (p, text) => p.getByRole("status").getByText(text).waitFor();
  const refused = (p, text) => p.getByRole("alert").getByText(text).waitFor();
  const unfold = async (p, title) => {
    await p.locator("main section:visible, main .lines:visible").first().waitFor();
    if (await heading(p, title).isVisible()) return;
    const parts = p.getByRole("navigation", { name: "Reactivegas", exact: true });
    if (await parts.isVisible()) await parts.getByRole("button", { name: title === T.identity.title ? T.parts.you : T.groups.title, exact: true }).click();
    await p.locator(".lines > button:visible").filter({ has: p.locator("b").getByText(title, { exact: true }) }).click();
  };
  // what can be done with one's identity is a line each, of which one is open
  const door = async (p, name) => {
    const line = p.locator(".doors > button").filter({ has: p.locator("b", { hasText: name }) });
    if ((await line.getAttribute("aria-expanded")) !== "true") await line.click();
  };
  const identifier = async (p) => {
    await unfold(p, T.letter.title);
    return (await p.locator("section").filter({ has: heading(p, T.letter.title) }).locator(":scope > code").innerText()).trim();
  };
  // the first screen, with the identity kept in a file: the answer is the file
  const inFile = async (p) => {
    await press(p, T.join.button);
    await press(p, T.first.file);
    return saveFile(p);
  };
  const saveFile = async (p) => {
    for (const name of ["identity-password", "identity-again"]) await p.locator(`input[name=${name}]`).fill(password);
    const [saved] = await Promise.all([p.waitForEvent("download"), press(p, T.identity.saveFile)]);
    return { name: saved.suggestedFilename(), mimeType: "application/json", buffer: require("fs").readFileSync(await saved.path()) };
  };
  const onlyHere = async (p) => {
    await press(p, T.join.button);
    await press(p, T.first.here);
    await press(p, T.first.goOn);
  };
  const openFile = async (p, file) => {
    const known = await p.getByRole("navigation", { name: "Reactivegas", exact: true }).isVisible();
    await unfold(p, known ? T.identity.title : T.join.already);
    if (known) await door(p, T.identity.replaced);
    await p.locator("input[name=open-file]").setInputFiles(file);
    await p.locator("input[name=file-password]").fill(password);
    await press(p, T.identity.openFile);
    await p.locator(".busy").waitFor({ state: "detached" });
  };
  const rules = [[T.settings.needs, T.settings.moreThanHalf], [T.settings.silence, T.day(14)], [T.settings.wait, T.day(3)]];
  const answer = async (p, [question, chosen]) => {
    await p.getByRole("group", { name: question, exact: true }).getByRole("button", { name: chosen, exact: true }).click();
    await press(p, T.start.next);
  };
  const toTheEnd = async (p, name) => {
    // among one's groups, starting one more is a line
    await unfold(p, T.entrance.startTitle);
    await press(p, T.start.begin);
    if (name) await p.locator("input[name=new-group]").fill(name);
    await press(p, T.start.next);
    for (const rule of rules) await answer(p, rule);
    await p.getByText(T.start.chosen).waitFor();
  };
  const create = async (p, name) => {
    await toTheEnd(p, name);
    await press(p, T.entrance.create);
    await said(p, T.done.groupStarted);
  };
  // the yes is said where it was asked for, and on the list of one's groups:
  // coming back to the list the page looks for it by itself, or it is asked to
  const came = async (p) => {
    const told = p.locator("section, .needs").getByText(T.start.yes).locator("visible=true").first();
    const parts = p.getByRole("navigation", { name: "Reactivegas", exact: true });
    if (!(await told.isVisible()) && !(await button(p, T.letter.lookAgain).isVisible())) await parts.getByRole("button", { name: T.groups.title, exact: true }).click();
    const line = p.locator(".lines > button:visible").filter({ has: p.locator("b").getByText(T.letter.title, { exact: true }) });
    // the answer takes its time on a slow machine: asked again until it is there
    const there = () => told.waitFor({ timeout: 1500 }).then(() => true, () => false);
    for (let i = 0; i < 20 && !(await there()); i++)
      for (const one of [button(p, T.letter.lookAgain), line]) await one.click({ timeout: 400 }).catch(() => {});
    await told.waitFor().catch(async (why) => {
      throw new Error(why.message + "\nthe page: " + p.url() + "\n" + (await p.locator("body").innerText()));
    });
  };
  const yes = async (p, who) => {
    await allow(who);
    await came(p);
    // where it is said on the list, its line opens it
    if (!(await button(p, T.start.begin).isVisible())) await unfold(p, T.entrance.startTitle);
  };

  // Another identity is opened beside the one that was asked with and allowed:
  // the yes is still found, and what was written with it
  const laptop = await opened();
  const other = await inFile(laptop);
  await unfold(laptop, T.letter.title);
  const theirs = await identifier(laptop);
  const phone = await opened();
  await onlyHere(phone);
  await unfold(phone, T.letter.title);
  const mine = await identifier(phone);
  check(mine !== theirs, "two browsers made one identity");
  await phone.locator("[name=ask-name]").fill("GAS Porto");
  await openFile(phone, other);
  check((await identifier(phone)) === mine, "the identity asked with gave its place to the one opened");
  // a file saved now has both
  await unfold(phone, T.identity.title);
  await door(phone, T.first.file);
  const both = await opened();
  await openFile(both, await saveFile(phone));
  check((await identifier(both)) === mine, "the file brings another identity than the one in use");
  // the yes may come for either
  await allow(theirs);
  await came(phone);
  await came(both);
  await both.context().close();
  await disallow(theirs);
  // what is typed in another tab leaves the request as it is
  const tab = await phone.context().newPage();
  tab.setDefaultTimeout(30000);
  await tab.goto(address);
  await tab.evaluate(() => (window.kept = localStorage.getItem("letter")));
  await unfold(tab, T.groups.askTitle);
  await tab.locator("input[name=join-group]").fill("a group");
  check(await tab.evaluate(() => window.kept === localStorage.getItem("letter") && window.kept.includes("GAS Porto")),
    "typing elsewhere changed the request kept");
  await tab.close();
  // the page looks when it opens, and is answered no before the yes is given:
  // that answer comes late, after the one that says yes, and takes nothing back
  let asked = 0, late;
  const held = new Promise((done) => (late = done));
  await phone.route("**/new-groups/*", async (route) => {
    if (++asked !== 2) return route.continue();
    const answer = await route.fetch();
    late(() => route.fulfill({ response: answer }));
  });
  await phone.reload();
  await phone.locator(".needs, main section").first().waitFor();
  const answerLate = await held;
  await yes(phone, mine);
  await answerLate();
  await phone.waitForTimeout(1000);
  check(await phone.getByText(T.start.yes).locator("visible=true").first().isVisible(), "an older answer took the yes back");
  await phone.unroute("**/new-groups/*");

  // What was answered is there after the page was closed, and Back works
  await press(phone, T.start.begin);
  check((await phone.locator("input[name=new-group]").inputValue()) === "GAS Porto", "the name written is not proposed");
  await phone.locator("input[name=new-group]").fill("GAS Molo");
  await press(phone, T.start.next);
  await answer(phone, rules[0]);
  await phone.getByRole("group", { name: rules[1][0], exact: true }).waitFor();
  await phone.reload();
  await phone.getByRole("group", { name: rules[1][0], exact: true }).waitFor();
  await press(phone, T.start.back);
  check((await phone.locator('.choices button[aria-pressed="true"]:visible').innerText()) === rules[0][1], "the answer is gone after a reload");
  await press(phone, T.start.next);
  await answer(phone, rules[1]);
  await answer(phone, rules[2]);
  await phone.getByText(T.start.named("GAS Molo")).waitFor();

  // The yes is taken back at the last moment: no group, and the same identity,
  // which can be allowed again
  await disallow(mine);
  await press(phone, T.entrance.create);
  await refused(phone, T.refusals.notAllowed);
  await phone.reload();
  await phone.locator("main").getByText(T.letter.title, { exact: true }).locator("visible=true").first().waitFor();
  check((await identifier(phone)) === mine, "a yes taken back made another identity");
  await allow(mine);
  await press(phone, T.letter.lookAgain);
  await phone.getByText(T.start.chosen).waitFor();

  // The page is closed as the group is made, before the answer: the group is
  // there, and what was written for it is not offered for another
  let taken;
  const made = new Promise((done) => (taken = done));
  await phone.route("**/actions", async (route) => {
    await route.fetch();
    taken();
  });
  await press(phone, T.entrance.create);
  await made;
  await phone.goto("about:blank");
  await phone.unroute("**/actions");
  await phone.goto(address);
  await said(phone, T.done.groupThere);
  await said(phone, T.done.groupUnnamed);
  await phone.reload();
  await phone.locator("main section").first().waitFor();
  for (const field of await phone.locator("[name=ask-name]").all())
    check((await field.inputValue()) === "", "the request answered is offered again");
  await phone.context().close();
  await laptop.context().close();

  // A creation that never reached the server made no group: the identity and
  // its yes are found from a file, and are still there if the yes is taken back
  const far = await opened();
  const kept = await inFile(far);
  await unfold(far, T.letter.title);
  const same = await identifier(far);
  await yes(far, same);
  await toTheEnd(far, "GAS Faro");
  await far.route("**/actions", (route) => route.abort());
  await press(far, T.entrance.create);
  await far.getByRole("alert").first().waitFor();
  await far.unroute("**/actions");
  // the group may be there: the list comes first, and the answers stay
  await far.reload();
  await unfold(far, T.entrance.startTitle);
  const again = async () => {
    await press(far, T.start.begin);
    for (let i = 0; i < 4; i++) await press(far, T.start.next);
    await far.getByText(T.start.named("GAS Faro")).waitFor();
  };
  await again();
  const near = await opened();
  await openFile(near, kept);
  await near.locator(".needs").getByText(T.start.yes).waitFor();
  await near.context().close();
  await disallow(same);
  await press(far, T.entrance.create);
  await refused(far, T.refusals.notAllowed);
  await far.reload();
  await unfold(far, T.letter.title);
  check((await identifier(far)) === same, "a creation that never arrived made another identity");
  await allow(same);
  await press(far, T.letter.lookAgain);
  await far.getByText(T.start.named("GAS Faro")).or(button(far, T.start.begin)).waitFor();
  if (await button(far, T.start.begin).count()) await again();
  await press(far, T.entrance.create);
  await said(far, T.done.groupStarted);
  await far.context().close();

  // A copy on the server says too that the key was replaced
  const copied = await opened(own.url);
  await onlyHere(copied);
  await unfold(copied, T.identity.title);
  const opener = async (p, fields) => {
    for (const [name, text] of Object.entries(fields)) await p.locator(`input[name=${name}]`).fill(text);
  };
  const locked = { "identity-name": "molo " + T.code, "identity-password": password, "identity-again": password };
  await door(copied, T.first.copy);
  await opener(copied, locked);
  await press(copied, T.identity.leaveCopy);
  await said(copied, T.done.copyLeft);
  await door(copied, T.identity.replace);
  await opener(copied, { "identity-name": locked["identity-name"], "identity-password": password });
  await press(copied, T.identity.replaceNow);
  await said(copied, T.done.keyReplaced);
  await copied.context().close();
  const fromCopy = await opened(own.url);
  await unfold(fromCopy, T.join.already);
  await opener(fromCopy, { "open-name": locked["identity-name"], "open-password": password });
  await press(fromCopy, T.identity.openCopy);
  await fromCopy.locator("main .lines b").getByText(T.entrance.startTitle, { exact: true }).waitFor();
  check(await fromCopy.evaluate(() => {
    const read = (key) => JSON.parse(localStorage.getItem(key) || "null");
    return (read("founders-moved") || []).includes(read("founder").identity);
  }), "the copy does not say that the key was replaced");
  await fromCopy.context().close();

  // A key replaced before there is a group: what a lost file has opens nothing
  // of the group founded afterwards, also where the server forgot meanwhile
  // that it was replaced. With the key as it was, the same file opens it
  const lostFile = async (at, between, { replaced = true } = {}) => {
    const p = await opened(at);
    const file = await inFile(p);
    await p.locator("main .lines b").getByText(T.groups.askTitle, { exact: true }).waitFor();
    if (replaced) {
      await unfold(p, T.identity.title);
      await door(p, T.identity.replace);
      await press(p, T.identity.replaceNow);
      await said(p, T.done.keyReplaced);
    }
    await between(p);
    await create(p, "GAS Lanterna");
    const group = new URL(p.url()).hash.replace("#group=", "").split("&")[0];
    await p.reload();
    await heading(p, "GAS Lanterna").waitFor();
    await p.context().close();
    // whoever has the file writes the group by hand in their browser
    const thief = await opened(at);
    await openFile(thief, file);
    await thief.evaluate(({ group }) => {
      const prefix = Object.keys(localStorage).find((k) => k.includes("secret:")).split("secret:")[0];
      const { server, identity, tag } = JSON.parse(localStorage.getItem(prefix + "founder") || "{}");
      if (identity === group)
        localStorage.setItem(prefix + "group:" + group, JSON.stringify({ order: 1, entry: { server, group, identity, tag, pending: null } }));
    }, { group });
    await thief.goto("about:blank");
    await thief.goto(at.replace(/\/$/, "") + "/#group=" + group);
    if (replaced) {
      await thief.getByText(T.moved.keyReplaced).waitFor();
      check((await heading(thief, "GAS Lanterna").count()) === 0, "a lost file opens the group");
    } else await heading(thief, "GAS Lanterna").waitFor();
    await thief.context().close();
  };
  await lostFile(address, async (p) => {
    await unfold(p, T.letter.title);
    await yes(p, await identifier(p));
  });
  await lostFile(own.url, async (p) => {
    await own.stop();
    own.empty();
    await own.start();
    await p.reload();
    await unfold(p, T.entrance.startTitle);
  });

  await lostFile(own.url, (p) => unfold(p, T.entrance.startTitle), { replaced: false });

  // The file of the first screen, opened once its group is there: it founds the
  // next one, and does not find the first again
  const here = await opened(own.url);
  const early = await inFile(here);
  await unfold(here, T.entrance.startTitle);
  await create(here, "GAS Uno");
  await here.context().close();
  const there = await opened(own.url);
  await openFile(there, early);
  await unfold(there, T.entrance.startTitle);
  await create(there, "GAS Due");
  await heading(there, "GAS Due").waitFor();
  await there.context().close();

  // A group whose answer never came, set aside for another identity and then
  // opened: from there on it is one of theirs like any other
  const mute = await opened(own.url);
  await onlyHere(mute);
  await unfold(mute, T.entrance.startTitle);
  await toTheEnd(mute, "GAS Muto");
  let gone;
  const arrived = new Promise((done) => (gone = done));
  await mute.route("**/actions", async (route) => {
    await route.fetch();
    gone();
  });
  await press(mute, T.entrance.create);
  await arrived;
  const muted = await mute.evaluate(() => {
    const prefix = Object.keys(localStorage).find((k) => k.includes("secret:")).split("secret:")[0];
    const founder = JSON.parse(localStorage.getItem(prefix + "founder"));
    localStorage.setItem(prefix + "founders", JSON.stringify([founder]));
    localStorage.setItem(prefix + "founder", "");
    return { key: prefix + "group:" + founder.identity, group: founder.identity };
  });
  const pending = () => mute.evaluate((key) => JSON.parse(localStorage.getItem(key)).entry.pending, muted.key);
  check((await pending()) !== null, "a group not heard of is written as one that is there");
  await mute.goto("about:blank");
  await mute.unroute("**/actions");
  await mute.goto(own.url.replace(/\/$/, "") + "/#group=" + muted.group);
  // its name was to be sent next, and never was
  await heading(mute, T.members.title).or(button(mute, T.parts.group)).first().waitFor();
  await mute.locator(".busy").first().waitFor({ state: "detached" });
  check((await pending()) === null, "a group opened is still written as not heard of");
  await mute.context().close();
  return "another beside it, its key replaced, its yes taken back, the page closed: one identity, one group";
}
