// Somebody who has never seen the page, on a phone. First their identity, alone
// on the screen, kept in a file, in a copy on the server, or only in this
// browser; then a group. Where groups are given on request, the page writes the
// email and offers none until the owner says yes, and then one. The yes is for
// one identity: it is kept, the browser is emptied, and it is opened again.
// The road is said before the request, what is written in it stays, its name
// becomes the group's, and the group is started one question to a screen.
// `allow` does what the owner does, for the identifier found in the email.
// `own` is a server of this journey's own, which forgets who is in no group.
async (first, allow, T, own, shots) => {
  const phone = { width: 390, height: 844 };
  const browser = first.context().browser();
  const address = first.url();
  const password = "sette barche al molo";
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  // what is missing is gathered, and said all at once at the end
  const missing = [];
  const wanted = async (what, look) => {
    try {
      await look();
    } catch (e) {
      missing.push(what + ": " + e.message.split("\n")[0]);
    }
  };
  const gone = (locator) => locator.waitFor({ state: "hidden", timeout: 2000 });
  const seen = (locator) => locator.waitFor({ state: "visible", timeout: 2000 });
  // what can be done with one's identity is a line each, of which one is open
  const door = async (p, name) => {
    const line = p.locator(".doors > button").filter({ has: p.locator("b", { hasText: name }) });
    if ((await line.getAttribute("aria-expanded")) !== "true") await line.click();
  };
  // What can be done is one closed line, among one's groups or about oneself
  const shut = (b, title) => b.page.locator(".lines > button:visible").filter({ has: b.page.locator("b").getByText(title, { exact: true }) });
  const goTo = (b, part) => b.page.getByRole("navigation", { name: "Reactivegas", exact: true }).getByRole("button", { name: part, exact: true }).click();
  const openUp = async (b, title) => {
    await goTo(b, title === T.identity.title ? T.parts.you : T.groups.title);
    await shut(b, title).click();
    await b.heading(title).waitFor();
  };
  // The words for a password take no room until there are some, and then
  // nothing above them moves
  // a line of a list, which opens one thing alone
  const line = (b, name) => b.page.locator(".lines > button:visible").filter({ has: b.page.locator("b").getByText(name, { exact: true }) }).click();
  const noGap = async (b, under) => {
    const above = await b.page.getByText(under, { exact: true }).boundingBox();
    const field = b.page.locator("input[name=identity-password]");
    const at = await field.boundingBox();
    check(at.y - (above.y + above.height) < 60, "an empty gap of " + Math.round(at.y - above.y - above.height));
    // on the page, not on the screen, which a press may scroll
    // and a finger reaches the field
    await field.click({ timeout: 2000 });
    const lock = b.button(T.identity.saveFile).or(b.button(T.identity.leaveCopy)).first();
    const place = () => lock.evaluate((e) => e.getBoundingClientRect().top + scrollY);
    const was = await place();
    await b.press(T.identity.suggest);
    const words = b.page.locator("main code").filter({ hasText: /^\S+( \S+){5}$/ });
    await seen(words);
    // a part of a pixel is only how the browser adds the scroll to the place
    const moved = (await place()) - was;
    check(Math.abs(moved) < 1, `the suggested words moved the button under them by ${moved}`);
    // they are in the field, to be read, and one's own can still be written
    check((await field.inputValue()) === (await words.innerText()), "the field does not have the suggested words");
    check((await field.getAttribute("type")) === "text", "the suggested words cannot be read in their field");
    await field.fill("");
    await gone(words);
    await b.press(T.identity.hide);
    await seen(b.page.locator("input[name=identity-again]"));
  };
  // A browser that has nothing: a new one, or one that was emptied
  const opened = async (at = address) => {
    const context = await browser.newContext({ viewport: phone, locale: T.code });
    const page = await context.newPage();
    page.setDefaultTimeout(30000);
    await page.goto(at);
    return on(page);
  };
  const on = (page) => {
    const button = (name) => page.getByRole("button", { name, exact: true });
    const heading = (name) => page.getByRole("heading", { name, exact: true });
    const card = (title) => page.locator("section").filter({ has: heading(title) });
    return {
      page,
      button,
      heading,
      card,
      press: (name) => button(name).click(),
      unfold: (within, title) => within.locator("summary").filter({ hasText: title }).click(),
      fill: async (name, text) => page.locator(`input[name=${name}]`).fill(text),
      // the file is gone with the browser that downloaded it: it is read at once
      download: async () => {
        const [saved] = await Promise.all([page.waitForEvent("download"), button(T.identity.saveFile).click()]);
        return { name: saved.suggestedFilename(), mimeType: "application/json", buffer: require("fs").readFileSync(await saved.path()) };
      },
      // how many secrets the browser keeps: one identity is made once
      secrets: () => page.evaluate(() => Object.keys(localStorage).filter((key) => key.includes("secret:")).length),
      identifier: async () => (await card(T.letter.title).locator(":scope > code").innerText()).trim(),
      shot: (name) => shots && page.screenshot({ path: `${shots}/${name}-${T.code}.png`, fullPage: true }),
      close: () => page.context().close(),
    };
  };
  // Nothing of a group on the screen: no form, no list, no request
  const identityAlone = async (b) => {
    await b.heading(T.first.title).waitFor();
    for (const title of [T.letter.title, T.entrance.startTitle, T.groups.title, T.groups.askTitle, T.identity.title, T.moved.startTitle])
      check((await b.heading(title).count()) === 0, "beside the identity, on its first screen: " + title);
    check((await b.page.locator("main section:visible").count()) === 1, "more than one thing on the first screen");
  };
  const begin = async (b) => {
    await b.press(T.join.button);
    await identityAlone(b);
    for (const choice of [T.first.file, T.first.copy, T.first.here]) await b.button(choice).waitFor();
  };
  const keepInFile = async (b) => {
    await b.press(T.first.file);
    for (const name of ["identity-password", "identity-again"]) await b.fill(name, password);
    const file = await b.download();
    await b.page.getByRole("status").getByText(T.done.savedToFile).waitFor();
    return file;
  };
  // nothing under way: asking to join a group and asking for one are both there
  const bothThere = async (b) => {
    for (const title of [T.groups.askTitle, T.letter.title, T.moved.startTitle]) await seen(shut(b, title));
    await gone(b.page.locator("input[name=identity-password]"));
    await gone(b.button(T.moved.start));
  };
  const keepOnServer = async (b, name) => {
    await b.press(T.first.copy);
    await b.fill("identity-name", name);
    for (const field of ["identity-password", "identity-again"]) await b.fill(field, password);
    await b.press(T.identity.leaveCopy);
    await b.page.getByRole("status").getByText(T.done.copyLeft).waitFor();
  };
  const openCopy = async (b, within, name) => {
    await shut(b, T.join.already).click();
    await b.fill("open-password", password);
    await b.fill("open-name", name);
    await b.press(T.identity.openCopy);
  };
  const rules = [
    [T.settings.needs, T.settings.moreThanHalf, T.settings.needsWhy, T.settings.needsExample, T.settings.needsUnsure],
    [T.settings.silence, T.day(14), T.settings.silenceWhy, T.settings.silenceExample, T.settings.silenceUnsure],
    [T.settings.wait, T.day(3), T.settings.waitWhy, T.settings.waitExample, T.settings.waitUnsure],
  ];
  const chosen = (b) => b.page.locator('main .choices button[aria-pressed="true"]:visible');
  // One thing on the screen: one card, and at most the one question asked
  const oneQuestion = async (b, asked) => {
    check((await b.page.locator("main section:visible").count()) === 1, "more than the question on the screen");
    for (const [question] of rules)
      check((await b.page.getByRole("group", { name: question, exact: true }).count()) === (question === asked ? 1 : 0),
        "with " + (asked ?? "no rule asked") + " there is also " + question);
    check((await b.page.locator("input[name=new-group]").count()) === (asked ? 0 : 1), "the name is beside " + asked);
  };
  // From the screen that offers to start: the name, the three rules one after
  // the other, each with why and an example and a way back, and then in words
  // what was chosen
  const createGroup = async (b, { name = "", shots = false } = {}) => {
    const shot = (n) => shots && b.shot(n);
    if (!(await b.heading(T.entrance.startTitle).isVisible())) await openUp(b, T.entrance.startTitle);
    await b.page.getByText(T.start.left).waitFor();
    await b.press(T.start.begin);
    await b.page.getByText(T.start.nameAsk).waitFor();
    await b.page.getByText(T.start.nameWhy).waitFor();
    await b.page.getByText(T.start.nameExample).waitFor();
    await oneQuestion(b);
    check((await b.page.locator("input[name=new-group]").inputValue()) === name, "the name proposed is not the one written");
    await shot("08-name");
    await b.press(T.start.next);
    for (const [i, [question, answer, why, example, unsure]] of rules.entries()) {
      const group = b.page.getByRole("group", { name: question, exact: true });
      await group.waitFor();
      await oneQuestion(b, question);
      for (const text of [why, example, unsure]) await b.page.getByText(text).waitFor();
      await shot(["09-rule-agree", "10-rule-silence", "11-rule-wait"][i]);
      await wanted("the rules can change, said on the screen of " + question, async () =>
        check((await b.page.getByText(T.start.later).count()) === 0, "said there too"));
      await wanted("how it is counted, one closed line: " + question, async () => {
        const [line, help] = [[T.settings.needsShort, T.settings.needsHelp], [T.settings.silenceShort, T.settings.silenceHelp], [T.settings.waitShort, T.settings.waitHelp]][i];
        await gone(group.locator("xpath=..").getByText(line));
        await group.locator("xpath=..").locator("summary").filter({ hasText: T.settings.counted }).click({ timeout: 2000 });
        for (const text of [line, help]) await seen(b.page.getByText(text));
      });
      await b.button(T.start.back).waitFor();
      check((await chosen(b).count()) === 0, "an answer is chosen in advance: " + question);
      await b.press(T.start.next);
      await b.page.getByRole("alert").getByText(T.problem.chooseFirst).waitFor();
      await group.getByRole("button", { name: answer, exact: true }).click();
      if (i === 1) {
        // back, and forward again: what was chosen is still chosen
        await b.press(T.start.back);
        await b.page.getByRole("group", { name: rules[0][0], exact: true }).waitFor();
        check((await chosen(b).innerText()) === rules[0][1], "what was chosen is gone on the way back");
        await b.press(T.start.next);
        await group.waitFor();
        check((await chosen(b).innerText()) === answer, "what was chosen is gone on the way back");
      }
      await b.press(T.start.next);
    }
    await b.page.getByText(T.start.chosen).waitFor();
    for (const text of [
      name ? T.start.named(name) : T.start.noName,
      T.settings.aPurchaseNeeds(T.settings.threshold(true)("1/2")),
      T.settings.silentAfter(T.day(14)),
      T.settings.silentWaits(T.day(3)),
      T.start.later,
    ]) await b.page.getByText(text).waitFor();
    const said = await b.card(T.entrance.startTitle).innerText();
    await wanted("the summary in the words of the question", async () =>
      check(said.includes(T.settings.moreThanHalf.toLowerCase()) && !said.includes("1/2"), said.replace(/\n+/g, " | ")));
    const time = b.page.getByText(T.settings.electionTime("§").split("§")[0]);
    await wanted("if all the admins stop signing, one closed line", async () => {
      await gone(time);
      await b.page.locator("summary").filter({ hasText: T.settings.allStop }).click({ timeout: 2000 });
      await seen(time);
      await b.page.locator("summary").filter({ hasText: T.settings.allStop }).click();
    });
    await shot("12-summary");
    await b.press(T.entrance.create);
    await wanted("that the group exists is what is said first", () =>
      seen(b.page.getByRole("status").getByText(T.done.groupStarted)));
    await shot("13-created");
    await b.press(T.parts.group);
    await line(b, T.members.title);
    await b.heading(T.members.title).waitFor();
    if (name) await b.page.getByRole("heading", { level: 1, name, exact: true }).waitFor();
    await shot("13-group");
  };
  // Look again after the yes: the page begins by saying it came and what is left
  const afterTheYes = async (b, identifier, how = {}) => {
    await allow(identifier);
    // The page looks by itself too: on a slow machine the yes can be there before
    // the button is pressed, and the button is gone with it
    const yes = b.card(T.entrance.startTitle).getByText(T.start.yes);
    await Promise.race([b.press(T.letter.lookAgain), yes.waitFor()]);
    await yes.waitFor();
    check((await b.page.locator("main section:visible h2").first().innerText()) === T.entrance.startTitle, "the yes is not where it was asked for");
    // and among one's groups it is what waits for them
    await goTo(b, T.groups.title);
    await b.page.locator(".needs").getByText(T.start.yes).waitFor();
    if (how.shots) await b.shot("07-yes-came");
    await createGroup(b, how);
  };

  // Kept in a file
  let b = on(first);
  first.setDefaultTimeout(30000);
  await first.setViewportSize(phone);
  await b.button(T.join.button).waitFor();
  await b.shot("01-first-page");
  // The first question can be answered while the server is still being heard:
  // its answer changes nothing on the screen, and no tap is lost when it comes
  let answers;
  const slow = new Promise((done) => (answers = done));
  await first.route(/\/lists/, async (route) => {
    await slow;
    await route.continue();
  });
  await begin(b);
  await first.locator(".busy").first().waitFor();
  await first.waitForFunction(() => document.body.style.pointerEvents === "");
  await first.evaluate(() => {
    window.deaf = 0;
    new MutationObserver(() => document.body.style.pointerEvents === "none" && (window.deaf += 1)).observe(document.body, { attributes: true });
  });
  answers();
  await first.locator(".busy").first().waitFor({ state: "detached" });
  check((await first.evaluate(() => new Promise((done) => setTimeout(() => done(window.deaf), 50)))) === 0,
    "taps are refused when the server answers, with the first question on show");
  await first.unroute(/\/lists/);
  await b.shot("02-identity");
  for (const [choice, shot] of [[T.first.file, "03-identity-file"], [T.first.copy, "04-identity-copy"], [T.first.here, "05-identity-only-here"]]) {
    await b.press(choice);
    await identityAlone(b);
    await b.shot(shot);
  }
  check((await b.secrets()) === 1, "no identity, or more than one");
  // left before choosing, and come back: the same screen and the same identity
  await b.page.reload();
  await identityAlone(b);
  check((await b.secrets()) === 1, "coming back made another identity");
  await b.press(T.first.file);
  await wanted("no empty gap on the identity screen", () => noGap(b, T.first.fileWhat));
  const file = await keepInFile(b);
  await b.heading(T.groups.title).waitFor();
  check((await b.heading(T.first.title).count()) === 0, "still asked how to keep it");
  check((await shut(b, T.entrance.startTitle).count()) === 0, "a group is offered to somebody not allowed");
  // the choice is remembered
  await b.page.reload();
  await b.heading(T.groups.title).waitFor();
  check((await b.heading(T.first.title).count()) === 0, "asked again how to keep it");
  await wanted("after the identity: both ways in, a line each", () => bothThere(b));
  await b.shot("06-after-identity");
  await openUp(b, T.letter.title);
  await b.card(T.letter.title).getByText(T.letter.keepHere).waitFor();
  // The road is said before anything is written
  for (const step of T.letter.road) await b.card(T.letter.title).getByText(step).waitFor();

  // Whoever has talked with the owner already needs no email
  const shownFirst = await b.identifier();
  await b.button(T.group.copyIdentifier).waitFor();

  const told = {
    "ask-name": "GAS Lipari & friends",
    "ask-who": "Anna, for twelve families.",
    "ask-history": "Since 2009.\nWe used a notebook.",
    "ask-place": "Lipari, perché è un'isola",
    "ask-why": "Nobody can check the notebook + we lose 10% of it?",
  };
  const email = b.page.getByRole("link", { name: T.letter.write });
  for (const [name, text] of Object.entries(told)) {
    check((await email.count()) === 0, "the email is offered before " + name + " is filled in");
    await b.page.locator(`[name=${name}]`).fill(text);
  }
  // closed and opened again before the yes: what was written is still there
  await b.page.reload();
  await email.waitFor();
  await gone(b.page.locator("input[name=join-group]"));
  for (const [name, text] of Object.entries(told))
    check((await b.page.locator(`[name=${name}]`).inputValue()) === text, "what was written is gone: " + name);
  await b.shot("06-request");
  const [to, rest] = (await email.getAttribute("href")).split("?subject=");
  const [subject, body] = rest.split("&body=").map(decodeURIComponent);
  check(to === "mailto:ada@example.org", "sent to " + to);
  check(subject.includes(told["ask-name"]), "about " + subject);
  for (const text of Object.values(told))
    check(body.includes(text.replace("\n", "\r\n")), "the email lacks: " + text);
  check(body.includes(T.letter.comeBack + ":\r\n" + address + "\r\n"), "the email does not say where to come back: " + body);
  const asked = body.trim().split("\n").pop();
  check(asked === shownFirst, "the email has another identifier: " + asked);

  // Where the browser cannot copy, the text is shown to be selected
  await b.page.evaluate(() => Object.defineProperty(navigator, "clipboard", { value: undefined, configurable: true }));
  await b.press(T.letter.copy);
  await b.page.getByRole("alert").getByText(T.problem.cannotCopy).waitFor();
  const shown = await b.page.locator("textarea[name=email-text]").inputValue();
  check(shown === body.replace(/\r\n/g, "\n"), "shown to be copied: " + shown);

  // Days later the browser has nothing of them: the first page says where an
  // identity may be, and the file brings it, with nothing more to choose
  // emptied of the identity; what was written in the request goes with the
  // browser's data, so it is written again where the name is wanted
  await b.close();
  b = await opened();
  await shut(b, T.join.already).click();
  await b.card(T.join.already).getByText(T.join.elsewhere).waitFor();
  await b.page.locator("input[name=open-file]").setInputFiles(file);
  await b.fill("file-password", password);
  await b.press(T.identity.openFile);
  await openUp(b, T.letter.title);
  check((await b.heading(T.first.title).count()) === 0, "asked how to keep what came from a file");
  check((await b.identifier()) === shownFirst, "the file brings another identifier");
  await b.page.locator("[name=ask-name]").fill(told["ask-name"]);
  // The page has looked, and shown what it found, before the owner says yes
  const answered = b.page.waitForResponse((r) => r.url().includes("/new-groups/"));
  await b.press(T.letter.lookAgain);
  await answered;
  await b.button(T.letter.lookAgain).click({ trial: true });
  check((await b.heading(T.entrance.startTitle).count()) === 0, "a group is offered before the yes");
  await afterTheYes(b, shownFirst, { name: told["ask-name"], shots: true });

  // one's groups are behind the name of the group, wherever one is
  await b.page.locator("header .to-groups").click();
  await openUp(b, T.letter.title);
  check((await b.heading(T.entrance.startTitle).count()) === 0, "a second group is offered");
  check((await b.page.locator("[name=ask-name]").inputValue()) === "", "the request of the group made is offered again");
  // the first letter leaves the field where it is, and the next ones go in it
  await b.page.locator("[name=ask-name]").click();
  await b.page.keyboard.type("Another", { delay: 30 });
  check((await b.page.locator("[name=ask-name]").inputValue()) === "Another", "what is typed goes nowhere after the first letter");
  await b.close();

  // Kept in a copy on the server, before there is any group
  const name = "barche " + T.code;
  b = await opened();
  await begin(b);
  await keepOnServer(b, name);
  await openUp(b, T.letter.title);
  const theirs = await b.identifier();
  await openUp(b, T.identity.title);
  await b.card(T.identity.title).getByText(T.identity.copyThere).waitFor();
  await b.close();
  // opened again by somebody who first pressed the button once more
  b = await opened();
  await begin(b);
  await openCopy(b, b.card(T.first.title), name);
  await openUp(b, T.letter.title);
  check((await b.identifier()) === theirs, "the copy brings another identifier");
  await openUp(b, T.identity.title);
  await b.card(T.identity.title).getByText(T.identity.copyThere).waitFor();
  await openUp(b, T.letter.title);
  await afterTheYes(b, theirs);
  await b.close();

  // Only here: allowed, told what it risks, and not asked again
  b = await opened();
  await begin(b);
  await b.press(T.first.here);
  await b.page.getByText(T.first.risk).waitFor();
  await identityAlone(b);
  await b.press(T.first.goOn);
  await openUp(b, T.letter.title);
  const alone = await b.identifier();
  await b.page.reload();
  await b.heading(T.letter.title).waitFor();
  await goTo(b, T.parts.you);
  await wanted("an identity only here says so on its closed line", () =>
    seen(shut(b, T.identity.title).getByText(T.identity.onlyHereShort)));
  await openUp(b, T.identity.title);
  await door(b.page, T.first.file);
  await wanted("no empty gap in the identity card", () => noGap(b, T.first.fileWhat));
  await openUp(b, T.letter.title);
  check((await b.identifier()) === alone && (await b.secrets()) === 1, "another identity after coming back");
  await b.close();

  // A server forgets, after thirty days, who is in no group: the copy can be
  // left again, and the group created
  b = await opened(own.url);
  await begin(b);
  await keepOnServer(b, name);
  await openUp(b, T.entrance.startTitle);
  const forget = async () => {
    await own.stop();
    own.empty();
    await own.start();
  };
  await forget();
  await b.page.reload();
  await b.heading(T.entrance.startTitle).waitFor();
  await openUp(b, T.identity.title);
  await b.card(T.identity.title).getByText(T.identity.copyNotThere).waitFor();
  await door(b.page, T.first.copy);
  await b.fill("identity-name", name);
  for (const field of ["identity-password", "identity-again"]) await b.fill(field, password);
  await b.press(T.identity.leaveCopy);
  await b.card(T.identity.title).getByText(T.identity.copyThere).waitFor();
  await forget();
  await b.page.reload();
  await b.heading(T.identity.title).waitFor();
  await openUp(b, T.entrance.startTitle);
  // where anybody may start a group there is no email, and no yes to speak of
  await b.heading(T.entrance.startTitle).waitFor();
  check((await b.page.getByText(T.start.yes).count()) === 0 && (await b.heading(T.letter.title).count()) === 0, "an email is spoken of");
  await createGroup(b);
  await b.close();
  check(missing.length === 0, missing.join("; "));
  return "kept in a file, in a copy and only here; lost, opened again, allowed, created";
}
