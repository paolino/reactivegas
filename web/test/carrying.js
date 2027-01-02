// One person in several browsers: a copy on the server, a file, and a key
// replaced on one of them. Run with a page of a browser that has opened the
// server's address, where anybody can create a group.
async (page, T) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const visit = async (address) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: T.code });
    context.setDefaultTimeout(30000);
    // the four parts of a group together, as in people.js
    await context.addInitScript(() => {
      const all = new CSSStyleSheet();
      all.replaceSync("[data-part][hidden], [data-thing][hidden] { display: block !important }");
      document.adoptedStyleSheets = [all];
    });
    const p = await context.newPage();
    await p.goto(address);
    return p;
  };
  const card = (p, title) => p.locator("section").filter({ has: p.getByRole("heading", { name: title, exact: true }) });
  const idle = (p) => p.locator(".busy").waitFor({ state: "detached" });
  const press = async (p, title, name) => {
    await card(p, title).getByRole("button", { name, exact: true }).click();
    await idle(p);
  };
  const again = async (p) => {
    await p.reload();
    await idle(p);
  };
  const fill = (p, title, name, text) => card(p, title).locator(`input[name=${name}]`).fill(text);
  const mine = T.identity.title, first = T.join.already;
  // what is needed rarely is folded away
  const unfold = async (p, title = mine) => {
    await p.locator("main section:visible, main .lines:visible").first().waitFor();
    if ((title === first || title === mine) && !(await card(p, title).first().isVisible())) {
      const parts = p.getByRole("navigation", { name: "Reactivegas", exact: true });
      if (title === mine) await parts.getByRole("button", { name: T.parts.you, exact: true }).click();
      await p.locator(".lines > button:visible").filter({ hasText: title }).click();
    }
    await card(p, title).locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  };
  // what can be done with one's identity is a line each, of which one is open
  const door = async (p, name) => {
    const line = p.locator(".doors > button").filter({ has: p.locator("b", { hasText: name }) });
    if ((await line.getAttribute("aria-expanded")) !== "true") await line.click();
  };
  const said = (p, text) => p.getByRole("status").getByText(text).waitFor();
  const refused = (p, text) => p.getByRole("alert").getByText(text).waitFor();
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const open = async (p, where, name, password) => {
    await unfold(p, where);
    if (where === mine) await door(p, T.identity.replaced);
    await fill(p, where, "open-name", name);
    await fill(p, where, "open-password", password);
    await press(p, where, T.identity.openCopy);
  };
  // something the group's only member can sign, as many times as one likes
  const writes = async (p) => {
    await unfold(p, T.supply.saidGroup);
    await card(p, T.supply.saidGroup).locator("textarea").fill("Buongiorno");
    await press(p, T.supply.saidGroup, T.supply.sayIt);
  };

  // Safari forgets what a page stored: the page says so until this browser has
  // seen the key saved somewhere else
  const warned = (p) => card(p, mine).getByText(T.identity.onlyHere);
  const warns = (p, when) => warned(p).waitFor().catch(() => {
    throw new Error(when + ": the page does not say that the browser can lose the identity");
  });
  const quiet = (p, when) => warned(p).waitFor({ state: "detached" }).catch(() => {
    throw new Error(when + ": the page still says that the browser can lose the identity");
  });

  // whoever one day removes an identity from a browser removes it in one place
  const storedOnce = async (p, when) => {
    const [held, again] = await p.evaluate(() => {
      const all = Object.keys(localStorage).map((name) => name + " " + localStorage.getItem(name)).join("\n");
      const secrets = Object.keys(localStorage).filter((name) => name.startsWith("secret:")).map((name) => name.slice(7));
      return [secrets.length, secrets.filter((secret) => all.split(secret).length > 2).length];
    });
    check(held > 0 && again === 0, when + ": of " + held + " secrets, " + again + " are stored more than once");
  };

  const onlyHere = async (p) => {
    await p.getByRole("button", { name: T.first.here, exact: true }).click();
    await press(p, T.first.title, T.first.goOn);
  };
  const computer = await visit(url);
  await press(computer, T.join.title, T.join.button);
  await onlyHere(computer);
  // the line that opens the identity says it
  await computer.locator(".lines > button").filter({ hasText: mine }).getByText(T.identity.onlyHereShort).waitFor({ state: "attached" });
  await press(computer, T.entrance.startTitle, T.start.begin);
  await press(computer, T.entrance.startTitle, T.start.next);
  for (const [question, answer] of [
    [T.settings.needs, T.settings.moreThanHalf], [T.settings.silence, T.day(14)], [T.settings.wait, T.day(3)],
  ]) {
    await computer.getByRole("group", { name: question, exact: true }).getByRole("button", { name: answer, exact: true }).click();
    await press(computer, T.entrance.startTitle, T.start.next);
  }
  await press(computer, T.entrance.startTitle, T.entrance.create);
  const group = computer.url();
  const who = await computer.locator("code.mine").innerText();

  // a copy on the server, with the password the page suggests
  await door(computer, T.first.copy);
  await press(computer, mine, T.identity.suggest);
  const words = await card(computer, mine).locator("code").innerText();
  check(words.split(" ").length === 6, "suggested: " + words);
  await fill(computer, mine, "identity-name", "Anna");
  await press(computer, mine, T.identity.leaveCopy);
  await said(computer, T.done.copyLeft);
  await quiet(computer, "with a copy on the server");
  await door(computer, T.first.copy);
  check((await card(computer, mine).locator("input[name=identity-password]").inputValue()) === "", "the password stays in the page");
  // two of its words together: one alone, as "group", can be there by chance
  const kept = await computer.evaluate(() => JSON.stringify(localStorage));
  check(!kept.includes(words.split(" ").slice(0, 2).join(" ")), "the password is kept");

  // the phone
  const phone = await visit(group);
  await open(phone, first, "Anna", "another password");
  await refused(phone, T.refusals.noCopy);
  await open(phone, first, " anna", words);
  await said(phone, T.done.identityHere);
  await quiet(phone, "opened from the copy");
  await storedOnce(phone, "opened from the copy");
  await storedOnce(computer, "a copy left");
  await writes(phone);
  await said(phone, T.supply.sayDone);
  await again(computer);
  await writes(computer);
  await said(computer, T.supply.sayDone);

  // a file, saved before the key is replaced
  await door(computer, T.first.file);
  await fill(computer, mine, "identity-password", "parola della nonna");
  await fill(computer, mine, "identity-again", "parola del nonno");
  await press(computer, mine, T.identity.saveFile);
  await refused(computer, T.problem.differentPasswords);
  await fill(computer, mine, "identity-again", "parola della nonna");
  const save = async () => {
    const [saved] = await Promise.all([computer.waitForEvent("download"), press(computer, mine, T.identity.saveFile)]);
    return saved.path();
  };
  const old = await save();

  // replaced on the phone: only with the password of the copy
  await door(phone, T.identity.replace);
  await press(phone, mine, T.identity.replaceNow);
  await refused(phone, T.problem.copyNeedsKey);
  await fill(phone, mine, "identity-name", "Anna");
  await fill(phone, mine, "identity-password", words);
  await press(phone, mine, T.identity.replaceNow);
  await said(phone, T.done.keyReplaced + " " + T.done.copyHasKey);
  await quiet(phone, "the key replaced in the copy too");
  await writes(computer);
  await refused(computer, T.refusals.notProven);
  await open(computer, mine, "Anna", words);
  await said(computer, T.done.identityHere);
  await writes(computer);
  await said(computer, T.supply.sayDone);

  // the old file, a new one, a wrong password
  const tablet = await visit(url);
  // the file is chosen with the page's own words, not the browser's
  const choosing = card(tablet, first).locator("input[name=open-file]");
  await unfold(tablet, first);
  await card(tablet, first).getByText(T.identity.chooseFile, { exact: true }).waitFor();
  await card(tablet, first).getByText(T.identity.noFile, { exact: true }).waitFor();
  const own = await choosing.boundingBox();
  check(!own || own.width <= 1, "the browser's own file control shows");
  const file = async (path, password) => {
    await choosing.setInputFiles(path);
    await card(tablet, first).getByText(path.split("/").pop()).waitFor();
    await fill(tablet, first, "file-password", password);
    await press(tablet, first, T.identity.openFile);
  };
  // a file is never tried without its password: the page asks for it
  await file(old, "");
  await refused(tablet, T.problem.passwordOfFile);
  await fill(tablet, first, "open-name", "Anna");
  await press(tablet, first, T.identity.openCopy);
  await refused(tablet, T.problem.openerOfCopy);
  await file(old, "parola della nonna");
  await refused(tablet, T.refusals.oldKeys);
  await door(computer, T.first.file);
  await fill(computer, mine, "identity-password", "parola della nonna");
  await fill(computer, mine, "identity-again", "parola della nonna");
  const now = await save();
  await file(now, "parola");
  await refused(tablet, T.refusals.wrongPassword);
  await file(now, "parola della nonna");
  await said(tablet, T.done.identityHere);
  await card(tablet, T.groups.title).locator(".lines > button").first().click();
  check((await tablet.locator("code.mine").innerText()) === who, "somebody else came out of the file");

  // what the page says is chosen is what the browser holds
  const agrees = async (p, when) => {
    await unfold(p);
    await door(p, T.identity.replaced);
    const input = p.locator("input[name=open-file]");
    const held = await input.evaluate((i) => i.files[0]?.name ?? "");
    const said = await input.locator("xpath=../../span").innerText();
    check(said === (held || T.identity.noFile), when + ": the page says " + said + ", the browser holds " + (held || "nothing"));
  };
  await agrees(tablet, "after opening a file");
  // a long name stays on a narrow screen, and is forgotten with its input
  const narrow = await visit(url);
  await narrow.setViewportSize({ width: 320, height: 800 });
  await unfold(narrow, first);
  await narrow.locator("input[name=open-file]").setInputFiles({ name: "IdentitaGruppoAcquistoDellaFamigliaRossi.json", mimeType: "application/json", buffer: Buffer.from("{}") });
  await narrow.getByText("IdentitaGruppoAcquistoDellaFamigliaRossi.json").waitFor();
  const wide = await narrow.evaluate(() => document.documentElement.scrollWidth);
  check(wide <= 320, "a long file name makes the page " + wide + " wide");
  await press(narrow, T.join.title, T.join.button);
  await onlyHere(narrow);
  await agrees(narrow, "after creating an identity");

  // a copy that cannot be read is not written over
  const leave = async (p) => {
    await door(p, T.first.copy);
    await fill(p, mine, "identity-name", "Anna");
    await fill(p, mine, "identity-password", words);
    await fill(p, mine, "identity-again", words);
    await press(p, mine, T.identity.updateCopy);
  };
  let written = 0;
  computer.on("request", (r) => (written += r.method() === "POST" && r.url().endsWith("/copies") ? 1 : 0));
  const reading = /\/copies\/(?!of\/)/;
  await computer.route(reading, (r) => r.fulfill({ status: 503 }));
  await leave(computer);
  await computer.getByRole("alert").waitFor();
  check(written === 0, "a copy that was not read was written over");
  await computer.unroute(reading);

  // the phone changes the copy while the computer replaces the key: whoever
  // opens it afterwards has the new key, and the one after it
  let beaten = false;
  await computer.route("**/copies", async (r) => {
    if (!beaten) {
      beaten = true;
      await leave(phone);
      await said(phone, T.done.copyUpdated);
    }
    await r.continue();
  });
  await door(computer, T.identity.replace);
  await fill(computer, mine, "identity-name", "Anna");
  await fill(computer, mine, "identity-password", words);
  await press(computer, mine, T.identity.replaceNow);
  await said(computer, T.done.keyReplaced);
  check(beaten && (await computer.getByRole("alert").count()) === 0, "the copy lost the new key");
  const next = await visit(group);
  await open(next, first, "Anna", words);
  await said(next, T.done.identityHere);
  await door(next, T.identity.replace);
  await fill(next, mine, "identity-name", "Anna");
  await fill(next, mine, "identity-password", words);
  await press(next, mine, T.identity.replaceNow);
  await said(next, T.done.keyReplaced);
  await open(computer, mine, "Anna", words);
  await said(computer, T.done.identityHere);

  // the copy is gone when it is deleted
  await door(computer, T.first.copy);
  await press(computer, mine, T.identity.deleteCopy);
  await said(computer, T.done.copyDeleted);
  await warns(computer, "the copy deleted, and the key in no file");
  const last = await visit(url);
  await open(last, first, "Anna", words);
  await refused(last, T.refusals.noCopy);
  // the first copy, left by another browser while the key is replaced here
  await again(next);
  let left = false;
  await computer.route("**/kel", async (r) => {
    if (!left) {
      left = true;
      await door(next, T.first.copy);
      await fill(next, mine, "identity-name", "Anna");
      await fill(next, mine, "identity-password", words);
      await fill(next, mine, "identity-again", words);
      await press(next, mine, T.identity.leaveCopy);
      await said(next, T.done.copyLeft);
    }
    await r.continue();
  });
  await door(computer, T.identity.replace);
  await press(computer, mine, T.identity.replaceNow);
  await refused(computer, T.problem.copyWithoutKey);
  await warns(computer, "the new key in no copy");
  await leave(computer);
  await said(computer, T.done.copyUpdated);
  await quiet(computer, "the new key in the copy");
  await open(last, first, "Anna", words);
  await said(last, T.done.identityHere);
  // a file alone; and the browser is asked once to keep what the page stored,
  // where asking puts no question to the person
  const made = async (options) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: T.code, ...options });
    context.setDefaultTimeout(30000);
    await context.addInitScript(() => {
      const count = () => localStorage.setItem("test-persist", 1 + Number(localStorage.getItem("test-persist") || 0));
      if (navigator.storage) navigator.storage.persist = async () => (count(), false);
    });
    const p = await context.newPage();
    await p.goto(url);
    await press(p, T.join.title, T.join.button);
    await onlyHere(p);
    await p.locator(".lines > button").filter({ hasText: mine }).getByText(T.identity.onlyHereShort).waitFor({ state: "attached" });
    await unfold(p);
    await warns(p, "a new identity");
    const asked = await p.evaluate(() => [!!navigator.storage, /Firefox\//.test(navigator.userAgent), Number(localStorage.getItem("test-persist") || 0)]);
    return { p, storage: asked[0], firefox: asked[1], asked: asked[2] };
  };
  const solo = await made({});
  check(solo.asked === (solo.storage && !solo.firefox ? 1 : 0), "the browser was asked to keep the identity " + solo.asked + " times");
  const fox = await made({ userAgent: "Mozilla/5.0 (X11; Linux x86_64; rv:140.0) Gecko/20100101 Firefox/140.0" });
  check(fox.asked === 0, "where asking opens a question the page asked " + fox.asked + " times");
  const saving = async () => {
    await unfold(solo.p);
    await door(solo.p, T.first.file);
    await fill(solo.p, mine, "identity-password", "parola della nonna");
    await fill(solo.p, mine, "identity-again", "parola della nonna");
    await Promise.all([solo.p.waitForEvent("download"), press(solo.p, mine, T.identity.saveFile)]);
  };
  await saving();
  await quiet(solo.p, "saved to a file");
  await solo.p.reload();
  await card(solo.p, mine).waitFor();
  await solo.p.locator(".busy").waitFor({ state: "detached" });
  check((await warned(solo.p).count()) === 0, "the saved file is forgotten when the page is opened again");
  await unfold(solo.p);
  await door(solo.p, T.identity.replace);
  // what is read after the key was announced does not come for now
  let holding = true, announced = false;
  const held = [];
  solo.p.on("request", (r) => { if (r.method() === "POST" && r.url().endsWith("/kel")) announced = true; });
  await solo.p.route("**/copies/of/*", (route) => (holding && announced ? held.push(() => route.continue()) : route.continue()));
  await card(solo.p, mine).getByRole("button", { name: T.identity.replaceNow, exact: true }).click();
  // it is said as soon as it is so, whatever is still being read
  await said(solo.p, T.done.keyReplaced);
  check(held.length > 0, "nothing was being read any more");
  holding = false;
  for (const go of held) await go();
  await warns(solo.p, "the key replaced after the file");
  await saving();
  await quiet(solo.p, "the new key saved to a file");
  await storedOnce(solo.p, "two keys saved to a file");

  for (const p of [computer, phone, tablet, next, last, solo.p, fox.p]) await p.context().close();
  return "one identity, by the server and by a file";
}
