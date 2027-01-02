// The page speaks the browser's language, can be switched, and remembers the
// choice; what it has already said changes with it; and no sentence is left
// as it is in English. Run with a page of a browser that has opened the
// server's address.
async (page, words, sweeping, loader) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const { en, it } = words;
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const visit = async (locale) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale });
    context.setDefaultTimeout(30000);
    const p = await context.newPage();
    await p.goto(url);
    return p;
  };
  const speaks = async (p, T) => {
    await p.getByRole("button", { name: T.join.button }).waitFor();
    check((await p.evaluate(() => document.documentElement.lang)) === T.code, "the page does not say it is " + T.code);
  };
  // before there is an identity it is on top; afterwards it is under You, where
  // this journey does not go every time
  const choose = async (p, code) => {
    const select = p.locator("select[name=language]");
    if (await select.isVisible()) await select.selectOption(code);
    else await select.evaluate((e, code) => { e.value = code; e.dispatchEvent(new Event("change", { bubbles: true })); }, code);
  };

  // every name the rules and the server can refuse with has a sentence
  const { rules } = await sweeping(page, url, loader, en);
  const names = (await rules({ ask: "refusals" })).ok?.names ?? [];
  check(names.length > 60, "the rules do not say what they refuse with: " + names.length);
  for (const T of [en, it]) {
    const none = names.filter((name) => !T.refusals[name]);
    check(none.length === 0, "no sentence in " + T.code + " for: " + none.join(", "));
  }

  const italian = await visit("it-IT");
  await speaks(italian, it);
  // written out, so that the words the other tests take from the page are Italian
  await italian.getByRole("heading", { name: "Partecipa", exact: true }).waitFor();
  await italian.getByRole("button", { name: "Crea la tua identità", exact: true }).waitFor();
  const french = await visit("fr-FR");
  await speaks(french, en);
  await choose(french, "it");
  await speaks(french, it);
  await french.reload();
  await speaks(french, it);

  // a refusal on the page is said again in the language chosen
  await italian.getByRole("button", { name: it.join.button }).click();
  // the choices about one's identity, and then the answers about a group, one
  // question to a screen, can be read whole on a phone, in both languages
  const answers = italian.locator(".choices button");
  const cut = [];
  const whole = async () => {
    await answers.first().waitFor();
    for (const T of [en, it]) {
      await choose(italian, T.code);
      for (const width of [320, 360, 390]) {
        await italian.setViewportSize({ width, height: 844 });
        cut.push(...await answers.evaluateAll((all, at) => all
          .filter((b) => b.scrollWidth > b.clientWidth || b.getBoundingClientRect().right > innerWidth)
          .map((b) => at + " " + b.textContent), T.code + " " + width));
      }
    }
  };
  const press = (name) => italian.getByRole("button", { name, exact: true }).click();
  await whole();
  await press(it.first.here);
  await press(it.first.goOn);
  const line = (title) => italian.locator(".lines > button:visible").filter({ has: italian.locator("b").getByText(title, { exact: true }) }).click();
  await line(it.entrance.startTitle);
  await press(it.start.begin);
  await press(it.start.next);
  for (const question of [it.settings.needs, it.settings.silence, it.settings.wait]) {
    await italian.getByRole("group", { name: question, exact: true }).waitFor();
    await whole();
    await italian.getByRole("group", { name: question, exact: true }).getByRole("button").first().click();
    await press(it.start.next);
  }
  // back from the summary to where the other things are
  for (let i = 0; i < 5; i++) await press(it.start.back);
  await press(it.groups.title);
  await line(it.groups.askTitle);
  check(cut.length === 0, "cut short: " + cut.join(", "));
  await italian.locator("input[name=join-group]").fill("nessuno");
  await italian.getByRole("button", { name: it.groups.ask, exact: true }).click();
  await italian.getByRole("alert").getByText(it.refusals.notAnIdentifier).waitFor();
  await choose(italian, "en");
  await italian.getByRole("alert").getByText(en.refusals.notAnIdentifier).waitFor();

  // every sentence differs from the English one, unless it is the same word
  const alike = ["assistant.part", "fund.partFor", "identity.password", "reach.email", "supply.whoOrdered"];
  // a sentence that takes a list is given one
  const lists = { "group.twice": ["a", "b", "c"], "unproven.confirming": ["a", "b"] };
  const given = (v, some) => (typeof v === "function" ? given(v(some), some) : v);
  // what a sentence is about is a number in some, and a text in others
  const say = (v, at) => {
    if (lists[at]) return given(v, lists[at]);
    try {
      return given(v, 2);
    } catch {
      return given(v, "2");
    }
  };
  const left = [];
  const compare = (one, other, path) => {
    for (const key of Object.keys(one)) {
      const at = path ? path + "." + key : key;
      if (typeof one[key] === "object") compare(one[key], other[key], at);
      else if (say(one[key], at) === say(other[key], at) && !alike.includes(at)) left.push(at);
    }
  };
  compare(en, it, "");
  check(left.length === 0, "the same in Italian as in English: " + left.join(", "));

  for (const p of [italian, french]) await p.context().close();

  // a browser that cannot run the page is told so: not a blank page, and not a
  // page that fails at the first thing asked of it
  const unable = {
    // WebAssembly switched off
    "without WebAssembly": async (context) => context.addInitScript(() => delete window.WebAssembly),
    // older than what the rules are built with, and than the page's own script
    "too old": async (context) => {
      await context.addInitScript(() => (WebAssembly.validate = () => false));
      await context.route("**/index.js*", (route) => route.fulfill({ contentType: "text/javascript", body: "let ) = ;" }));
    },
  };
  const told = {
    "en-GB": "This browser cannot run Reactivegas",
    "it-IT": "Questo browser non può far funzionare Reactivegas",
  };
  for (const [which, make] of Object.entries(unable))
    for (const [locale, sentence] of Object.entries(told)) {
      const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale });
      context.setDefaultTimeout(30000);
      await make(context);
      const p = await context.newPage();
      await p.goto(url);
      await p.getByText(sentence).waitFor().catch(() => {
        throw new Error("a browser " + which + " is not told in " + locale);
      });
      await p.getByText("Safari 16.4").waitFor();
      check((await p.getByRole("button").count()) === 0, "a browser " + which + " is offered something to press");
      await context.close();
    }

  // WebKit now and then cannot read back what was put together in the browser:
  // the rules' answers must not depend on it
  const unread = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: "en-GB" });
  unread.setDefaultTimeout(30000);
  await unread.addInitScript(() => (Blob.prototype.text = () =>
    Promise.reject(new DOMException("The I/O read operation failed.", "NotReadableError"))));
  const reader = await unread.newPage();
  await reader.goto(url);
  await reader.getByRole("button", { name: en.join.button }).click();
  await reader.getByRole("button", { name: en.first.here, exact: true }).click();
  await reader.getByRole("button", { name: en.first.goOn, exact: true }).click();
  await reader.getByRole("heading", { name: en.groups.title, exact: true }).waitFor();
  await reader.locator(".busy").waitFor({ state: "detached" });
  const alerts = await reader.getByRole("alert").allInnerTexts();
  check(alerts.length === 0, "where nothing can be read back the page says: " + alerts.join(" "));
  await unread.close();

  // WebKit now and then stops the rules' program where the same question,
  // asked again, is answered: it is asked once more, and only for that
  const crashing = async (times, error) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: "en-GB" });
    context.setDefaultTimeout(30000);
    const p = await context.newPage();
    const warnings = [];
    p.on("console", (m) => m.type() === "warning" && warnings.push(m.text()));
    await p.goto(url);
    await p.getByRole("button", { name: en.join.button }).click();
    await p.getByRole("button", { name: en.first.file, exact: true }).click();
    await p.locator(".busy").waitFor({ state: "detached" });
    // from here on, the next question crashes
    const program = p.workers()[0];
    await program.evaluate(([times, error]) => {
      const instantiate = WebAssembly.instantiate;
      let left = times;
      self.crashed = 0;
      WebAssembly.instantiate = async (...args) => {
        const instance = await instantiate(...args);
        if (left === 0) return instance;
        left--;
        const _start = () => {
          self.crashed++;
          throw new (error === "crash" ? WebAssembly.RuntimeError : Error)("made to crash");
        };
        return { exports: { memory: instance.exports.memory, _start } };
      };
    }, [times, error]);
    for (const field of ["identity-password", "identity-again"])
      await p.locator(`input[name=${field}]`).fill("parola della nonna");
    const saved = p.waitForEvent("download", { timeout: 8000 }).then(() => true, () => false);
    await p.getByRole("button", { name: en.identity.saveFile }).click();
    await p.locator(".busy").waitFor({ state: "detached" });
    const alerts = await p.getByRole("alert").allInnerTexts();
    const answer = { saved: alerts.length === 0 && (await saved), alerts, crashed: await program.evaluate(() => self.crashed), warnings };
    await context.close();
    return answer;
  };
  const once = await crashing(1, "crash");
  check(once.saved && once.crashed === 1, "after one crash of the rules the page says: " + once.alerts.join(" "));
  check(once.warnings.length === 1 && once.warnings[0].startsWith("The rules program crashed"),
    "the crash is not told: " + once.warnings.join(" "));
  const twice = await crashing(2, "crash");
  check(twice.alerts.length === 1 && twice.crashed === 2, "after two crashes: " + twice.crashed + " tries, " + twice.alerts.join(" "));
  const other = await crashing(1, "another error");
  check(other.alerts.length === 1 && other.crashed === 1 && other.warnings.length === 0, "another error is tried again");

  // a server that fails is not a server that lies
  for (const [status, T] of [[500, en], [507, it]]) {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: T === en ? "en-GB" : "it-IT" });
    context.setDefaultTimeout(30000);
    const p = await context.newPage();
    await p.route("**/copies/**", (route) => route.fulfill({ status, contentType: "text/html", body: "<html>no</html>" }));
    await p.goto(url);
    await p.getByRole("button", { name: T.join.button }).click();
    await p.locator(".busy").waitFor({ state: "detached" });
    await p.locator(".lines > button:visible").filter({ hasText: T.join.already }).click();
    await p.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await p.locator("input[name=open-name]").fill("Anna");
    await p.locator("input[name=open-password]").fill("parola della nonna");
    await p.getByRole("button", { name: T.identity.openCopy }).click();
    await p.getByRole("alert").getByText(T.refusals.status500).waitFor().catch(async () => {
      throw new Error("a server answering " + status + " makes the page say: " + (await p.getByRole("alert").allInnerTexts()).join(" "));
    });
    await context.close();
  }
  return "the browser's language, a switch that is remembered, every sentence in both, and a browser that cannot is told";
}
