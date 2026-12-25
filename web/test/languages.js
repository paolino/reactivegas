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
    context.setDefaultTimeout(8000);
    const p = await context.newPage();
    await p.goto(url);
    return p;
  };
  const speaks = async (p, T) => {
    await p.getByRole("button", { name: T.join.button }).waitFor();
    check((await p.evaluate(() => document.documentElement.lang)) === T.code, "the page does not say it is " + T.code);
  };
  const choose = (p, code) => p.locator("select[name=language]").selectOption(code);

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
  await italian.getByRole("button", { name: "Crea la mia identità", exact: true }).waitFor();
  const french = await visit("fr-FR");
  await speaks(french, en);
  await choose(french, "it");
  await speaks(french, it);
  await french.reload();
  await speaks(french, it);

  // a refusal on the page is said again in the language chosen
  await italian.getByRole("button", { name: it.join.button }).click();
  // the chosen voting rule can be read whole on a phone, in both languages
  const rule = italian.locator("select[name=majority]");
  await rule.waitFor();
  const cut = [];
  for (const T of [it, en]) {
    await choose(italian, T.code);
    for (const width of [320, 360, 390]) {
      await italian.setViewportSize({ width, height: 844 });
      for (const value of ["moreThanHalf", "twoThirds", "everyone"]) {
        await rule.selectOption(value);
        const fits = await rule.evaluate((select) => {
          const style = getComputedStyle(select);
          const ink = document.createElement("canvas").getContext("2d");
          ink.font = style.fontSize + " " + style.fontFamily;
          // the arrow takes its place beside the words
          const room = select.clientWidth - parseFloat(style.paddingLeft) - parseFloat(style.paddingRight) - 24;
          return ink.measureText(select.selectedOptions[0].text).width <= room;
        });
        if (!fits) cut.push(T.code + " " + width + " " + value);
      }
    }
  }
  check(cut.length === 0, "cut short: " + cut.join(", "));
  await choose(italian, "it");
  await italian.locator("input[name=join-group]").fill("nessuno");
  await italian.getByRole("button", { name: it.groups.ask, exact: true }).click();
  await italian.getByRole("alert").getByText(it.refusals.notAnIdentifier).waitFor();
  await choose(italian, "en");
  await italian.getByRole("alert").getByText(en.refusals.notAnIdentifier).waitFor();

  // every sentence differs from the English one, unless it is the same word
  const alike = ["identity.password"];
  const say = (v) => (typeof v === "function" ? say(v(2)) : v);
  const left = [];
  const compare = (one, other, path) => {
    for (const key of Object.keys(one)) {
      const at = path ? path + "." + key : key;
      if (typeof one[key] === "object") compare(one[key], other[key], at);
      else if (say(one[key]) === say(other[key]) && !alike.includes(at)) left.push(at);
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
      await context.route("**/index.js", (route) => route.fulfill({ contentType: "text/javascript", body: "let ) = ;" }));
    },
  };
  const told = {
    "en-GB": "This browser cannot run Reactivegas",
    "it-IT": "Questo browser non può far funzionare Reactivegas",
  };
  for (const [which, make] of Object.entries(unable))
    for (const [locale, sentence] of Object.entries(told)) {
      const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale });
      context.setDefaultTimeout(8000);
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
  unread.setDefaultTimeout(8000);
  await unread.addInitScript(() => (Blob.prototype.text = () =>
    Promise.reject(new DOMException("The I/O read operation failed.", "NotReadableError"))));
  const reader = await unread.newPage();
  await reader.goto(url);
  await reader.getByRole("button", { name: en.join.button }).click();
  await reader.getByRole("heading", { name: en.identity.title, exact: true }).waitFor();
  await reader.locator(".busy").waitFor({ state: "detached" });
  const alerts = await reader.getByRole("alert").allInnerTexts();
  check(alerts.length === 0, "where nothing can be read back the page says: " + alerts.join(" "));
  await unread.close();
  return "the browser's language, a switch that is remembered, every sentence in both, and a browser that cannot is told";
}
