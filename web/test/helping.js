// The help is the repository's documentation, a page at a time: from the first
// screen, from the question mark beside what is in view, and from a link. It
// goes back to where one was, with what was being written; and the sentences
// that only explain can be left out. Run with a page of a browser that has
// opened the server, and the words of the page.
async (page, people, T) => {
  const problems = [];
  const { visitor, person, answer, card, press, line, idle, close } = people(page.context().browser(), page.url(), T, problems, { parted: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("helping: " + what);
  };
  const pages = await (await fetch(new URL("/help/" + T.code + ".json", page.url()))).json();
  const titled = (name) => pages.find((p) => p.name === name).title;
  const reads = async (w, name) => {
    await w.p.locator(".manual h1:visible").getByText(titled(name), { exact: true }).waitFor();
    const [over, top] = await w.p.evaluate(() => [document.documentElement.scrollWidth - innerWidth, scrollY]);
    check(over <= 0, `${name} is ${over} wider than the screen`);
    return top;
  };
  const shut = async (w) => {
    await w.p.locator("header .back").click();
    await w.p.locator(".manual:visible").waitFor({ state: "detached" });
  };
  const ask = (w) => w.p.getByRole("button", { name: T.help.open, exact: true }).click();

  // Who has only opened the address reads first what this is, and all of it,
  // one page after another
  const nobody = await visitor("nobody");
  await nobody.p.getByRole("button", { name: T.help.what, exact: true }).click();
  for (const [i, { name }] of pages.entries()) {
    check((await reads(nobody, name)) === 0, name + " does not begin at its top");
    const next = nobody.p.locator(".manual .next");
    check((await next.count()) === (i < pages.length - 1 ? 1 : 0), "after " + name + " the next page is not offered");
    if (await next.count()) await next.click();
  }
  // from the list of them all, and by a link inside one of them
  await nobody.p.locator('.manual [data-thing=""] button').getByText(titled("index"), { exact: true }).click();
  await reads(nobody, "index");
  await nobody.p.locator('.manual article a[data-help^="guide/money#"]').first().click();
  await reads(nobody, "guide/money");
  const section = nobody.p.locator('.manual article a[data-help*="#"]:not([data-help$="#"])').first();
  const to = (await section.getAttribute("data-help")).split("#")[1];
  await section.click();
  await nobody.p.waitForFunction((id) => Math.abs(document.getElementById(id)?.getBoundingClientRect().top) < 200, to);
  // the browser's back goes to the page before, and closing leaves the help
  await nobody.p.goBack();
  await reads(nobody, "guide/money");
  await nobody.p.goBack();
  await reads(nobody, "index");
  await shut(nobody);
  await nobody.p.getByRole("button", { name: T.join.button }).waitFor();

  // A link to a page of the help opens it, and what is under it is the page
  const linked = await visitor("linked", new URL("/#help=guide/money", page.url()).href);
  await reads(linked, "guide/money");
  // another language is the same page in that language
  const other = T.code === "en" ? "it" : "en";
  await linked.p.locator("select[name=language]").selectOption(other);
  const theirs = (await (await fetch(new URL("/help/" + other + ".json", page.url()))).json()).find((p) => p.name === "guide/money");
  await linked.p.locator(".manual h1:visible").getByText(theirs.title, { exact: true }).waitFor();
  // on a computer its list is beside it
  await linked.p.setViewportSize({ width: 1440, height: 900 });
  const [list, text] = await linked.p.evaluate(() =>
    ["[data-thing=\"\"]", "article"].map((e) => document.querySelector(".manual " + e).getBoundingClientRect().left));
  check(list < text, "on a computer the list of the pages is not beside the page");


  // In a group the question mark opens what is about the thing in view, and one
  // comes back to it with what was being written
  const anna = await person("anna");
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  const bar = anna.p.getByRole("navigation", { name: T.parts.title, exact: true });
  const go = (part) => bar.getByRole("button", { name: new RegExp("^" + part) }).click();
  await line(anna, T.supply.askFor);
  await card(anna, T.supply.askFor).locator("a, button").first().waitFor();
  await ask(anna);
  await reads(anna, "guide/buying");
  check(!(await bar.isVisible()), "the bar stands over the help");
  await shut(anna);
  await card(anna, T.supply.askFor).waitFor();
  await go(T.parts.producers);
  await line(anna, T.opinions.write);
  await anna.p.locator("input[name=producer-name]").fill("Cascina");
  await ask(anna);
  await reads(anna, "guide/producers");
  await anna.p.goBack();
  check((await anna.p.locator("input[name=producer-name]").inputValue()) === "Cascina", "what was being written is lost under the help");
  await go(T.parts.money);
  await ask(anna);
  await reads(anna, "guide/money");
  await shut(anna);

  // Without the explanations their sentences are gone, also when the page is
  // opened again, and what concerns one's identity stays
  await go(T.parts.producers);
  const explains = anna.p.getByText(T.opinions.explain, { exact: true });
  await explains.waitFor();
  await go(T.parts.you);
  await line(anna, T.help.explained);
  await card(anna, T.help.explained).getByRole("button", { name: T.help.hide, exact: true }).click();
  await anna.p.reload();
  await idle(anna);
  await bar.waitFor();
  await go(T.parts.producers);
  await card(anna, T.supply.producers).waitFor();
  check(!(await explains.isVisible()), "an explanation is shown to who wants none");
  await go(T.parts.you);
  await line(anna, T.identity.title);
  await card(anna, T.identity.title).getByText(T.identity.onlyHere, { exact: true }).waitFor();
  await anna.p.locator("header .back").click();
  await line(anna, T.help.explained);
  await card(anna, T.help.explained).getByRole("button", { name: T.help.show, exact: true }).click();
  await go(T.parts.producers);
  await explains.waitFor();

  // The question mark is where the help is in every part, on any screen
  await go(T.parts.producers);
  await ask(anna);
  await reads(anna, "guide/producers");
  for (const [width, height] of [[768, 1024], [1440, 900]]) {
    await anna.p.setViewportSize({ width, height });
    await reads(anna, "guide/producers");
  }

  // It stands in the frame of the other parts, on a tablet and on a computer:
  // the same menu, the list where the lists are, and what is read where what is
  // opened is. A press on a part leaves it for that part
  for (const [width, height] of [[820, 1180], [1440, 900], [2560, 1300]]) {
    await anna.p.setViewportSize({ width, height });
    const at = width + " by " + height;
    const places = (list, one) => anna.p.evaluate(([list, one]) => {
      const shown = (what) => [...document.querySelectorAll(what)].find((e) => e.getClientRects().length).getBoundingClientRect();
      return [shown("nav").left, shown("nav").width, shown(list).left, shown(one).left, shown(one).right].map(Math.round);
    }, [list, one]);
    const helped = await places(".manual [data-thing=\"\"] .lines", ".manual article");
    await go(T.parts.producers);
    await card(anna, T.supply.producers).waitFor();
    check(!(await anna.p.locator(".manual").isVisible()), "the help stays over the part that was pressed, on " + at);
    await line(anna, T.opinions.write);
    const others = await places('[data-part]:not([hidden]) [data-thing=""] section', '[data-part]:not([hidden]) [data-thing="propose"]');
    check(JSON.stringify(helped) === JSON.stringify(others), `on ${at} the help is at ${helped}, and the parts at ${others}`);
    await go(T.parts.producers);
    await ask(anna);
    await reads(anna, "guide/producers");
  }

  // There is one page: whatever is on show, and on any screen, its top, its
  // list and what is opened from it are in the same places
  const link = anna.p.url().replace(/&view=.*/, "");
  const at = (w, where) => w.p.goto(new URL(where, link).href).then(() => w.p.reload()).then(() => idle(w));
  const about = (w, part) => w.p.getByRole("navigation").getByRole("button", { name: new RegExp("^" + part + "($|, )") }).click();
  const first = await visitor("first"), making = await visitor("making"), alone = await person("alone");
  const waits = await visitor("waits", link), boss = await visitor("boss", new URL("/#owner", link).href);
  await making.p.getByRole("button", { name: T.join.button }).click();
  await making.p.getByRole("heading", { name: T.first.title, exact: true }).waitFor();
  const asks = await person("asks");
  await at(asks, "/" + new URL(link).hash);
  const home = await person("home");
  await about(home, T.parts.you);
  await line(home, T.language);
  await shut(anna);
  await go(T.parts.purchases);
  const screens = { "a group": anna, "the first page": first, "a new identity": making, "one's groups": alone, "an invitation": waits, "a group one is not in": asks, "oneself": home, "the manager's page": boss };
  const edges = (w) => w.p.evaluate(() => {
    const seen = (all) => [...document.querySelectorAll(all)].filter((e) => e.getClientRects().length > 0);
    const [left, right] = [(e) => e.getBoundingClientRect().left, (e) => e.getBoundingClientRect().right].map((of) => (all) => all.map(of).map(Math.round));
    const lists = seen('[data-thing=""] > *').filter((e) => e.closest("[data-part]")), rest = seen("[data-part] > div > :not([data-thing=\"\"])");
    const of = (all) => (all.length ? [Math.min(...left(all)), Math.max(...right(all))].join("-") : "none");
    // on a phone the way back takes the place of the title, which goes to its side
    const title = seen("header h1")[0], narrow = innerWidth < 736 && seen("header .back").length > 0;
    return { top: of(seen("header")), title: narrow ? "none" : getComputedStyle(title).fontSize + " at " + Math.round(title.getBoundingClientRect().left), list: of(lists), opened: of(rest), paper: getComputedStyle(seen("header")[0]).backgroundColor };
  });
  for (const [width, height] of [[390, 844], [820, 1180], [1280, 800], [1440, 900], [2560, 1300]]) {
    const found = {};
    for (const [name, w] of Object.entries(screens)) {
      await w.p.setViewportSize({ width, height });
      found[name] = await edges(w);
    }
    for (const [name, one] of Object.entries(found))
      for (const [what, place] of Object.entries(one))
        check(place === "none" || found["a group"][what] === "none" || place === found["a group"][what], `at ${width} the ${what} of ${name} is ${place}, and of a group ${found["a group"][what]}`);
    // beside each other wherever there is room, on every screen
    if (width > 800) for (const [name, one] of Object.entries(found)) check(one.list !== "none" && one.opened !== "none", `at ${width} ${name} has not two columns: ${JSON.stringify(one)}`);
  }

  // and on a computer whatever is opened can be left again
  const shown = (w, title) => w.p.getByRole("heading", { name: title, exact: true }).waitFor();
  for (const w of [first, waits, asks, home]) await w.p.setViewportSize({ width: 1280, height: 800 });
  await line(first, T.join.already);
  await first.p.locator("header .back").click();
  await shown(first, T.join.title);
  await line(waits, T.join.already);
  await waits.p.locator("header .back").click();
  await shown(waits, T.invite.invited);
  // an invitation is still there after a look at oneself, or at the help
  await about(asks, T.parts.you);
  await about(asks, T.groups.title);
  await shown(asks, T.invite.invited);
  await ask(asks);
  await about(asks, T.groups.title);
  await shown(asks, T.invite.invited);
  // and what is opened while the server is still answering stays open, also
  // for who has asked to come in and is not in yet
  await press(asks, T.invite.invited, T.invite.ask);
  if (await asks.p.getByRole("alert").getByText(T.invite.noName).count()) await press(asks, T.invite.invited, T.invite.ask);
  await shown(asks, T.invite.oneStep);
  const slow = async (route) => {
    if (route.request().resourceType() === "fetch") await new Promise((done) => setTimeout(done, 700));
    await route.fallback();
  };
  await asks.p.route("**/*", slow);
  await asks.p.reload();
  await about(asks, T.parts.you);
  await line(asks, T.identity.title);
  await asks.p.waitForTimeout(5000);
  await shown(asks, T.identity.title);
  await asks.p.unroute("**/*", slow);
  await ask(home);
  await about(home, T.groups.title);
  await shown(home, T.groups.title);
  check(!(await home.p.locator(".manual").isVisible()), "the help stays over one's groups");

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "the help is read, from everywhere, and goes back";
}
