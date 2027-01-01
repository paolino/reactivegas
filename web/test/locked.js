// What members write is locked for them alone, and each page judges it. What a
// newcomer is told of who let them in; what the server's answers do not show;
// and an action that is recorded and does not count: which one that is, is for
// the rules, tried on their own; here one is put in their answer, to be shown.
// Run with a page of a browser that has opened the server's address.
async (page, people, T) => {
  const url = new URL(page.url()).origin;
  const problems = [];
  const { card, again, idle, press, said: answered, person, create, ask, add, join, promote, close, somebody } = people(page.context().browser(), url, T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  // it is folded under Money: there for who looks, not the first thing read
  const oneOfTwo = async (w) => {
    const text = await w.p.locator("main").evaluate((main) => main.textContent);
    return text.includes(T.unproven.confirmed(1)(2)) && text.includes(bruno.id.slice(0, 10));
  };
  const told = async (w) => (await w.p.locator("main").evaluate((main) => main.textContent)).includes(T.unproven.confirming("|")([]).split("|")[1]);

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  await create(anna);
  await join(anna, bruno);
  check(!(await told(bruno)), "in a group with one admin something is still missing");
  await promote(anna, bruno);
  await join(anna, carla);

  // everything the server says while a purchase is opened and read back
  const heard = [];
  for (const w of [anna, carla])
    w.p.on("response", async (r) => {
      if (/\/(groups|kel|actions)/.test(r.url())) heard.push(await r.text().catch(() => ""));
    });
  await anna.p.locator("input[name=purchase]").fill("strawberries");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await again(carla);
  await card(carla, "strawberries").waitFor();
  check(heard.some((text) => text.includes(anna.id)), "nothing was heard from the server");
  check(!heard.some((text) => text.includes("strawberries")), "the server knows what is bought");

  // carla was let in by anna, and bruno, the other admin, has not signed since
  check(await oneOfTwo(carla), "a newcomer is not told how many admins have confirmed what they see");
  check(!(await told(anna)), "the founder is told that somebody has to confirm");
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("5");
  await press(anna, T.cash.title, T.cash.deposit);
  await answered(anna, somebody((name) => T.done.deposited(T.amount(500))(name)));
  await again(bruno);
  await bruno.p.locator("input[name=pledge-strawberries]").fill("1");
  await press(bruno, "strawberries", T.purchase.pledge);
  await answered(bruno, T.done.pledged(T.amount(100)));
  await again(carla);
  check(!(await told(carla)), "a newcomer is still told that admins are missing");

  // an action that does not count is shown with who signed it and why
  const shows = card(carla, T.unproven.title);
  check((await shows.count()) === 0, "something does not count in a group where all does");
  await carla.p.addInitScript((by) => {
    const parse = JSON.parse;
    JSON.parse = (text, ...more) => parse(String(text).replace('"notCounted":[]', () =>
        '"notCounted":' + JSON.stringify(["notReadable", "sawOther", "againstTheRules"].map((why) => ({ by, time: 0, why })))), ...more);
  }, bruno.id);
  await again(carla);
  for (const why of ["notReadable", "sawOther", "againstTheRules"])
    await shows.getByText(T.unproven[why]).waitFor();
  await idle(carla);

  // the checks of the changes of key that came out right are kept with the
  // browser's copy, and every later reading is given them
  await carla.p.addInitScript(() => {
    const post = Worker.prototype.postMessage;
    window.questions = [];
    Worker.prototype.postMessage = function (question, ...more) {
      window.questions.push(question);
      return post.call(this, question, ...more);
    };
  });
  await again(carla);
  const given = await carla.p.evaluate(() => window.questions
    .map((q) => (typeof q === "string" ? JSON.parse(q) : q))
    .filter((q) => q.ask === "see")
    .map((q) => ({ goesOn: Boolean(q.from), events: Object.values(q.histories).flat().length })));
  check(given.length > 0 && given.every((q) => q.goesOn && q.events < 5), "a reading does not go on from what is kept: " + JSON.stringify(given));

  // what was kept and is damaged costs time only: the group is shown, also
  // when the server does not answer if it is only the names of checks
  const damage = (checked, field = "checked") => carla.p.evaluate(async ({ group, checked, field }) => {
    const db = await new Promise((done, fail) => {
      const opening = indexedDB.open("reactivegas");
      opening.onsuccess = () => done(opening.result);
      opening.onerror = () => fail(opening.error);
    });
    await new Promise((done, fail) => {
      const all = db.transaction("kept", "readwrite");
      const groups = all.objectStore("kept");
      const asked = groups.get(group);
      asked.onsuccess = () => groups.put({ ...asked.result, [field]: eval(checked) }, group);
      all.oncomplete = done;
      all.onerror = () => fail(all.error);
    });
    db.close();
  }, { group: anna.id, checked, field });
  const silent = /\/(groups|challenges|sessions|kel|lists|copies)(\/|$|\?)/;
  const cut = (route) => route.abort();
  const shown = async (how, checked) => {
    await again(carla).then(() => card(carla, "strawberries").waitFor()).catch(() => {
      throw new Error("locked: " + how + ", no group where the kept checks are " + checked);
    });
  };
  for (const checked of ["[5]", "5", "({})", "null", "undefined"]) {
    await damage(checked);
    await shown("with the server answering", checked);
    const before = problems.length;
    await damage(checked);
    await carla.p.context().route(silent, cut);
    await shown("with the server silent", checked);
    await carla.p.context().unroute(silent, cut);
    // what the browser says of the requests cut off here is no fault of the page
    problems.push(...problems.splice(before).filter((said) => !said.includes("Failed to load resource")));
  }

  for (const [field, value] of [["from", "({})"], ["from", "null"], ["have", "[1]"], ["tips", "({})"], ["news", "({ a: 1 })"], ["latest", "5"], ["count", "null"]]) {
    await damage(value, field);
    await shown("with the server answering, " + field, value);
  }

  // who reads the group for the first time reads some actions at a time, and
  // comes to the same page; what stops them is gone on from
  const inBase = (what) => carla.p.evaluate(async (what) => {
    if (what === "drop") return new Promise((done, fail) => {
      const dropping = indexedDB.deleteDatabase("reactivegas");
      dropping.onsuccess = () => done();
      dropping.onerror = () => fail(dropping.error);
    });
    const db = await new Promise((done, fail) => {
      const opening = indexedDB.open("reactivegas");
      opening.onsuccess = () => done(opening.result);
      opening.onerror = () => fail(opening.error);
    });
    const keys = await new Promise((done) => {
      const asked = db.transaction("kept").objectStore("kept").getAllKeys();
      asked.onsuccess = () => done(asked.result);
    });
    db.close();
    return keys;
  }, what);
  const wholePage = () => carla.p.locator("main").evaluate((main) => main.textContent);
  await again(carla);
  const asRead = await wholePage();
  for (const most of [1, 2, 5]) {
    const asked = [];
    let left = most === 2 ? 2 : -1, few = most;
    const fewAtATime = async (route) => {
      const question = route.request().postDataJSON();
      // where nothing can be put away so soon, it asks for more after the same
      const again = JSON.stringify(question.have) === JSON.stringify(asked.at(-1)?.have);
      few = again ? 2 * few : most;
      asked.push(question);
      if (left-- === 0) return route.abort();
      return route.continue({ postData: JSON.stringify(question.most ? { ...question, most: few } : question) });
    };
    await inBase("drop");
    const before = problems.length;
    await carla.p.context().route("**/news", fewAtATime);
    if (most === 2) {
      await again(carla).catch(() => {});
      check((await inBase("keys")).some((name) => name.startsWith("part:")), "what was read before the server went silent is not kept");
      const last = asked.length;
      left = -1;
      await again(carla);
      check(Object.keys(asked[last].have).length > 0, "a reading that was stopped begins again from nothing");
    } else await again(carla);
    await card(carla, "strawberries").waitFor();
    await carla.p.context().unroute("**/news", fewAtATime);
    problems.push(...problems.splice(before).filter((said) => !said.includes("Failed to load resource")));
    check(asked.filter((question) => question.most).length > (most === 5 ? 1 : 2), "the group is not read some actions at a time");
    check((await inBase("keys")).every((name) => name === anna.id), "what was read in pieces is left behind: " + (await inBase("keys")));
    const now = await wholePage();
    check(now === asRead, "a group read " + most + " actions at a time is shown otherwise:\n" + asRead + "\n" + now);
    await again(carla);
    check((await wholePage()) === asRead, "a group read in pieces is shown otherwise the next time");
  }

  // who comes back after a while reads what they missed so too, each piece on
  // from the one before it, and what stops them costs only the last
  await carla.p.goto("about:blank");
  for (const amount of ["2", "3", "4", "6"]) {
    await anna.p.locator("select[name=cash-member]").selectOption(carla.id);
    await anna.p.locator("input[name=cash]").fill(amount);
    await press(anna, T.cash.title, T.cash.deposit);
    await answered(anna, somebody((name) => T.done.deposited(T.amount(100 * amount))(name)));
  }
  const haves = [];
  let left = 3;
  const oneAtATime = (route) => {
    const question = route.request().postDataJSON();
    haves.push(JSON.stringify(question.have));
    return left-- === 0 ? route.abort() : route.continue({ postData: JSON.stringify(question.most ? { ...question, most: 1 } : question) });
  };
  const different = (some) => new Set(some).size;
  const before = problems.length;
  await carla.p.context().route("**/news", oneAtATime);
  await carla.p.goto(url);
  await idle(carla).catch(() => {});
  check(different(haves) > 2, "who comes back does not read what they missed some actions at a time: " + haves.join(" "));
  const stopped = haves.splice(0);
  await again(carla);
  check(haves[0] === stopped.at(-1), "who was stopped does not go on from where they were");
  await card(carla, "strawberries").waitFor();
  await carla.p.context().unroute("**/news", oneAtATime);
  problems.push(...problems.splice(before).filter((said) => !said.includes("Failed to load resource")));
  check((await inBase("keys")).every((name) => name === anna.id), "who comes back leaves pieces behind: " + (await inBase("keys")));
  const back = await wholePage();
  await inBase("drop");
  await again(carla);
  const afresh = await wholePage();
  check(back === afresh, "what was missed, read some actions at a time, is shown otherwise:\n" + afresh + "\n" + back);

  // a first long opening says in plain sight that the group is being opened;
  // with a copy kept it is not the first time. The rules are made slow here
  const slow = () => {
    const post = Worker.prototype.postMessage;
    Worker.prototype.postMessage = function (question, ...more) {
      const asked = typeof question === "string" ? JSON.parse(question) : question;
      if (asked.ask === "see") setTimeout(() => post.call(this, question, ...more), 5000);
      else post.call(this, question, ...more);
    };
  };
  const opening = (w) => w.p.getByRole("status").getByText(T.group.opening);
  // it is said only while the group is being opened: a computer that is slow to
  // load the page has the time it needs
  const said = async (w, who) => {
    await opening(w).waitFor({ timeout: 20000 }).catch(() => {
      throw new Error("locked: " + who + " is not told that the group is being opened");
    });
  };

  // somebody just added, who reads it for the first time
  const dora = await person("dora");
  await add(anna, await ask(dora, anna.p.url()), T.adding.noIntroduction);
  await dora.p.evaluate(slow);
  await card(dora, T.invite.waiting).getByRole("button", { name: T.group.readAgain }).click();
  await said(dora, "who was just added");
  await card(dora, "strawberries").waitFor({ timeout: 20000 });
  check((await opening(dora).count()) === 0, "a group that is shown is still said to be opening");

  // and somebody whose browser lost its copy
  await anna.p.addInitScript(slow);
  await anna.p.evaluate(async (group) => {
    const db = await new Promise((done, fail) => {
      const opening = indexedDB.open("reactivegas");
      opening.onsuccess = () => done(opening.result);
      opening.onerror = () => fail(opening.error);
    });
    await new Promise((done, fail) => {
      const all = db.transaction("kept", "readwrite");
      all.objectStore("kept").delete(group);
      all.oncomplete = done;
      all.onerror = () => fail(all.error);
    });
    db.close();
  }, anna.id);
  const read = card(anna, "strawberries");
  await anna.p.reload();
  await anna.p.waitForTimeout(1500);
  check((await opening(anna).count()) === 0, "a long opening is announced before it is long");
  await said(anna, "who has no copy");
  await read.waitFor({ timeout: 20000 });
  check((await opening(anna).count()) === 0, "a group that is shown is still said to be opening");
  await idle(anna);
  await anna.p.reload();
  await anna.p.waitForTimeout(4000);
  check((await opening(anna).count()) === 0, "a group read before is said to open for the first time");
  await read.waitFor({ timeout: 20000 });

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "locked for the members, and judged by each of them";
}
