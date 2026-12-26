// What members write is locked for them alone, and each page judges it. What a
// newcomer is told of who let them in; what the server's answers do not show;
// and an action that is recorded and does not count: which one that is, is for
// the rules, tried on their own; here one is put in their answer, to be shown.
// Run with a page of a browser that has opened the server's address.
async (page, people, T) => {
  const url = new URL(page.url()).origin;
  const problems = [];
  const { card, again, idle, press, said, person, create, join, close, somebody } = people(page.context().browser(), url, T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
    // who it is, is written as the page writes it
  const [before, after] = T.unproven.comesFrom("|").split("|");
  // it is folded under Money: there for who looks, not the first thing read
  const alone = async (w) => {
    const text = await w.p.locator("main").evaluate((main) => main.textContent);
    return text.includes(before) && text.includes(after);
  };

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  await create(anna);
  await join(anna, bruno, carla);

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

  // carla was let in by anna, and nobody else has signed since
  check(await alone(carla), "a newcomer is not told who the accounts come from");
  check(!(await alone(anna)), "the founder is told the accounts come from somebody");
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("5");
  await press(anna, T.cash.title, T.cash.deposit);
  await said(anna, somebody((name) => T.done.deposited(T.amount(500))(name)));
  await again(bruno);
  await bruno.p.locator("input[name=pledge-strawberries]").fill("1");
  await press(bruno, "strawberries", T.purchase.pledge);
  await said(bruno, T.done.pledged(T.amount(100)));
  await again(carla);
  check(!(await alone(carla)), "a newcomer is still told the accounts come from one person");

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
    .map((q) => (q.checked || []).length));
  check(given.length > 0 && given.every((names) => names > 0), "a reading is given no kept checks: " + JSON.stringify(given));

  // a kept list that was damaged costs time only: the group is shown, also
  // from the browser's own copy when the server does not answer
  const damage = (checked) => carla.p.evaluate(async ({ group, checked }) => {
    const db = await new Promise((done, fail) => {
      const opening = indexedDB.open("reactivegas", 1);
      opening.onsuccess = () => done(opening.result);
      opening.onerror = () => fail(opening.error);
    });
    await new Promise((done, fail) => {
      const all = db.transaction("groups", "readwrite");
      const groups = all.objectStore("groups");
      const asked = groups.get(group);
      asked.onsuccess = () => groups.put({ ...asked.result, checked: eval(checked) }, group);
      all.oncomplete = done;
      all.onerror = () => fail(all.error);
    });
    db.close();
  }, { group: anna.id, checked });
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

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "locked for the members, and judged by each of them";
}
