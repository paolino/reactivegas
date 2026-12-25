// What members write is locked for them alone, and each page judges it. What a
// newcomer is told of who let them in; what the server's answers do not show;
// and an action that is recorded and does not count: which one that is, is for
// the rules, tried on their own; here one is put in their answer, to be shown.
// Run with a page of a browser that has opened the server's address.
async (page, people, T) => {
  const url = new URL(page.url()).origin;
  const problems = [];
  const { card, idle, press, said, person, create, join, close } = people(page.context().browser(), url, T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const again = (w) => press(w, T.group.title, T.group.readAgain);
  // who it is, is written as the page writes it
  const [before, after] = T.unproven.comesFrom("|").split("|");
  const alone = async (w) =>
    (await w.p.locator("main").innerText()).split("\n").some((line) => line.includes(before) && line.includes(after));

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
  await said(anna, T.done.deposited);
  await again(bruno);
  await bruno.p.locator("input[name=pledge-strawberries]").fill("1");
  await press(bruno, "strawberries", T.purchase.pledge);
  await said(bruno, T.done.pledged);
  await again(carla);
  check(!(await alone(carla)), "a newcomer is still told the accounts come from one person");

  // an action that does not count is shown with who signed it and why
  const shows = card(carla, T.unproven.title);
  check((await shows.count()) === 0, "something does not count in a group where all does");
  await carla.p.evaluate((by) => {
    const decode = TextDecoder.prototype.decode;
    TextDecoder.prototype.decode = function (...given) {
      return decode.apply(this, given).replace('"notCounted":[]', () =>
        '"notCounted":' + JSON.stringify(["notReadable", "sawOther", "againstTheRules"].map((why) => ({ by, time: 0, why }))));
    };
  }, bruno.id);
  await again(carla);
  for (const why of ["notReadable", "sawOther", "againstTheRules"])
    await shows.getByText(T.unproven[why]).waitFor();
  await idle(carla);

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "locked for the members, and judged by each of them";
}
