// A server that is there no more. Who had read the group still opens the page,
// sees the group as they last read it, signs nothing, and has it in a file that
// a server can start it from. Run with a page of a browser, a server that only
// this journey uses and stops, and the words of the page.
async (page, server, people, T) => {
  const problems = [];
  const { card, again, idle, press, said, person, create, join, close } =
    people(page.context().browser(), server.url, T, problems, { lasting: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("gone: " + what);
  };
  // the browser says so of each request to a server that is gone
  const unheard = () => {
    for (let i = problems.length; i--; ) if (/Failed to load resource|Failed to fetch|NetworkError|Load failed/.test(problems[i])) problems.splice(i, 1);
  };
  // the files of the page are kept a moment after it was opened first
  const settled = (w) => w.p.evaluate(async () => {
    await navigator.serviceWorker.ready;
    const kept = await caches.open("page");
    for (let tries = 0; tries < 100 && (await kept.keys()).length < 9; tries++) await new Promise((done) => setTimeout(done, 100));
    return (await kept.keys()).length;
  });
  const saves = async (w, title, name) => {
    const [file] = await Promise.all([w.p.waitForEvent("download"), press(w, title, name)]);
    const parts = [];
    for await (const part of await file.createReadStream()) parts.push(part);
    return JSON.parse(Buffer.concat(parts));
  };
  const inOrder = ({ copy, group, kels }) => JSON.stringify({ copy, group, kels: kels.map((kel) => JSON.stringify(kel)).sort() });

  const anna = await person("anna"), bruno = await person("bruno");
  const deposit = async (amount) => {
    await again(anna);
    await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
    await anna.p.locator("input[name=cash]").fill(amount);
    await press(anna, T.cash.title, T.cash.deposit);
    await said(anna, T.done.deposited);
  };
  await create(anna);
  await join(anna, bruno);
  await deposit("30");
  await again(bruno);
  check((await settled(bruno)) === 9, "the page is not kept whole");
  await card(bruno, T.kept.cardTitle).getByText(T.kept.here).waitFor();
  const given = await saves(bruno, T.group.title, T.moved.download);

  // The server is gone, and the page is opened anew
  await server.stop();
  await again(bruno);
  const own = card(bruno, T.kept.title);
  await own.getByText(T.kept.goesOn).waitFor();
  await card(bruno, T.account.title).getByText(T.amount(3000)).first().waitFor();
  check((await bruno.p.getByRole("alert").count()) === 0, "it is said twice that the server does not answer");
  check((await card(bruno, T.supply.askFor).count()) === 0, "something can still be signed");
  check((await bruno.p.getByRole("button", { name: T.moved.download }).count()) === 0, "a server that does not answer is asked for the group");
  check((await card(bruno, T.server.title).count()) === 0, "the page speaks of a signature of a server that says nothing");
  const saved = await saves(bruno, T.kept.title, T.kept.save);
  await said(bruno, T.kept.saved);
  check(inOrder(saved) === inOrder(given), "the file is not the group the server gave");
  // what stands before it says that nothing is there: it is the same
  const there = await server.instead(404);
  await again(bruno);
  await own.getByText(T.kept.goesOn).waitFor();
  await card(bruno, T.account.title).getByText(T.amount(3000)).first().waitFor();
  await there();
  // the last copy is not removed with one press, and can be put back from what
  // is on show
  await press(bruno, T.kept.cardTitle, T.kept.remove);
  await card(bruno, T.kept.cardTitle).getByText(T.kept.lastOne).waitFor();
  await press(bruno, T.kept.cardTitle, T.kept.leaveIt);
  await press(bruno, T.kept.cardTitle, T.kept.remove);
  await press(bruno, T.kept.cardTitle, T.kept.removeAnyway);
  await said(bruno, T.kept.removed);
  check(inOrder(await saves(bruno, T.kept.title, T.kept.save)) === inOrder(given), "the group on show cannot be saved");
  await press(bruno, T.kept.cardTitle, T.kept.allow);
  await said(bruno, T.kept.keptNow);
  // asked again, it still does not answer
  await press(bruno, T.kept.title, T.group.readAgain);
  await own.waitFor();

  // A server that takes every request and answers none is waited for once
  await server.start();
  server.freeze();
  const began = Date.now();
  await bruno.p.reload({ timeout: 25000 });
  const late = card(bruno, T.kept.notYet);
  await late.waitFor({ timeout: 25000 });
  check(Date.now() - began < 22000, "a server that hangs is waited for again and again: " + (Date.now() - began) + " ms");
  server.goOn();

  // It is back: the group is read from it, and can be signed on
  await again(bruno);
  check((await own.count()) + (await late.count()) === 0, "a server that answers is said not to");
  await card(bruno, T.supply.askFor).waitFor();

  // Another server, started from a copy one action old: it is not said to have
  // lost it, and this browser has it, until its copy follows the server
  await deposit("7");
  await again(bruno);
  const whole = await saves(bruno, T.group.title, T.moved.download);
  await server.stop();
  server.aside("whole");
  await server.another(given);
  await again(bruno);
  const missing = card(bruno, T.lost.title);
  await missing.getByText(T.kept.hasMissing).waitFor();
  const [accused, excused] = [T.server.hadSigned, T.server.anotherHadSigned].map((f) => f(4)("").split("4")[1]);
  check((await missing.getByText(excused).count()) === 1 && (await missing.getByText(accused).count()) === 0, "a server that lost nothing is accused");
  check(inOrder(await saves(bruno, T.lost.title, T.kept.save)) === inOrder(whole), "the copy lost what the server has not");
  await press(bruno, T.kept.cardTitle, T.kept.remove);
  await press(bruno, T.kept.cardTitle, T.kept.leaveIt);
  await press(bruno, T.lost.title, T.lost.goOn);
  await said(bruno, T.lost.wentOn);

  // The server was started with nothing: this browser has the group
  await server.stop();
  server.empty();
  await server.start();
  await again(bruno);
  const nowhere = T.moved.notHereTitle;
  await card(bruno, nowhere).waitFor();
  check(inOrder(await saves(bruno, nowhere, T.kept.save)) === inOrder(given), "the group is not saved where the server has nothing");
  await server.stop();
  server.back("whole");
  await server.start();
  await again(bruno);
  await card(bruno, T.supply.askFor).waitFor();

  // Who wants no copy here has none, also after the group is read again
  await press(bruno, T.kept.cardTitle, T.kept.remove);
  await said(bruno, T.kept.removed);
  await again(bruno);
  await card(bruno, T.kept.cardTitle).getByText(T.kept.none).waitFor();
  await server.stop();
  await again(bruno);
  await bruno.p.getByRole("alert").waitFor();
  check((await own.count()) === 0, "a copy that was removed is shown");
  await server.start();
  await again(bruno);
  await press(bruno, T.kept.cardTitle, T.kept.allow);
  await said(bruno, T.kept.keptNow);

  // Whom the server lets in no more has the group they had read
  await again(anna);
  const row = card(anna, T.members.title).locator("details").filter({ has: anna.p.locator("code", { hasText: bruno.id }) });
  await row.locator("summary").click();
  await row.getByRole("button", { name: T.members.remove, exact: true }).click();
  await idle(anna);
  await card(anna, T.proposals.title).getByRole("button", { name: T.proposals.approve, exact: true }).click();
  await said(anna, T.done.approved);
  await again(bruno);
  check(inOrder(await saves(bruno, T.account.outside, T.kept.save)) === inOrder(whole), "who is out has another group");
  await press(bruno, T.account.outside, T.kept.remove);
  await press(bruno, T.account.outside, T.kept.removeAnyway);
  await said(bruno, T.kept.removed);
  check((await card(bruno, T.account.outside).getByRole("button", { name: T.kept.save }).count()) === 0, "it is still there");

  unheard();
  await close();
  if (problems.length) throw new Error(JSON.stringify(problems));
  return "the group is read without its server";
}
