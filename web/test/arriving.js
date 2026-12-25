// What others do arrives by itself: nobody here presses "read again". It waits
// while somebody is busy with the page, keeps the last answer on show, lets in
// who was waiting, and says when the server is silent. The page's clock is
// moved, not waited for. Run with a page of a browser that has opened the
// server, and the words of the page.
async (page, people, T) => {
  const problems = [];
  const { card, idle, press, person, create, ask, add, join, close } =
    people(page.context().browser(), page.url(), T, problems, { arriving: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("arriving: " + what);
  };
  // Seconds go by on this person's page, with nobody touching it
  const pass = async (w, seconds) => {
    await w.p.clock.runFor(seconds * 1000);
    await idle(w);
  };
  const asks = (w, act) => {
    const seen = [];
    const note = (r) => /\/(groups|kel|sessions|challenges)\b/.test(r.url()) && seen.push(r.url());
    w.p.on("request", note);
    return act().then(() => (w.p.off("request", note), seen));
  };

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  const link = await create(anna);
  await join(anna, bruno);
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("50");
  await press(anna, T.cash.title, T.cash.deposit);

  // who waits to be let in sees the group once they are
  const request = await ask(carla, link);
  await pass(carla, 25);
  await card(carla, T.account.outside).waitFor();
  check((await carla.p.getByRole("alert").count()) === 0, "who waits is told of a trouble");
  await add(anna, request, T.adding.noIntroduction);
  await pass(carla, 25);
  await card(carla, T.members.title).waitFor();

  // a purchase, and then a pledge, arrive; the last answer stays on show
  await card(anna, T.purchase.openTitle).locator("input").fill("oil");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await pass(bruno, 25);
  await card(bruno, "oil").waitFor();
  await card(bruno, "oil").locator("input").first().fill("7");
  await press(bruno, "oil", T.purchase.pledge);
  await pass(anna, 25);
  await card(anna, "oil").getByRole("button", { name: T.purchase.accept, exact: true }).waitFor();
  await anna.p.getByRole("status").getByText(T.done.opened).waitFor();

  // with nothing new, only the newest action is asked for, in the same session
  await pass(anna, 25);
  const quiet = await asks(anna, () => pass(anna, 25));
  check(quiet.length === 1 && /\/groups\/[^/]+$/.test(quiet[0]), "with nothing new it asked for " + JSON.stringify(quiet));

  // under the hands of somebody nothing moves; it comes when they stop
  await card(anna, T.purchase.openTitle).locator("input").fill("salt");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  for (let i = 0; i < 15; i++) {
    await bruno.p.mouse.wheel(0, i % 2 ? -5 : 5);
    await bruno.p.keyboard.press("Shift");
    await pass(bruno, 2);
  }
  check((await card(bruno, "salt").count()) === 0, "a card arrived under somebody's hands");
  await pass(bruno, 10);
  await card(bruno, "salt").waitFor();

  // a server that is silent is said, and no more once it answers
  const silent = (route) => route.abort();
  const said = bruno.p.getByText(T.problem.unanswered);
  await bruno.p.route("**/groups/**", silent);
  await pass(bruno, 25);
  await said.waitFor();
  await card(bruno, "oil").waitFor();
  await bruno.p.unroute("**/groups/**", silent);
  await pass(bruno, 25);
  await said.waitFor({ state: "detached" });

  await close();
  const other = problems.filter((p) => !/ERR_FAILED|Load failed|NetworkError|due to access control/.test(p));
  if (other.length) throw new Error(JSON.stringify(other));
  return "what others do arrives by itself";
}
