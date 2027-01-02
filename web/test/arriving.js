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
  // What others did is on show after a while with nobody touching the page, or
  // after the second or third such while, each with a look in it or two
  const arrives = async (w, what) => {
    for (let round = 1; ; round++) {
      await pass(w, 25);
      if (await what.waitFor(round < 3 ? { timeout: 5000 } : {}).then(() => true, (e) => { if (round === 3) throw e; })) return;
    }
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
  const refused = carla.p.waitForResponse((r) => /\/groups\//.test(r.url()) || /\/(sessions|challenges)\b/.test(r.url()) && !r.ok());
  await pass(carla, 25);
  // Chromium does not always tell here that an answer read piece by piece ended
  await refused;
  await carla.p.waitForTimeout(1000);
  await card(carla, T.invite.waiting).waitFor();
  check((await carla.p.getByRole("alert").count()) === 0, "who waits is told of a trouble");
  await add(anna, request, T.adding.noIntroduction);
  await arrives(carla, card(carla, T.members.title));

  // a purchase, and then a pledge, arrive; the last answer stays on show
  await card(anna, T.purchase.openTitle).locator("input[name=purchase]").fill("oil");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await arrives(bruno, card(bruno, "oil"));
  await card(bruno, "oil").locator("input").first().fill("7");
  await press(bruno, "oil", T.purchase.pledge);
  await arrives(anna, card(anna, "oil").getByRole("button", { name: T.purchase.accept, exact: true }).first());
  await anna.p.getByRole("status").getByText(T.done.opened).waitFor();

  // The amount changes under her hand: pressing Accept in that moment, as Enter
  // does, accepts nothing
  await anna.p.evaluate((accept) => {
    window.pressed = 0;
    new MutationObserver((_, all) => {
      if (document.body.style.pointerEvents !== "none") return;
      all.disconnect();
      setTimeout(() => {
        window.now = document.body.innerText;
        [...document.querySelectorAll("button")].find((b) => b.innerText === accept).click();
        window.pressed = 1;
      }, 100);
    }).observe(document.body, { attributes: true, attributeFilter: ["style"] });
  }, T.purchase.accept);
  await card(bruno, "oil").locator("input[name=change-oil]").fill("17");
  await press(bruno, "oil", T.purchase.changeMine);
  await pass(anna, 25);
  await anna.p.waitForFunction(() => window.pressed === 1);
  await idle(anna);
  check((await anna.p.evaluate(() => window.now)).includes(T.amount(1700)), "the new amount was not on show yet");
  await card(anna, "oil").getByRole("button", { name: T.purchase.accept, exact: true }).first().waitFor();

  // with nothing new, only the newest action is asked for, in the same session:
  // two or three times in this while, which begins anywhere between two looks
  await pass(anna, 25);
  const quiet = await asks(anna, () => pass(anna, 25));
  check([2, 3].includes(quiet.length) && quiet.every((u) => /\/groups\/[^/]+$/.test(u)), "with nothing new it asked for " + JSON.stringify(quiet));

  // under the hands of somebody nothing moves; it comes when they stop
  await card(anna, T.purchase.openTitle).locator("input[name=purchase]").fill("salt");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  // on a slow machine his page may have looked by itself before his hands were on it
  const early = (await card(bruno, "salt").count()) > 0;
  for (let i = 0; i < 15; i++) {
    await bruno.p.mouse.wheel(0, i % 2 ? -5 : 5);
    await bruno.p.keyboard.press("Shift");
    await pass(bruno, 2);
  }
  check(early || (await card(bruno, "salt").count()) === 0, "a card arrived under somebody's hands");
  await arrives(bruno, card(bruno, "salt"));

  // Bruno reads what leaving does. Cash recorded for him while he reads does
  // not become part of what he says yes to: he is asked again
  const leaving = card(bruno, T.group.leaveTitle);
  await press(bruno, T.group.leaveTitle, T.group.leave);
  await leaving.getByText(T.group.leaving(T.amount(3300))).waitFor();
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("37");
  await press(anna, T.cash.title, T.cash.deposit);
  // and for a moment no press counts: it was meant for what stood there before
  // the pause after his own press is over before what follows is recorded
  await bruno.p.locator("body[style*='pointer-events']").waitFor({ state: "detached" });
  await bruno.p.evaluate(() => {
    window.held = [];
    new MutationObserver(() => window.held.push(document.body.style.pointerEvents))
      .observe(document.body, { attributes: true, attributeFilter: ["style"] });
  });
  await arrives(bruno, card(bruno, T.account.title).getByText(T.amount(7000)).first());
  await bruno.p.waitForFunction(() => window.held.join() === "none,");
  check((await leaving.getByText(T.group.leaving(T.amount(3300))).count()) === 1, "what he was reading changed under his eyes");
  // but it does not pass for what is so now
  await leaving.getByText(T.group.leavingStale).waitFor();
  check((await leaving.getByText(T.group.leavingBack("|").split("|")[1]).count()) === 0, "money that came in is said to be pledged");
  check((await leaving.getByRole("button", { name: T.group.leaveNow, exact: true }).count()) === 0, "a yes is offered beside what is no longer so");
  await press(bruno, T.group.leaveTitle, T.group.leavingReread);
  await leaving.getByText(T.group.leaving(T.amount(7000))).waitFor();
  await press(bruno, T.group.leaveTitle, T.group.stay);

  // a server that is silent is said, and no more once it answers
  const silent = (route) => route.abort();
  const everything = /\/(groups|sessions|challenges|actions)\b/;
  const said = bruno.p.getByText(T.problem.unanswered);
  await bruno.p.route(everything, silent);
  await pass(bruno, 25);
  await said.waitFor();
  await card(bruno, "oil").waitFor();
  // what was pressed meanwhile was not taken, and once it answers one is told to
  // press again
  await press(bruno, T.group.leaveTitle, T.group.leave);
  await press(bruno, T.group.leaveTitle, T.group.leaveNow);
  const untold = bruno.p.getByRole("alert").getByText(T.refusals.nothingRecorded);
  // it asks again by itself before it gives up, by the clock of the page
  for (let round = 0; round < 10 && !(await untold.count()); round++) {
    await bruno.p.clock.runFor(2000);
    await bruno.p.waitForTimeout(200);
  }
  await untold.waitFor();
  await bruno.p.unroute(everything, silent);
  await pass(bruno, 25);
  await said.waitFor({ state: "detached" });
  await untold.waitFor({ state: "detached" });
  await bruno.p.getByRole("alert").getByText(T.refusals.pressLost).waitFor();

  // one look is never answered and the later ones are: when the first gives
  // up, nothing is said
  let first = null, later = 0;
  const once = (route) => first ? (later++, route.continue()) : void (first = route);
  await bruno.p.route("**/groups/**", once);
  for (let round = 0; round < 4 && !first; round++) await pass(bruno, 25);
  for (let round = 0; round < 4 && !later; round++) await pass(bruno, 25);
  if (!first || !later) throw new Error("arriving: no second look while the first waited");
  await bruno.p.waitForTimeout(500);
  await first.abort();
  await bruno.p.waitForTimeout(500);
  check((await said.count()) === 0, "a look that gave up is said over later answers");
  await bruno.p.unroute("**/groups/**", once);

  // an answer that never comes is no answer after a minute, and what others do
  // arrives again
  let held = 0, holding = true;
  await bruno.p.route("**/groups/**", (route) => holding ? void held++ : route.continue());
  await bruno.p.reload();
  await bruno.p.locator(".busy").waitFor();
  while (!held) await bruno.p.waitForTimeout(50);
  holding = false;
  await card(anna, T.purchase.openTitle).locator("input[name=purchase]").fill("rice");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await bruno.p.clock.runFor(61000);
  await bruno.p.locator(".busy").waitFor({ state: "detached" });
  await arrives(bruno, card(bruno, "rice"));

  // and also when the clock of the computer is set back
  await bruno.p.clock.setSystemTime(Date.now() - 400000);
  await card(anna, T.purchase.openTitle).locator("input[name=purchase]").fill("soap");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await arrives(bruno, card(bruno, "soap"));

  // a clock a little ahead goes by the server's: what is signed is taken. One
  // that is far ahead has to be put right
  const ahead = async (seconds, goods) => {
    await bruno.p.clock.setSystemTime(Date.now() + seconds * 1000);
    await bruno.p.reload();
    await card(bruno, "soap").waitFor();
    await card(bruno, goods).locator("input").first().fill("1");
    await press(bruno, goods, T.purchase.pledge);
  };
  await ahead(200, "soap");
  await bruno.p.getByRole("status").getByText(T.done.pledged("|").split("|")[0]).waitFor();
  await ahead(2000, "rice");
  await bruno.p.getByRole("alert").getByText(T.refusals.timeAhead).waitFor();

  await close();
  const other = problems.filter((p) => !/ERR_FAILED|Load failed|NetworkError|due to access control/.test(p));
  if (other.length) throw new Error(JSON.stringify(other));
  return "what others do arrives by itself";
}
