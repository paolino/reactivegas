// Three people, three browser profiles, one group: election, collection,
// pledge, vote, purchase, refund; then somebody never added and somebody
// removed, a second group, and a server that refuses. Run with a page of a
// browser that has opened the server's address.
async (page, people, T) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const problems = [];
  const { toGroups, settle, settled, card, again, idle, press, said, person, follow, create, ask, add, admitted, askToJoin, close, somebody, keep, line } = people(browser, url, T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  // Answer the next such request, and only that one. The interception stays:
  // taken away while the page's next request is on its way, it can leave that
  // request unanswered.
  const once = async (w, pattern, answer) => {
    let answered = false;
    await w.p.route(pattern, (route) => {
      if (answered) return route.fallback();
      answered = true;
      return answer(route);
    });
  };
  const refused = async (w, text) => w.p.getByRole("alert").getByText(text).waitFor({ timeout: 5000 });
  // In another language no English is left, identifiers aside
  const noEnglish = async (w) => {
    if (T.code === "en") return;
    const shown = await w.p.locator("main").evaluate((main) => {
      const copy = main.cloneNode(true);
      copy.querySelectorAll("code, select[name=language]").forEach((e) => e.remove());
      document.body.append(copy);
      copy.querySelectorAll("details").forEach((e) => (e.open = true));
      const text = copy.innerText;
      copy.remove();
      return text;
    });
    const left = shown.match(/(^|\s)(the|you|your|is|are|of|and|members?|group|pledged?|vote|admins?|cash|purchase)(?=[\s.,:]|$)/i);
    if (left) problems.push(w.name + " reads English: " + shown.slice(Math.max(0, left.index - 40), left.index + 40));
  };
    // folded away until it is needed
  const replace = async (w) => {
    await keep(w, T.identity.replace);
    await press(w, T.identity.title, T.identity.replaceNow);
  };
  const row = (w, name) => card(w, T.members.title).locator("details:has(> summary .who)").filter({ has: w.p.locator(".who", { hasText: name }) });
  const inRow = async (w, r, name) => {
    await r.getByRole("button", { name, exact: true }).click();
    await idle(w);
  };
  // How many of the cards only a member sees are shown
  const reads = async (w) => (await card(w, T.members.title).count()) + (await card(w, T.account.title).count());

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");

  const link = await create(anna);
  for (const w of [bruno, carla]) {
    const request = await ask(w, link);
    check((await reads(w)) === 0, w.name + " reads the group before being added");
    await noEnglish(w);
    await add(anna, request, T.adding.noIntroduction);
    const r = row(anna, w.id.slice(0, 10));
    await r.locator("> summary").click();
    await r.locator("input").fill(w.name);
    await inRow(anna, r, T.members.save);
    await admitted(w);
  }
  // somebody who asked and was not added reads nothing
  const dora = await person("dora");
  await ask(dora, link);
  await press(dora, T.invite.waiting, T.group.readAgain);
  check((await reads(dora)) === 0, "a stranger reads the group");
  await noEnglish(dora);

  // election: one admin decides alone, then two decide together
  await inRow(anna, row(anna, "bruno"), T.members.grant);
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);
  await again(bruno);
  const carlaAtBruno = row(bruno, carla.id.slice(0, 10));
  await carlaAtBruno.locator("> summary").click();
  await inRow(bruno, carlaAtBruno, T.members.grant);
  await again(anna);
  await press(anna, T.proposals.title, T.proposals.approve);

  // collection
  for (const [id, amount] of [[bruno.id, "50"], [carla.id, "100,50"]]) {
    await anna.p.locator("select[name=cash-member]").selectOption(id);
    await anna.p.locator("input[name=cash]").fill(amount);
    await press(anna, T.cash.title, T.cash.deposit);
    await said(anna, somebody((name) => T.done.deposited(T.amount(Math.round(parseFloat(amount.replace(",", ".")) * 100)))(name)));
  }

  // pledge
  await anna.p.locator("input[name=purchase]").fill("oil");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await again(bruno);
  await bruno.p.locator("input[name=pledge-oil]").fill("900");
  await press(bruno, "oil", T.purchase.pledge);
  await refused(bruno, T.refusals.balanceTooLow);
  await bruno.p.locator("input[name=pledge-oil]").fill("20");
  await press(bruno, "oil", T.purchase.pledge);
  await again(carla);
  await carla.p.locator("input[name=pledge-oil]").fill("30");
  await press(carla, "oil", T.purchase.pledge);
  await again(anna);
  await press(anna, "oil", T.purchase.accept);
  await press(anna, "oil", T.purchase.accept);

  // vote and purchase
  await press(anna, "oil", T.purchase.ask);
  await again(bruno);
  await press(bruno, "oil", T.vote.yes);
  await again(carla);
  await press(carla, "oil", T.vote.yes);
  await again(anna);
  await settle(anna, "oil");
  await said(anna, settled(5000));

  // refund
  await again(bruno);
  await bruno.p.locator("input[name=purchase]").fill("wine");
  await press(bruno, T.purchase.openTitle, T.purchase.open);
  await again(carla);
  await carla.p.locator("input[name=pledge-wine]").fill("10");
  await press(carla, "wine", T.purchase.pledge);
  await again(bruno);
  await press(bruno, "wine", T.purchase.accept);
  await press(bruno, "wine", T.purchase.ask);
  for (const w of [anna, carla]) {
    await again(w);
    await press(w, "wine", T.vote.no);
  }
  await again(bruno);
  await press(bruno, "wine", T.purchase.close);
  // a browser with all that Bruno's had: refused once he replaces his key
  const lost = { name: "lost", p: await (await browser.newContext({ storageState: await bruno.p.context().storageState(), locale: T.code })).newPage() };
  lost.p.setDefaultTimeout(30000);
  await lost.p.goto(link);
  await lost.p.getByRole("button", { name: T.parts.money, exact: true }).click();
  await replace(bruno);
  await said(bruno, T.done.keyReplaced);
  await line(lost, T.fund.title);
  await lost.p.locator("input[name=donate]").fill("9");
  await press(lost, T.fund.title, T.fund.donate);
  await refused(lost, T.refusals.notProven);
  await lost.p.context().close();
  // two tabs at once: one has read the history, the other replaces the key
  // before the first goes on. What the slow one keeps is not written over it.
  const slow = { name: "slow", p: await bruno.p.context().newPage() };
  await slow.p.goto(link);
  await idle(slow);
  let read, go;
  const hasRead = new Promise((r) => (read = r)), goOn = new Promise((r) => (go = r));
  await once(slow, "**/kel/*", async (route) => {
    const response = await route.fetch();
    read();
    await goOn;
    await route.fulfill({ response });
  });
  await keep(slow, T.identity.replace);
  await card(slow, T.identity.title).getByRole("button", { name: T.identity.replaceNow }).click();
  await hasRead;
  await replace(bruno);
  await said(bruno, T.done.keyReplaced);
  go();
  await slow.p.getByRole("alert").waitFor();
  await slow.p.close();
  await bruno.p.reload();
  await idle(bruno);
  await replace(bruno);
  await said(bruno, T.done.keyReplaced);
  await bruno.p.locator("input[name=donate]").fill("5");
  await press(bruno, T.fund.title, T.fund.donate);
  await said(bruno, T.done.donated(T.amount(500)));
  await again(carla);

  const balance = (w) => card(w, T.account.title).locator(".big").innerText();
  const result = { bruno: await balance(bruno), carla: await balance(carla), anna: await balance(anna), problems };
  const want = { bruno: T.amount(2500), carla: T.amount(7050), anna: T.amount(0) };
  for (const w of [anna, bruno, carla]) await noEnglish(w);
  for (const k of Object.keys(want)) if (result[k] !== want[k]) throw new Error(JSON.stringify(result));

  // a second group: bruno asks to join it as the one anna knows in the first
  const choir = new URLSearchParams(new URL(link).hash.slice(1)).get("group");
  await anna.p.locator(`input[name=group-name]`).fill("choir");
  await press(anna, T.group.title, T.groups.sayName);
  await said(anna, T.done.groupNamed);
  await toGroups(anna);
  const club = await create(anna);
  await add(anna, await ask(bruno, club, choir), T.adding.checked("bruno")("choir"));
  await row(anna, "bruno").waitFor();
  await admitted(bruno);
  // a removed member reads it no more
  await add(anna, await ask(carla, club), T.adding.noIntroduction);
  const gone = row(anna, carla.id.slice(0, 10));
  await admitted(carla);
  await gone.locator("> summary").click();
  await inRow(anna, gone, T.members.remove);
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);
  await again(carla);
  await card(carla, T.account.outside).waitFor();
  check((await reads(carla)) === 0, "a removed member reads the group");
  await noEnglish(carla);
  // a new key is in every group
  await replace(bruno);
  await said(bruno, T.done.keyReplaced);
  await toGroups(bruno);
  await card(bruno, T.groups.title).getByText(T.groups.member, { exact: true }).nth(1).waitFor();
  check((await bruno.p.getByRole("alert").count()) === 0, "replacing the key left something undone");
  await follow(bruno, link);
  await bruno.p.locator("input[name=donate]").fill("1");
  await press(bruno, T.fund.title, T.fund.donate);
  await said(bruno, T.done.donated(T.amount(100)));

  const refusal = (status, error, detail) => (route) =>
    route.fulfill({ status, contentType: "application/json", body: JSON.stringify({ error, detail }) });
  const moved = "https://gas.example.org";
  const kept = (w) => w.p.evaluate(() => Object.keys(localStorage).filter((name) => name.startsWith("group:")).length);
  const emma = await person("emma");
  // what is no group is refused, and nothing is kept of it
  await emma.p.locator("input[name=join-group]").fill(choir.slice(0, -1));
  await press(emma, T.groups.askTitle, T.groups.ask);
  await refused(emma, T.refusals.notAnIdentifier);
  await noEnglish(emma);
  check((await kept(emma)) === 0, "something is kept of a request for what is no group");
  // a server with no room: the request is kept, and sent again later
  await follow(emma, link);
  await once(emma, "**/kel", refusal(429, "tooManyWaiting", ""));
  await askToJoin(emma);
  await refused(emma, T.refusals.tooManyWaiting);
  await noEnglish(emma);
  check((await kept(emma)) === 1, "a request kept for later is not kept");
  // the person's list is brought up to date meanwhile, and then the server
  // refuses it for its group: nothing of it stays, here or in the list
  await follow(emma, link);
  await once(emma, "**/kel", refusal(410, "movedAway", moved));
  await press(emma, T.groups.notSentTitle, T.groups.sendAgain);
  await refused(emma, T.problem.movedTo(moved));
  await card(emma, T.invite.invited).waitFor();
  check((await kept(emma)) === 0, "a request refused for its group is kept");
  await follow(emma, link);
  await card(emma, T.invite.invited).waitFor();
  check((await kept(emma)) === 0, "a request refused for its group came back from the list");
  // on a slow line it is said that nothing went to anybody yet
  let heard;
  const slowly = new Promise((done) => (heard = done));
  await once(emma, "**/kel", async (route) => {
    await slowly;
    await refusal(429, "tooManyWaiting", "")(route);
  });
  const asks = askToJoin(emma);
  await emma.p.getByRole("status").getByText(T.groups.preparing).waitFor();
  await noEnglish(emma);
  heard();
  await asks;
  await card(emma, T.groups.notSentTitle).waitFor();
  // with room again it is sent again, and once more if it did not arrive
  await press(emma, T.groups.notSentTitle, T.groups.sendAgain);
  await card(emma, T.invite.waiting).locator("code.request").waitFor({ state: "attached" });
  // a web server in front answers for itself, and the page says what it means
  const front = [[429, "status429"], [503, "status503"], [413, "status413"], [502, "status502"]];
  for (const [status, name] of front) {
    const answer = (route) => route.fulfill({ status, contentType: "text/html", body: "<html>no</html>" });
    await anna.p.route("**/groups/**", answer);
    await again(anna);
    // where it cannot reach the group's server, the page has its own copy
    if (status > 500) await card(anna, T.kept.title).waitFor();
    else await refused(anna, T.refusals[name]);
    await anna.p.unroute("**/groups/**", answer);
  }
  // a server put back to an older file: what it answers now is kept, more is
  // signed, and then it answers as before
  let older;
  const readingGroup = /\/groups\/[^/]+(\/news)?$/;
  // of the group as it was, what comes after what the page says it has
  const asBefore = (route) => {
    const { news, ...index } = older;
    if (route.request().method() === "GET") return route.fulfill({ json: index });
    const { have } = route.request().postDataJSON();
    const after = Object.entries(news).map(([who, events]) => [who, events.slice((have[who] ?? -1) + 1)]);
    return route.fulfill({ json: { ...index, news: Object.fromEntries(after.filter(([, events]) => events.length)) } });
  };
  const keeping = async (route) => {
    if (route.request().method() === "GET") return route.fallback();
    older = await (await route.fetch({ postData: JSON.stringify({ have: {} }) })).json();
    return asBefore(route);
  };
  const missingCard = card(anna, T.lost.title);
  const record = async () => {
    await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
    await anna.p.locator("input[name=cash]").fill("1");
    await press(anna, T.cash.title, T.cash.deposit);
  };
  // the list of one's groups cannot be brought up to date: it is said at once,
  // and nothing else can be pressed while the group is still being read
  let release;
  const held = new Promise((done) => (release = done));
  const noList = (route) => route.fulfill({ status: 503, body: "" });
  const stillReading = async (route) => {
    await held;
    await route.fallback();
  };
  await anna.p.route("**/lists/*", noList);
  await anna.p.route("**/groups/**", stillReading);
  await anna.p.reload();
  const readAgain = card(anna, T.group.title).getByRole("button", { name: T.group.readAgain, exact: true });
  const notSynced = T.problem.notSynced("\u0000").split("\u0000")[0];
  await anna.p.getByRole("alert").getByText(notSynced).waitFor();
  check(await readAgain.isDisabled(), "a button can be pressed in the middle of a reading");
  release();
  await idle(anna);
  await anna.p.unroute("**/lists/*", noList);
  await anna.p.unroute("**/groups/**", stillReading);
  // a second admin, whose cash Anna can collect
  await row(anna, "bruno").locator("> summary").click();
  await inRow(anna, row(anna, "bruno"), T.members.grant);
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);
  await anna.p.route(readingGroup, keeping);
  await again(anna);
  await anna.p.unroute(readingGroup, keeping);
  await record();
  await said(anna, somebody((name) => T.done.deposited(T.amount(100))(name)));
  // one old reading is not yet lost actions: the group is read again first.
  check(Object.keys(older.news).length > 0, "no history was kept to answer with");
  let given = false;
  const onceOld = (route) => {
    if (given) return route.fallback();
    given = route.request().method() === "POST";
    return asBefore(route);
  };
  await anna.p.route(readingGroup, onceOld);
  await again(anna);
  check(given && (await missingCard.count()) === 0, "one old reading is taken for lost actions");
  await anna.p.unroute(readingGroup, onceOld);
  // answered so every time, it is said, and nothing is signed until it has them again
  const restored = asBefore;
  await anna.p.route(readingGroup, restored);
  // a button drawn before the server was put back: that actions are missing is
  // said, and nothing is asked about what it showed
  await anna.p.locator("select[name=between-from]").selectOption(bruno.id);
  await anna.p.locator("input[name=between-cash]").fill("1000");
  await press(anna, T.between.title, T.cash.collect);
  await refused(anna, T.lost.nothingSigned);
  await again(anna);
  await missingCard.waitFor();
  await noEnglish(anna);
  // the server had signed what it lost: the proof goes to a file
  const [proof] = await Promise.all([
    anna.p.waitForEvent("download"),
    missingCard.getByRole("button", { name: T.server.saveProof, exact: true }).click(),
  ]);
  const proven = [];
  for await (const chunk of await proof.createReadStream()) proven.push(chunk);
  const { signedBefore, actionsShownNow } = JSON.parse(Buffer.concat(proven));
  const [, , howMany, lastSigned] = signedBefore.text.split("\n");
  check(Number(howMany) > actionsShownNow.length && !actionsShownNow.includes(lastSigned), "the proof proves nothing");
  await said(anna, T.server.proofSaved);
  // the group is shown as it was last read, and there is nothing to sign with
  check((await anna.p.locator("select[name=cash-member]").count()) === 0, "cash can be recorded while actions are missing");
  // nobody goes on without them alone: the server has to have them again
  await missingCard.getByText(T.lost.who).waitFor();
  await again(anna);
  await missingCard.waitFor();
  await anna.p.unroute(readingGroup, restored);
  await again(anna);
  check((await missingCard.count()) === 0, "what the server has again is said to be missing");
  // a server that signs nothing is said to be so, until it signs again
  const unsigned = async (route) => {
    const response = await route.fetch();
    const { said: _, ...rest } = await response.json();
    await route.fulfill({ response, json: rest });
  };
  await anna.p.route("**/groups/**", unsigned);
  await again(anna);
  await card(anna, T.server.title).getByText(T.server.unsigned).waitFor();
  await noEnglish(anna);
  await anna.p.unroute("**/groups/**", unsigned);
  await again(anna);
  check((await card(anna, T.server.title).count()) === 0, "a server that signs is said not to");
  // a server that takes an action, signs that it has it and shows the group
  // without it: that is said, and its word is kept as the proof
  await anna.p.route(readingGroup, keeping);
  await again(anna);
  await anna.p.unroute(readingGroup, keeping);
  await anna.p.route(readingGroup, restored);
  await record();
  await refused(anna, T.lost.withheld);
  await missingCard.getByRole("button", { name: T.server.saveProof, exact: true }).waitFor();
  check((await missingCard.getByText(T.kept.hasMissing).count()) === 0, "a copy older than the action is said to have it");
  await again(anna);
  await missingCard.getByRole("button", { name: T.server.saveProof, exact: true }).waitFor();
  await anna.p.unroute(readingGroup, restored);
  await again(anna);
  check((await missingCard.count()) === 0, "an action that is there is said to be missing");
  // who is no longer let in, and had read the group, is told of both ways
  const before = T.lost.before("\u0000").split("\u0000")[0];
  await again(bruno);
  await bruno.p.route("**/groups/**", refusal(403, "notAMember", ""));
  await again(bruno);
  await card(bruno, T.account.outside).getByText(T.groups.noMore, { exact: true }).waitFor();
  await card(bruno, T.account.outside).locator("summary").getByText(T.groups.notRemoved, { exact: true }).click();
  await card(bruno, T.account.outside).getByText(before).waitFor();
  await noEnglish(bruno);
  // a group that moved says where it went
  await anna.p.route("**/groups/**", refusal(410, "movedAway", moved));
  await again(anna);
  await refused(anna, T.problem.movedTo(moved));

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return result;
}
