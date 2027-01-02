// A member who wants it is told on their device that something waits for them.
// The browser is asked only after a press; who acts says to the server whom to
// tell and nothing more; and what arrives says there is something, in which
// group, in the reader's words. Run with a page of a browser that has opened the
// server, and the words of the page.
async (page, people, T) => {
  const problems = [];
  const { onRules, card, idle, press, said, person, ask, answer, close, byHand, propose, line } =
    people(page.context().browser(), page.url(), T, problems, { parted: true });
  // whose browser keeps what shows a notice with the page closed
  const keeping = people(page.context().browser(), page.url(), T, problems, { parted: true, lasting: true });
  const check = (ok, what) => {
    if (!ok) throw new Error("telling: " + what);
  };
  const { group, you, producers } = T.parts;
  const go = (w, part) =>
    w.p.getByRole("navigation", { name: T.parts.title, exact: true }).getByRole("button", { name: new RegExp("^" + part + "(,|$)") }).click();
  const aside = (w) => w.p.locator('[data-opens="alerts"] .aside').first();
  const wait = async (ready, what) => {
    for (let i = 0; i < 80; i++, await page.waitForTimeout(100)) if (await ready()) return;
    check(false, what);
  };

  // No browser of a test is reached by anybody: this one says where it would
  // be, and the server is not let ask there
  const reachable = async (w, { permission, apple }) => {
    const c = w.p.context();
    if (permission) await c.grantPermissions(["notifications"]);
    await c.addInitScript((apple) => {
      if (apple) {
        Object.defineProperty(navigator, "userAgent", { value: "Mozilla/5.0 (iPhone; CPU iPhone OS 18_0 like Mac OS X)" });
        delete window.PushManager;
        return;
      }
      const buffer = (n, first) => Uint8Array.from({ length: n }, (_, i) => (i ? i : first)).buffer;
      const text = "BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4";
      const point = Uint8Array.from(atob(text.replace(/-/g, "+").replace(/_/g, "/")), (l) => l.charCodeAt(0)).buffer;
      const there = (key) => ({
        endpoint: "https://updates.push.services.mozilla.com/wpush/v2/a-test",
        options: { applicationServerKey: key },
        getKey: (name) => (name === "auth" ? buffer(16, 9) : point),
        unsubscribe: async () => (localStorage.removeItem("test-told"), true),
      });
      const ours = () => Uint8Array.from(JSON.parse(localStorage.getItem("test-told"))).buffer;
      PushManager.prototype.getSubscription = async () => (localStorage.getItem("test-told") ? there(ours()) : null);
      PushManager.prototype.subscribe = async ({ userVisibleOnly, applicationServerKey }) => {
        if (!userVisibleOnly) throw new Error("told in silence");
        localStorage.setItem("test-told", JSON.stringify([...applicationServerKey]));
        return there(ours());
      };
    }, apple);
  };
  const told = [], where = [];
  const listen = async (w) => {
    await w.p.context().route("**/alerts/wake", async (route) => {
      told.push(JSON.parse(route.request().postData()));
      await route.fulfill({ contentType: "application/json", body: '{"asked":true}' });
    });
    w.p.on("request", (r) => {
      if (r.url().endsWith("/sessions")) w.identity = JSON.parse(r.postData()).reader;
    });
    w.p.on("response", (r) => {
      if (r.request().method() === "POST" && r.url().endsWith("/alerts")) where.push([r.status(), r.request().postData()]);
    });
  };

  const anna = await person("anna"), bruno = await keeping.person("bruno"), carla = await person("carla");
  for (const w of [anna, bruno, carla]) await listen(w);
  await reachable(bruno, { permission: true });
  await reachable(carla, { apple: true });
  // where the members still vote on their producers
  await onRules(anna, 4);
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await anna.p.getByRole("navigation", { name: T.parts.title, exact: true }).waitFor();
  const link = anna.p.url(), id = /#group=([\w-]+)/.exec(link)[1];
  check(told.length === 0, "somebody is told of a group with nobody else in it");

  const request = await ask(bruno, link);
  await go(anna, group);
  await line(anna, T.members.title);
  await byHand(anna);
  await anna.p.locator("input[name=add]").fill(request);
  await press(anna, T.members.title, T.members.add);
  await press(anna, T.members.title, T.adding.add);
  await said(anna, T.done.added);
  await wait(() => told.length === 1, "who is let in is not told");
  check(JSON.stringify(told[0]) === JSON.stringify({ who: [bruno.identity] }), "of who is let in the server hears " + JSON.stringify(told[0]));

  // Bruno is told only once he asks, and the page says how it stands
  await bruno.p.reload();
  await idle(bruno);
  await go(bruno, you);
  await aside(bruno).getByText(T.alerts.off, { exact: true }).waitFor();
  check(where.length === 0, "the server hears of a browser that asked nothing");
  await line(bruno, T.alerts.title);
  await card(bruno, T.alerts.title).getByText(T.alerts.says, { exact: true }).waitFor();
  await press(bruno, T.alerts.title, T.alerts.start);
  await said(bruno, T.alerts.started);
  check(where.length > 0 && where.every(([status]) => status === 200), "the server did not take where to tell: " + JSON.stringify(where));
  await card(bruno, T.alerts.title).getByRole("button", { name: T.alerts.stop, exact: true }).waitFor();

  // A producer is voted by all the members
  await go(anna, producers);
  await line(anna, T.supply.propose);
  await propose(anna, "Cascina");
  await wait(() => told.length === 2, "nobody is told of a vote");
  check(JSON.stringify(told[1]) === JSON.stringify({ who: [bruno.identity] }), "of a vote the server hears " + JSON.stringify(told[1]));

  // What arrives shows, in his words, and names the group
  const devtools = await bruno.p.context().newCDPSession(bruno.p);
  const registered = new Promise((done) =>
    devtools.on("ServiceWorker.workerRegistrationUpdated", ({ registrations }) => registrations[0] && done(registrations[0].registrationId)));
  await devtools.send("ServiceWorker.enable");
  const deliver = async (data) =>
    devtools.send("ServiceWorker.deliverPushMessage", { origin: new URL(link).origin, registrationId: await registered, data });
  const shown = () => bruno.p.evaluate(async () => (await (await navigator.serviceWorker.ready).getNotifications()).map((n) => [n.title, n.body, n.data.group]));
  await deliver(JSON.stringify({ group: id }));
  await wait(async () => (await shown()).length === 1, "nothing shows of what arrived");
  const [[title, body, of]] = await shown();
  check((title === T.alerts.waits || title.startsWith(T.alerts.waitsIn(""))) && body === "" && of === id, "what shows is " + JSON.stringify([title, body, of]));
  // of the same group one is enough, and what cannot be read says no less
  await deliver(JSON.stringify({ group: id }));
  await deliver("?");
  // the browser can lose one that arrives while it shows another: sent again, it takes the place of itself
  await wait(async () => {
    if ((await shown()).length === 2) return true;
    await deliver("?");
    return false;
  }, "two for the same group, or none for what is not understood");
  check((await shown()).some(([title]) => title === T.alerts.waits), "what is not understood is not said in the reader's words");

  // It holds after the page is opened again, and ends where it began
  const before = where.length;
  await bruno.p.reload();
  await idle(bruno);
  await wait(() => where.length > before, "a browser opened again is not told of anew");
  await press(bruno, T.alerts.title, T.alerts.stop);
  await said(bruno, T.alerts.stopped);
  await go(bruno, you);
  await aside(bruno).getByText(T.alerts.off, { exact: true }).waitFor();

  // An iPhone tells only from among the apps, and the page says how
  await carla.p.reload();
  await idle(carla);
  await carla.p.getByRole("button", { name: you, exact: true }).click();
  await line(carla, T.alerts.title);
  for (const step of [T.alerts.install, T.alerts.installFirst, T.alerts.installThen, T.alerts.installLast])
    await card(carla, T.alerts.title).getByText(step, { exact: true }).waitFor();

  // Nobody is told by who has not signed in
  for (const [at, body] of [["alerts", { endpoint: "https://web.push.apple.com/a", key: "", auth: "" }], ["alerts/wake", { who: [bruno.identity] }]]) {
    const refused = await fetch(new URL(at, link), { method: "POST", headers: { "Content-Type": "application/json", "Reactivegas-Reads": "9" }, body: JSON.stringify(body) });
    check(refused.status === 401, at + " answers " + refused.status + " to a stranger");
  }
  check(problems.length === 0, problems.join("; "));
  await close();
  await keeping.close();
  return "a member is told on their device when something waits, and the server hears only whom";
}
