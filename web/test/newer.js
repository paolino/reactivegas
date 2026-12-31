// A history that holds a kind of key this program does not know was written by
// a newer one: wherever it is read it is told as that, never as false. Run with
// a page of a browser, the words of the page, such a history and such a
// request to join.
async (page, people, T, history, request) => {
  const problems = [];
  const { card, idle, press, person, follow, create, byHand, askToJoin, again, close } =
    people(page.context().browser(), page.url(), T, problems);
  const told = (w, where) =>
    w.p.getByRole("alert").getByText(T.refusals.newerKind).first().waitFor().catch(() => {
      throw new Error("newer: " + where + " is not told as of a newer kind");
    });

  const anna = await person("anna");
  const link = await create(anna);

  // a request to join this group, as a newer program writes it
  const [marker, body] = request.trim().split(":");
  const written = { ...JSON.parse(Buffer.from(body, "base64url")), group: anna.id };
  await byHand(anna);
  await anna.p.locator("input[name=add]").fill(marker + ":" + Buffer.from(JSON.stringify(written)).toString("base64url"));
  await press(anna, T.members.title, T.members.add);
  await told(anna, "a request");

  // what the server shows
  const events = JSON.parse(history);
  const shown = (route) =>
    route.fulfill({ json: { head: "", kels: [{ prefix: "newer", tip: events.at(-1).event.d }], news: { newer: events } } });
  await anna.p.context().route("**/groups/*/news", shown);
  await again(anna);
  await told(anna, "the history a server shows");
  await anna.p.context().unroute("**/groups/*/news", shown);

  // the browser's own copy, when the server does not answer
  await again(anna);
  await card(anna, T.group.title).waitFor();
  await anna.p.evaluate(async ({ group, history }) => {
    const db = await new Promise((done, fail) => {
      const opening = indexedDB.open("reactivegas", 1);
      opening.onsuccess = () => done(opening.result);
      opening.onerror = () => fail(opening.error);
    });
    await new Promise((done, fail) => {
      const all = db.transaction("groups", "readwrite");
      const groups = all.objectStore("groups");
      const asked = groups.get(group);
      asked.onsuccess = () => groups.put({ ...asked.result, histories: { ...asked.result.histories, newer: history } }, group);
      all.oncomplete = done;
      all.onerror = () => fail(all.error);
    });
    db.close();
  }, { group: anna.id, history: JSON.parse(history) });
  const before = problems.length;
  const silent = /\/(groups|challenges|sessions|kel|lists|copies)(\/|$|\?)/;
  await anna.p.context().route(silent, (route) => route.abort());
  await again(anna);
  await told(anna, "the browser's own copy");
  // what the browser says of the requests cut off here is no fault of the page
  problems.push(...problems.splice(before).filter((said) => !said.includes("Failed to load resource")));
  await anna.p.close();

  // a file a group is started from
  const carla = await person("carla");
  const start = card(carla, T.moved.startTitle);
  await start.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  const file = JSON.stringify({ copy: "kelgroups 1", group: anna.id, kels: [JSON.parse(history)] });
  await carla.p.locator("input[name=group-file]").setInputFiles({ name: "group.json", mimeType: "application/json", buffer: Buffer.from(file) });
  await press(carla, T.moved.startTitle, T.moved.start);
  await told(carla, "a file");

  // a server that refuses a request as of a newer kind: the identity is kept
  const bruno = await person("bruno");
  await bruno.p.context().route("**/kel", (route) => route.request().method() === "POST"
    ? route.fulfill({ status: 422, contentType: "application/json", body: JSON.stringify({ error: "newerKind", detail: "" }) })
    : route.continue());
  await follow(bruno, link);
  await askToJoin(bruno);
  await told(bruno, "a refused request");
  const held = await bruno.p.evaluate((group) =>
    Object.entries(localStorage).some(([name, value]) => name.startsWith("group:") && value.includes(group)), anna.id);
  if (!held) throw new Error("newer: the identity a server refused as of a newer kind was let go");

  await close();
  if (problems.length) throw new Error("newer: " + problems.join("; "));
  return "a newer kind is told as that";
}
