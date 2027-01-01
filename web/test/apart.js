// A page that came from one address and talks to a server at another: two
// people make a group, join it and read it, and nothing of a group is asked of
// where the page came from. Run with a page of a browser, the address the page
// comes from, the server it talks to, and the words of the page.
async (page, from, server, people, T) => {
  const problems = [], contexts = [], given = new Set(), talked = new Set();
  const own = new URL(from.url).origin, theirs = new URL(server.url).origin;
  // the files a page is made of: nothing else may be asked of where it is
  const ofPage = /^\/(|sw\.js|app\.webmanifest|offer-for-ai\.txt|(index|start|rules)\.js|rules\.wasm|style\.css|icon[\w-]*\.(png|svg)|(words|help)\/\w+\.(txt|json))$/;
  const allowed = { "access-control-allow-origin": own, "access-control-allow-headers": "authorization, content-type, reactivegas-reads" };
  const apart = async (context) => {
    contexts.push(context);
    await context.route((url) => url.origin === own, async (route) => {
      const { pathname } = new URL(route.request().url());
      if (!ofPage.test(pathname)) problems.push("asked of where the page is: " + route.request().method() + " " + pathname);
      given.add(pathname);
      const answer = await route.fetch();
      if (pathname !== "/") return route.fulfill({ response: answer });
      const text = await answer.text();
      const body = text.replace('<meta name="server" content="">', `<meta name="server" content="${theirs}">`);
      if (body === text) problems.push("the page has no place for the name of a server");
      return route.fulfill({ response: answer, body });
    });
    // what a server will say by itself to the address it lets in
    await context.route((url) => url.origin === theirs, async (route) => {
      const { pathname } = new URL(route.request().url());
      if (route.request().method() === "OPTIONS") return route.fulfill({ status: 204, headers: allowed });
      if (ofPage.test(pathname)) problems.push("a file of the page asked of the server: " + pathname);
      talked.add(pathname.split("/")[1]);
      const answer = await route.fetch();
      return route.fulfill({ response: answer, headers: { ...answer.headers(), ...allowed } });
    });
    return context;
  };
  const browser = page.context().browser();
  const { person, create, join, again, propose, close } =
    people({ newContext: async (options) => apart(await browser.newContext(options)) }, own, T, problems);
  try {
    const anna = await person("anna"), bruno = await person("bruno");
    await create(anna);
    await join(anna, bruno);
    await propose(bruno, "Forno");
    await again(anna);
    await anna.p.getByText("Forno").first().waitFor({ state: "attached" });
    // kept with the address of the server, not with that of the page
    const kept = await anna.p.evaluate(() => Object.keys(localStorage).filter((name) => name.startsWith("group:"))
      .map((name) => JSON.parse(localStorage.getItem(name)).entry.server));
    if (kept.join() !== theirs) problems.push("the identity is kept for " + kept.join());
    // what an AI is told is fetched with the producers in view, and the help when
    // it is opened: both are the page's own
    await anna.p.goto(anna.p.url().replace(/&view=.*/, "") + "&view=producers");
    await Promise.all([anna.p.waitForResponse((answer) => answer.url().endsWith("/offer-for-ai.txt")), anna.p.reload()]);
    await anna.p.evaluate(() => { location.hash = "#help=guide/money"; });
    await anna.p.locator(".manual h1").waitFor();
    for (const name of ["/", "/index.js", "/rules.wasm", "/help/" + T.code + ".json", "/offer-for-ai.txt"])
      if (!given.has(name)) problems.push("never asked of where the page is: " + name);
    for (const name of ["challenges", "sessions", "kel", "actions", "groups"])
      if (!talked.has(name)) problems.push("never asked of the server: " + name);
  } catch (e) {
    problems.push(e.message.split("\n")[0]);
  } finally {
    // what is still being asked ends with the page
    for (const context of contexts) await context.unrouteAll({ behavior: "ignoreErrors" });
    await close();
  }
  if (problems.length) throw new Error("apart: " + problems.join("; "));
  return "a page from elsewhere talks to its one server";
}
