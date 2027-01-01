// Whoever runs a server becomes its manager with the PIN they started it with,
// and says from the page who can create a group. `server` was started with the
// PIN; `strange` is the page of somebody else, who has neither PIN nor password.
async (page, strange, visitor, server, pin, T) => {
  const W = T.owner;
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  for (const p of [page, strange, visitor]) p.setDefaultTimeout(30000);
  const press = (p, name) => p.getByRole("button", { name, exact: true }).click();
  const heading = (p, name) => p.getByRole("heading", { name, exact: true });
  const write = (p, name, text) => p.locator(`[name=${name}]`).fill(text);
  const alert = (p, text) => p.getByRole("alert").getByText(text, { exact: true }).waitFor();
  const status = (p, text) => p.getByRole("status").getByText(text, { exact: true }).waitFor();
  const password = "sei parole scelte con calma";
  const takeOver = async (p, given, chosen, again = chosen) => {
    await write(p, "owner-pin", given);
    await write(p, "owner-new", chosen);
    await write(p, "owner-again", again);
    await press(p, W.takeOver);
  };

  // a line of the list, which opens one thing
  const line = (p, title) => p.locator(".lines > button:visible").filter({ has: p.locator("b").getByText(title, { exact: true }) }).click();
  const begin = async (p) => {
    await p.goto(server.url);
    for (const step of [T.join.button, T.first.here, T.first.goOn]) await press(p, step);
    await line(p, T.letter.title);
    await heading(p, T.letter.title).waitFor();
  };

  // Somebody asks for a group, and their email has the link that allows it
  await begin(visitor);
  const asker = (await visitor.locator("main code").innerText()).trim();
  for (const name of ["name", "who", "history", "place", "why"]) await write(visitor, "ask-" + name, "Lipari");
  const email = decodeURIComponent(await visitor.getByRole("link", { name: T.letter.write }).getAttribute("href"));
  const link = /http\S+#allow=\S+/.exec(email)?.[0];
  check(link === server.url + "#allow=" + asker, "the link of the email: " + link);

  // Before there is a manager the link allows nothing: it asks for the PIN
  await page.goto(link);
  await heading(page, W.takeOverTitle).waitFor();
  check((await page.getByRole("button", { name: W.allow, exact: true }).count()) === 0, "allowed before there is a manager");
  await takeOver(page, "000000", password);
  await alert(page, T.refusals.wrongPin);
  await takeOver(page, pin, password, "another");
  await alert(page, T.problem.differentPasswords);
  // the answer is lost on the way back: it was done, and the page finds out
  await page.route("**/owner", async (route) => {
    if (route.request().method() !== "POST") return route.continue();
    await route.fetch();
    await route.abort();
  });
  await takeOver(page, pin, password);
  await status(page, W.tookOver);
  await page.unroute("**/owner");

  // The PIN is spent: whoever comes later finds the place taken
  await strange.goto(server.url);
  await strange.goto(link);
  await strange.getByText(W.elsewhere).waitFor();
  check((await strange.locator("input").count()) === 0, "a browser without an identity is asked for something");
  await begin(strange);
  await strange.goto(link);
  await heading(strange, W.asksTitle).waitFor();
  await strange.getByText(W.elsewhere).waitFor();
  check((await strange.locator("[name=owner-pin]").count()) === 0, "the PIN is asked for again");

  // The one who asks is there, and each yes wants the password
  await heading(page, W.asksTitle).waitFor();
  check((await page.locator("main code").first().innerText()).trim() === asker, "another identifier is shown");
  await press(page, W.allow);
  await alert(page, W.writePassword);
  await write(page, "owner-password", "not this one");
  await press(page, W.allow);
  await alert(page, W.wrongPassword);
  await press(visitor, T.letter.lookAgain);
  await visitor.getByRole("status").getByText(T.letter.notYet).waitFor();
  await write(page, "owner-password", password);
  await press(page, W.allow);
  await status(page, W.allowed);
  await heading(page, W.title).waitFor();
  check((await page.locator("[name=owner-password]").inputValue()) === "", "the password stays in the page");
  await page.getByText(asker).waitFor();
  check(new URL(page.url()).hash === "#owner", "the address still asks: " + page.url());

  // Somebody else has no way in, whatever password they write: the same one too
  await press(strange, T.owner.notNow);
  await write(strange, "owner-password", password);
  await press(strange, W.show);
  await alert(strange, T.refusals.notTheOwner);
  check((await strange.getByText(asker).count()) === 0, "shown to a stranger who is allowed");

  // What was allowed by hand is taken back; what was used is not
  const other = "F" + "A".repeat(43);
  await page.getByText(W.byHand).click();
  await write(page, "owner-allow", other);
  await write(page, "owner-password", password);
  await page.locator("[name=owner-password]").press("Enter");
  await status(page, W.allowed);
  await write(page, "owner-password", password);
  await page.locator(".row", { hasText: other }).getByRole("button", { name: W.disallow }).click();
  await status(page, W.disallowed);
  check((await page.getByText(other).count()) === 0, "still allowed after it was taken back");

  // The yes serves: the group is created, and the manager sees that it was
  await press(visitor, T.letter.lookAgain);
  await heading(visitor, T.entrance.startTitle).waitFor();
  await press(visitor, T.start.begin);
  await press(visitor, T.start.next);
  for (const [question, answer] of [
    [T.settings.needs, T.settings.moreThanHalf], [T.settings.silence, T.day(14)], [T.settings.wait, T.day(3)],
  ]) {
    await visitor.getByRole("group", { name: question, exact: true }).getByRole("button", { name: answer, exact: true }).click();
    await press(visitor, T.start.next);
  }
  await press(visitor, T.entrance.create);
  await visitor.getByRole("button", { name: T.parts.group, exact: true }).waitFor();
  // the group is still told its name, which the page keeps too
  await visitor.locator(".busy").waitFor({ state: "detached" });
  // Whoever manages the server has nobody to ask for a group of their own: the
  // password, and the questions begin
  await page.goto(server.url);
  await line(page, T.entrance.startTitle);
  await heading(page, T.entrance.startTitle).waitFor();
  await page.getByText(W.ownGroup, { exact: true }).waitFor();
  check((await heading(page, T.letter.title).count()) === 0, "the manager is asked for an email to themselves");
  await press(page, T.start.begin);
  await alert(page, W.writePassword);
  await write(page, "owner-password", "not this one");
  await press(page, T.start.begin);
  await alert(page, W.wrongPassword);
  check((await page.locator("[name=new-group]").count()) === 0, "a group begins without the password");
  await write(page, "owner-password", password);
  await press(page, T.start.begin);
  await page.locator("[name=new-group]").fill("Salina");
  await press(page, T.start.next);
  for (const [question, answer] of [
    [T.settings.needs, T.settings.moreThanHalf], [T.settings.silence, T.day(14)], [T.settings.wait, T.day(3)],
  ]) {
    await page.getByRole("group", { name: question, exact: true }).getByRole("button", { name: answer, exact: true }).click();
    await press(page, T.start.next);
  }
  await press(page, T.entrance.create);
  // the line may carry how many things wait there
  const you = page.getByRole("navigation", { name: T.parts.title, exact: true }).locator("button", { hasText: T.parts.you });
  await you.waitFor();
  await page.locator(".busy").waitFor({ state: "detached" });
  // from anywhere in the group, its name on top leads to one's groups
  const toGroups = async () => {
    await page.locator("header .to-groups").click();
    await line(page, T.entrance.startTitle);
  };
  // one yes for one group: the next one asks for the password again, and is
  // found where one's groups are
  await you.click();
  await toGroups();
  await page.getByText(W.ownGroup, { exact: true }).waitFor();
  // a password that could not be used is not left there for whoever comes next
  await write(page, "owner-password", password);
  await page.route("**/owner", (route) => (route.request().method() === "POST" ? route.abort() : route.continue()));
  await press(page, T.start.begin);
  await page.getByRole("alert").waitFor();
  await page.unroute("**/owner");
  await page.getByRole("button", { name: T.groups.title, exact: true }).click();
  await page.locator("section .lines > button").first().click();
  await you.click();
  await toGroups();
  check((await page.locator("[name=owner-password]").inputValue()) === "", "the manager's password stays in the page");
  // the yes is recorded and what follows it is lost: it is not said to be missing
  await write(page, "owner-password", password);
  await page.route("**/new-groups**", (route) => route.abort());
  await press(page, T.start.begin);
  await page.getByRole("alert").waitFor();
  check((await page.getByText(T.letter.notYet).count()) === 0, "the manager is told to ask the manager");
  await page.unroute("**/new-groups**");
  await page.goto(server.url + "/#owner");
  // The names a person gave are theirs: the link of another's email, opened by
  // mistake, leaves them as they are
  const names = () => visitor.evaluate(() => JSON.parse(localStorage.getItem("names")));
  await visitor.evaluate((i) => localStorage.setItem("names", JSON.stringify({ ...JSON.parse(localStorage.getItem("names")), [i]: "Dora" })), other);
  const before = await names();
  check(before[other] === "Dora", "the name was not kept");
  await visitor.goto(link);
  await heading(visitor, W.asksTitle).waitFor();
  check(JSON.stringify(await names()) === JSON.stringify(before), "opening a link changed the names: " + JSON.stringify(await names()));
  await page.reload();
  await write(page, "owner-password", password);
  await press(page, W.show);
  await page.getByText(W.created).first().waitFor();
  // the manager's own yes, given above and not used, can be taken back; used ones cannot
  check((await page.getByRole("button", { name: W.disallow }).count()) === 1, "not only the yes that was not used can be taken back");
  await write(page, "owner-password", password);
  await page.getByRole("button", { name: W.disallow }).click();
  await status(page, W.disallowed);
  check((await page.getByRole("button", { name: W.disallow }).count()) === 0, "a used yes can be taken back");

  // Started again with the same PIN it takes none; with a new one, whoever has
  // it takes over, and the one before can say nothing more
  await server.stop();
  await server.start();
  await strange.reload();
  await heading(strange, W.title).waitFor();
  check((await strange.locator("[name=owner-pin]").count()) === 0, "a spent PIN is taken");
  await server.stop();
  await server.start("--ask-at", "ada@example.org", "--owner-pin", "a new one");
  await strange.reload();
  await strange.getByText(W.againTitle).click();
  await takeOver(strange, "a new one", "un'altra password lunga");
  await status(strange, W.tookOver);
  await write(page, "owner-password", password);
  await press(page, W.show);
  await alert(page, T.refusals.notTheOwner);
  // whoever has the place and writes a wrong PIN is told so
  await server.stop();
  await server.start("--ask-at", "ada@example.org", "--owner-pin", "a third one");
  await strange.reload();
  await strange.getByText(W.againTitle).click();
  await takeOver(strange, "a thirds one", "un'altra password lunga");
  await alert(strange, T.refusals.wrongPin);
  // nor is it said to be done when the message never left
  await strange.route("**/owner", (route) => (route.request().method() === "POST" ? route.abort() : route.continue()));
  await takeOver(strange, "a third one", "un'altra password lunga");
  await strange.getByRole("alert").waitFor();
  check((await strange.getByText(W.tookOver, { exact: true }).count()) === 0, "said to be done, and it was not");
  await strange.unroute("**/owner");

  // Too many wrong PINs are not "nobody manages it", and where anybody can
  // create a group there is nothing to allow
  await strange.route("**/owner", (route) =>
    route.fulfill({ json: { key: null, open: false, worn: true, onRequest: true } }));
  await strange.reload();
  await strange.getByText(W.worn).waitFor();
  await strange.unroute("**/owner");
  await server.stop();
  await server.start("--owner-pin", "");
  await strange.reload();
  await strange.getByText(W.anybody).waitFor();
  check((await strange.locator("input").count()) === 0, "something is asked where nothing is decided");
  return "the PIN once, the password at each yes, and a new PIN for a new manager";
}
