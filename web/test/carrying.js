// One person in several browsers: a copy on the server, a file, and a key
// replaced on one of them. Run with a page of a browser that has opened the
// server's address, where anybody can create a group.
async (page) => {
  const url = new URL(page.url()).origin;
  const browser = page.context().browser();
  const visit = async (address) => {
    const context = await browser.newContext({ viewport: { width: 390, height: 844 }, locale: "it-IT" });
    context.setDefaultTimeout(15000);
    const p = await context.newPage();
    await p.goto(address);
    return p;
  };
  const card = (p, title) => p.locator("section").filter({ has: p.getByRole("heading", { name: title, exact: true }) });
  const press = async (p, title, name) => {
    await card(p, title).getByRole("button", { name, exact: true }).click();
    await p.locator(".busy").waitFor({ state: "detached" });
  };
  const fill = (p, title, name, text) => card(p, title).locator(`input[name=${name}]`).fill(text);
  const mine = "Your identity", first = "I already have an identity";
  // what is needed rarely is folded away
  const unfold = (p) =>
    card(p, mine).locator("details:not([open]) > summary").evaluateAll((titles) => titles.forEach((title) => title.click()));
  const said = (p, text) => p.getByRole("status").getByText(text).waitFor();
  const refused = (p, text) => p.getByRole("alert").getByText(text).waitFor();
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const open = async (p, where, name, password) => {
    await fill(p, where, "open-name", name);
    await fill(p, where, "open-password", password);
    await press(p, where, "Open the copy");
  };
  const donate = async (p) => {
    await p.locator("input[name=donate]").fill("1");
    await press(p, "Common fund", "Record a donation");
  };

  const computer = await visit(url);
  await press(computer, "Take part", "Create my identity");
  const who = await computer.locator("code").first().innerText();
  await computer.locator("select[name=majority]").selectOption("moreThanHalf");
  await computer.locator("input[name=silence]").fill("14");
  await computer.locator("input[name=wait]").fill("3");
  await press(computer, "Start a new group", "Create the group");
  const group = computer.url();

  // a copy on the server, with the password the page suggests
  await press(computer, mine, "Suggest a password");
  const words = await card(computer, mine).locator("code").innerText();
  check(words.split(" ").length === 6, "suggested: " + words);
  await fill(computer, mine, "identity-name", "Anna");
  await press(computer, mine, "Leave a copy on the server");
  await said(computer, "A locked copy is on the server");
  check((await card(computer, mine).locator("input[name=identity-password]").inputValue()) === "", "the password stays in the page");
  check(!(await computer.evaluate(() => JSON.stringify(localStorage))).includes(words.split(" ")[0]), "the password is kept");

  // the phone
  const phone = await visit(group);
  await open(phone, first, "Anna", "another password");
  await refused(phone, "no copy for this name and password");
  await open(phone, first, " anna", words);
  await said(phone, "Your identity is in this browser");
  await donate(phone);
  await said(phone, "Added to the common fund");
  await press(computer, "This group", "Read again");
  await donate(computer);
  await said(computer, "Added to the common fund");

  // a file, saved before the key is replaced
  await fill(computer, mine, "identity-password", "parola della nonna");
  await fill(computer, mine, "identity-again", "parola del nonno");
  await press(computer, mine, "Save to a file");
  await refused(computer, "different");
  await fill(computer, mine, "identity-again", "parola della nonna");
  const save = async () => {
    const saving = computer.waitForEvent("download");
    await press(computer, mine, "Save to a file");
    return (await saving).path();
  };
  const old = await save();

  // replaced on the phone: only with the password of the copy
  await unfold(phone);
  await press(phone, mine, "Replace my key");
  await refused(phone, "Your key was not replaced");
  await fill(phone, mine, "identity-name", "Anna");
  await fill(phone, mine, "identity-password", words);
  await press(phone, mine, "Replace my key");
  await said(phone, "on any device");
  await press(computer, "This group", "Read again");
  await donate(computer);
  await refused(computer, "you replaced them elsewhere");
  await unfold(computer);
  await open(computer, mine, "Anna", words);
  await said(computer, "Your identity is in this browser");
  await donate(computer);
  await said(computer, "Added to the common fund");

  // the old file, a new one, a wrong password
  const tablet = await visit(url);
  const file = async (path, password) => {
    await card(tablet, first).locator("input[name=open-file]").setInputFiles(path);
    await fill(tablet, first, "open-password", password);
    await press(tablet, first, "Open the file");
  };
  await file(old, "parola della nonna");
  await refused(tablet, "from before your key was replaced");
  await fill(computer, mine, "identity-password", "parola della nonna");
  await fill(computer, mine, "identity-again", "parola della nonna");
  const now = await save();
  await file(now, "parola");
  await refused(tablet, "This does not open");
  await file(now, "parola della nonna");
  await said(tablet, "Your identity is in this browser");
  check((await tablet.locator("code").first().innerText()) === who, "somebody else came out of the file");

  // the copy is gone when it is deleted
  await press(computer, mine, "Delete the copy on the server");
  await said(computer, "was deleted");
  const last = await visit(url);
  await open(last, first, "Anna", words);
  await refused(last, "no copy for this name and password");
  for (const p of [computer, phone, tablet, last]) await p.context().close();
  return "one identity, by the server and by a file";
}
