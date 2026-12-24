// A server that gives groups to those who ask by email: the page writes the
// email and offers no group until its owner says yes, and then one. `allow`
// does what the owner does, for the identifier found in the email.
async (page, allow) => {
  page.setDefaultTimeout(8000);
  const press = (name) => page.getByRole("button", { name, exact: true }).click();
  const heading = (name) => page.getByRole("heading", { name, exact: true });
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  await press("Create my identity");
  await heading("Ask for a new group").waitFor();
  check((await heading("Start a new group").count()) === 0, "a group is offered to somebody not allowed");

  const told = {
    "ask-name": "GAS Lipari & friends",
    "ask-who": "Anna, for twelve families.",
    "ask-history": "Since 2009.\nWe used a notebook.",
    "ask-place": "Lipari, perché è un'isola",
    "ask-why": "Nobody can check the notebook + we lose 10% of it?",
  };
  const email = page.getByRole("link", { name: "Write the email" });
  for (const [name, text] of Object.entries(told)) {
    check((await email.count()) === 0, "the email is offered before " + name + " is filled in");
    await page.locator(`[name=${name}]`).fill(text);
  }
  const [to, rest] = (await email.getAttribute("href")).split("?subject=");
  const [subject, body] = rest.split("&body=").map(decodeURIComponent);
  check(to === "mailto:ada@example.org", "sent to " + to);
  check(subject.includes(told["ask-name"]), "about " + subject);
  for (const text of Object.values(told))
    check(body.includes(text.replace("\n", "\r\n")), "the email lacks: " + text);

  // Where the browser cannot copy, the text is shown to be selected
  await page.evaluate(() => Object.defineProperty(navigator, "clipboard", { value: undefined, configurable: true }));
  await press("Copy the text");
  await page.getByRole("alert").getByText("select the text").waitFor();
  const shown = await page.locator("textarea[name=email-text]").inputValue();
  check(shown === body.replace(/\r\n/g, "\n"), "shown to be copied: " + shown);

  // The page has looked, and shown what it found, before the owner says yes
  const answered = page.waitForResponse((r) => r.url().includes("/new-groups/"));
  await press("They said yes: look again");
  await answered;
  await page.getByRole("button", { name: "They said yes: look again" }).click({ trial: true });
  check((await heading("Start a new group").count()) === 0, "a group is offered before the yes");
  allow(body.trim().split("\n").pop());
  await press("They said yes: look again");
  await heading("Start a new group").waitFor();
  await page.locator("select[name=majority]").selectOption("moreThanHalf");
  await page.locator("input[name=silence]").fill("14");
  await page.locator("input[name=wait]").fill("3");
  await press("Create the group");
  await heading("Members").waitFor();

  await press("Another group");
  await heading("Ask for a new group").waitFor();
  check((await heading("Start a new group").count()) === 0, "a second group is offered");
  return "asked, allowed, created one group";
}
