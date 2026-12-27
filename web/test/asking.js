// A server that gives groups to those who ask by email: the page writes the
// email and offers no group until its owner says yes, and then one. `allow`
// does what the owner does, for the identifier found in the email.
async (page, allow, T) => {
  page.setDefaultTimeout(8000);
  const press = (name) => page.getByRole("button", { name, exact: true }).click();
  const heading = (name) => page.getByRole("heading", { name, exact: true });
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  await press(T.join.button);
  await heading(T.letter.title).waitFor();
  check((await heading(T.entrance.startTitle).count()) === 0, "a group is offered to somebody not allowed");

  // Whoever has talked with the owner already needs no email
  const shownFirst = (await page.locator("main code").innerText()).trim();
  await page.getByRole("button", { name: T.group.copyIdentifier, exact: true }).waitFor();

  const told = {
    "ask-name": "GAS Lipari & friends",
    "ask-who": "Anna, for twelve families.",
    "ask-history": "Since 2009.\nWe used a notebook.",
    "ask-place": "Lipari, perché è un'isola",
    "ask-why": "Nobody can check the notebook + we lose 10% of it?",
  };
  const email = page.getByRole("link", { name: T.letter.write });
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
  await press(T.letter.copy);
  await page.getByRole("alert").getByText(T.problem.cannotCopy).waitFor();
  const shown = await page.locator("textarea[name=email-text]").inputValue();
  check(shown === body.replace(/\r\n/g, "\n"), "shown to be copied: " + shown);

  // The page has looked, and shown what it found, before the owner says yes
  const answered = page.waitForResponse((r) => r.url().includes("/new-groups/"));
  await press(T.letter.lookAgain);
  await answered;
  await page.getByRole("button", { name: T.letter.lookAgain }).click({ trial: true });
  check((await heading(T.entrance.startTitle).count()) === 0, "a group is offered before the yes");
  const asked = body.trim().split("\n").pop();
  check(asked === shownFirst, "the email has another identifier: " + asked);
  await allow(asked);
  await press(T.letter.lookAgain);
  await heading(T.entrance.startTitle).waitFor();
  for (const [question, answer] of [
    [T.settings.needs, T.settings.moreThanHalf], [T.settings.silence, T.day(14)], [T.settings.wait, T.day(3)],
  ])
    await page.getByRole("group", { name: question, exact: true }).getByRole("button", { name: answer, exact: true }).click();
  await press(T.entrance.create);
  await press(T.parts.group);
  await heading(T.members.title).waitFor();

  // the badge says that the name is still to be told
  await page.getByRole("button", { name: new RegExp("^" + T.parts.you) }).click();
  await press(T.group.another);
  await heading(T.letter.title).waitFor();
  check((await heading(T.entrance.startTitle).count()) === 0, "a second group is offered");
  return "asked, allowed, created one group";
}
