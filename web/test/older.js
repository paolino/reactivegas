// Identities made by a version from before the second key, kept in a browser:
// nobody takes them now. One who asked to join is given another when they send
// the request again, and one who was going to create a group, as soon as the
// page is opened. A file of a group from then is told as from an earlier
// version. Run with a page of a browser, the words of the page, the two old
// identities and the old file.
async (page, people, T, old, file) => {
  const problems = [];
  const { card, idle, press, said, person, follow, create, add, admitted, answer, close } =
    people(page.context().browser(), page.url(), T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error("older: " + what);
  };
  const pending = (made, request) => ({
    event: JSON.stringify(made.event), signed: made.signed, request, sent: false,
  });

  const anna = await person("anna");
  const link = await create(anna);

  // Bruno's browser holds, for this group, only what the older page had made:
  // the server never took it
  const bruno = await person("bruno");
  await bruno.p.evaluate(({ identity, group, pending }) => {
    const entry = { server: location.origin, group, identity, tag: "aa", pending };
    localStorage.setItem("group:" + identity, JSON.stringify({ order: 1, entry }));
  }, { identity: old.joining.identity, group: anna.id, pending: pending(old.joining, old.joining.request) });
  await follow(bruno, link);
  await press(bruno, T.groups.notSentTitle, T.groups.sendAgain);
  await said(bruno, T.done.olderRequest);
  const waiting = card(bruno, T.invite.waiting);
  const asked = await waiting.locator("code.request").textContent();
  check(asked !== old.joining.request, "the old request is shown still");
  bruno.id = await waiting.locator("code.mine").innerText();
  check(bruno.id !== old.joining.identity, "the old identifier is shown still");
  await add(anna, asked, T.adding.noIntroduction);
  await admitted(bruno);

  // Dora's browser holds, to create a group, what the older page had made
  const dora = await person("dora");
  await card(dora, T.entrance.startTitle).waitFor();
  await dora.p.evaluate(({ identity, pending }) => {
    const kept = JSON.parse(localStorage.getItem("founder"));
    localStorage.setItem("founder", JSON.stringify({ ...kept, group: identity, identity, pending }));
  }, { identity: old.founder.identity, pending: pending(old.founder, null) });
  await dora.p.reload();
  await idle(dora);
  await said(dora, T.done.olderFounder);
  await answer(dora);
  await press(dora, T.entrance.startTitle, T.entrance.create);
  await card(dora, T.group.title).waitFor();
  check(await dora.p.locator("code.mine").innerText() !== old.founder.identity, "the group is of the old identity");

  // Erin's browser holds what a file saved then gives: the secret, and the
  // identity with no first event. The server does not take it: sending the
  // request again makes another one, and says why
  const erin = await person("erin");
  await erin.p.evaluate(({ secret, identity, group }) => {
    const entry = { server: location.origin, group, identity, tag: "aa" };
    localStorage.setItem("secret:" + secret, "1");
    localStorage.setItem("group:" + identity, JSON.stringify({ order: 1, entry }));
  }, { secret: "02" + "07".repeat(31), identity: old.joining.identity, group: old.joining.group });
  await follow(erin, link.replace(anna.id, old.joining.group));
  await erin.p.getByRole("button", { name: T.groups.askAgain, exact: true }).click();
  await said(erin, T.done.olderRequest);
  check(await card(erin, T.invite.waiting).locator("code.mine").innerText() !== old.joining.identity, "the identity of the file is shown still");

  // A file of a group from before is told as that, not as a changed history
  const carla = await person("carla");
  const start = card(carla, T.moved.startTitle);
  await start.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
  await carla.p.locator("input[name=group-file]").setInputFiles({ name: "group.json", mimeType: "application/json", buffer: file });
  await press(carla, T.moved.startTitle, T.moved.start);
  await carla.p.getByRole("alert").getByText(T.refusals.groupOfBefore).waitFor();

  await close();
  check(!problems.length, problems.join("; "));
  return "old identities are replaced";
}
