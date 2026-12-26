// Identities made by a version from before the second key, kept in a browser:
// nobody takes them now. One who asked to join is given another when they send
// the request again, and one who was going to create a group, when they press
// to create it. Run with a page of a browser, the words of the page and the
// two old identities.
async (page, people, T, old) => {
  const problems = [];
  const { card, idle, press, said, person, create, ask, add, admitted, answer, close } =
    people(page.context().browser(), page.url(), T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error("older: " + what);
  };
  const pending = (made, request) => ({
    event: JSON.stringify(made.event), signed: made.signed, request, sent: false,
  });

  const anna = await person("anna");
  const link = await create(anna);

  // Bruno's browser holds, for this group, what the older page had made
  const bruno = await person("bruno");
  await ask(bruno, link);
  await bruno.p.evaluate(({ identity, pending }) => {
    for (const key of Object.keys(localStorage).filter((k) => k.startsWith("group:"))) {
      const kept = JSON.parse(localStorage.getItem(key));
      localStorage.removeItem(key);
      kept.entry.identity = identity;
      kept.entry.pending = pending;
      localStorage.setItem("group:" + identity, JSON.stringify(kept));
    }
  }, { identity: old.joining.identity, pending: pending(old.joining, old.joining.request) });
  await bruno.p.reload();
  await idle(bruno);
  await press(bruno, T.invite.waiting, T.groups.sendAgain);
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
  await answer(dora);
  await press(dora, T.entrance.startTitle, T.entrance.create);
  await said(dora, T.done.olderFounder);
  await answer(dora);
  await press(dora, T.entrance.startTitle, T.entrance.create);
  await card(dora, T.group.title).waitFor();
  check(await dora.p.locator("code.mine").innerText() !== old.founder.identity, "the group is of the old identity");

  await close();
  check(!problems.length, problems.join("; "));
  return "old identities are replaced";
}
