// Two people ask to join, and strangers take their places before an admin has
// added them; one had replaced their key while waiting. Neither meets a dead
// end: reading again asks again, and who is added goes on with the new key.
// `flood` asks to join a group more often than it has places for. Run with a
// page of a browser that has opened the server's address.
async (page, flood, people, T) => {
  const problems = [];
  const { card, press, said, person, create, ask, add, admitted, close } =
    people(page.context().browser(), page.url(), T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };

  const anna = await person("anna");
  const link = await create(anna);
  const carla = await person("carla"), erin = await person("erin");
  const carlas = await ask(carla, link);
  const erins = await ask(erin, link);
  await card(carla, T.identity.title).locator("details:not([open]) > summary", { hasText: T.identity.lost }).click();
  await press(carla, T.identity.title, T.identity.replace);
  await said(carla, T.done.keyReplaced);
  await flood(anna.id);

  // before being added: the page asks again by itself, and says what is so
  await press(erin, T.account.outside, T.group.readAgain);
  await card(erin, T.account.outside).waitFor();
  for (const said of [T.refusals.wrongKeys, T.refusals.notProven])
    check((await erin.p.getByText(said).count()) === 0, "erin is told of keys replaced elsewhere");

  // added from the request, which holds the first key: the new one follows
  await add(anna, carlas, T.adding.noIntroduction);
  await press(carla, T.account.outside, T.group.readAgain);
  await said(carla, T.done.olderSent);
  await card(carla, T.members.title).waitFor();
  await add(anna, erins, T.adding.noIntroduction);
  await admitted(erin);

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "lost places taken again, and a replaced key sent again";
}
