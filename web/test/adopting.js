// A group that is there already, on the older rules for its purchases: it goes on
// with them, what the newer ones change is told, and an admin proposes them. Once
// the admins have said yes a pledge is the most a member pays, also on a purchase
// opened before, and nobody is offered the older way any more. Run with a page of a
// browser, whose address is the server, and the words of the page.
async (page, people, T) => {
  const problems = [];
  const { settle, settled, card, again, press, said, person, create, join, close } =
    people(page.context().browser(), page.url(), T, problems);
  const check = (ok, what) => {
    if (!ok) throw new Error("adopting: " + what);
  };
  const same = (got, want, what) => check(got === want, `${what}: ${got}, not ${want}`);

  // a new group starts with the newest rules: this one is made as the page before
  // them made it
  const anna = await person("anna");
  await anna.p.evaluate(() => {
    const post = Worker.prototype.postMessage;
    Worker.prototype.postMessage = function (question, ...more) {
      return post.call(this, typeof question === "string" ? question.replaceAll('"rules":3', '"rules":2') : question, ...more);
    };
  });
  await create(anna);
  await anna.p.reload();
  const bruno = await person("bruno");
  await join(anna, bruno);
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("30");
  await press(anna, T.cash.title, T.cash.deposit);
  await anna.p.locator("input[name=purchase]").fill("cheese");
  await press(anna, T.purchase.openTitle, T.purchase.open);
  await again(bruno);
  await bruno.p.locator("input[name=pledge-cheese]").fill("15");
  await press(bruno, "cheese", T.purchase.pledge);
  await again(anna);
  await press(anna, "cheese", T.purchase.accept);
  await press(anna, "cheese", T.purchase.ask);
  await press(anna, "cheese", T.vote.yes);
  // as it was: the whole is paid, and the page does not speak of a rest
  await card(anna, "cheese").getByRole("button", { name: T.purchase.pay(T.amount(1500)), exact: true }).waitFor();
  same(await card(anna, "cheese").getByRole("button", { name: T.purchase.toClose, exact: true }).count(), 0, "figures asked for under the older rules");

  // a member reads what the newer rules change, and that the admins decide
  await again(bruno);
  const newer = (w) => card(w, T.rules.title).locator("details").filter({ hasText: T.rules.newer });
  const read = async (w) => {
    await newer(w).locator("summary").click();
    for (const line of T.rules.newerWhat) await newer(w).getByText(line, { exact: true }).waitFor();
  };
  await read(bruno);
  same(await newer(bruno).getByRole("button").count(), 0, "a member can propose them");
  await read(anna);
  await press(anna, T.rules.title, T.rules.newerPropose);
  await newer(anna).getByText(T.rules.newerProposed, { exact: true }).waitFor();
  await press(anna, T.proposals.title, T.proposals.approve);
  await said(anna, T.done.approved);

  // from here on the purchase that was open is closed with what was spent
  await card(anna, T.rules.title).waitFor();
  same(await newer(anna).count(), 0, "the newer rules are still offered");
  await settle(anna, "cheese", { [bruno.id]: "13.40" });
  await said(anna, settled(1340, 160));
  await again(bruno);
  same(await card(bruno, T.account.title).locator(".big").innerText(), T.amount(1660), "bruno's account");
  same(await newer(bruno).count(), 0, "a member still reads of newer rules to come");

  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "a group takes newer rules by the vote of its admins";
}
