// What a group that has moved says to who reads its old page about
// themselves: nobody signs there any more, and what is about the reader is
// still said to them. Run with a page of a browser that has opened the server,
// and the words of the page.
async (page, people, T) => {
  const problems = [], failed = [];
  const { card, idle, press, follow, person, create, join, close } =
    people(page.context().browser(), page.url(), T, problems);
  const must = async (what, look) => {
    try {
      await look();
    } catch (e) {
      failed.push(what + ": " + e.message.split("\n")[0]);
    }
  };
  const shows = (w, title, text) => card(w, title).getByText(text).first().waitFor({ timeout: 3000 });
  const id = (w) => w.id.slice(0, 10);
  const propose = async (w, who, what) => {
    const row = card(w, T.members.title).locator("details:has(> summary .who)").filter({ hasText: who.id });
    if ((await row.getAttribute("open")) === null) await row.locator("> summary").click();
    await row.getByRole("button", { name: what, exact: true }).click();
    await idle(w);
  };
  const approve = async (w, what) => {
    await card(w, T.proposals.title).locator(".proposal").filter({ hasText: what })
      .getByRole("button", { name: T.proposals.approve, exact: true }).click();
    await idle(w);
  };
  // Some things take longer to happen than a journey can wait: a choice of an
  // admin, or a proposal that others have made idle. The page is given them by
  // adding them to what the rules answer it, and nothing else is changed
  const told = (w, added) =>
    w.p.addInitScript((added) => {
      const Real = window.Worker;
      window.Worker = class extends Real {
        set onmessage(heard) {
          super.onmessage = ({ data }) => {
            if (!data || !("answer" in data)) return heard({ data });
            const answer = JSON.parse(data.answer, (key, value) => (Object.hasOwn(added, key) ? added[key] : value));
            heard({ data: { ...data, answer: JSON.stringify(answer) } });
          };
        }
      };
    }, added);

  // Three admins: one loses the role while what he proposed still waits, and
  // another has a purchase the vote will not pass
  const anna = await person("anna"), bruno = await person("bruno"),
    carla = await person("carla"), dora = await person("dora");
  await create(anna);
  const link = anna.p.url();
  await join(anna, bruno, carla, dora);
  await follow(anna, link);
  await propose(anna, bruno, T.members.grant);
  await approve(anna, T.proposals.grant(id(bruno)));
  await propose(anna, dora, T.members.grant);
  await follow(bruno, link);
  await approve(bruno, T.proposals.grant(id(dora)));
  await propose(bruno, carla, T.members.remove);
  await follow(anna, link);
  await propose(anna, bruno, T.members.revoke);
  await follow(dora, link);
  await approve(dora, T.proposals.revoke(id(bruno)));
  await card(dora, T.purchase.openTitle).locator("input[name=purchase]").fill("wine");
  await press(dora, T.purchase.openTitle, T.purchase.open);
  await press(dora, "wine", T.purchase.ask);
  await follow(anna, link);
  await press(anna, "wine", T.vote.no);
  // a proposal still open goes with the group
  await follow(dora, link);
  await propose(dora, carla, T.members.remove);
  await must("the buyer is not told they can cancel, before the move", () => shows(dora, "wine", T.vote.youCanCancel));
  await follow(anna, link);
  await card(anna, T.group.title).locator("summary").getByText(T.moved.moveTitle).click();
  await anna.p.locator("input[name=move]").fill("gas.example.org");
  await press(anna, T.group.title, T.moved.propose);
  await press(anna, T.group.title, T.moved.confirm);
  await follow(dora, link);
  await approve(dora, T.proposals.move("gas.example.org"));
  await card(dora, T.moved.title).waitFor();

  await told(bruno, { chosen: [bruno.id], moot: { why: "notAdmin", who: bruno.id } });
  await follow(bruno, link);
  await card(bruno, T.moved.title).waitFor();
  await must("who proposed is not told they are no admin any more", () =>
    shows(bruno, T.proposals.title, T.proposals.stopped(T.proposals.remove(id(carla)))(T.you.them)(T.proposals.notAdminYou)));
  await must("who was chosen is not told they were", () => shows(bruno, T.proposals.title, T.proposals.chosenYou));
  await must("who is no admin is not told that they are not", () =>
    shows(bruno, T.proposals.title, T.proposals.mootNotAdminYou));

  await told(dora, { moot: { why: "alreadyAdmin", who: dora.id } });
  await follow(dora, link);
  await card(dora, T.moved.title).waitFor();
  await must("the buyer is not told they can cancel", () => shows(dora, "wine", T.vote.youCanCancel));
  await must("who is an admin already is not told that they are", () =>
    shows(dora, T.proposals.title, T.proposals.mootAdminYou));

  if (failed.length || problems.length) throw new Error(JSON.stringify([...failed, ...problems]));
  await close();
  return "a group that moved speaks to who reads it";
}
