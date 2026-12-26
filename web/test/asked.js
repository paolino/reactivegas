// When a member is asked about a group its admins brought to another server.
// What is said yes to while it waits there is what was shown: once it is open
// the arrival is asked about on its own. A vote that moves the group on does
// not hide it. A damaged record of what was seen leaves the identity whole. Run
// with a page of a browser, three servers, and the words of the page.
async (page, [old, fresh, further], people, T) => {
  const problems = [], failed = [];
  const { card, again, idle, press, said, visitor, person, create, join, close } =
    people(page.context().browser(), old.url, T, problems, { lasting: true });
  const must = async (what, look) => {
    try {
      await look();
    } catch (e) {
      failed.push(what + " (" + String(e.message).split("\n")[0].slice(0, 160) + ")");
    }
  };
  const file = async (w, title, name) => {
    const [download] = await Promise.all([
      w.p.waitForEvent("download"),
      card(w, title).getByRole("button", { name, exact: true }).click(),
    ]);
    await idle(w);
    const chunks = [];
    for await (const chunk of await download.createReadStream()) chunks.push(chunk);
    return Buffer.concat(chunks);
  };
  const given = (name, buffer) => ({ name, mimeType: "application/json", buffer });
  const password = "six words for a file of mine";
  const saveIdentity = async (w) => {
    await w.p.locator("input[name=identity-password]").fill(password);
    await w.p.locator("input[name=identity-again]").fill(password);
    return file(w, T.identity.title, T.identity.saveFile);
  };
  const openIdentity = async (w, bytes) => {
    const takes = w.p.locator("section").filter({ has: w.p.locator("input[name=open-file]") });
    await takes.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await w.p.locator("input[name=open-file]").setInputFiles(given("identity.json", bytes));
    await w.p.locator("input[name=open-password]").fill(password);
    await takes.getByRole("button", { name: T.identity.openFile, exact: true }).click();
    await idle(w);
  };
  const giveFile = async (w, server, bytes) => {
    await w.p.goto(server.url);
    await idle(w);
    await card(w, T.moved.startTitle).locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await w.p.locator("input[name=group-file]").setInputFiles(given("group.json", bytes));
    await press(w, T.moved.startTitle, T.moved.start);
  };
  const arrive = async (w, server, group, identity) => {
    await w.p.goto(server.url + "#group=" + group);
    await idle(w);
    await openIdentity(w, identity);
  };
  const asked = (w) => card(w, T.elsewhere.questionTitle);
  const shown = (locator) => locator.first().waitFor({ timeout: 3000 });
  const goOnIfAsked = async (w) => {
    if (await asked(w).count()) await press(w, T.elsewhere.questionTitle, T.elsewhere.goOn);
  };

  const anna = await person("anna"), bruno = await person("bruno"), dora = await person("dora");
  await create(anna);
  const group = anna.id;
  await join(anna, bruno, dora);
  await again(anna);
  // from before bruno was an admin
  const early = await file(anna, T.group.title, T.moved.download);
  const row = card(anna, T.members.title).locator("details").filter({ has: anna.p.locator("code", { hasText: bruno.id }) });
  await row.locator("summary").click();
  await row.getByRole("button", { name: T.members.grant, exact: true }).click();
  await idle(anna);
  await press(anna, T.proposals.title, T.proposals.approve);
  await again(dora);
  const doras = await saveIdentity(dora);
  await again(anna);
  const annas = await saveIdentity(anna);

  // A yes said while the group waits is for what was shown then
  await giveFile(anna, fresh, early);
  await arrive(dora, fresh, group, doras);
  await shown(asked(dora).getByText(T.elsewhere.lacks));
  await press(dora, T.elsewhere.questionTitle, T.elsewhere.goOn);
  await arrive(anna, fresh, group, annas);
  await goOnIfAsked(anna);
  await press(anna, T.elsewhere.waitingTitle, T.elsewhere.sign);
  await card(anna, T.supply.askFor).waitFor();
  await again(dora);
  await must("the arrival is not asked about after a yes said while it waited", async () => {
    await shown(asked(dora));
    if (await card(dora, T.supply.askFor).count()) throw new Error("something can be signed");
  });

  // A vote moves it on: the arrival by signatures is still there to be told
  await card(anna, T.group.title).locator("summary").getByText(T.moved.moveTitle).click();
  await anna.p.locator("input[name=move]").fill(new URL(further.url).host);
  await press(anna, T.group.title, T.moved.propose);
  await press(anna, T.group.title, T.moved.confirm);
  if (await card(anna, T.proposals.title).getByRole("button", { name: T.proposals.approve, exact: true }).count())
    await press(anna, T.proposals.title, T.proposals.approve);
  await card(anna, T.moved.title).waitFor();
  const moved = await file(anna, T.moved.title, T.moved.download);
  await giveFile(anna, further, moved);
  const later = await visitor("later", further.url + "#group=" + group);
  await idle(later);
  await openIdentity(later, doras);
  await must("after a vote moved it on, the arrival by signatures is not told", async () => {
    await shown(asked(later).getByText(new URL(fresh.url).origin));
    if (await card(later, T.supply.askFor).count()) throw new Error("something can be signed");
  });

  // What was seen, damaged in the file, costs itself only
  for (const [name, damaged] of [["one group's", { [group]: 5 }], ["all of it", 5]]) {
    const w = await visitor("damaged " + name, further.url + "words.js");
    await w.p.addInitScript((damaged) => {
      const Real = window.Worker;
      window.Worker = class extends Real {
        set onmessage(heard) {
          super.onmessage = ({ data }) => {
            if (!data || !("answer" in data)) return heard({ data });
            const answer = JSON.parse(data.answer, (key, value) => (key === "had" && typeof value === "object" && value !== null ? damaged : value));
            heard({ data: { ...data, answer: JSON.stringify(answer) } });
          };
        }
      };
    }, damaged);
    await w.p.goto(further.url + "#group=" + group);
    await idle(w);
    await openIdentity(w, doras);
    await must("with " + name + " damaged the identity is not opened", () => shown(asked(w)));
  }

  await close();
  if (failed.length) throw new Error("asked: " + failed.join("; "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  return "an arrival is asked about once, whatever was said before and after it";
}
