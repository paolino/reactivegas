// When a member is asked about a group its admins brought to another server.
// While it waits there nothing is asked, and what it lacks is said. Once it is
// open by the signatures of more than half of the admins the member knew, they
// are asked, once, also about what is missing. Opened by the vote of admins
// they did not know, they cannot go on without what is missing. Who was let in
// after it arrived is not asked. A vote that moves the group on does not hide
// it, and on the server it left nothing is asked. A damaged record of what was
// seen leaves the identity whole. Run with a page of a browser, four servers,
// and the words of the page.
async (page, [old, fresh, further, rescue], people, T) => {
  const problems = [], failed = [];
  const { card, again, idle, press, said, visitor, person, create, join, close, askToJoin, add, admitted, unshut, keep } =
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
    await keep(w, T.first.file);
    await w.p.locator("input[name=identity-password]").fill(password);
    await w.p.locator("input[name=identity-again]").fill(password);
    return file(w, T.identity.title, T.identity.saveFile);
  };
  const openIdentity = async (w, bytes) => {
    const takes = w.p.locator("section").filter({ has: w.p.locator("input[name=open-file]") });
    await takes.locator("details:not([open])").evaluateAll((all) => all.forEach((d) => (d.open = true)));
    await w.p.locator("input[name=open-file]").setInputFiles(given("identity.json", bytes));
    await w.p.locator("input[name=file-password]").fill(password);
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
  const propose = async (by, who) => {
    const row = card(by, T.members.title).locator("details:has(> summary .who)").filter({ has: by.p.locator("code", { hasText: who.id }) });
    await row.locator("> summary").click();
    await row.getByRole("button", { name: T.members.grant, exact: true }).click();
    await idle(by);
  };
  const makeAdmin = async (by, who) => {
    await propose(by, who);
    await press(by, T.proposals.title, T.proposals.approve);
  };
  const lead = (tells) => tells("\u0000").split("\u0000")[0];
  const cannotGoOn = async (w) => {
    if (await asked(w).getByRole("button", { name: T.elsewhere.goOn, exact: true }).count()) throw new Error("they can go on");
    if (await card(w, T.supply.askFor).count()) throw new Error("something can be signed");
  };
  const moveTo = async (by, server) => {
    await card(by, T.group.title).locator("summary").getByText(T.moved.moveTitle).click();
    await by.p.locator("input[name=move]").fill(new URL(server.url).host);
    await press(by, T.group.title, T.moved.propose);
    await press(by, T.group.title, T.moved.confirm);
  };
  const approveIfOpen = async (by) => {
    await again(by);
    if (await card(by, T.proposals.title).getByRole("button", { name: T.proposals.approve, exact: true }).count())
      await press(by, T.proposals.title, T.proposals.approve);
  };

  const anna = await person("anna"), bruno = await person("bruno"), dora = await person("dora");
  await create(anna);
  const group = anna.id;
  await join(anna, bruno, dora);
  await again(anna);
  await makeAdmin(anna, bruno);
  await again(bruno);
  const brunos = await saveIdentity(bruno);
  await again(anna);
  const early = await file(anna, T.group.title, T.moved.download);
  // an action more, that the file has not
  await propose(anna, dora);
  await again(dora);
  const doras = await saveIdentity(dora);
  await again(anna);
  const annas = await saveIdentity(anna);

  // While the group waits it says what it lacks, and asks nobody
  await giveFile(anna, fresh, early);
  const waits = (w) => card(w, T.elsewhere.waitingTitle);
  await arrive(dora, fresh, group, doras);
  await shown(waits(dora).getByText(lead(T.elsewhere.waitsWithout)));
  await must("while it waits a member is asked", async () => {
    if (await asked(dora).count()) throw new Error("there is a question");
    await cannotGoOn(dora);
  });
  await arrive(anna, fresh, group, annas);
  await shown(waits(anna).getByText(lead(T.elsewhere.waitsWithout)));
  await press(anna, T.elsewhere.waitingTitle, T.elsewhere.sign);
  await arrive(bruno, fresh, group, brunos);
  await press(bruno, T.elsewhere.waitingTitle, T.elsewhere.sign);
  await card(bruno, T.supply.askFor).waitFor();
  // both admins brought it here without what anna and dora had seen: they are
  // asked, also the one who signed for it, and only once
  for (const w of [anna, dora]) {
    await again(w);
    await must(w.name + " is not asked about going on without what is missing", async () => {
      await shown(asked(w).getByText(lead(T.elsewhere.chosen)));
      if (await card(w, T.supply.askFor).count()) throw new Error("something can be signed");
    });
    await press(w, T.elsewhere.questionTitle, T.elsewhere.goOn);
    await card(w, T.supply.askFor).waitFor();
    await again(w);
    await must(w.name + " is asked again", async () => {
      await card(w, T.supply.askFor).waitFor({ timeout: 3000 });
      if (await asked(w).count()) throw new Error("there is a question");
      if (await card(w, T.lost.title).count()) throw new Error("what was given up is said to be missing");
    });
  }

  // Who is let in after it arrived finds it where it is: nothing to ask
  const fred = await visitor("fred", fresh.url + "#group=" + group);
  await askToJoin(fred);
  const before = await saveIdentity(fred);
  await again(fred);
  await add(anna, await card(fred, T.invite.waiting).locator("code.request").textContent(), T.adding.noIntroduction);
  await admitted(fred);
  const phone = await visitor("phone", fresh.url + "#group=" + group);
  await idle(phone);
  await openIdentity(phone, before);
  await must("who was let in after it arrived is asked about the arrival", async () => {
    await card(phone, T.supply.askFor).waitFor({ timeout: 3000 });
    if (await asked(phone).count()) throw new Error("there is a question");
  });

  // A vote moves it on: the arrival by signatures is still there to be told
  await moveTo(anna, further);
  await approveIfOpen(anna);
  await approveIfOpen(bruno);
  await again(anna);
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

  // On the server it left there is nothing to go on with, and nothing to ask
  const left = await visitor("left", fresh.url + "#group=" + group);
  await idle(left);
  await openIdentity(left, doras);
  await must("on the server the group left there is a question", async () => {
    await card(left, T.moved.title).waitFor({ timeout: 3000 });
    if (await asked(left).count()) throw new Error("there is a question");
  });

  // No vote of admins they did not know takes anybody back: here another group,
  // opened from a later file that has other admins
  const nina = await person("nina"), bea = await person("bea"), dina = await person("dina"), eve = await person("eve");
  await create(nina);
  await join(nina, bea, dina, eve);
  await again(nina);
  const first = await file(nina, T.group.title, T.moved.download);
  const ninas = await saveIdentity(nina);
  await again(eve);
  const eves = await saveIdentity(eve);
  await again(nina);
  await makeAdmin(nina, bea);
  await again(dina);
  const dinas = await saveIdentity(dina);
  const giver = await visitor("giver", fresh.url);
  await giveFile(giver, fresh, first);
  await arrive(dina, fresh, nina.id, dinas);
  await shown(waits(dina).getByText(lead(T.elsewhere.waitsWithout)));
  // meanwhile another server, started from the first file, where eve becomes
  // an admin and the admins move the group to where it waits
  await rescue.stop();
  await rescue.another(JSON.parse(first.toString()));
  await arrive(nina, rescue, nina.id, ninas);
  await goOnIfAsked(nina);
  await arrive(eve, rescue, nina.id, eves);
  await goOnIfAsked(eve);
  await again(nina);
  await makeAdmin(nina, eve);
  await again(nina);
  await moveTo(nina, fresh);
  await approveIfOpen(eve);
  await again(nina);
  await card(nina, T.moved.title).waitFor();
  const voted = await file(nina, T.moved.title, T.moved.download);
  await giveFile(giver, fresh, voted);
  await again(dina);
  await must("opened by a vote with other admins, a member can go on without what is missing", async () => {
    await shown(asked(dina).getByText(T.elsewhere.lacks));
    await cannotGoOn(dina);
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
