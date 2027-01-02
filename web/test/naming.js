// What people are called: each member says it once and every reader sees it, an
// admin says it of the group, and a name a reader wrote for themselves stays.
// Run with a page of a browser that has opened the server, and the words of
// the page.
async (page, people, T) => {
  const problems = [], failed = [];
  const { card, again, press, said, person, create, ask, add, admitted, close } =
    people(page.context().browser(), page.url(), T, problems);
  const must = async (what, promise) => {
    try {
      await promise();
    } catch (e) {
      failed.push(what + " (" + e.message.split("\n")[0].slice(0, 160) + ")");
    }
  };
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const members = (w) => card(w, T.members.title).locator("details .who");
  const sees = (w, name) => members(w).getByText(name, { exact: true }).first().waitFor();
  const tell = async (w, name) => {
    await w.p.locator("input[name=own-name]").fill(name);
    await press(w, T.called.title, T.called.save);
  };
  const waits = (w) => w.p.locator(".needs .lines > button").filter({ has: w.p.locator("b").getByText(T.called.title, { exact: true }) }).count();
  const badge = (w) => w.p.getByRole("navigation", { name: T.parts.title }).getByRole("button", { name: new RegExp("^" + T.parts.you) }).innerText();

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  const link = await create(anna, { name: "Borgo" });
  await must("the name written when the group is created is not said to it", async () => {
    await anna.p.getByRole("heading", { level: 1, name: "Borgo", exact: true }).waitFor();
  });
  for (const w of [bruno, carla]) {
    await add(anna, await ask(w, link), T.adding.noIntroduction);
    await admitted(w);
  }

  await must("somebody without a name is not asked for one", async () => {
    check((await waits(bruno)) === 1, "nothing waits for him");
    check(/1/.test(await badge(bruno)), "the bar says nothing: " + (await badge(bruno)));
    await card(bruno, T.called.title).getByText(T.called.proves).waitFor();
  });
  await must("an empty name is taken", async () => {
    await tell(bruno, "  ");
    await bruno.p.getByRole("alert").getByText(T.refusals.nameMissing).waitFor();
  });
  await must("a member cannot say what they are called", async () => {
    await tell(bruno, "Bruno");
    await said(bruno, T.done.called);
    await card(bruno, T.called.title).getByText(T.called.now("Bruno")).waitFor();
    check((await waits(bruno)) === 0, "it still waits");
    check(!/1/.test(await badge(bruno)), "the bar still says something waits");
  });
  await must("the others do not see the name", async () => {
    for (const w of [anna, carla]) {
      await again(w);
      await sees(w, "Bruno");
    }
  });

  // A name written by the reader stays, and the others follow a new one
  await must("a name the reader wrote gives way to another", async () => {
    const row = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ has: anna.p.getByText("Bruno", { exact: true }) });
    await row.locator("> summary").click();
    await row.locator("input[name^=name-]").fill("Zio Bruno");
    await row.getByRole("button", { name: T.members.save, exact: true }).click();
    await tell(bruno, "Bruno R.");
    await said(bruno, T.done.called);
    await again(anna);
    await sees(anna, "Zio Bruno (Bruno R.)");
    await again(carla);
    await sees(carla, "Bruno R.");
  });

  await must("the official names cannot be hidden and shown again", async () => {
    const official = card(anna, T.called.officialTitle);
    await official.getByRole("button", { name: T.called.officialHide, exact: true }).click();
    await sees(anna, "Zio Bruno");
    await again(anna);
    await sees(anna, "Zio Bruno");
    await official.getByRole("button", { name: T.called.officialShow, exact: true }).click();
    await sees(anna, "Zio Bruno (Bruno R.)");
  });
  await must("there is no way back from a name of one's own", async () => {
    const row = card(anna, T.members.title).locator("details:has(> summary .who)").filter({ hasText: "Zio Bruno" });
    if (!(await row.evaluate((d) => d.open))) await row.locator("> summary").click();
    await row.getByText(T.members.official("Bruno R.")).waitFor();
    await row.getByRole("button", { name: T.members.useOfficial, exact: true }).click();
    await sees(anna, "Bruno R.");
  });

  // Two by one name are told apart, however it is written
  await must("two people by one name look the same", async () => {
    await tell(anna, "Maria");
    await tell(carla, " maria");
    await again(bruno);
    const names = (await members(bruno).allInnerTexts()).filter((n) => /^maria/i.test(n));
    check(names.length === 2 && names.every((n) => /^maria \(.{6}\)$/i.test(n)), names.join(", "));
  });
  await must("somebody passes for another by copying how the name is shown", async () => {
    const shown = `Maria (${anna.id.slice(0, 6)})`;
    await tell(carla, shown);
    await again(bruno);
    const names = await members(bruno).allInnerTexts();
    check(names.filter((n) => n === shown).length === 0 && names.filter((n) => n.startsWith(shown + " (")).length === 1, names.join(", "));
  });
  await must("somebody called like the reader is taken for them", async () => {
    await tell(carla, T.code === "it" ? "Io" : "Me");
    await again(bruno);
    const names = await members(bruno).allInnerTexts();
    check(names.some((n) => /^(io|me) \(.{6}\)$/i.test(n)), names.join(", "));
  });

  // An admin says what the group is called: it is at the top of every page
  await must("the group's name is not on everybody's page", async () => {
    await anna.p.locator("input[name=group-name]").fill("Borgo e Valle");
    await press(anna, T.group.title, T.groups.sayName);
    await said(anna, T.done.groupNamed);
    await anna.p.getByRole("heading", { level: 1, name: "Borgo e Valle", exact: true }).waitFor();
    for (const w of [bruno, carla]) {
      await again(w);
      await w.p.getByRole("heading", { level: 1, name: "Borgo e Valle", exact: true }).waitFor();
      check((await w.p.locator("input[name=group-name]").count()) === 0, "a member is offered to name it");
      await card(w, T.group.title).getByText(T.groups.whoNames).waitFor();
    }
  });
  await must("a group called otherwise hides what the others call it", async () => {
    for (const w of [anna, carla]) {
      await w.p.locator("input[name^='name-group ']").fill("La spesa");
      await press(w, T.group.title, T.members.save);
      await w.p.getByRole("heading", { level: 1, name: "La spesa (Borgo e Valle)", exact: true }).waitFor();
    }
    await again(bruno);
    await bruno.p.getByRole("heading", { level: 1, name: "Borgo e Valle", exact: true }).waitFor();
  });

  if (failed.length) throw new Error(T.code + ": " + failed.length + " places\n - " + failed.join("\n - "));
  if (problems.length) throw new Error(JSON.stringify(problems));
  await close();
  return "people are called what they say, and a reader's own names stay";
}
