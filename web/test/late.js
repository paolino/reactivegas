// What comes late moves nothing that is about to be pressed. Each thing that
// appears without a press, or a moment after one, is made to appear, and the
// places on the screen are read before and after: what can be pressed stands
// where it stood. Where the whole page changes, no press counts for a moment.
// The page's clock is moved, not waited for. Run with a page of a browser that
// has opened the server, and the words of the page. Every place that moves is
// gathered.
async (page, people, T) => {
  const problems = [], failed = [];
  const { toGroups, groupLine, unshut, keep, openIt, card, idle, press, person, create, ask, add, join, close } =
    people(page.context().browser(), page.url(), T, problems, { arriving: true });
  const must = async (what, look) => {
    try {
      await look();
    } catch (e) {
      failed.push(what + " (" + String(e.message).split("\n")[0].slice(0, 160) + ")");
    }
  };
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };
  const short = { timeout: 4000 };
  const pass = async (w, seconds) => {
    await w.p.clock.runFor(seconds * 1000);
    await idle(w);
  };

  // A look comes every while of the page's clock: go on until it has said so
  const until = async (w, what, state = "visible") => {
    for (let round = 1; ; round++) {
      await pass(w, 25);
      if (await what.waitFor({ state, ...short }).then(() => true, (e) => { if (round === 3) throw e; })) return;
    }
  };

  // Where these stand, in the page and not in the window, so that a scroll is
  // not taken for a move
  const places = (found) => Promise.all(found.map((one) => one.evaluate((e) => {
    const r = e.getBoundingClientRect();
    return [Math.round(r.x + scrollX), Math.round(r.y + scrollY)];
  }, null, short)));
  // They stand where they stood once this has been done
  const stay = async (found, act) => {
    const before = await places(found);
    await act();
    const after = await places(found);
    check(JSON.stringify(before) === JSON.stringify(after), "from " + JSON.stringify(before) + " to " + JSON.stringify(after));
  };
  const named = (within, name) => within.getByRole("button", { name, exact: true }).first();

  // A share menu and a clipboard that keep what they are given
  const phone = async (w) => {
    await w.p.evaluate(() => {
      window.shared = [];
      Object.defineProperty(navigator, "share", { value: async (data) => void window.shared.push(data), configurable: true });
      Object.defineProperty(navigator, "canShare", { value: () => true, configurable: true });
      Object.defineProperty(navigator, "clipboard", { value: { writeText: async (text) => void window.shared.push({ url: text }) }, configurable: true });
    });
  };

  // The page as it is opened, with nothing said on it yet, which would take the
  // room of what is said next
  const unsaid = async (w) => {
    await w.p.reload();
    await card(w, T.group.title).waitFor(short);
    await idle(w);
    await phone(w);
  };

  const anna = await person("anna"), bruno = await person("bruno"), carla = await person("carla");
  const link = await create(anna);
  await join(anna, bruno);
  await anna.p.reload();
  await idle(anna);
  await phone(anna);

  const below = () => [
    named(card(anna, T.purchase.openTitle), T.purchase.open),
    named(card(anna, T.group.title), T.group.copyIdentifier),
    anna.p.locator(".doors > button").first(),
  ];

  // -- A server that falls silent, and answers again -------------------------
  const silent = (route) => route.abort();
  const unanswered = anna.p.getByText(T.problem.unanswered);
  await must("the note of a silent server moves what is about to be pressed", () =>
    stay(below(), async () => {
      await anna.p.route("**/groups/**", silent);
      await until(anna, unanswered);
    }));
  await must("the note of a silent server does not fit where it stands, on the narrowest phone", async () => {
    await anna.p.setViewportSize({ width: 320, height: 700 });
    const cut = await unanswered.evaluate((said) => {
      const at = said.getBoundingClientRect(), bar = said.closest(".top").getBoundingClientRect();
      return Math.max(bar.left - at.left, at.right - bar.right, at.bottom - bar.bottom, at.height - 20);
    }, null, short);
    check(cut <= 0, cut + " px of it are cut off");
    await anna.p.setViewportSize({ width: 390, height: 844 });
  });
  await must("the note going away moves what is about to be pressed", async () => {
    await stay(below(), async () => {
      await anna.p.unroute("**/groups/**", silent);
      await until(anna, unanswered, "detached");
    });
  });
  await anna.p.unroute("**/groups/**", silent);

  // Requests of this pattern wait until they are let go, and the later ones pass.
  // The route stays: taken away while the page is sending, it can lose what is
  // on its way, and the page then waits a minute for it
  const holding = async (w, pattern) => {
    const held = [];
    let on = true;
    const hold = (route) => on ? void held.push(route) : route.continue();
    await w.p.route(pattern, hold);
    return async () => {
      if (!on) return;
      on = false;
      for (const route of held.splice(0)) await route.continue();
    };
  };

  // -- "working…" on a narrow phone ------------------------------------------
  for (const width of [320, 340, 360, 390]) {
    await must("«working» moves what is about to be pressed, on a phone " + width + " px wide", async () => {
      await anna.p.setViewportSize({ width, height: 700 });
      await unsaid(anna);
      const go = await holding(anna, "**/groups/**");
      try {
        await card(anna, T.purchase.openTitle).locator("input[name=purchase]").fill("oil" + width);
        await anna.p.locator("select[name=purchase-producer]").selectOption({ index: 1 });
        await openIt(anna, { sign: false });
        await stay(below(), async () => {
          await named(card(anna, T.purchase.openTitle), T.purchase.open).click(short);
          await anna.p.locator(".busy").waitFor(short);
        });
      } finally {
        await go();
        await idle(anna);
        await anna.p.setViewportSize({ width: 390, height: 844 });
      }
    });
  }

  // -- What answers a press ---------------------------------------------------
  // It has one place, under the title, wherever the page was scrolled to. It
  // covers nothing: what was read is still there, below it
  await must("what is said of a copy covers what was being read, or is somewhere else", async () => {
    await unsaid(anna);
    const copy = named(card(anna, T.group.title), T.group.copyIdentifier);
    await copy.evaluate((e) => e.scrollIntoView({ block: "center" }), null, short);
    await copy.click(short);
    const told = anna.p.getByRole("status").getByText(T.done.groupCopied);
    await told.waitFor(short);
    const at = await told.evaluate((e) => [document.querySelector(".top").getBoundingClientRect().bottom, e.closest(".told").getBoundingClientRect().top]);
    check(Math.abs(at[0] - at[1]) <= 1, "the title ends at " + at[0] + " and it begins at " + at[1]);
    // at the top of the page, where nothing is above to give way
    await anna.p.evaluate(() => scrollTo(0, 0));
    const over = await anna.p.evaluate(() => {
      const first = [...document.querySelectorAll("main section, .lines")].find((e) => e.getClientRects().length);
      return document.querySelector("header").getBoundingClientRect().bottom - first.getBoundingClientRect().top;
    });
    check(over <= 0, "it covers " + over + " px of the first card");
  });
  await must("what is said of a link sent has another place", async () => {
    await unsaid(anna);
    await named(card(anna, T.members.title), T.invite.somebody).click(short);
    await anna.p.locator("header .told").getByRole("status").getByText(T.invite.sent).waitFor(short);
  });

  // -- What has a place of its own hides nothing, and brings nothing back ------
  await must("what was said of a copy keeps the note of a silent server away", async () => {
    await unsaid(anna);
    await named(card(anna, T.group.title), T.group.copyIdentifier).click(short);
    await anna.p.getByRole("status").getByText(T.done.groupCopied).waitFor(short);
    await anna.p.route("**/groups/**", silent);
    try {
      await until(anna, unanswered);
    } finally {
      await anna.p.unroute("**/groups/**", silent);
    }
  });


  // -- A password the page suggests -------------------------------------------
  const identity = () => card(anna, T.identity.title);
  await unsaid(anna);
  await keep(anna, T.first.copy);
  await must("the suggested password moves what is about to be pressed", async () => {
    await stay([named(identity(), T.identity.suggest), named(identity(), T.identity.leaveCopy)], async () => {
      await named(identity(), T.identity.suggest).click(short);
      await identity().getByText(T.identity.writeDown).waitFor(short);
    });
    const six = await identity().locator("code").first().innerText(short);
    check(six.split(" ").length === 6, "the words on show are " + JSON.stringify(six));
    const [words, save] = await Promise.all([identity().locator("code").first().boundingBox(short), named(identity(), T.identity.leaveCopy).boundingBox(short)]);
    check(words.y + words.height <= save.y, "the words stand below the button that locks with them");
    const beside = await identity().locator(".either").innerText(short);
    check(/nobody can give them back|nessuno può ridartele/i.test(beside), "beside the words nothing says that nobody can recover them: " + beside);
  });

  // -- Somebody let in while their page is open ------------------------------
  await phone(carla);
  const request = await ask(carla, link);
  await phone(carla);
  await add(anna, request, T.adding.noIntroduction);
  await must("a press on its way as one is let in counts on the group's page", async () => {
    // pressed as the group's page arrives, before anybody could have read it
    await carla.p.evaluate((copy) => {
      window.pressed = 0;
      new MutationObserver((_, all) => {
        const button = [...document.querySelectorAll("button")].find((b) => b.innerText === copy);
        if (!button) return;
        all.disconnect();
        setTimeout(() => {
          button.click();
          window.pressed = 1;
        }, 100);
      }).observe(document.body, { childList: true, subtree: true });
    }, T.group.copyIdentifier);
    for (let round = 0; round < 3 && !(await carla.p.evaluate(() => window.pressed)); round++) await pass(carla, 25);
    await carla.p.waitForFunction(() => window.pressed === 1, null, short);
    await idle(carla);
    check((await carla.p.evaluate(() => window.shared.length)) === 0, "it copied");
  });

  // -- A second tap after the answer -----------------------------------------
  await anna.p.reload();
  await idle(anna);
  await anna.p.locator("select[name=cash-member]").selectOption(bruno.id);
  await anna.p.locator("input[name=cash]").fill("50");
  await press(anna, T.cash.title, T.cash.deposit);
  for (const what of ["rice", "beans"]) {
    await anna.p.locator("input[name=purchase]").fill(what);
    await press(anna, T.purchase.openTitle, T.purchase.open);
  }
  await bruno.p.reload();
  await idle(bruno);
  for (const what of ["rice", "beans"]) {
    await bruno.p.locator(`input[name=pledge-${what}]`).fill("5");
    await press(bruno, what, T.purchase.pledge);
  }
  await anna.p.reload();
  await idle(anna);
  await must("a press on a page just opened is lost", async () => {
    await card(anna, T.purchase.openTitle).waitFor();
    await idle(anna);
    check((await anna.p.evaluate(() => document.body.style.pointerEvents)) === "", "no press is taken");
  });
  // A finger where this button is now, the answer awaited, and 400 ms later or
  // as soon as the answer is in, the same finger in the same place
  const tap = async (w, button, times) => {
    // one who reads before tapping: a mouse, unlike a click, waits for nothing
    await w.p.locator("body[style*='pointer-events']").waitFor({ state: "detached" });
    // part way down a scrolled page, as when one reads: what appears above
    // leaves what is on the screen where it is
    await button.evaluate((e) => scrollBy(0, e.getBoundingClientRect().y - 200), null, short);
    const box = await button.boundingBox(short);
    const at = [box.x + box.width / 2, box.y + 6];
    for (let n = 0; n < times; n++) {
      if (n) {
        await w.p.waitForTimeout(400);
        await w.p.locator(".busy").waitFor({ state: "detached" });
      }
      await w.p.mouse.click(...at);
    }
    await w.p.waitForTimeout(800);
    await idle(w);
  };
  // the same buttons are on the screen of all the orders too, which is another
  const accept = anna.p.locator("button:not([data-thing$=\"/all\"] button)").and(anna.p.getByRole("button", { name: T.purchase.accept, exact: true }));
  await must("a second tap on Accept accepts another pledge", async () => {
    check((await accept.count()) === 2, "there are not two pledges waiting");
    await tap(anna, accept.first(), 2);
    check((await accept.count()) === 1, 2 - (await accept.count()) + " pledges were accepted");
  });
  await must("a press by somebody who has read the answer is lost", async () => {
    await tap(anna, accept.first(), 1);
    check((await accept.count()) === 0, "the pledge still waits");
  });
  await must("a second tap on Vote yes presses what has come under it", async () => {
    await press(anna, "rice", T.purchase.ask);
    await tap(anna, card(anna, "rice").getByRole("button", { name: T.vote.yes, exact: true }), 2);
    check((await anna.p.getByRole("status").getByText(T.done.votedYes).count()) === 1,
      "what is said is " + JSON.stringify(await anna.p.getByRole("status").allInnerTexts()));
    check((await card(anna, "rice").getByRole("button", { name: T.purchase.cancel, exact: true }).count()) === 1, "the purchase was cancelled");
  });

  // -- The page being opened: where one stands in each group ------------------
  await must("where one stands in each group moves the button that starts a new group", async () => {
    // a long name, as a group may have: its line is full on a narrow phone
    await card(anna, T.group.title).locator("input[name=group-name]").fill("The shared shop of the street");
    await press(anna, T.group.title, T.groups.sayName);
    await anna.p.setViewportSize({ width: 320, height: 700 });
    await toGroups(anna);
    await anna.p.reload();
    await idle(anna);
    const go = await holding(anna, "**/sessions");
    try {
      await anna.p.reload();
      await unshut(anna, T.entrance.startTitle);
      const first = card(anna, T.entrance.startTitle).getByRole("button", { name: T.start.begin, exact: true });
      await first.waitFor(short);
      await stay([first, groupLine(anna)], async () => {
        await go();
        await card(anna, T.groups.title).getByText(T.groups.member, { exact: true }).waitFor(short);
        await idle(anna);
      });
    } finally {
      await go();
    }
  });

  await close();
  const other = problems.filter((p) => !/ERR_FAILED|Load failed|NetworkError|due to access control/.test(p));
  if (failed.length || other.length) throw new Error("late: " + JSON.stringify(failed.concat(other)));
  return "what comes late moves nothing";
}
