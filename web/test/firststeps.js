// Where people who have never seen the page stopped: every step is one of
// those places, on a phone, one part of the page at a time. Each step is told
// of by itself, so that one that fails hides no other that does not lean on it.
// Run with a page of a browser that has opened the server, and the words.
async (page, people, T) => {
  const problems = [], failed = [];
  const { card, idle, press, said, visitor, person, answer, propose, choose: answerWith, onlyHere, close, unshut, keep, line, back } =
    people(page.context().browser(), page.url(), T, problems, { parted: true, opened: true });
  const url = page.url().replace(/#.*/, "").replace(/\/$/, "");
  const short = { timeout: 4000 };
  const step = async (what, run) => {
    try {
      await run();
    } catch (e) {
      failed.push(what + " (" + e.message.split("\n").slice(0, 3).join(" ").slice(0, 300) + ")");
    }
  };
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };

  // A phone's share menu and clipboard: what they are given is kept
  const phone = async (w) => {
    await w.p.addInitScript(() => {
      window.shared = [];
      window.has = { menu: true, clipboard: true };
      navigator.canShare = () => true;
      const share = async (data) => void window.shared.push(data);
      Object.defineProperty(navigator, "share", { get: () => (window.has.menu ? share : undefined), configurable: true });
      const writeText = async (text) => {
        if (!window.has.clipboard) throw new Error("no clipboard");
        window.shared.push({ url: text });
      };
      Object.defineProperty(navigator, "clipboard", { get: () => ({ writeText }), configurable: true });
    });
    await w.p.goto("about:blank");
    await w.p.goto(url + "/");
    await idle(w);
  };
  const passed = async (w) => {
    await w.p.waitForFunction(() => window.shared.length > 0, null, short);
    return w.p.evaluate(() => window.shared.splice(0).pop().url);
  };
  const newcomer = async (name) => {
    const w = await visitor(name, "about:blank");
    await phone(w);
    return w;
  };
  const bar = (w) => w.p.getByRole("navigation", { name: T.parts.title, exact: true });
  const go = async (w, part) => {
    await bar(w).getByRole("button", { name: new RegExp("^" + part + "($|, )") }).click();
    await idle(w);
  };
  const shows = (w, title, text) => card(w, title).getByText(text, { exact: false }).first().waitFor(short);
  const alert = (w, text) => w.p.getByRole("alert").getByText(text, { exact: false }).waitFor(short);
  const first = (w) => w.p.locator("main section h2:visible").first().innerText(short);
  const reload = async (w) => {
    await w.p.reload();
    await idle(w);
  };
  const tap = async (w, link) => {
    await w.p.goto(link);
    await idle(w);
  };
  const click = async (w, locator) => {
    await locator.click(short);
    await idle(w);
  };

  // What follows may stop short where a step it leans on has failed: what
  // was found until then is told all the same
  const walk = async () => {
  const anna = await newcomer("anna"), bruno = await newcomer("bruno");
  let invitation;

  await step("10: the first page says what it is for, and has two ways in", async () => {
    await anna.p.getByText(T.join.what).waitFor(short);
    await anna.p.getByRole("button", { name: T.join.button, exact: true }).waitFor(short);
    check(!(await anna.p.getByText(T.identity.secret).isVisible()), "the secret is explained before anything else");
    await click(anna, anna.p.locator("summary", { hasText: T.join.invited }));
    await anna.p.locator("input[name=invitation-link]").fill("not a link", short);
    await click(anna, anna.p.getByRole("button", { name: T.join.openLink, exact: true }));
    await alert(anna, T.invite.notWhole);
  });

  await click(anna, anna.p.getByRole("button", { name: T.join.button }));
  await onlyHere(anna.p);
  await step("10: the words about the secret are under You", async () => {
    // in no group yet, one's identity is a closed line
    await unshut(anna);
    await anna.p.getByText(T.identity.secret).waitFor(short);
  });
  await answer(anna);
  await press(anna, T.entrance.startTitle, T.entrance.create);
  await bar(anna).waitFor();

  await step("15: an admin who is alone sees first how to invite the others", async () => {
    check((await first(anna)) === T.invite.alone, "the first card is " + (await first(anna)));
    await card(anna, T.invite.alone).locator("input[name=inviter-name]").fill("Anna", short);
    await press(anna, T.invite.alone, T.invite.somebody);
    invitation = await passed(anna);
  });
  if (!invitation) {
    await go(anna, T.parts.group);
    await card(anna, T.members.title).locator("input[name=inviter-name]").fill("Anna", short);
    await press(anna, T.members.title, T.invite.somebody);
    invitation = await passed(anna);
  }

  const invited = () => bruno.p.getByRole("button", { name: T.invite.askOne("Anna"), exact: true }).or(bruno.p.getByRole("button", { name: T.invite.ask, exact: true }));
  await step("10: an invitation pasted on the first page is opened", async () => {
    await click(bruno, bruno.p.locator("summary", { hasText: T.join.invited }));
    await bruno.p.locator("input[name=invitation-link]").fill(invitation, short);
    await click(bruno, bruno.p.getByRole("button", { name: T.join.openLink, exact: true }));
    await invited().waitFor(short);
  });
  if (!(await invited().isVisible())) await tap(bruno, invitation);

  await step("26: an empty name is asked for once", async () => {
    await bruno.p.evaluate(() => (window.has = { menu: false, clipboard: false }));
    await click(bruno, invited());
    await alert(bruno, T.invite.noName);
  });
  if (await bruno.p.locator("input[name=your-name]").isVisible()) {
    await bruno.p.evaluate(() => (window.has = { menu: false, clipboard: false }));
    await bruno.p.locator("input[name=your-name]").fill("Bruno");
    await click(bruno, invited());
  }

  await step("14: what is still to do is said before waiting", async () => {
    check((await first(bruno)) === T.invite.oneStep, "the first card is " + (await first(bruno)));
    await shows(bruno, T.invite.oneStep, T.invite.sendFirst("Anna"));
  });
  let request;
  await step("14: a copy is not sent, also later: waiting is said once a share menu took it", async () => {
    await bruno.p.evaluate(() => (window.has.clipboard = true));
    await press(bruno, T.invite.oneStep, T.invite.send);
    request = await passed(bruno);
    await shows(bruno, T.invite.oneStep, T.invite.pasteTo("Anna"));
    await reload(bruno);
    await shows(bruno, T.invite.oneStep, T.invite.pasteTo("Anna"));
    await bruno.p.evaluate(() => (window.has.menu = true));
    await press(bruno, T.invite.oneStep, T.invite.send);
    await card(bruno, T.invite.waitingFor("Anna")).waitFor(short);
    request = await passed(bruno);
  });
  if (!request) {
    await press(bruno, T.invite.oneStep, T.invite.send);
    request = await passed(bruno);
  }

  const brunoId = await bruno.p.locator("code.mine").first().innerText(short);
  await tap(anna, request);
  await press(anna, T.adding.who, T.adding.add);
  await said(anna, T.done.added);
  await reload(bruno);

  await step("11: a newcomer reads first that they are in, where, and what to do next", async () => {
    await bar(bruno).waitFor(short);
    check((await first(bruno)) === T.welcome.title, "the first card is " + (await first(bruno)));
    const group = await bruno.p.locator("h1.group-name").innerText();
    await shows(bruno, T.welcome.title, T.welcome.youAreIn(group));
    await shows(bruno, T.welcome.title, T.welcome.giveCash("Anna"));
  });
  await step("11: who signed what is seen is under Money, folded", async () => {
    const warning = bruno.p.getByText(T.unproven.comesFrom("Anna"));
    check(!(await warning.isVisible()), "the warning is the first thing read");
    await go(bruno, T.parts.money);
    await click(bruno, bruno.p.locator("summary", { hasText: T.unproven.fromOne("Anna") }));
    await warning.waitFor(short);
  });

  await step("26: the keyboard's key presses the button of its field", async () => {
    await go(anna, T.parts.group);
    await anna.p.locator("input[name=group-name]").fill("Borgo");
    await anna.p.locator("input[name=group-name]").press("Enter");
    await idle(anna);
    await said(anna, T.done.groupNamed);
  });

  await go(anna, T.parts.group);
  const row = card(anna, T.members.title).locator("details").filter({ has: anna.p.locator("code", { hasText: brunoId }) });
  await row.locator("summary").click();
  await click(anna, row.getByRole("button", { name: T.members.grant, exact: true }));
  await press(anna, T.proposals.title, T.proposals.approve);
  await reload(bruno);
  await step("24: who becomes an admin is told what they can do now", async () => {
    await shows(bruno, T.newAdmin.became, T.newAdmin.can);
    await press(bruno, T.newAdmin.became, T.newAdmin.understood);
    await reload(bruno);
    await bar(bruno).waitFor();
    check((await card(bruno, T.newAdmin.became).count()) === 0, "it is told again");
  });

  // ------------------------------------------------- purchases
  const S = T.supply;
  const unfold = async (w, title, name) => {
    const fold = card(w, title).locator("details", { has: w.p.locator("summary", { hasText: name }) }).last();
    if (!(await fold.evaluate((d) => d.open, null, short))) await fold.locator("> summary").click();
    return fold;
  };
  // What is typed of a quantity is kept under its form and its good, two things
  const of = (stem, code) => JSON.stringify([stem, code]);
  const type = (w, name, text) => w.p.locator(`[name=${JSON.stringify(name)}]`).fill(text, short);
  // An offer as an AI gives it, pasted and signed
  const offered = async (name, offer) => {
    await go(anna, T.parts.producers);
    await unfold(anna, S.producers, "Iris");
    await unfold(anna, S.producers, S.addOffer);
    await unfold(anna, S.producers, S.withAi);
    await type(anna, "offer-paste Iris", JSON.stringify(offer));
    await press(anna, S.producers, S.readPaste);
    await type(anna, "offer-name Iris", name);
    await press(anna, S.producers, S.signOffer);
    await said(anna, S.offerAdded);
  };
  const goods = [
    { code: "p", title: "Spaghetti", measure: "piece", price: 100, per: 1, tax: 400, box: 12 },
    { code: "f", title: "Farina", measure: "gram", price: 150, per: 1000, tax: 400, box: 5000 },
  ];
  await reload(anna);
  await go(anna, T.parts.producers);
  await propose(anna, "Iris");
  await reload(bruno);
  await go(bruno, T.parts.producers);
  await press(bruno, "Iris", S.yes);
  await reload(anna);
  await go(anna, T.parts.producers);
  await offered("Inverno", { note: "", until: "2099-01-31", terms: { minBoxes: 2, minAmount: 5000, transport: 1200, freeFrom: 20000 }, goods });
  await offered("Vecchio", { note: "", until: "2020-01-31", terms: {}, goods });
  await go(anna, T.parts.money);
  await anna.p.locator("select[name=cash-member]").selectOption(brunoId);
  await type(anna, "cash", "50");
  await press(anna, T.cash.title, T.cash.deposit);
  const recorded = () => anna.p.getByRole("status").getByText(T.done.deposited(T.amount(5000))("Bruno"), { exact: false });
  await step("18: the message says whose and how much", async () => {
    await recorded().waitFor(short);
  });
  await step("28: a green message stays to be read, and goes when it is closed", async () => {
    await anna.p.waitForTimeout(3000);
    await recorded().waitFor(short);
    await anna.p.locator(".told").getByRole("button", { name: T.parts.close, exact: true }).click(short);
    await recorded().waitFor({ state: "detached", ...short });
  });

  await step("7: where an offer is chosen, its days are said to be over", async () => {
    await go(anna, T.parts.purchases);
    await anna.p.locator("select[name=purchase-producer]").selectOption("Iris");
    const old = await anna.p.locator("select[name=purchase-offer] option", { hasText: "Vecchio" }).innerText(short);
    check(old.includes(S.oldOffer), "the choice says " + old);
  });
  await step("7: and in a purchase by it", async () => {
    await type(anna, "purchase", "Roba vecchia");
    await anna.p.locator("select[name=purchase-offer]").selectOption("Vecchio");
    await press(anna, T.purchase.openTitle, T.purchase.open);
    await shows(anna, "Roba vecchia", S.daysOver);
  });

  const ask = async (w, what, offer, wishes) => {
    await reload(w);
    await go(w, T.parts.purchases);
    await type(w, "request", what);
    await w.p.locator("select[name=request-producer]").selectOption("Iris");
    if (offer) await w.p.locator("select[name=request-offer]").selectOption(offer);
    for (const [code, n] of wishes) await type(w, of("request-wish", code), n);
  };

  await step("22: an admin who opens a request without an offer can choose one", async () => {
    await ask(bruno, "Scorta", null, []);
    await press(bruno, S.askFor, S.askIt);
    await reload(anna);
    await go(anna, T.parts.purchases);
    await anna.p.locator('select[name="open-offer Scorta"]').selectOption("Inverno", short);
    await press(anna, "Scorta", S.openForIt);
    await shows(anna, "Scorta", S.fromBy("Iris")("Inverno"));
  });

  await ask(bruno, "Pasta", "Inverno", [["p", "6"], ["f", "1"]]);
  await step("23: under a quantity sold in boxes, what part of a box it is", async () => {
    await shows(bruno, S.askFor, S.ofBox("1/5"));
  });
  await press(bruno, S.askFor, S.askIt);
  await reload(anna);
  await go(anna, T.parts.purchases);
  await type(anna, of("wish Pasta", "p"), "2");
  await press(anna, "Pasta", S.joinIt);
  await press(anna, "Pasta", S.openForIt);

  await reload(bruno);
  await go(bruno, T.parts.purchases);
  await step("9: what was asked for waits for its order, counted on the bar", async () => {
    await bar(bruno).getByRole("button", { name: T.parts.purchases + ", " + T.parts.waiting(1), exact: true }).waitFor(short);
    check((await bruno.p.locator(`[name=${JSON.stringify(of("take Pasta", "p"))}]`).inputValue(short)) === "6", "the field is empty");
    check((await bruno.p.locator(`[name=${JSON.stringify(of("take Pasta", "f"))}]`).inputValue(short)) === "1", "the field is empty");
  });
  await step("9: one press orders and pledges it", async () => {
    await press(bruno, "Pasta", S.orderAndPledge(T.amount(780)));
    await said(bruno, S.orderedPledged(T.amount(780)));
    await bar(bruno).getByRole("button", { name: T.parts.purchases, exact: true }).waitFor(short);
  });
  await step("9: who has not the money is told, and cannot order", async () => {
    await reload(anna);
    await go(anna, T.parts.purchases);
    check((await anna.p.locator(`[name=${JSON.stringify(of("take Pasta", "p"))}]`).inputValue(short)) === "2", "the field is empty");
    await shows(anna, "Pasta", S.cannotOrder(T.amount(0))(T.amount(208)));
    check((await card(anna, "Pasta").getByRole("button", { name: S.orderAndPledge(T.amount(208)), exact: true }).count()) === 0, "there is a button to order");
  });

  const A = S.against;
  const pasta = () => card(bruno, "Pasta").innerText(short);
  await step("13: with nothing accepted, only what the producer asks is said", async () => {
    await shows(bruno, "Pasta", S.terms.minAmount(T.amount(5000)));
    await shows(bruno, "Pasta", S.terms.freeFrom(T.amount(20000)));
    const said = await pasta();
    check(!said.includes(A.notReached) && !said.includes(A.short(T.amount(4250))), "it is compared: " + said);
  });
  await step("13: what would go to the producer is compared with what they ask", async () => {
    await press(anna, "Pasta", T.purchase.accept);
    await reload(bruno);
    await go(bruno, T.parts.purchases);
    await shows(bruno, "Pasta", A.ordered(T.amount(780))(T.amount(750)));
    await shows(bruno, "Pasta", A.least(T.amount(5000)) + " " + A.short(T.amount(4250)));
    await shows(bruno, "Pasta", A.boxes("2")("0") + " " + A.notReached);
    check(!(await pasta()).includes(A.delivery(T.amount(1200))), "a charge is said under the least order");
  });

  // ------------------------------------------------- the keyboard's key
  await step("Enter in a quantity field casts no vote", async () => {
    await reload(anna);
    await go(anna, T.parts.purchases);
    await press(anna, "Pasta", T.purchase.ask);
    await reload(bruno);
    await go(bruno, T.parts.purchases);
    await bruno.p.locator(`[name=${JSON.stringify(of("take Pasta", "p"))}]`).press("Enter", short);
    await idle(bruno);
    await reload(anna);
    await go(anna, T.parts.purchases);
    await shows(anna, "Pasta", T.vote.tally(T.nobody)(T.nobody));
  });
  await step("Enter pledges in the purchase the field is in, not in one whose name and good read the same", async () => {
    await reload(anna);
    await go(anna, T.parts.producers);
    await offered("Olii", { note: "", terms: {}, goods: [
      { code: "Oil", title: "Oil", measure: "piece", price: 1100, per: 1, tax: 0 },
      { code: "Olive Oil", title: "Olive Oil", measure: "piece", price: 450, per: 1, tax: 0 },
    ] });
    await go(anna, T.parts.purchases);
    for (const name of ["Groceries", "Groceries Olive"]) {
      await anna.p.locator("select[name=purchase-producer]").selectOption("Iris");
      await anna.p.locator("select[name=purchase-offer]").selectOption("Olii");
      await type(anna, "purchase", name);
      await press(anna, T.purchase.openTitle, T.purchase.open);
    }
    await reload(bruno);
    await go(bruno, T.parts.purchases);
    const oil = card(bruno, "Groceries").locator("label", { hasText: /^Olive Oil/ }).locator("input");
    const theOther = () => card(bruno, "Groceries Olive").locator("label", { hasText: /^Oil/ }).locator("input");
    await theOther().fill("3", short);
    await oil.fill("2", short);
    // only what was said before the press is signed
    await shows(bruno, "Groceries", S.orderAndPledge(T.amount(900)));
    await oil.press("Enter", short);
    await idle(bruno);
    await said(bruno, S.orderedPledged(T.amount(900)));
    check((await theOther().inputValue(short)) === "3", "what was typed in the other purchase is gone");
    await reload(anna);
    await go(anna, T.parts.purchases);
    const own = await card(anna, "Groceries").innerText(short);
    check(own.includes(T.amount(900)), "the purchase it was written in shows: " + own.replace(/\s+/g, " ").slice(0, 600));
    const other = await card(anna, "Groceries Olive").innerText(short);
    check(!other.includes(T.amount(900)), "the other purchase has it: " + other);
  });
  await step("Enter in a password field saves what was written, and suggests nothing over it", async () => {
    await go(anna, T.parts.you);
    await line(anna, T.identity.title);
    await keep(anna, T.first.file);
    const one = anna.p.locator("input[name=identity-password]"), again = anna.p.locator("input[name=identity-again]");
    await one.fill("a password long enough", short);
    await again.fill("a password long enough", short);
    const saved = anna.p.waitForEvent("download", short);
    await one.press("Enter", short);
    await saved;
    await idle(anna);
  });
  await step("Enter where there are two ways to go presses neither", async () => {
    await go(anna, T.parts.money);
    await anna.p.locator("select[name=cash-member]").selectOption(brunoId);
    await type(anna, "cash", "3");
    await anna.p.locator("input[name=cash]").press("Enter", short);
    await idle(anna);
    check((await anna.p.locator("input[name=cash]").inputValue(short)) === "3", "the cash was recorded");
  });

  // ------------------------------------------------- words
  await step("29: sums have the sign of the money, days are words, the board says what it is for", async () => {
    check(T.amount(3548).includes("€"), "a sum is " + T.amount(3548));
    await reload(anna);
    await go(anna, T.parts.producers);
    await unfold(anna, S.producers, "Iris");
    await unfold(anna, S.producers, "Inverno");
    await shows(anna, S.producers, T.code === "it" ? "31 gennaio 2099" : "31 January 2099");
    await go(anna, T.parts.group);
    await card(anna, S.saidGroup).locator("summary", { hasText: S.writeAll }).waitFor(short);
  });
  if (T.code === "en")
    await step("English: three more yes votes are needed", async () => {
      check(S.missing(3) === "3 more yes votes are needed.", S.missing(3));
      check(T.vote.missing(3) === "3 more yes votes are needed.", T.vote.missing(3));
    });

  // ------------------------------------------------- votes on producers
  const open = async (w, part) => {
    await reload(w);
    await go(w, part);
  };
  await open(anna, T.parts.producers);
  await propose(anna, "Frantoio");
  await step("16: a producer being voted is said to be", async () => {
    const line = card(anna, S.producers).locator("summary", { hasText: "Frantoio" });
    check((await line.innerText(short)).includes(S.beingVoted), "the list says " + (await line.innerText()));
    await go(anna, T.parts.purchases);
    const choice = await anna.p.locator('select[name=request-producer] option[value="Frantoio"]').innerText(short);
    check(choice.includes(S.beingVoted), "the choice says " + choice);
  });
  await step("16: who votes last is told the result, and it stays with its numbers", async () => {
    await open(bruno, T.parts.producers);
    await press(bruno, "Frantoio", S.yes);
    await said(bruno, S.ended.listed("Frantoio")("2")("0"));
    await unfold(bruno, S.producers, "Frantoio");
    await shows(bruno, S.producers, S.ended.listed("Frantoio")("2")("0"));
  });
  await step("16: and of a producer turned down", async () => {
    await open(anna, T.parts.producers);
    await propose(anna, "Discount");
    await open(bruno, T.parts.producers);
    await press(bruno, "Discount", S.no);
    await said(bruno, S.ended.refused("Discount")("1")("1"));
    await open(anna, T.parts.producers);
    await unfold(anna, S.producers, "Discount");
    await shows(anna, S.producers, S.ended.refused("Discount")("1")("1"));
  });
  await step("a ballot is signed only for the vote its button showed", async () => {
    await open(bruno, T.parts.producers);
    await propose(bruno, "Terzo");
    await open(anna, T.parts.producers);
    await press(bruno, "Terzo", S.withdraw);
    await press(anna, "Terzo", S.yes);
    await alert(anna, S.voteGone);
  });
  await step("nor for the same proposal made again", async () => {
    await open(bruno, T.parts.producers);
    await propose(bruno, "Quarto");
    await open(anna, T.parts.producers);
    await press(bruno, "Quarto", S.withdraw);
    await unfold(bruno, S.producers, "Quarto");
    await press(bruno, S.producers, S.askToList);
    await press(anna, "Quarto", S.yes);
    await alert(anna, S.voteGone);
  });

  // ------------------------------------------------- a press held while news arrives
  // The page looks for news by itself, and at once when somebody comes back to
  // it: never within three seconds of a touch
  const news = async (w, text) => {
    await w.p.waitForTimeout(3500);
    await w.p.evaluate(() => document.dispatchEvent(new Event("visibilitychange")));
    await w.p.getByText(text).first().waitFor({ state: "attached", ...short });
    // past the moment in which no press at all is taken: the finger is held on
    await w.p.waitForTimeout(1500);
  };
  const somethingElse = async (what) => {
    await go(bruno, T.parts.purchases);
    await type(bruno, "request", what);
    await bruno.p.locator("select[name=request-producer]").selectOption("Iris");
    await press(bruno, S.askFor, S.askIt);
    await go(bruno, T.parts.producers);
  };
  const yes = (w, title) => card(w, title).getByRole("button", { name: S.yes, exact: true });
  const stillOpen = async (title) => {
    await anna.p.waitForTimeout(1000);
    await open(anna, T.parts.producers);
    await yes(anna, title).waitFor(short);
  };
  await step("a press held over a vote that another replaced signs nothing", async () => {
    await open(bruno, T.parts.producers);
    await propose(bruno, "Sesto");
    await open(anna, T.parts.producers);
    await yes(anna, "Sesto").scrollIntoViewIfNeeded(short);
    const box = await yes(anna, "Sesto").boundingBox(short);
    await anna.p.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
    await anna.p.mouse.down();
    await press(bruno, "Sesto", S.withdraw);
    await unfold(bruno, S.producers, "Sesto");
    await press(bruno, S.producers, S.askToList);
    await somethingElse("Ceci");
    await news(anna, "Ceci");
    await anna.p.mouse.up();
    await stillOpen("Sesto");
  });
  await step("nor does a key held on any button while news arrives, and the next press counts", async () => {
    await open(bruno, T.parts.producers);
    await propose(bruno, "Settimo");
    await open(anna, T.parts.producers);
    await yes(anna, "Settimo").focus(short);
    await anna.p.keyboard.down(" ");
    await somethingElse("Fave");
    await news(anna, "Fave");
    await anna.p.keyboard.up(" ");
    await stillOpen("Settimo");
    await press(anna, "Settimo", S.yes);
    await said(anna, S.ended.listed("Settimo")("2")("0"));
  });
  await step("nor is a press of the hand taken because a key is pressed while it is held", async () => {
    await open(bruno, T.parts.money);
    const account = () => card(bruno, T.account.title).innerText(short);
    const before = await account();
    await open(anna, T.parts.money);
    await anna.p.locator("select[name=cash-member]").selectOption(brunoId);
    await type(anna, "cash", "3");
    await anna.p.locator("input[name=donate]").fill("4", short);
    const button = (name) => card(anna, T.cash.title).getByRole("button", { name, exact: true });
    await button(T.cash.deposit).scrollIntoViewIfNeeded(short);
    const box = await button(T.cash.deposit).boundingBox(short);
    await anna.p.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
    await anna.p.mouse.down();
    await somethingElse("Lenticchie");
    await news(anna, "Lenticchie");
    // Enter in a field presses that field's button: not now either
    await anna.p.locator("input[name=donate]").press("Enter", short);
    await anna.p.waitForTimeout(1500);
    check((await anna.p.getByText(T.done.donated(T.amount(400))).count()) === 0, "the money of another field is given");
    await button(T.cash.withdraw).focus(short);
    await anna.p.keyboard.down(" ");
    await anna.p.mouse.up();
    await anna.p.keyboard.up(" ");
    await anna.p.waitForTimeout(1500);
    await anna.p.locator("input[name=donate]").fill("", short);
    await open(bruno, T.parts.money);
    const after = await account();
    check(after === before, "recorded: " + after.replace(/\s+/g, " ").slice(0, 200));
  });
  await step("a key held down presses once", async () => {
    await open(anna, T.parts.group);
    const copy = card(anna, T.group.title).getByRole("button", { name: T.group.copyIdentifier, exact: true });
    await anna.p.evaluate(() => (window.shared.length = 0));
    await copy.focus(short);
    await anna.p.keyboard.down("Enter");
    await anna.p.waitForTimeout(1000);
    await anna.p.keyboard.down("Enter");
    await anna.p.keyboard.up("Enter");
    await anna.p.waitForTimeout(300);
    const copies = await anna.p.evaluate(() => window.shared.length);
    check(copies === 1, "copied " + copies + " times");
  });

  // ------------------------------------------------- an offer by hand
  const comma = (text) => (T.code === "it" ? text.replace(".", ",") : text);
  const choose = (w, name, value) => w.p.locator(`select[name="${name}"]`).selectOption(value, short);
  const iris = () => card(anna, S.producers).locator("details", { has: anna.p.locator("summary", { hasText: "Iris" }) }).first();
  const inIris = async (name) => {
    const fold = iris().locator("details", { has: anna.p.locator("summary", { hasText: name }) }).last();
    if (!(await fold.evaluate((d) => d.open, null, short))) await fold.locator("> summary").click(short);
  };
  const writing = async () => {
    await open(anna, T.parts.producers);
    await unfold(anna, S.producers, "Iris");
    await inIris(S.addOffer);
  };
  const thing = async (title, price, per, tax) => {
    await type(anna, "good-title Iris", title);
    await type(anna, "good-price Iris", price);
    await choose(anna, "good-per Iris", per);
    await type(anna, "good-tax Iris", tax);
    await choose(anna, "good-taxin Iris", "in");
    await press(anna, S.producers, S.addGood);
  };
  await step("19: one says whether the price has the tax in it, and nothing is chosen", async () => {
    await writing();
    await inIris(S.byHand);
    check((await anna.p.locator('select[name="good-taxin Iris"]').inputValue(short)) === "", "an answer is chosen already");
    await thing("Olio", comma("14.50") + " €", "piece", "4%");
    await shows(anna, S.producers, T.amount(1450));
  });
  await step("20: 4% and 14,50 € are taken, and the form stays open", async () => {
    await shows(anna, S.producers, S.understood);
    await anna.p.locator('[name="good-title Iris"]').waitFor(short);
    await thing("Sugo", comma("1.08"), "piece", "22");
    await shows(anna, S.producers, T.amount(108));
  });
  await step("a price that cannot be written without its tax within what the group takes is refused, with why", async () => {
    await thing("Oro", "2000000", "piece", "4" + comma(".") + "01");
    await alert(anna, S.problem.tooLarge);
  });
  await step("a price for a kilo with the tax in it is shown as it was written", async () => {
    await thing("Miele", comma("9.99"), "gram", "4%");
    await shows(anna, S.producers, T.amount(999) + " / kg");
  });
  await step("20: days, delivery and least order can be written by hand", async () => {
    await inIris(S.byHandTerms);
    await anna.p.locator('[name="offer-from Iris"]').fill("2026-01-01", short);
    await anna.p.locator('[name="offer-until Iris"]').fill("2099-12-31", short);
    await type(anna, "offer-transport Iris", "7 €");
    await type(anna, "offer-free Iris", "90");
    await type(anna, "offer-least Iris", "30");
    await type(anna, "offer-boxes Iris", "1");
    await type(anna, "offer-name Iris", "Zagara");
    await press(anna, S.producers, S.signOffer);
    await said(anna, S.offerAdded);
    await inIris("Zagara");
    await shows(anna, S.producers, S.terms.transport(T.amount(700)));
    await shows(anna, S.producers, S.terms.freeFrom(T.amount(9000)));
    await shows(anna, S.producers, S.terms.minAmount(T.amount(3000)));
    await shows(anna, S.producers, S.terms.minBoxes("1"));
    await shows(anna, S.producers, T.code === "it" ? "31 dicembre 2099" : "31 December 2099");
  });
  await step("a new offer starts with nothing answered, after one was signed", async () => {
    await inIris(S.addOffer);
    await inIris(S.byHand);
    for (const name of ["good-tax Iris", "good-taxin Iris"])
      check((await anna.p.locator(`[name="${name}"]`).inputValue(short)) === "", name + " is answered already");
  });
  await step("and costs what was written, for a part of a kilo too", async () => {
    await open(anna, T.parts.purchases);
    await anna.p.locator("select[name=purchase-producer]").selectOption("Iris");
    await anna.p.locator("select[name=purchase-offer]").selectOption("Zagara");
    await type(anna, "purchase", "Dolci");
    await press(anna, T.purchase.openTitle, T.purchase.open);
    await open(bruno, T.parts.purchases);
    const honey = card(bruno, "Dolci").locator("label", { hasText: /^Miele/ }).locator("input");
    await honey.fill("1" + comma(".") + "5", short);
    await card(bruno, "Dolci").getByRole("button", { name: S.orderAndPledge(T.amount(1499)), exact: true }).waitFor(short);
  });
  await step("27: a cut answer is said to be cut, in the page's language", async () => {
    await writing();
    await inIris(S.withAi);
    await type(anna, "offer-paste Iris", '{"note": "", "terms": {}, "goods": [{"code": "a", "title": "Pa');
    await press(anna, S.producers, S.readPaste);
    await alert(anna, S.cut);
    await type(anna, "offer-paste Iris", '{"note": ""}');
    await press(anna, S.producers, S.readPaste);
    await alert(anna, S.notRead);
    const why = await anna.p.getByRole("alert").innerText(short);
    check(!/expected|Error in|unexpected/i.test(why), why);
  });

  // ------------------------------------------------- sent, and waiting
  const dino = await newcomer("dino");
  await step("14: once the request has left, nothing still says to send it", async () => {
    await tap(dino, invitation);
    await dino.p.locator("input[name=your-name]").fill("Dino", short);
    await click(dino, dino.p.getByRole("button", { name: T.invite.askOne("Anna"), exact: true }));
    await passed(dino);
    await card(dino, T.invite.waitingFor("Anna")).waitFor(short);
    check((await dino.p.getByText(T.done.requestReady).count()) === 0, "the page still says to send it");
    await card(dino, T.invite.waitingFor("Anna")).getByRole("button", { name: T.invite.sendAgain, exact: true }).waitFor(short);
  });
  await step("14: who is in no group, also while waiting for one, is offered to ask to join a group", async () => {
    await card(dino, T.invite.waitingFor("Anna")).getByRole("button", { name: T.groups.askTitle, exact: true }).waitFor(short);
  });

  // ------------------------------------------------- the three questions
  const carla = await newcomer("carla");
  await click(carla, carla.p.getByRole("button", { name: T.join.button }));
  await onlyHere(carla.p);
  await press(carla, T.entrance.startTitle, T.start.begin);
  await press(carla, T.entrance.startTitle, T.start.next);
  for (const [question, unsure, answered] of [
    [T.settings.needs, T.settings.needsUnsure, T.settings.moreThanHalf],
    [T.settings.silence, T.settings.silenceUnsure, T.day(14)],
    [T.settings.wait, T.settings.waitUnsure, T.day(3)],
  ]) {
    await step("17: advice stands by each question, and nothing is chosen", async () => {
      await shows(carla, T.entrance.startTitle, unsure);
      check((await carla.p.locator('button[aria-pressed="true"]').count()) === 0, "an answer is chosen already");
    });
    await step("6: who has not chosen is asked to choose", async () => {
      await press(carla, T.entrance.startTitle, T.start.next);
      const why = await carla.p.getByRole("alert").innerText(short);
      check(!/number|numeri/i.test(why), why);
    });
    await answerWith(carla.p, question, answered);
    await press(carla, T.entrance.startTitle, T.start.next);
  }

  };
  try {
    await walk();
  } catch (e) {
    failed.push("stopped (" + e.message.split("\n").slice(0, 3).join(" ").slice(0, 300) + ")");
  }
  if (failed.length || problems.length) throw new Error(JSON.stringify([...failed, ...problems], null, 2));
  await close();
  return "nobody is stuck";
}
