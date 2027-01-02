// The rules, asked as the page asks them, and every button of the group page
// put to them: press it, keep what it would send from being recorded, and ask
// the rules whether they take it. The buttons are read from the page, so one
// added later is pressed too. A button offered and refused fails the test.
async (page, url, loader, T) => {
  // The page's own loader of rules.wasm, handed to a browser that has the page
  await page.route(url + "/rules-for-the-test.js", (route) => route.fulfill({ contentType: "text/javascript", body: loader }));
  const rules = async (question) => JSON.parse(await page.evaluate(async (q) => {
    const { askImpl } = await import("/rules-for-the-test.js");
    return new Promise((done, fail) => askImpl(q)((e) => () => fail(e))((a) => () => done(a))());
  }, JSON.stringify(question)));
  const idle = (w) => w.p.locator(".busy").waitFor({ state: "detached" });

  // Sign in as the identity this browser has in a group, the one its address
  // shows: only members read a group
  const signedIn = async (w) => {
    const kept = await w.p.evaluate(() => {
      const under = (prefix) => Object.keys(localStorage)
        .filter((name) => name.startsWith(prefix))
        .map((name) => [name.slice(prefix.length), localStorage.getItem(name)]);
      return {
        secrets: under("secret:").sort((a, b) => a[1] - b[1]).map(([secret]) => secret),
        entries: under("group:").map(([, value]) => JSON.parse(value).entry),
      };
    });
    const group = new URLSearchParams(new URL(w.p.url()).hash.slice(1)).get("group");
    const { identity, tag } = kept.entries.find((e) => e.group === group);
    const post = async (path, body) =>
      (await fetch(url + path, { method: "POST", headers: { "Reactivegas-Reads": "9" }, body: JSON.stringify(body) })).json();
    const { challenge } = await post("/challenges", {});
    const { ok } = await rules({
      ask: "prove", secrets: kept.secrets, tag, host: new URL(url).host, reader: identity, challenge, attempt: 0,
    });
    const { session } = await post("/sessions", { reader: identity, challenge, signature: ok.signature });
    const read = async (path) =>
      (await fetch(url + path, { headers: { Authorization: "Bearer " + session } })).json();
    return { group, identity, tag, secrets: kept.secrets, read };
  };

  // What a signed event tells everybody: what concerns the money is locked
  const payloadIn = (value) => {
    if (!value || typeof value !== "object") return null;
    if (value.payload !== undefined) return value.payload;
    for (const inner of Object.values(value)) {
      const found = payloadIn(inner);
      if (found) return found;
    }
    return null;
  };
  const random = () =>
    [1, 2].map(() => Array.from(crypto.getRandomValues(new Uint8Array(32)), (b) => b.toString(16).padStart(2, "0")).join(""));
  // Not a rule that says no: the test itself is wrong
  const broken = [
    "notAQuestion", "historyNotBelievable", "groupNotBelievable", "groupOfBefore", "trialRules", "newerRules", "newerRecipe",
    "noKeyYet", "noKeyFor", "wrongKeys", "noSecret",
  ];

  // Sign payloads as this person, one on top of the other, on the group as it
  // is now and after the events this person has signed already; nothing is
  // sent. Somebody being added is not in the group yet, and shows their own
  // history. What the rules refuse is not signed; what is signed must count
  const signed = async (w, payloads, stranger, already = []) => {
    const me = await signedIn(w);
    const index = await me.read("/groups/" + me.group);
    const histories = {};
    for (const k of index.kels) histories[k.prefix] = await me.read("/groups/" + me.group + "/kel/" + k.prefix);
    for (const p of [...already.map(payloadIn), ...payloads])
      if (p.t === "add") {
        const them = await signedIn(stranger);
        histories[p.member] = await them.read("/kel/" + p.member);
      }
    histories[me.identity] = await me.read("/kel/" + me.identity);
    histories[me.identity].push(...already);
    const events = [];
    let head = already.length ? already[already.length - 1].event.d : index.head;
    const now = Math.floor(Date.now() / 1000);
    for (const payload of payloads) {
      const made = await rules({
        ask: "sign", history: histories[me.identity], secrets: me.secrets, tag: me.tag,
        time: now, place: { group: me.group, head }, tried: [], payload, histories, random: random(),
      });
      if (broken.includes(made.error)) throw new Error("not signed: " + JSON.stringify(made));
      if (!made.ok) return { events, seen: made };
      events.push(made.ok.event);
      histories[me.identity] = [...histories[me.identity], made.ok.event];
      head = made.ok.signed;
    }
    const seen = await rules({
      ask: "see", group: me.group, head, histories, now, identity: me.identity, secrets: me.secrets, tag: me.tag,
    });
    const lost = seen.ok?.notCounted ?? [];
    return { events, seen: lost.length ? { error: "notCounted", detail: "not counted: " + lost[0].why } : seen };
  };

  // Buttons that sign nothing, and cards that are not the group's
  const local = [T.group.readAgain, T.group.copyIdentifier, T.members.save, T.moved.download, T.invite.somebody,
    T.supply.goPropose, T.supply.copyForAi, T.supply.readPaste, T.assistant.own.check, T.assistant.own.begin, T.assistant.own.beginWithNames, T.assistant.own.send, T.assistant.own.anew, T.assistant.own.forget, T.assistant.own.another, T.identity.showIt,
    T.assistant.copy, T.assistant.copyWithNames, T.assistant.read, T.assistant.goThere, T.assistant.again, T.assistant.leaveOut, T.assistant.leaveAll, T.supply.addGood, T.supply.removeGood, T.supply.startAgain,
    T.supply.copyList, T.newAdmin.understood, T.join.openLink, T.purchase.toClose, T.purchase.allAsPledged,
    // on to the next question about a purchase to open
    T.start.next, T.supply.openForIt, T.supply.buyFrom];
  const elsewhere = [
    T.join.title, T.join.already, T.identity.title,
    // one's other groups, and what somebody outside this one sees of it
    T.groups.title, T.invite.invited, T.invite.waiting, T.invite.oneStep, T.account.outside,
    // a group that comes from another server
    T.moved.startTitle,
    // what this browser keeps
    T.kept.cardTitle, T.alerts.title,
  ];

  // Press everything; returns how many buttons that sign were found
  const sweep = async (w, standing, stranger) => {
    const sent = [];
    const actions = url + "/actions";
    await w.p.route(actions, (route) => {
      sent.push(route.request().postData());
      return route.fulfill({ status: 422, contentType: "application/json", body: '{"error":"swept","detail":"swept"}' });
    });
    // The page as this person finds it, every box filled with something legal
    const arrange = async (member) => {
      await w.p.reload();
      await idle(w);
      await w.p.getByRole("button").first().waitFor();
      await w.p.locator("details").evaluateAll((all) => all.forEach((d) => (d.open = true)));
      // a list to choose from: its first choice, once what depends on another is there
      for (const name of ["purchase-producer", "purchase-offer", "request-producer", "request-offer"]) {
        const choice = w.p.locator(`select[name=${name}]:visible`);
        if ((await choice.count()) && (await choice.locator("option").count()) > 1) await choice.selectOption({ index: 1 });
      }
      for (const per of await w.p.locator('select[name^="good-per "]:visible').all()) await per.selectOption({ index: 1 });
      for (const in_ of await w.p.locator('select[name^="good-taxin "]:visible').all()) await in_.selectOption({ index: 1 });
      for (const text of await w.p.locator("main textarea:visible").all()) await text.fill("something");
      // how much of each thing; what a search would hide stays
      const filling = (name, held) =>
        // a line more comes with each one written
        /(title|text) [1-9]\d*$/.test(name) || name.startsWith("find ") ? "" : name.startsWith("open ") ? held : /^(take|wish|request-wish) /.test(name) ? "1"
          : ["purchase", "request", "producer"].includes(name) ? "zz" : null;
      const inputs = w.p.locator("main input:not([type=file]):not([type=password]):visible");
      for (let n = 0; n < await inputs.count(); n++) {
        const input = inputs.nth(n);
        const name = await input.getAttribute("name");
        // a day still to come, and later than any said
        if ((await input.getAttribute("type")) === "date") await input.fill("2099-01-31");
        else if (!name.startsWith("name-")) await input.fill(filling(name, await input.inputValue()) ?? (name === "silence" || name === "wait" ? "10" : name === "add" ? stranger.id : name === "move" ? "gas.example.org" : "0.01"));
      }
      if (member) await w.p.locator("select[name=cash-member]").selectOption(member);
      // and the group's cash comes from another admin
      const holder = w.p.locator("select[name=between-from]:visible");
      if (await holder.count()) await holder.selectOption({ index: 1 });
      // a change of the rules is offered only once an answer differs
      const answers = w.p.getByRole("group", { name: T.settings.needs, exact: true }).locator("button[aria-pressed=false]");
      if (await answers.count()) await answers.first().click();
    };
    const buttons = () => w.p.evaluate(({ local, elsewhere }) => {
      const seen = {};
      const all = [...document.querySelectorAll("main button")];
      return all.flatMap((button, index) => {
        const card = button.closest("section")?.querySelector("h2, h3")?.textContent ?? "";
        const label = button.textContent;
        // an answer to one of the three questions signs nothing;
        // the bar and one's money on top only go from part to part, and a line
        // opens what it names
        if (button.closest("nav, header, [data-opens]")) return [];
        if (button.disabled || button.hasAttribute("aria-pressed") || local.includes(label) || elsewhere.includes(card)) return [];
        const key = card + ", " + label;
        seen[key] = (seen[key] ?? 0) + 1;
        return [{ index, card, label, key: key + " " + seen[key] }];
      });
    }, { local, elsewhere });

    await arrange(null);
    const members = await w.p.locator("select[name=cash-member] option").evaluateAll((all) => all.map((o) => o.value).filter(Boolean));
    const accepted = new Set();
    const refused = new Map();
    for (const member of members.length ? members : [null]) {
      await arrange(member);
      for (const { index, card, label, key } of await buttons()) {
        if (accepted.has(key)) continue;
        await arrange(member);
        // what each part came to, as closing the purchase will send it
        const part = "part-" + card + "-";
        const spent = await w.p.locator("main input").evaluateAll((all, part) =>
          all.filter((i) => i.name.startsWith(part)).map((i) => ({ member: i.name.slice(part.length), amount: Math.round(parseFloat(i.value) * 100) })), part);
        sent.length = 0;
        await w.p.locator("main button").nth(index).click();
        const alert = w.p.getByRole("alert");
        const answer = (name) => w.p.getByRole("button", { name, exact: true });
        const confirm = answer(T.group.leaveNow).or(answer(T.moved.confirm))
          .or(answer(T.adding.add)).or(answer(T.cash.anyway));
        await alert.or(confirm).first().waitFor().catch((error) => {
          throw new Error(`${standing}: "${key}" answered nothing: ${error.message}`);
        });
        // leaving, moving, adding by an identifier alone and cash past what is
        // held ask first: what is sent is sent by the answer
        if (await confirm.count()) {
          await confirm.click();
          await alert.waitFor();
        }
        await idle(w);
        if (sent.length !== 1) {
          refused.set(key, "sent " + sent.length + ": " + (await alert.innerText()));
          continue;
        }
        const event = JSON.parse(sent[0]);
        let { seen } = await signed(w, [], stranger, [event]);
        // paying is two actions, the second judged after the first, unless the
        // first was done before
        if (seen.ok && label === T.purchase.closeNow) {
          const closing = { t: "app", data: { t: "settle", purchase: card, spent } };
          const after = (await signed(w, [closing], stranger, [event])).seen;
          if (after.error !== "noSuchPurchase") seen = after;
        }
        // and so is ordering with a pledge: the pledge is made by the page once the
        // order is in, and its own journey tells that it is taken
        if (seen.ok) accepted.add(key);
        else refused.set(key, seen.detail);
      }
    }
    await w.p.unroute(actions);
    await w.p.reload();
    await idle(w);
    const wrong = [...refused].filter(([key]) => !accepted.has(key));
    if (wrong.length) throw new Error(standing + " is offered and refused: " + wrong.map(([k, why]) => k + " (" + why + ")").join("; "));
    return accepted.size;
  };
  return { rules, signed, sweep };
}
