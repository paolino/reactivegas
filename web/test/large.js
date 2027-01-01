// Who has asked the browser for text twice as large: on a phone what is open can
// be reached and read, on a tablet and a computer too. Run with a page of a
// browser that has opened the server, and the words of the page.
async (page, people, T) => {
  // the size of the text is asked of a browser as it starts, each in its own way
  if (page.context().browser().browserType().name() !== "chromium") return "text twice as large is tried in Chromium";
  const large = await page.context().browser().browserType()
    .launch({ channel: "chromium", args: ["--blink-settings=defaultFontSize=32"] });
  try {
    const problems = [];
    const { person, create, line, propose, press, again, idle, openIt, card, said, close } =
      people(large, page.url(), T, problems, { arriving: true, parted: true });
    const S = T.supply;
    const wrong = [];
    const must = (ok, what) => { if (!ok) wrong.push(what); };
    const anna = await person("anna");
    const { p } = anna;
    const go = async (part) => {
      await p.getByRole("navigation", { name: T.parts.title, exact: true }).getByRole("button", { name: new RegExp("^" + part + "($|, )") }).click();
      await idle(anna);
    };
    const name = "Gruppo d'acquisto L'Orto di Giù";
    await create(anna, { producer: null, name });
    await go(T.parts.producers);
    await line(anna, T.opinions.write);
    await propose(anna, "Mulino");
    await again(anna);
    await go(T.parts.producers);
    await line(anna, "Mulino");
    for (const what of [S.addOffer, S.withAi]) await card(anna, "Mulino").locator("summary").filter({ hasText: what }).first().click();
    await p.locator('textarea[name="offer-paste 1"]').fill(JSON.stringify({ note: "", terms: {}, goods: [
      { code: "f", title: "Farina di grano tenero", measure: "gram", price: 150, per: 1000, tax: 400 },
      { code: "p", title: "Pane", measure: "gram", price: 300, per: 1000, tax: 400 },
    ] }));
    await press(anna, "Mulino", S.readPaste);
    await p.locator('input[name="offer-name 1"]').fill("Inverno");
    await press(anna, "Mulino", S.signOffer);
    await said(anna, S.offerAdded);
    await go(T.parts.purchases);
    await line(anna, T.purchase.openTitle);
    await p.locator("input[name=purchase]").fill("Farina e pane di gennaio");
    await p.locator("select[name=purchase-producer]").selectOption("Mulino");
    await p.locator("select[name=purchase-offer]").selectOption("Inverno");
    await openIt(anna);
    await idle(anna);

    for (const [width, height] of [[390, 844], [360, 640], [820, 1180], [1440, 900]]) {
      const at = `${width}x${height}: `;
      await p.setViewportSize({ width, height });
      await again(anna);
      await go(T.parts.purchases);
      const sees = () => p.evaluate((name) => {
        const box = (e) => e?.getBoundingClientRect();
        const text = (e) => { const r = document.createRange(); r.selectNodeContents(e); return r.getBoundingClientRect(); };
        const names = [...document.querySelectorAll("nav button > span:not(.count)")].map(text).sort((a, b) => a.top - b.top || a.left - b.left);
        const line = [...document.querySelectorAll(".lines > button")].find((b) => b.getClientRects().length && b.innerText.includes("Farina e pane"));
        line?.scrollIntoView({ block: "center" });
        const l = box(line), header = box(document.querySelector("header"));
        const there = l && document.elementFromPoint(l.left + l.width / 2, l.top + l.height / 2);
        return {
          wide: document.documentElement.scrollWidth - innerWidth,
          header: Math.max(0, header.bottom) / innerHeight,
          reached: !!there && line.contains(there),
          over: names.filter((n, i) => names.slice(i + 1).some((m) => n.right > m.left + 1 && m.right > n.left + 1 && n.bottom > m.top + 1 && m.bottom > n.top + 1)).length,
        };
      }, name);
      const list = await sees();
      must(list.wide <= 0, at + "the page is wider than the screen by " + list.wide);
      must(list.reached, at + "the purchase cannot be reached");
      must(list.header < 0.45, at + "the top takes " + Math.round(list.header * 100) + "% of the screen");
      must(list.over === 0, at + "the names of the parts run into each other");
      await line(anna, "Farina e pane di gennaio");
      await line(anna, S.yourOrder);
      const goods = await p.evaluate(() => [...document.querySelectorAll("label.good")].filter((g) => g.getClientRects().length).map((g) => {
        const said = g.querySelector("span"), size = parseFloat(getComputedStyle(said).fontSize);
        return { letters: said.getBoundingClientRect().width / size, out: g.getBoundingClientRect().right - innerWidth };
      }));
      must(goods.length === 2, at + goods.length + " things to order");
      must(goods.every((g) => g.letters >= 5), at + "what one orders is read letter by letter: " + goods.map((g) => g.letters.toFixed(1)));
      must(goods.every((g) => g.out <= 0), at + "the quantity is out of the screen");
      must((await p.evaluate(() => document.documentElement.scrollWidth - innerWidth)) <= 0, at + "the order is wider than the screen");
      if (process.env.SHOTS) await p.screenshot({ path: `${process.env.SHOTS}/large-${T.code}-${width}.png` });
    }
    // as most people have it, the top of a phone stays one row: here the page is
    // told what the browser was not asked for, half the size
    await p.addStyleTag({ content: ":root { font-size: 50%; }" });
    for (const width of [360, 320]) {
      await p.setViewportSize({ width, height: 640 });
      const rows = await p.evaluate(() => {
        const all = [...document.querySelectorAll(".top > *")].map((e) => e.getBoundingClientRect()).filter((b) => b.width && b.height);
        return { apart: Math.max(...all.map((b) => b.top)) >= Math.min(...all.map((b) => b.bottom)), out: Math.max(...all.map((b) => b.right)) - document.documentElement.clientWidth };
      });
      must(!rows.apart, width + " wide, text of the ordinary size: the top is broken in two");
      must(rows.out <= 0, width + " wide, text of the ordinary size: the top goes out of the screen");
    }
    if (wrong.length + problems.length) throw new Error(wrong.concat(problems.map(String)).join("\n - "));
    await close();
    return "text twice as large can be read and reached";
  } finally {
    await large.close();
  }
}
