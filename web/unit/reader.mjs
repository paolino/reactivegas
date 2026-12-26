// No sentence names its own reader. The whole group page is drawn for a reader
// who is in every place a sentence puts somebody, under a name no sentence
// holds by chance: nothing read, and nothing a button would say when the group
// has changed under it, may hold that name. A list row is not a sentence.
// Run with the folder the compiled modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

// the browser the page loads in is not here
globalThis.addEventListener ??= () => {};
const output = path.resolve(process.argv[2]);
const load = (module) => import(pathToFileURL(path.join(output, module, "index.js")));
const { blank, groupPage } = await load("Reactivegas.App");
const { vouched } = await load("Reactivegas.Tell");
const { speaking } = await load("Reactivegas.Languages");
const { Just, Nothing } = await load("Data.Maybe");
const { Tuple } = await load("Data.Tuple");
const { Purchases } = await load("Reactivegas.Page.Part");

const me = "Qwreader";
const [reader, bruno, carla] = ["R", "B", "C"].map((c) => "E" + c.repeat(43));
const nothing = Nothing.value;
const just = (x) => Just.create(x);
const rows = [
  new RegExp(`^${me}$`), // a member's line
  new RegExp(`^${me}: [-0-9.,]+( returned| restituiti)?$`), // a pledge, or a share
  new RegExp(`^${me}: [-0-9.,]+, (waiting to be accepted|in attesa di essere accettato)$`),
];

const config = { silence: 2592000, wait: 172800, threshold: { t: "moreThan", num: 1, den: 2 }, rules: nothing };
const change = (t, member) => ({ t: "group", mutation: just({ t, member: member ? just(member) : nothing, config: t === "configure" ? just(config) : nothing, to: t === "move" ? just("gas.example.org") : nothing }) });
const because = (why, who) => ({ why, who: just(who) });
// each said of the reader, and of somebody else
const either = [reader, bruno];
const proposal = (n, what, moot) => ({ proposal: "p" + n, proposer: reader, change: what, approvals: [reader, bruno], due: n === 0 ? just(2000000) : nothing, mayApprove: false, awaited: [reader, bruno], othersDecide: n === 0, moot });
const proposals = [
  change("remove", reader), change("remove", bruno), change("revoke", reader), change("revoke", bruno),
  change("grant", reader), change("grant", carla), change("elect", reader), change("elect", carla),
  change("configure"), change("move"),
].map((what, n) => proposal(n, what, nothing))
  .concat(["notMember", "notAdmin", "alreadyAdmin"].flatMap((why, n) =>
    either.map((who, m) => proposal(10 + 2 * n + m, change("grant", who), just(because(why, who))))));

const stopped = ["notMember", "notAdmin", "alreadyAdmin", "adminCounts", "notDone"].flatMap((why) =>
  [false, true].flatMap((pointless) =>
    either.map((who) => ({ change: change("remove", who), proposer: who, pointless, why, who: just(who) }))));

const moved = (what, why, who) => ({ time: 100, by: just(who), what, purchase: just("wine"), why: why ? just(why) : nothing, who: just(who), lines: [{ account: reader, amount: 100, after: 100 }, { account: "comune", amount: -100, after: 100 }] });
const movements = either.flatMap((who) => ["deposit", "withdrawal", "donation", "share", "pledge", "pledgeChanged", "pledgeRefused"].map((w) => moved(w, undefined, who))
  .concat([undefined, "vote", "left", "removed", "notAdmin"].map((why) => moved("cancelled", why, who)))
  .concat(["left", "removed", "notAdmin"].map((why) => moved("cashTaken", why, who)))
  .concat(["left", "removed"].map((why) => moved("accountToFund", why, who))));
const over = either.flatMap((who) => [undefined, "buyer", "vote", "left", "removed", "notAdmin"].map((why) =>
  ({ purchase: "oil", buyer: who, time: 100, by: just(who), why: why ? just(why) : nothing, shares: [{ member: who, amount: 100 }] })));

const purchase = (name, buyer, accepted, pending) => ({ purchase: name, referente: buyer, permitted: false, accepted, pending });
const ofPurchase = (name) => just({ t: "purchase", purchase: just(name), amount: nothing });
const view = {
  time: 1000000,
  members: [reader, bruno, carla],
  admins: [reader, bruno],
  silent: [],
  presentAdmins: [reader, bruno],
  rules: { config },
  proposals,
  notCounted: either.map((by) => ({ by, time: 999000, why: "sawOther" })),
  votedTotals: { wine: 500 },
  votedWithout: { wine: [reader, bruno], bread: [reader] },
  pledgesChanged: [{ purchase: "wine", by: reader, from: 100, to: 200 }, { purchase: "wine", by: bruno, from: 100, to: 200 }],
  stopped,
  chosen: [reader, bruno],
  rulesChanged: true,
  lacking: {
    "wine-1": { missing: just(1), toVote: [reader], uncounted: [reader], noHolds: [reader], silentCanReturn: [reader] },
    "bread-1": { missing: just(2), toVote: [reader, carla], uncounted: [carla, reader], noHolds: [reader, carla], silentCanReturn: [carla, reader] },
    "oil-1": { missing: nothing, toVote: [], uncounted: [], noHolds: [bruno], silentCanReturn: [] },
  },
  departures: {},
  comesFrom: just(bruno),
  movedTo: nothing,
  actions: [],
  missing: nothing,
  movements,
  over,
  money: {
    commonFund: 100000,
    stalled: false,
    accounts: { [reader]: 500, [bruno]: 500, [carla]: 0 },
    cashBoxes: { [reader]: 100, [bruno]: 100 },
    purchases: [
      purchase("wine", reader, { [reader]: 100, [bruno]: 100 }, { [reader]: 100, [carla]: 100 }),
      purchase("bread", bruno, { [reader]: 100 }, { [carla]: 100 }),
      purchase("oil", bruno, {}, { [reader]: 100 }),
    ],
    questions: ["wine", "bread", "oil"].map((name) => ({ question: name + "-1", proposer: bruno, yes: [reader], no: [reader, bruno], target: ofPurchase(name) }))
      .concat([{ question: "share-1", proposer: bruno, yes: [reader], no: [], target: just({ t: "share", purchase: nothing, amount: just(10) }) }]),
    decisions: [],
    authorizations: [{ question: "share-2", target: { t: "share", purchase: nothing, amount: just(10) }, result: "yes" }],
  },
};

// What leaves with each of the two admins: one holds cash and the other has
// paid from their pocket, then the other way round
const departures = [1, -1].map((sign) => ({
  [reader]: { account: sign > 0 ? 100 : 0, cash: 100 * sign, purchases: ["wine"], pledged: [{ purchase: "bread", amount: 100 }] },
  [bruno]: { account: sign > 0 ? 0 : 100, cash: -100 * sign, purchases: ["bread"], pledged: [{ purchase: "wine", amount: 100 }] },
}));

// The group as it can be when a button is pressed that was drawn on `view`
const purchases = view.money.purchases;
const now = (money, more) => ({ ...view, ...more, money: { ...view.money, ...money } });
const each = (f) => purchases.map((p) => ({ ...p, ...f(p) }));
const raised = (pledges) => Object.fromEntries(Object.entries(pledges).map(([u, a]) => [u, a + 1]));
const later = [
  now({ purchases: [] }, { over: ["wine", "bread", "oil"].map((p) => ({ ...over[0], purchase: p })) }),
  now({ purchases: [] }, { over: ["wine", "bread", "oil"].map((p) => ({ ...over[1], purchase: p })) }),
  now({ purchases: each((p) => ({ pending: raised(p.pending), accepted: raised(p.accepted) })) }),
  now({ purchases: each((p) => ({ pending: {}, accepted: p.pending })) }),
  now({ purchases: each(() => ({ pending: {}, accepted: {} })) }),
  now({ questions: [] }),
  now({ questions: [], decisions: ["wine-1", "bread-1", "oil-1", "share-1"].map((question) => ({ question, result: "yes", reason: "" })) }),
];

// Every word, noting which were made into a sentence
const noted = (words, made, at = "") =>
  Object.fromEntries(Object.entries(words).map(([k, v]) => [k,
    typeof v === "function" ? (first) => { made.add(at + k); return v(first); }
    : v && v.constructor === Object ? noted(v, made, at + k + ".")
    : v]));
const every = (words, at = "") => Object.entries(words).flatMap(([k, v]) =>
  typeof v === "function" ? [at + k] : v && v.constructor === Object ? every(v, at + k + ".") : []);

// What is on a page as drawn: every text, and what every button holds
const read = (html, texts, stills) => {
  if (Array.isArray(html)) return html.forEach((h) => read(h, texts, stills));
  const kind = html.constructor.name;
  if (kind === "Text") return texts.push(html.value0);
  assert.ok(kind === "Elem" || kind === "Keyed", "the page holds a " + kind);
  for (const prop of html.value2) {
    if (prop.constructor.name === "Handler") {
      if (prop.value0 !== "click") continue;
      const action = prop.value1({}).value0.value0;
      if (["SignShown", "SignAmountShown", "AskVote"].includes(action.constructor.name)) stills.push(action.value0);
    } else {
      const value = prop.constructor.name === "Attribute" ? prop.value2 : prop.value1;
      if (typeof value === "string") texts.push(value);
    }
  }
  read(kind === "Keyed" ? html.value3.map((t) => t.value1) : html.value3, texts, stills);
};

// Said of somebody who cannot be the reader: the reader is not on the list of
// whose cash to take, and nobody else's words are drawn on this page
const unreachable = ["changed.holds"];

const found = [];
for (const code of ["en", "it"]) {
  const made = new Set();
  const words = noted(speaking(code), made);
  for (const movedTo of [nothing, just("https://gas.example.org")])
  for (const left of departures) {
    const shown = { ...view, movedTo, departures: left };
    const loaded = { group: "G", head: "h", histories: {}, view: shown };
    const state = {
      ...blank,
      server: "s",
      names: { [reader]: me, [bruno]: "bruno", [carla]: "carla", "group G": "gas" },
      group: just("G"),
      loaded: just(loaded),
      part: Purchases.value,
      words,
      inputs: { "cash-member": bruno, share: "1" },
      overdrawn: just({ from: bruno, amount: 200, held: 100 }),
    };
    const texts = [], stills = [];
    read(groupPage(state)(reader)(loaded), texts, stills);
    for (const still of stills)
      for (const after of later) {
        const said = still({ ...after, movedTo });
        if (said instanceof Just) texts.push(said.value0(words));
      }
    for (const text of texts)
      if (text.includes(me) && !rows.some((row) => row.test(text))) found.push(code + ": " + text);
  }
  // a request made by the reader themselves, from a group they are in: it is
  // checked while it is read, so what is said of it is asked for here
  const said = vouched(speaking(code))((k) => (k === reader ? me : k))(reader)(reader)("gas");
  if (said.includes(me)) found.push(code + ": " + said);
  // a sentence added to these cards has to be drawn here too
  const unmade = ["past", "proposals", "vote", "purchase", "changed", "unproven"]
    .flatMap((part) => every(speaking(code)[part], part + "."))
    .filter((word) => !made.has(word) && !unreachable.includes(word));
  assert.deepEqual(unmade, [], code + ": sentences the check never made");
}
assert.deepEqual([...new Set(found)].sort(), [], "sentences that hold the reader's own name");
