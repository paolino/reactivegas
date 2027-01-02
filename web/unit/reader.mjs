// No sentence names its own reader. The whole group page is drawn for a reader
// who is in every place a sentence puts somebody, under a name no sentence
// holds by chance: nothing read, nothing a button would say when the group has
// changed under it, and nothing it says once pressed may hold that name. A list
// row is not a sentence. The page is drawn also for a group of more than five,
// for a common fund below zero, and for a reader with two identities there.
// Run with the folder the compiled modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

// the browser the page loads in is not here
globalThis.addEventListener ??= () => {};
const output = path.resolve(process.argv[2]);
const load = (module) => import(pathToFileURL(path.join(output, module, "index.js")));
const { blank, groupPage } = await load("Reactivegas.App");
const { atStart, noOlder } = await load("Reactivegas.Kept");
const { All, Some, Nought } = await load("Reactivegas.Server");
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
  new RegExp(`^${me}: [-0-9.,]+ €( returned| restituiti)?$`), // a pledge, or a share
  new RegExp(`^${me}: [-0-9.,]+ € \\((pledged|impegnati) [-0-9.,]+ €\\)$`), // what somebody ordered
  new RegExp(`^${me}: [-0-9.,]+ € (of|su) [-0-9.,]+ € (pledged|impegnati), [-0-9.,]+ € (back|restituiti)$`), // what a part came to
  new RegExp(`^${me}: [-0-9.,]+ € \\((spent|spesi) [-0-9.,]+ €\\)$`), // a part of the common fund
  new RegExp(`^${me}, (pledged|impegnati) [-0-9.,]+ €$`), // where the buyer writes what a part came to
  new RegExp(`^${me}: [-0-9.,]+ €, (waiting to be accepted|in attesa di essere accettato)$`),
];

const config = { silence: 2592000, wait: 172800, threshold: { t: "moreThan", num: 1, den: 2 }, rules: nothing };
const change = (t, member) => ({ t: "group", mutation: just({ t, member: member ? just(member) : nothing, config: t === "configure" ? just(config) : nothing, to: t === "move" ? just("gas.example.org") : nothing, key: t === "move" || t === "accept" ? just("D" + "B".repeat(43)) : nothing }) });
const because = (why, who) => ({ why, who: just(who) });
// each said of the reader, and of somebody else
const either = [reader, bruno];
const proposal = (n, what, moot) => ({ proposal: "p" + n, proposer: reader, change: what, approvals: [reader, bruno], due: n === 0 ? just(2000000) : nothing, mayApprove: false, awaited: n === 2 ? [] : [reader, bruno], needs: n === 2 ? 0 : 1 + n % 2, othersDecide: n === 0, moot, noElection: n === 8, electionTime: n === 7 ? just(82800) : nothing });
const proposals = [
  change("remove", reader), change("remove", bruno), change("revoke", reader), change("revoke", bruno),
  change("grant", reader), change("grant", carla), change("elect", reader), change("elect", carla),
  change("configure"), change("move"), change("accept"),
].map((what, n) => proposal(n, what, nothing))
  .concat(["notMember", "notAdmin", "alreadyAdmin"].flatMap((why, n) =>
    either.map((who, m) => proposal(11 + 2 * n + m, change("grant", who), just(because(why, who))))))
  // rules that somebody else's newer ones hold already
  .concat([config, { ...config, rules: just(9) }].map((rules, n) => ({
    ...proposal(17 + n, { ...change("configure"), mutation: just({ t: "configure", member: nothing, config: just(rules), to: nothing, key: nothing }) }, nothing),
    proposer: bruno,
  })));

const stopped = ["notMember", "notAdmin", "alreadyAdmin", "adminCounts", "withdrawn", "notDone"].flatMap((why) =>
  [false, true].flatMap((pointless) =>
    either.map((who) => ({ change: change("remove", who), proposer: who, pointless, why, who: just(who) }))));

const moved = (what, why, who) => ({ time: 100, by: just(who), what, purchase: just("wine"), why: why ? just(why) : nothing, who: just(who), lines: [{ account: reader, amount: 100, after: 100 }, { account: "comune", amount: -100, after: 100 }], cash: [{ account: reader, amount: 100, after: 100 }, { account: reader, amount: -100, after: 0 }], strangers: [] });
const movements = either.flatMap((who) => ["deposit", "withdrawal", "donation", "cashDonation", "share", "pledge", "pledgeChanged", "pledgeRefused", "restBack", "handed"].map((w) => moved(w, undefined, who))
  .concat([undefined, "vote", "left", "removed", "notAdmin"].map((why) => moved("cancelled", why, who)))
  .concat(["left", "removed", "notAdmin"].map((why) => moved("cashTaken", why, who)))
  .concat(["left", "removed"].map((why) => moved("accountToFund", why, who))))
  // what the common fund took of those who were members no more
  .concat([[reader], [bruno], [bruno, carla], [reader, bruno]].map((strangers) => ({ ...moved("pledgeRefused", undefined, bruno), strangers })));
const over = either.flatMap((who) => [undefined, "buyer", "vote", "left", "removed", "notAdmin"].map((why) =>
  ({ purchase: "oil", buyer: who, time: 100, nth: 1, by: just(who), why: why ? just(why) : nothing, shares: [{ member: who, amount: 100, toFund: why !== undefined && who === bruno }], covered: either, pledged: { [reader]: 150 }, of: just({ producer: "farm", offer: just("offer0"), arrives: just("2027-01-31"), orders: either.map((member) => ({ member, lines: [{ code: "flour", quantity: 3 }] })) }) })));
// closed when somebody had left: what was not spent of theirs went to the fund
over.push({ ...over[0], shares: [{ member: bruno, amount: 100, toFund: true }], pledged: { [bruno]: 150 } });
// a pledge of one that was paid, and is open no more
over.push({ ...over[0], purchase: "salt" });
movements.push({ ...moved("pledge", undefined, reader), purchase: just("salt") });

const purchase = (name, buyer, accepted, pending) => ({ purchase: name, referente: buyer, permitted: false, accepted, pending });
const ofPurchase = (name) => just({ t: "purchase", purchase: just(name), amount: nothing });
const terms = { minBoxes: nothing, minAmount: nothing, transport: nothing, freeFrom: nothing };
const goods = [{ code: "flour", title: "Flour", measure: "piece", price: 100, per: 1, tax: 4, box: nothing }];
const lines = [{ code: "flour", quantity: 3 }];
const view = {
  time: 1000000,
  members: [reader, bruno, carla],
  admins: [reader, bruno],
  silent: [],
  presentAdmins: [reader, bruno],
  countsUntil: { [reader]: 1000000, [bruno]: 1000000 },
  rules: { config },
  proposals,
  notCounted: either.map((by) => ({ by, time: 999000, why: "sawOther" })),
  votedWithout: { wine: [reader, bruno], bread: [reader] },
  voted: { wine: { yes: [reader, carla], no: [bruno] } },
  takenBack: { bread: reader, wine: bruno },
  wished: { wine: { lines: [{ code: "flour", quantity: 2 }], cost: 200 } },
  endings: [{ producer: "mill", listed: true, carried: true, yes: 2, no: 1 }, { producer: "dairy", listed: false, carried: false, yes: 0, no: 2 }],
  uneven: either.flatMap((member) => [[0, 100], [300, 100], [50, 100]].map(([cost, pledged]) => ({ purchase: "wine", member, cost, pledged }))),
  covered: { wine: [bruno] },
  pledgesChanged: [{ purchase: "wine", by: reader, from: 100, to: 200, refused: false }, { purchase: "wine", by: bruno, from: 100, to: 200, refused: false }, { purchase: "wine", by: bruno, from: 100, to: 0, refused: true }],
  stopped,
  chosen: [reader, bruno],
  rulesChanged: true,
  lacking: {
    "wine-1": { missing: just(1), toVote: [reader], uncounted: [reader], silentCounted: [reader], noHolds: [reader], silentCanReturn: [reader] },
    "bread-1": { missing: just(2), toVote: [reader, carla], uncounted: [carla, reader], silentCounted: [carla, reader], noHolds: [], silentCanReturn: [carla, reader] },
    "oil-1": { missing: nothing, toVote: [], uncounted: [], silentCounted: [bruno], noHolds: [bruno, reader], silentCanReturn: [] },
  },
  departures: {},
  countersigned: just({ by: bruno, signed: [bruno], missing: [carla], enough: false }),
  server: { worth: "otherKey", key: just("DIqI4910CfGV_VLbLTy6XXLKZwm_HZQSG_N0iAG0D29c"), said: nothing },
  movedTo: nothing,
  waiting: nothing,
  arrival: nothing,
  lacks: false,
  actions: [],
  ends: {},
  missing: nothing,
  movements,
  over,
  producerNames: { farm: "The farm", mill: "The mill", dairy: "The dairy" },
  recordVotes: { mill: { opened: "a", missing: 1, toVote: [reader, bruno] }, dairy: { opened: "b", missing: 1, toVote: [bruno, reader] } },
  recordsDecided: [{ producer: "mill", carried: true, yes: 2, no: 1 }, { producer: "dairy", carried: false, yes: 0, no: 2 }],
  producerVotes: { mill: { opened: "a", missing: 1, toVote: [reader, bruno] }, dairy: { opened: "b", missing: 1, toVote: [bruno, reader] } },
  supply: {
    written: nothing,
    nextProducer: nothing,
    producers: [
      { producer: "farm", about: "", listed: true, vote: nothing },
      { producer: "mill", about: "", listed: true, vote: just({ proposer: reader, yes: [reader, bruno], no: [carla] }) },
      { producer: "dairy", about: "", listed: false, vote: just({ proposer: bruno, yes: [bruno], no: [reader] }) },
    ],
    offers: either.map((author, n) => ({ offer: "offer" + n, producer: "farm", author, note: "", from: nothing, until: nothing, terms, goods })),
    requests: either.flatMap((asker, n) => [nothing, just("offer" + n)].map((offer, m) =>
      ({ request: "request" + n + m, asker, producer: "farm", text: "", wishes: either.map((member) => ({ member, text: "", lines: offer === nothing ? [] : lines })), offer, purchase: nothing }))),
    buys: ["wine", "bread"].map((name, n) => ({
      purchase: name, buyer: either[n], producer: "farm", taking: true, offer: just("offer" + n), request: nothing,
      orders: [...either, carla].map((member) => ({ member, lines })), costs: [...either, carla].map((member) => ({ member, cost: 300 })),
      // opened before ordering pledged
      ordersPledge: nothing,
      // the last day to order is over in the one somebody else opened
      closes: just(n === 0 ? 1e12 : 1), arrives: just("2027-01-31"),
    })),
    statements: [{ t: "producer", name: just("farm") }, { t: "offer", name: just("offer0") }, { t: "group", name: nothing },
      { t: "purchase", name: just("wine"), time: just(1) }, { t: "purchase", name: just("bread"), time: just(1) }]
      .map((about) => ({ time: nothing, ...about }))
      .flatMap((about) => either.map((author) => ({ author, about, text: "good" }))),
    called: [{ member: reader, name: "Somebody" }],
    groupName: nothing,
    contacts: either.map((member) => ({ member, ways: [{ kind: "phone", value: "+39 000" }] })),
    openings: ["wine", "bread", "oil"].map((purchase) => ({ purchase, times: 1 })),
  },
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
    questions: ["wine", "bread", "oil"].map((name) => ({ question: name + "-1", proposer: bruno, yes: [reader], no: [reader, bruno, carla], target: ofPurchase(name) }))
      .concat([{ question: "share-1", proposer: bruno, yes: [reader], no: [], target: just({ t: "share", purchase: nothing, amount: just(10) }) }]),
    decisions: [],
    authorizations: [{ question: "share-2", target: { t: "share", purchase: nothing, amount: just(10) }, result: "yes" }],
  },
  sharing: nothing,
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
  // every pledge given back: accepted at nothing
  now({ purchases: each((p) => ({ pending: {}, accepted: Object.fromEntries(Object.keys({ ...p.pending, ...p.accepted }).map((m) => [m, 0])) })) }),
  // the same amounts, for other goods
  now({}, { supply: { ...view.supply, buys: view.supply.buys.map((b) => ({ ...b, orders: b.orders.map((o) => ({ ...o, lines: [] })) })) } }),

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
const read = (html, texts, stills, answers) => {
  if (Array.isArray(html)) return html.forEach((h) => read(h, texts, stills, answers));
  const kind = html.constructor.name;
  if (kind === "Text") return texts.push(html.value0.replace(/\u00a0/g, " "));
  assert.ok(kind === "Elem" || kind === "Keyed", "the page holds a " + kind);
  for (const prop of html.value2) {
    if (prop.constructor.name === "Handler") {
      if (prop.value0 !== "click") continue;
      let action = prop.value1({}).value0.value0;
      // a vote on a producer is signed, and its end is told after
      if (action.constructor.name === "ThenTell") action = action.value1;
      const name = action.constructor.name;
      if (["SignShown", "SignAmountShown", "AskVote"].includes(name)) stills.push(action.value0);
      // what the press will answer with, where the button holds it: of money,
      // it answers for the figure written
      const figured = (done) => (words) => done(100)(words);
      if (["Sign", "Copy"].includes(name)) answers.push(action.value0);
      if (name === "SignAmount") answers.push(figured(action.value0));
      if (name === "SignShown") answers.push(action.value1);
      if (name === "SignAmountShown") answers.push(figured(action.value1));
    } else {
      const value = prop.constructor.name === "Attribute" ? prop.value2 : prop.value1;
      if (typeof value === "string") texts.push(value);
    }
  }
  read(kind === "Keyed" ? html.value3.map((t) => t.value1) : html.value3, texts, stills, answers);
};

// Said of somebody who cannot be the reader: the reader is not on the list of
// whose cash to take, and nobody else's words are drawn on this page. What the
// pledges come to is looked at when paying, and names nobody; and a purchase that
// ended while one was writing is said of the purchase alone. What others opened
// meanwhile is looked at with a form that is filled in, which this view is not
const unreachable = ["changed.openedMeanwhile", "changed.openedMeanwhileYou", "changed.holds", "changed.total", "changed.overMeanwhile", "changed.requestOpened", "changed.requestGone"];

// The group of the check, and three more it can be
const members = ["D", "E", "F", "G"].map((c) => "E" + c.repeat(43));
const many = {
  ...view,
  members: view.members.concat(members),
  money: { ...view.money, accounts: { ...view.money.accounts, ...Object.fromEntries(members.map((m) => [m, 100])) } },
};
const pledging = { ...view, supply: { ...view.supply, buys: view.supply.buys.map((b) => ({ ...b, ordersPledge: just(true) })) } };
const closingBy = {
  ...view,
  rules: { config: { ...config, rules: just(3) } },
  supply: { ...view.supply, buys: view.supply.buys.map((b) => ({ ...b, closes: just(1e12) })) },
  // and one of the reader's that can be closed
  money: { ...view.money, purchases: view.money.purchases.concat([{ ...purchase("cheese", reader, { [reader]: 100, [bruno]: 100 }, {}), permitted: true }]) },
};
// where the common fund goes back by what each spent: as it is before the
// admins are asked, and while they vote and once they have said yes
const partly = either.map((member) => ({ member, amount: 100 }));
const sharing = {
  ...closingBy,
  rules: { config: { ...config, rules: just(4) } },
  sharing: just({ spent: partly, parts: partly, asked: {}, taken: [] }),
  money: { ...closingBy.money, questions: [], authorizations: [] },
};
const sharingAsked = {
  ...sharing,
  sharing: just({ spent: partly, parts: partly, asked: { "share-1": partly, "share-2": partly }, taken: [] }),
  money: {
    ...sharing.money,
    questions: [{ question: "share-1", proposer: bruno, yes: [reader], no: [], target: just({ t: "sharing", purchase: nothing, amount: nothing }) }],
    authorizations: [{ question: "share-2", target: { t: "sharing", purchase: nothing, amount: nothing }, result: "yes" }],
  },
};
// money in it, and no purchase paid since the last time
const unspent = { ...sharing, sharing: just({ spent: [], parts: [], asked: {}, taken: [] }) };
const owing = { ...view, money: { ...view.money, commonFund: -100000, stalled: true } };

// The reader's other identity is in every place the reader was: the one in use
// stays a member and nothing else
const other = "E" + "O".repeat(43);
const moved2 = (v) => {
  if (v === reader) return other;
  if (Array.isArray(v)) return v.map(moved2);
  if (v === null || typeof v !== "object") return v;
  const copy = Object.fromEntries(Object.entries(v).map(([k, x]) => [moved2(k), moved2(x)]));
  return Object.getPrototypeOf(v) === Object.prototype ? copy : Object.assign(Object.create(Object.getPrototypeOf(v)), copy);
};
const second = moved2(view);
const twice = { ...second, members: [reader, ...second.members], admins: [reader, ...second.admins] };
// the page calls every identity of one's own "me"
const word = /(^|[^\p{L}])me($|[^\p{L}])/u;
const names = { [reader]: me, [bruno]: "bruno", [carla]: "carla", "group G": "gas" };
const worlds = [
  { name: "the group", view, departures, names },
  { name: "more than five members", view: many, departures, names },
  { name: "ordering pledges", view: pledging, departures, names },
  { name: "the rules by which a pledge is the most", view: closingBy, departures, names },
  { name: "the common fund by what each spent", view: sharing, departures, names },
  { name: "the common fund, with nothing bought", view: unspent, departures, names },
  { name: "the common fund, voted on", view: sharingAsked, departures, names },
  { name: "a common fund below zero", view: owing, departures, names },
  { name: "two identities", view: twice, departures: moved2(departures), names: { ...names, [reader]: "me", [other]: "me" },
    holds: (t) => word.test(t) && t !== "me", row: other.slice(0, 10) },
].map((w) => ({ holds: (t) => t.includes(me) && !rows.some((row) => row.test(t)), ...w }));
// when all that does not count is the reader's, there is nobody else to ask
worlds.push({ ...worlds[0], name: "only the reader's actions do not count", view: { ...view, notCounted: [view.notCounted.find((n) => n.by === reader)] },
  holds: (t) => /who signed them|chi le ha firmate/.test(t) });
// admins whose role ends with no cash and no purchase of theirs
worlds.push({ ...worlds[0], name: "admins who hold nothing", departures: [Object.fromEntries([reader, bruno].map((who) => [who, { account: 100, cash: 0, purchases: [], pledged: [] }]))] });
// a server that lost actions, the group that waits without them, and the group the
// admins brought without them, once they are asked
const gone = just({ count: 2, keys: [], since: 999000, signed: nothing });
const arrived = just({ at: 999500, url: "https://gas.example.org", digest: "D" });
const asking = (key) => just({ key, arrived, from: just("https://old.example.org"), knew: just([reader, bruno, carla]), lacks: true });
worlds.push(
  { ...worlds[0], name: "a server where old keys are back", view: { ...view, missing: just({ ...gone.value0, count: 0, keys: [reader, bruno] }) }, loaded: { copied: true, holding: All.value } },
  { ...worlds[0], name: "a server that lost actions", view: { ...view, missing: gone }, loaded: { copied: true, holding: All.value } },
  { ...worlds[0], name: "a group that waits without some actions", loaded: { copied: true, holding: Some.value },
    view: { ...view, missing: gone, waiting: just({ url: "https://gas.example.org", address: "gas", signedUpTo: 999000, said: [bruno], needed: 1 }) } },
  { ...worlds[0], name: "asked to go on without some actions", view: { ...view, missing: gone }, loaded: { copied: true, holding: All.value, question: asking(just("arrived D")), dropped: movements } },
  { ...worlds[0], name: "nobody to go on with", view: { ...view, missing: gone }, loaded: { question: asking(nothing) } },
);
// spoken to, the reader is not then spoken about, and Italian says "senza di te"
const about = /^(You|Tu), .*(whoever signed|chi l'ha firmata)|senza te\b/;

// what the members think of the producers, and changes voted by the admins
const record = (name) => ({ name, about: "Down the road", entries: [{ title: "quality", text: "good" }] });
const known = [["farm", nothing], ["mill", just({ proposer: reader, record: record("The new mill"), yes: [reader, bruno], no: [carla] })], ["dairy", just({ proposer: bruno, record: record("The dairy"), yes: [bruno], no: [reader] })]]
  .map(([producer, change]) => ({ producer, record: record("The " + producer), edition: 1, change, opinions: either.map((author, edition) => ({ author, wouldBuy: author === reader, why: "They come on time", edition })) }));

const found = [];
for (const code of ["en", "it"]) {
  const made = new Set();
  const words = noted(speaking(code), made);
  // what a press can answer that takes no figure, whichever button holds it
  const answered = Object.values(speaking(code).done).filter((w) => typeof w === "string");
  // a word that takes nobody's name cannot name anybody
  const fixed = new Set();
  const gather = (words) => Object.values(words).forEach((w) =>
    typeof w === "string" ? fixed.add(w) : w && w.constructor === Object && gather(w));
  gather(speaking(code));
  for (const world of worlds) {
    const drawn = new Set();
    for (const movedTo of [nothing, just("https://gas.example.org")])
    for (const left of world.departures)
    for (const written of [nothing, just(known)]) {
      const shown = { ...world.view, supply: { ...world.view.supply, written, nextProducer: just(4) }, movedTo, departures: left };
      const loaded = { group: "G", head: "h", base: atStart, view: shown, older: noOlder, read: 0, copied: false, holding: Nought.value, own: false, question: nothing, dropped: [], from: nothing, ...world.loaded };
      const state = {
        ...blank,
        server: "s",
        names: world.names,
        group: just("G"),
        loaded: just(loaded),
        part: Purchases.value,
        words,
        inputs: { "cash-member": bruno, "between-from": bruno, share: "1", [`part-cheese-${reader}`]: "1", [`part-cheese-${bruno}`]: "1" },
        overdrawn: just({ from: bruno, amount: 200, held: 100 }),
      };
      const texts = [], stills = [], answers = [];
      read(groupPage(state)(reader)(loaded), texts, stills, answers);
      for (const still of stills)
        for (const after of later) {
          const then = world.name === "two identities" ? moved2(after) : after;
          const said = still({ ...then, rules: world.view.rules, movedTo });
          if (said instanceof Just) texts.push(said.value0(words));
        }
      for (const answer of answers) texts.push(answer(words));
      for (const text of texts.concat(answered)) {
        drawn.add(text);
        if ((world.holds(text) && !(world.row && fixed.has(text))) || about.test(text)) found.push(`${code}, ${world.name}: ${text}`);
      }
    }
    // the other identity has a line of its own, which says which it is
    if (world.row && !drawn.has(world.row)) found.push(`${code}, ${world.name}: no line for ${world.row}`);
  }
  // a request made by the reader themselves, from a group they are in: it is
  // checked while it is read, so what is said of it is asked for here
  const said = vouched(speaking(code))((k) => (k === reader ? me : k))(reader)(reader)("gas");
  if (said.includes(me)) found.push(code + ": " + said);
  // a sentence added to these cards has to be drawn here too
  const unmade = ["past", "proposals", "vote", "purchase", "changed", "unproven"]
    .flatMap((part) => every(speaking(code)[part], part + "."))
    // of what is bought, only these say who somebody is
    .concat(["requestOf", "offerBy", "whoOrdered", "acceptedAlready", "acceptedYourOwn", "toVote"].map((word) => "supply." + word))
    .concat(["talk.reachBuyer", "days.buyerMoves"])
    .filter((word) => !made.has(word) && !unreachable.includes(word));
  assert.deepEqual(unmade, [], code + ": sentences the check never made");
}
assert.deepEqual([...new Set(found)].sort(), [], "sentences that hold the reader's own name");
