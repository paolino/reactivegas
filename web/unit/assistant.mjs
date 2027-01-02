// What an assistant prepares is said whole before it is signed, and is signed as
// it is said: a name becomes the one member called so, a day its last instant,
// and what the page cannot say is not offered. What the assistant is told holds
// no identifier and, unless one chooses, no name.
// Run with the folder the compiled modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

globalThis.addEventListener ??= () => {};
const load = (module) => import(pathToFileURL(path.join(path.resolve(process.argv[2]), module, "index.js")));
const { alike, told, proposed, sentence, priced, unpriced } = await load("Reactivegas.Assistant");
const { speaking } = await load("Reactivegas.Languages");
const { Just, Nothing } = await load("Data.Maybe");
const { Right } = await load("Data.Either");

const nothing = Nothing.value, just = (x) => Just.create(x);
const [anna, bruno, carla, other] = ["A", "B", "C", "D"].map((c) => "E" + c.repeat(43));
const good = (code, title, measure) => ({ code, title, measure, price: 100, per: measure === "piece" ? 1 : 1000, tax: 0, box: nothing });
const terms = { minBoxes: nothing, minAmount: nothing, transport: nothing, freeFrom: nothing };
const offer = { offer: "winter", producer: "mill", author: anna, note: "", from: nothing, until: nothing, terms, goods: [good("flour", "Flour", "gram"), good("eggs", "Eggs", "piece")] };
const buy = {
  purchase: "Bread", buyer: anna, producer: "mill", taking: true, orders: [{ member: bruno, lines: [{ code: "eggs", quantity: 2 }] }],
  costs: [{ member: bruno, cost: 200 }], offer: just("winter"), request: nothing, ordersPledge: just(true), closes: nothing, arrives: nothing,
};
const ofPurchase = { t: "purchase", purchase: just("Bread"), amount: nothing };
const view = {
  members: [anna, bruno, carla, other], admins: [anna, bruno], silent: [], presentAdmins: [anna, bruno],
  rules: { config: { silence: 1, wait: 1, threshold: { t: "moreThan", num: 1, den: 2 }, rules: nothing } },
  proposals: [{ proposal: "p1", proposer: anna, change: { t: "group", mutation: just({ t: "grant", member: just(carla), config: nothing, to: nothing, key: nothing }) }, approvals: [], due: nothing, mayApprove: true, awaited: [], needs: 1, othersDecide: false, moot: nothing, noElection: false }],
  over: [], uneven: [], departures: {}, recordVotes: {}, sharing: nothing, producerNames: { mill: "The Mill" },
  supply: {
    written: nothing, nextProducer: nothing, contacts: [{ member: bruno, ways: [{ kind: "phone", value: "1" }] }],
    producers: [{ producer: "mill", about: "", listed: true, vote: nothing }], offers: [offer], buys: [buy], openings: [{ purchase: "Bread", times: 2 }],
    requests: [{ request: "Oil", asker: carla, producer: "mill", text: "good oil", wishes: [], offer: nothing, purchase: nothing }],
  },
  money: {
    commonFund: 0, accounts: { [bruno]: 800 }, cashBoxes: { [anna]: 1000 },
    purchases: [{ purchase: "Bread", referente: anna, permitted: false, accepted: {}, pending: { [bruno]: 200 } }],
    questions: [{ question: "Bread-1", proposer: anna, yes: [], no: [], target: just(ofPurchase) }], decisions: [], authorizations: [],
  },
};
// the two called alike, and one with a capital
const names = { [anna]: "Anna", [bruno]: "Bruno", [carla]: "Gio", [other]: "gio" };

for (const code of ["en", "it"]) {
  const words = speaking(code), reader = { view, me: bruno, names, words }, A = words.assistant;
  const held = JSON.stringify(told(false)(reader));
  for (const who of [anna, bruno, carla, other]) assert(!held.includes(who), "an identifier is told");
  for (const who of Object.values(names)) assert(!held.includes(`"${who}`) && !held.includes(` ${who} `), "a name is told: " + who);
  assert.equal(told(true)(reader).names["member-1"], "Anna");
  assert.equal(told(false)(reader).you.who, "member-2");

  const read = (...steps) => proposed(reader)("Here it is:\n```json\n" + JSON.stringify({ steps }) + "\n```");
  const one = (step) => { const r = read(step); if (!(r instanceof Right)) assert.fail(r.value0(words)); return r.value0[0]; };
  const why = (step) => read(step).value0(words);
  const event = (step) => one(step).data;
  const says = (step, at = reader) => {
    let it = { payload: one(step), cost: nothing };
    if (unpriced(view)(it) instanceof Just) it = priced(1234)(it);
    const r = sentence(at)(it);
    return r instanceof Right ? [r.value0.does, ...r.value0.more] : r.value0(words);
  };

  // who is meant
  const cash = (member) => ({ t: "deposit", member, amount: 2000 });
  for (const said of ["Anna", " anna", "member-1", anna]) assert.equal(event(cash(said)).member, anna, said);
  assert.equal(why(cash("Zoe")), A.noMember("Zoe"));
  assert.equal(why(cash("Gio")), A.twoMembers("Gio"));
  assert.deepEqual(says(cash("Anna")), [A.deposit("Anna")(words.amount(2000))]);

  // what the page puts in
  assert.deepEqual(event({ t: "askVote", purchase: "Bread" }), { t: "askMoney", question: "Bread-2", target: { t: "purchase", purchase: "Bread" } });
  const opened = event({ t: "openPurchase", purchase: "Cake", producer: "mill", offer: "winter", closes: "2027-01-31", arrives: null });
  assert.deepEqual(opened, { t: "openPurchase", purchase: "Cake", producer: "mill", offer: "winter", closes: new Date(2027, 1, 1).getTime() / 1000, orders: "pledge", own: "accepted" });
  assert.equal(why({ t: "openPurchase", purchase: "Cake", producer: "mill", closes: "soon" }), A.noDay("soon"));
  assert.equal(event({ t: "donate", amount: 100 }).from, "account");
  assert.deepEqual(event({ t: "say", about: { t: "purchase", name: "Bread" }, text: "x" }).about, { t: "purchase", name: "Bread", time: 2 });
  assert.deepEqual(one({ t: "approve", proposal: "p1" }), { t: "approve", proposal: "p1" });

  // what each is said to do
  const order = (...lines) => ({ t: "order", purchase: "Bread", lines: lines.map(([code, quantity]) => ({ code, quantity })) });
  const flour = says(order(["flour", 1500]));
  assert.equal(flour[0], A.order("Bread")(words.amount(1234)));
  assert(flour[1].includes("Flour") && flour[2].includes("Eggs") && flour[2].includes(words.amount(200)), flour.join(" | "));
  assert.equal(says(order())[0], A.takeOrderAway("Bread"));
  assert.equal(says(order(["salt", 1])), words.supply.unknownCodes("salt"));
  assert.equal(says({ ...order(["eggs", 1]), purchase: "Cake" }), A.notOpen("Cake"));
  assert.equal(says({ t: "openPurchase", purchase: "Cake", producer: "mill", offer: "winter", closes: "2027-01-31" })[0], A.open("Cake")("The Mill"));
  assert.equal(says({ t: "vote", question: "Bread-1", ballot: "no" })[0], A.voteNo(A.thePurchase("Bread")));
  assert.equal(says({ t: "vote", question: "Bread-9", ballot: "no" }), A.noVote);
  const accepting = says({ t: "acceptPledge", member: "Bruno", purchase: "Bread" }, { ...reader, me: anna });
  assert.equal(accepting[0], A.accept("Bruno")("Bread")(words.amount(200)));
  assert(accepting[1].includes("Eggs"));
  assert.equal(says({ t: "acceptPledge", member: "member-3", purchase: "Bread" }, { ...reader, me: anna }), A.noOrderWaits("Gio")("Bread"));
  assert.equal(says({ t: "acceptPledge", member: "Bruno", purchase: "Bread" }), A.notForYou);
  assert(says({ t: "approve", proposal: "p1" })[1].includes("Gio"));
  assert.equal(says({ t: "leaveRequest", request: "Oil" })[0], A.leaveRequest("Oil"));
  assert.equal(says({ t: "leaveRequest", request: "Salt" }), A.noRequest("Salt"));
  assert.deepEqual(says({ t: "say", about: { t: "group" }, text: "Hello" }), [A.sayGroup, "Hello"]);

  // what it has no words for, and what is no answer
  for (const t of ["shareOut", "remove", "genesis"]) assert.equal(says({ t, amount: 1 }), A.unsaid, t);

  // who administers: what is put to the others
  const boss = { ...reader, me: anna }, c = view.rules.config;
  const propose = (mutation) => ({ t: "propose", mutation });
  assert.deepEqual(one({ t: "proposeRemoval", member: "Bruno" }), propose({ t: "remove", member: bruno }));
  assert.equal(says({ t: "proposeRemoval", member: "Bruno" }, boss)[0], A.propose);
  assert(says({ t: "proposeRemoval", member: "Bruno" }, boss).length > 2, "what goes with a removal is not said");
  assert.equal(says({ t: "proposeAdmin", member: "Bruno" }, boss), A.changesNothing);
  assert.equal(says({ t: "proposeAdmin", member: "member-3" }, boss), A.proposedAlready);
  assert.equal(says({ t: "proposeNoAdmin", member: "Bruno" }, boss)[0], A.propose);
  assert.deepEqual(one({ t: "proposeRules", silenceDays: 10, purchaseNeeds: "everyone" }), propose({ t: "configure", config: { wait: 1, silence: 864000, threshold: { t: "atLeast", num: 1, den: 1 } } }));
  assert(one({ t: "proposeRules", newest: true }).mutation.config.rules >= 5);
  assert.equal(says({ t: "proposeRules" }, boss), A.changesNothing);
  assert.equal(says({ t: "withdrawProposal", proposal: "p1" }, boss)[0], A.withdrawProposal);
  assert.equal(says({ t: "withdrawProposal", proposal: "p1" }), A.notYourProposal);
  assert.equal(why({ t: "proposeRules", newest: true, silenceDays: 10 }), A.newestAlone);
  assert.deepEqual(says({ t: "present" }, { ...reader, view: { ...view, silent: [bruno], presentAdmins: [] } }), [A.present]);
  assert.equal(says({ t: "present" }), A.changesNothing);
  assert.deepEqual(event({ t: "addContact", kind: "email", value: "b" }).contacts, [{ kind: "phone", value: "1" }, { kind: "email", value: "b" }]);
  assert.deepEqual(event({ t: "removeContact", kind: "phone", value: "1" }).contacts, []);
  assert.equal(says({ t: "callGroup", name: "Us" }, boss)[0], A.callGroup("Us"));
  assert.equal(says({ t: "writeOffer", producer: "mill", name: "spring", goods: [] })[0], A.writeOffer("spring")("The Mill"));
  assert.equal(says({ t: "look", page: "alerts" })[0], A.look);
  // what a button signs is what was prepared, also once an amount is changed
  const app = (data) => ({ t: "app", data });
  assert(alike(one(cash("Anna")))(app({ t: "deposit", member: anna, amount: 0 })));
  assert(!alike(one(cash("Anna")))(app({ t: "withdraw", member: anna, amount: 2000 })));
  assert(!alike(one(cash("Anna")))(app({ t: "deposit", member: carla, amount: 2000 })));
  const ballot = (b) => one({ t: "vote", question: "Bread-1", ballot: b });
  assert(alike(ballot("yes"))(ballot("yes")) && !alike(ballot("yes"))(ballot("no")));
  const putOut = (who) => one({ t: "proposeRemoval", member: who });
  assert(alike(putOut("Bruno"))(putOut("member-2")) && !alike(putOut("Bruno"))(putOut("Anna")));
  assert.equal(says({ t: "takeBackVote", question: "Bread-1" }, boss)[0], A.takeBackVote(A.thePurchase("Bread")));
  assert.equal(says({ t: "takeBackVote", question: "Bread-1" }), A.noVote);
  assert.equal(why({ t: "payOutFund" }), A.noSharing);
  assert.equal(says({ t: "askSharing" }, boss), A.noSharing);
  assert.deepEqual(event({ t: "writeProducer", name: "Farm", about: "eggs", entries: [{ title: "Phone", text: "1" }] }), { t: "proposeProducer", producer: "Farm", about: "eggs\nPhone: 1" });
  assert.equal(says({ t: "voteProducer", producer: "mill", ballot: "yes" }), A.noVote);

  // who has no form for it is told why: a member, who did not open the purchase,
  // one's own cash, a day that is earlier, and what older rules have not
  const gio = { ...reader, me: carla };
  for (const step of [cash("Anna"), { t: "withdraw", member: "Anna", amount: 1 }, { t: "openPurchase", purchase: "Cake", producer: "mill" }, { t: "proposeRules", silenceDays: 10 },
    { t: "vote", question: "Bread-1", ballot: "no" }, { t: "askVote", purchase: "Bread" }]) assert.equal(says(step, gio), A.onlyAdmins, step.t);
  for (const t of ["closeOn", "arriveOn", "stopOrders"]) assert.equal(says({ t, purchase: "Bread", closes: "2027-01-31", arrives: "2027-02-01" }), A.notForYou, t);
  assert.equal(says({ t: "stopOrders", purchase: "Bread" }, boss)[0], A.stopOrders("Bread"));
  assert.equal(says(cash("Anna"), boss), A.ownCash);
  const until = { ...boss, view: { ...view, supply: { ...view.supply, buys: [{ ...buy, closes: just(new Date(2027, 1, 1).getTime() / 1000) }] } } };
  const last = (closes) => says({ t: "closeOn", purchase: "Bread", closes }, until);
  assert.equal(last("2027-01-30"), words.days.onlyLater);
  assert.equal(last("2027-01-31"), words.days.onlyLater);
  assert.equal(typeof last("2027-02-01")[0], "string");
  assert.equal(last("2027-02-01").length, 1);
  assert.equal(says({ t: "think", producer: "mill", wouldBuy: true }), A.olderRules);
  const settled = { ...view, proposals: view.proposals.map((p) => ({ ...p, mayApprove: false })) };
  assert.equal(says({ t: "approve", proposal: "p1" }, { ...reader, view: settled }), A.notYourYes);

  // a purchase is paid, in the two things it takes, or cancelled
  const agreed = (rules, pending = {}) => ({ ...view, rules: { config: { ...c, rules } }, money: { ...view.money, questions: [],
    purchases: [{ purchase: "Bread", referente: anna, permitted: false, accepted: { [bruno]: 200, [carla]: 300 }, pending }],
    authorizations: [{ question: "Bread-1", target: ofPurchase, result: "yes" }] } });
  const pays = (at, more = {}) => {
    const r = proposed({ ...boss, view: at })(JSON.stringify({ steps: [{ t: "pay", purchase: "Bread", ...more }] }));
    return r instanceof Right ? r.value0.map((payload) => { const s = sentence({ ...boss, view: at })({ payload, cost: nothing }); return s instanceof Right ? [s.value0.does, ...s.value0.more] : s.value0(words); }) : r.value0(words);
  };
  const euro = words.amount;
  assert.deepEqual(pays(agreed(just(3)), { spent: { "member-2": 150 } }), [[A.permit("Bread")],
    [A.pay("Bread")(euro(450)), A.part("Bruno")(euro(150)) + A.comesBack(euro(50)), A.part("Gio")(euro(300))]]);
  assert.equal(pays(agreed(just(3)), { spent: { Bruno: 250 } })[1], words.refusals.moreThanPledged);
  assert(pays(agreed(just(3)), { spent: { Anna: 1 } }).includes("“Bread”"));
  assert.equal(pays(agreed(nothing))[1][0], A.pay("Bread")(euro(500)));
  assert.equal(pays(agreed(nothing), { spent: { Bruno: 150 } }), A.wholeOnly);
  assert.equal(pays(agreed(just(3), { [other]: 1 }))[1], words.missing.pledgesWaiting);
  assert.equal(pays(view)[1], A.notForYou);
  const stops = (at, me) => says({ t: "cancelPurchase", purchase: "Bread" }, { ...reader, view: at, me });
  assert.equal(stops(agreed(nothing), anna)[0], A.cancelPurchase("Bread")(euro(500)));
  assert.equal(stops(agreed(nothing), bruno), A.notForYou);
  for (const text of ["", "Two eggs, then.", "{ \"steps\": 3 }", "} {"]) assert.equal(proposed(reader)(text).value0(words), A.unreadable, text);
  assert.equal(proposed(reader)("{ \"steps\": [] }").value0(words), A.nothingThere);
}
console.log("what an assistant prepares is read and said");
