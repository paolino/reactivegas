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
const { told, proposed, sentence, priced, unpriced } = await load("Reactivegas.Assistant");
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
  over: [], sharing: nothing, producerNames: { mill: "The Mill" },
  supply: {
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
  assert.equal(says({ t: "acceptPledge", member: "Anna", purchase: "Bread" }), A.noOrderWaits("Anna")("Bread"));
  assert(says({ t: "approve", proposal: "p1" })[1].includes("Gio"));
  assert.equal(says({ t: "leaveRequest", request: "Oil" })[0], A.leaveRequest("Oil"));
  assert.equal(says({ t: "leaveRequest", request: "Salt" }), A.noRequest("Salt"));
  assert.deepEqual(says({ t: "say", about: { t: "group" }, text: "Hello" }), [A.sayGroup, "Hello"]);

  // what it has no words for, and what is no answer
  for (const t of ["closePurchase", "failPurchase", "settle", "renounce"]) assert.equal(says({ t, purchase: "Bread" }), A.unsaid, t);
  assert.equal(says({ t: "remove", member: anna }), A.unsaid);
  for (const text of ["", "Two eggs, then.", "{ \"steps\": 3 }", "} {"]) assert.equal(proposed(reader)(text).value0(words), A.unreadable, text);
  assert.equal(proposed(reader)("{ \"steps\": [] }").value0(words), A.nothingThere);
}
console.log("what an assistant prepares is read and said");
