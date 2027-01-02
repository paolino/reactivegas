// The button that pays is good for what it showed. Between the two actions
// that pay, and before each is tried again, any of it can have changed: then
// neither may be signed. Run with the folder the compiled modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

globalThis.addEventListener ??= () => {};
const output = path.resolve(process.argv[2]);
const load = (module) => import(pathToFileURL(path.join(output, module, "index.js")));
const { payable } = await load("Reactivegas.Page.Purchases");
const { settled, closing } = await load("Reactivegas.Model");
const { close, Offered } = await load("Reactivegas.May");
const { Nothing, Just } = await load("Data.Maybe");

const group = ({ pledged = 200, quantity = 2, uneven = [], covered = ["bruno"], permitted = true, open = true, pending = {} } = {}) => ({
  admins: ["anna"],
  rules: { config: { rules: Nothing.value } },
  uneven,
  covered: { bread: covered },
  supply: { buys: [{ purchase: "bread", producer: "farm", offer: Nothing.value, taking: true, orders: [{ member: "bruno", lines: [{ code: "loaf", quantity }] }], costs: [] }] },
  money: { stalled: false, decisions: [], authorizations: [], questions: [], purchases: open ? [{ purchase: "bread", referente: "anna", permitted, accepted: { bruno: pledged }, pending }] : [] },
});
const read = group();
const purchase = read.money.purchases[0];
const pays = (now, before = read) =>
  payable("anna")(purchase)(settled(before)(before.money.purchases[0]))(() => (why) => why)({ view: now }) instanceof Nothing;

assert.ok(pays(group()), "what was read is not paid");
assert.ok(!pays(group({ pledged: 300 })), "a pledge changed after it was read is paid");
assert.ok(!pays(group({ quantity: 3 })), "an order changed after it was read is paid");
assert.ok(!pays(group({ covered: [] })), "a purchase is paid without an order it had");
assert.ok(!pays(group({ pending: { carla: 100 } })), "a purchase with a pledge that waits is paid");
assert.ok(!pays(group({ permitted: false })), "a purchase the admins did not permit is paid");
assert.ok(!pays(group({ open: false })), "a purchase that is closed is paid");
const uneven = group({ uneven: [{ purchase: "bread", member: "bruno", cost: 300, pledged: 200 }] });
assert.ok(!pays(uneven), "a pledge that is not the order is paid");
assert.ok(!pays(uneven, uneven), "a pledge nobody settled is paid, being read before");

// after a no any admin gives every pledge back, but not while it is voted on again
const target = closing("bread");
const refused = (again) => ({ ...read, admins: ["anna", "dora"], money: { ...read.money, authorizations: [{ question: "q", target, result: "no" }], questions: again ? [{ question: "r", target: Just.create(target), proposer: "anna", yes: [], no: [] }] : [] } });
assert.ok(close(refused(false))("dora")(purchase) instanceof Offered, "a refused purchase cannot be given back by another admin");
assert.ok(!(close(refused(true))("dora")(purchase) instanceof Offered), "a purchase voted on again can be given back by any admin");
console.log("paid is only what was read");
