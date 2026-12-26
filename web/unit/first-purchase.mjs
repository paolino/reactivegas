// On the way to a first purchase: what a person writes of money, what a price
// with its tax included costs in any quantity, what is said of a producer's
// terms, and who is still greeted. Run with the folder the compiled modules are
// in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

globalThis.addEventListener ??= () => {};
const output = path.resolve(process.argv[2]);
const load = (module) => import(pathToFileURL(path.join(output, module, "index.js")));
const { readAmount } = await load("Reactivegas.Model");
const { netPrice, asks } = await load("Reactivegas.Supply");
const { Just, Nothing } = await load("Data.Maybe");
const { en } = await load("Reactivegas.Words.En");
const { greeted } = await load("Reactivegas.May");

// A euro sign stands before the whole number or after it, nowhere else
for (const [written, cents] of [["12,50", 1250], ["12.50 €", 1250], ["€ 12,50", 1250], ["12€", 1200], ["€12", 1200]])
  assert.equal(readAmount(written).value0, cents, written);
for (const written of ["12€50", "12 € 50", "1€2", "€12€", "€€12", "12.€50", "€"])
  assert.ok(readAmount(written) instanceof Nothing, written + " is read as " + readAmount(written).value0);

// What the rules make so many grams or pieces cost: to the nearest cent
const cost = ({ price, per }, tax, quantity) =>
  Number((2n * BigInt(quantity) * BigInt(price) * (10000n + BigInt(tax)) + BigInt(per) * 10000n) / (2n * BigInt(per) * 10000n));

// Whole pieces and whole kilos cost the price that was written, tax and all
for (const [measure, one] of [["piece", 1], ["gram", 1000]])
  for (const tax of [400, 1000, 2200])
    for (const cents of [1, 99, 1000, 12345]) {
      const good = netPrice(true)(measure)(cents)(tax);
      for (const n of [1, 3, 10, 99, 500])
        assert.equal(cost(good, tax, n * one), n * cents, `${n} ${measure} at ${cents} with ${tax}: ${JSON.stringify(good)}`);
    }
// a price whose net is a whole number of cents is kept for one
assert.deepEqual(netPrice(true)("piece")(1040)(400), { price: 1000, per: 1 });
assert.deepEqual(netPrice(true)("gram")(1220)(2200), { price: 1000, per: 1000 });
assert.deepEqual(netPrice(false)("piece")(1000)(400), { price: 1000, per: 1 });

// A producer's terms against what would go to them now
const terms = { minBoxes: Just.create(2), minAmount: Just.create(5000), transport: Just.create(1200), freeFrom: Just.create(20000) };
const none = { minBoxes: Nothing.value, minAmount: Nothing.value, transport: Nothing.value, freeFrom: Nothing.value };
const said = (t, going) => asks(en)(String)(t)(going);
const going = (net, full) => Just.create({ net, full });
const T = en.supply.terms, A = en.supply.against;

assert.deepEqual(said(terms, Nothing.value), [T.minBoxes("2"), T.minAmount("5000"), T.transport("1200"), T.freeFrom("20000")]);
assert.deepEqual(said(terms, going(750, 0)), [A.least("5000") + " " + A.short("4250"), A.boxes("2")("0") + " " + A.notReached]);
assert.deepEqual(said(terms, going(6000, 5)), [
  A.least("5000") + " " + A.reached,
  A.boxes("2")("5") + " " + A.reached,
  A.freeFrom("20000") + " " + A.short("14000"),
  A.delivery("1200"),
  A.share,
]);
assert.deepEqual(said(terms, going(20000, 16)), [A.least("5000") + " " + A.reached, A.boxes("2")("16") + " " + A.reached, A.free]);
// a charge with no free delivery applies to whatever goes
assert.deepEqual(said({ ...none, transport: Just.create(700) }, going(100, 0)), [A.delivery("700"), A.share]);
// nothing is said of delivery where the producer charges none
assert.deepEqual(said(none, going(100, 0)), []);

// Whoever has nothing recorded for them yet is told where they are, also once
// others have signed and nobody can say any more who let them in
const view = ({ recorded = [], comesFrom = Nothing.value } = {}) => ({
  members: ["anna", "bruno"],
  admins: ["anna"],
  movements: recorded.map((account) => ({ lines: [{ account }] })),
  comesFrom,
});
assert.ok(greeted(view())("bruno"), "a member with nothing recorded is not greeted");
assert.ok(greeted(view({ recorded: ["anna"] }))("bruno"), "another's money hides the greeting");
assert.ok(!greeted(view({ recorded: ["bruno"] }))("bruno"), "who has money recorded is greeted");
assert.ok(!greeted(view())("anna"), "an admin who was let in by nobody is greeted");
assert.ok(greeted(view({ comesFrom: Just.create("carla") }))("anna"), "an admin who was just let in is not");
assert.ok(!greeted(view())("dora"), "who is no member is greeted");

console.log("first purchase: sums, prices with tax, delivery and the greeting are as they are said");
