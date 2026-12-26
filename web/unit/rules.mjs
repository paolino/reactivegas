// The page puts its questions to a worker, one at a time. One that froze is
// replaced and the question put again: node rules.mjs OUTPUT
import assert from "node:assert/strict";
import { resolve } from "node:path";
import { mock } from "node:test";

const { askImpl } = await import(resolve(process.argv[2], "Reactivegas.Rules/foreign.js"));
console.warn = () => {};
mock.timers.enable({ apis: ["setTimeout"] });

// What the workers do, by the order in which they are started
let started = [], conduct = [];
globalThis.document = { querySelector: () => ({ content: "this one" }) };
globalThis.Worker = class {
  constructor() {
    this.does = conduct[started.length] ?? "answers";
    this.got = [];
    started.push(this);
    if (this.does === "missing") queueMicrotask(() => this.onerror({ message: "" }));
    else if (this.does !== "slow to come") queueMicrotask(() => this.say({ ready: true }));
  }
  say(data) { this.onmessage({ data }); }
  postMessage(question) {
    this.got.push(question);
    if (this.does === "frozen") return;
    if (this.does === "freezes after one" && this.got.length > 1) return;
    this.say({ taken: true });
    if (this.does !== "thinks long") queueMicrotask(() =>
      this.say(question === "bad" ? { failed: "no" } : { answer: question.toUpperCase() }));
  }
  terminate() { this.ended = true; }
};
const settle = () => new Promise((ok) => setImmediate(ok));
const ask = (question) => {
  const said = [];
  askImpl(question)((e) => () => said.push("failed: " + e.message))((a) => () => said.push(a))();
  return said;
};
const begin = async (...does) => {
  // the worker of the test before is thrown away
  if (started.length) { started.at(-1).onerror({ message: "end" }); await settle(); }
  started = [];
  conduct = does;
};

// answered in the order asked, by one worker, one at a time
await begin("answers");
const three = [ask("a"), ask("bad"), ask("c")];
await settle();
assert.deepEqual(three, [["A"], ["failed: no"], ["C"]]);
assert.equal(started.length, 1);

// frozen after its first answer, as Chromium does: nothing is lost
await begin("freezes after one");
const first = ask("a");
await settle();
const rest = [ask("b"), ask("c")];
await settle();
assert.deepEqual([first, ...rest], [["A"], [], []]);
mock.timers.tick(4999);
await settle();
assert.equal(started.length, 1);
mock.timers.tick(1);
await settle();
assert.deepEqual(rest, [["B"], ["C"]]);
assert.ok(started[0].ended);
assert.deepEqual(started[1].got, ["b", "c"]);
// what the old one says when it wakes is not listened to
started[0].say({ answer: "LATE" });
const after = ask("d");
started[0].say({ answer: "LATE" });
await settle();
assert.deepEqual(after, ["D"]);

// one that took the question may think as long as it needs
await begin("thinks long");
const long = ask("a");
await settle();
mock.timers.tick(600000);
await settle();
assert.equal(started.length, 1);
started[0].say({ answer: "A" });
assert.deepEqual(long, ["A"]);

// and one that is still being fetched is waited for
await begin("slow to come");
const slow = ask("a");
await settle();
mock.timers.tick(600000);
await settle();
assert.equal(started.length, 1);
started[0].does = "answers";
started[0].say({ ready: true });
await settle();
assert.deepEqual(slow, ["A"]);

// each time twice the patience, and after four it says so; the next question
// begins anew
await begin("frozen", "frozen", "frozen", "frozen", "answers");
const never = ask("a"), next = ask("b");
for (const patience of [5000, 10000, 20000, 40000]) {
  await settle();
  mock.timers.tick(patience - 1);
  await settle();
  assert.deepEqual(never, []);
  mock.timers.tick(1);
}
await settle();
assert.deepEqual(never, ["failed: The rules program does not answer."]);
assert.deepEqual(next, ["B"]);
assert.equal(started.length, 5);

// one that cannot be fetched is said, and fetched again at the next question
await begin("missing", "answers");
const missing = ask("a");
await settle();
assert.deepEqual(missing, ["failed: The rules program could not be fetched."]);
const again = ask("b");
await settle();
assert.deepEqual(again, ["B"]);
console.log("ok   a frozen rules program is replaced and asked again");
