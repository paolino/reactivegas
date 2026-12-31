// Whom a notice goes to after an action: those something waits for now that did
// not before, and never who acted. Run with the folder the compiled modules are
// in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

globalThis.addEventListener ??= () => {};
const load = (module) => import(pathToFileURL(path.join(path.resolve(process.argv[2]), module, "index.js")));
const { newlyAwaited } = await load("Reactivegas.Alerts");

const view = (more) => ({ members: ["anna", "bruno", "carla"], proposals: [], lacking: {}, recordVotes: {}, supply: { producers: [] }, money: { purchases: [] }, ...more });
const change = (opened, toVote) => view({ recordVotes: { 1: { opened, missing: 1, toVote } } });
const told = (me, before, now) => newlyAwaited(me)(before)(now).sort();

// a change of what is written of a producer waits for the admins alone
assert.deepEqual(told("carla", view(), change("a", ["anna", "bruno"])), ["anna", "bruno"]);
// an admin who proposes it is not told of their own act
assert.deepEqual(told("anna", view(), change("a", ["anna", "bruno"])), ["bruno"]);
// a vote tells nobody again, and the next change does
assert.deepEqual(told("anna", change("a", ["anna", "bruno"]), change("a", ["bruno"])), []);
assert.deepEqual(told("carla", change("a", ["bruno"]), change("b", ["anna", "bruno"])), ["anna", "bruno"]);
// what somebody thinks of a producer waits for nobody
assert.deepEqual(told("carla", view(), view()), []);
console.log("alerts: a change of a record waits for the admins, once each");
