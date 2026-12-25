// What a browser keeps of two places in one group. Run with the folder the
// compiled modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

const load = (name) => import(pathToFileURL(path.join(path.resolve(process.argv[2]), name, "index.js")));
// the storage of a browser, as the page reads it: its names are its keys
const storage = {};
for (const [name, value] of [
  ["getItem", (k) => (Object.hasOwn(storage, k) ? storage[k] : null)],
  ["setItem", (k, v) => void (storage[k] = String(v))],
  ["removeItem", (k) => void delete storage[k]],
]) Object.defineProperty(storage, name, { value });
globalThis.localStorage = storage;
// what the page listens for, which nothing here says
globalThis.addEventListener = () => {};

const Home = await load("Reactivegas.Home");
const { Just, Nothing } = await load("Data.Maybe");
const nothing = Nothing.value;
const place = (identity, replaces) => ({ server: "here", group: "club", identity, tag: "aa", replaces });
const used = () => Home.entryOf("here")("club")(Home.read()).value0.identity;

// the first place waits, with its request
Home.keep({ ...place("first", nothing), pending: Just.create({ event: "{}", signed: "", request: Just.create("asked"), sent: true }) })();
// the list brings one made in its place
Home.addPlaces([place("second", Just.create("first"))])();
const second = () => Home.read().entries.find((e) => e.identity === "second");
assert.equal(second().replaces.value0, "first", "what a place replaces is kept");
assert.equal(Home.place(second()).replaces.value0, "first", "and goes back to the list");

Home.giveUp();
assert.ok(Home.read().entries.find((e) => e.identity === "first").pending instanceof Nothing, "a place given up keeps no request");

assert.equal(used(), "first");
Home.prefer("second")();
assert.equal(used(), "second", "the preferred place is the one used");
assert.equal(Home.read().entries.length, 2, "and none is removed");
console.log("ok   a replaced place");
