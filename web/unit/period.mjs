// The periods of the rules, said in full. Run with the folder the compiled
// modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

const load = (name) => import(pathToFileURL(path.join(path.resolve(process.argv[2]), name, "index.js")));
const { whole } = await load("Reactivegas.Tell");
const day = 86400;
for (const [language, name] of [["English", "En"], ["Italian", "It"]]) {
  const words = Object.values(await load("Reactivegas.Words." + name)).find((w) => w?.day);
  const { day: d, hour: h, minute: m } = words;
  for (const [seconds, said] of [
    [14 * day, [d(14)]],
    [90060, [d(1), h(1), m(1)]],
    [90061, [d(1), h(1), m(1), "1 s"]],
    [59, ["59 s"]],
    [0, [words.noTime]],
    // more seconds than 32 bits hold
    [25000 * day, [d(25000)]],
    [2000000 * day + 3660, [d(2000000), h(1), m(1)]],
  ]) assert.equal(whole(words)(seconds), said.join(" "), language + " " + seconds);
}
console.log("ok   a period is said in full");
