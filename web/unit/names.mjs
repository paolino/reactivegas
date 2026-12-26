// No two people of a group are shown by one name, whatever they and the reader
// call them, but for two the reader named alike. The compiled page's rule is
// asked for many small groups whose names and identifiers collide often.
//
//   node unit/names.mjs output
import assert from "node:assert/strict";
import { pathToFileURL } from "node:url";
import { resolve } from "node:path";

const from = (name) => import(pathToFileURL(resolve(process.argv[2], name, "index.js")));
const { learned, called } = await from("Reactivegas.Model");
const { Nothing } = await from("Data.Maybe");

let seed = 7;
const upTo = (n) => (seed = (seed * 48271) % 2147483647) % n;
const one = (xs) => xs[upTo(xs.length)];
// as one sees it: without the spaces and what is not drawn
const plain = (s) => [...s].filter((c) => !" \u200b\u3164\ufe0f\u2800".includes(c)).join("").toLowerCase();

const letters = () => {
  // few beginnings, some shared for more than ten letters
  const start = one(["EABCDE", "EABCDEFGHIJ", "EABCDEFGHIJK", "EBCDEF", "EX"]);
  return (start + Array.from({ length: 44 }, () => one(["A", "B"])).join("")).slice(0, 44);
};
let told = 0;
for (let round = 0; round < 20000; round++) {
  const members = [...new Set(Array.from({ length: 2 + upTo(4) }, letters))];
  const names = ["Sam", "sam ", "Sam\u200b", "\u3164Sam", "Sa\u2800m\ufe0f", "Sam (EABCDE)", "Sam(EABCDE\u200b)", "Sam (EBCDEF)", "sam (eabcdef)", "me", "tu", "EABCDE", "EABCDEFGHI", "EBCDEFAAAA", members[0].slice(0, 10)];
  const says = members.filter(() => upTo(3) > 0).map((member) => ({ member, name: one(names) }));
  const mine = Object.fromEntries(members.filter(() => upTo(4) === 0).map((member) => [member, one(names)]));
  const view = { members, supply: { called: says, groupName: Nothing.value } };
  const seen = learned("group")(view)(mine);
  const shown = members.map((m) => plain(called(seen)(m)));
  members.forEach((a, i) =>
    members.forEach((b, j) => {
      if (i >= j || (a in mine && b in mine)) return;
      told++;
      assert.notEqual(shown[i], shown[j], JSON.stringify({ a, b, says, mine, shown }));
    }));
  // asked again, it says the same
  assert.deepEqual(learned("group")(view)(seen), seen);
}
assert.ok(told > 20000);
