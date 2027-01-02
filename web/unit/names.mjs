// No two people of a group are shown by one name, whatever they and the reader
// call them, but for two the reader named alike. The compiled page's rule is
// asked for many small groups whose names and identifiers collide often.
//
// The first of those groups are kept, with what everybody is shown as, for the
// command line to be asked the same (coordinator/test/CalledSpec.hs).
//
//   node unit/names.mjs output ../coordinator/test/names.json
//   UPDATE_NAMES=1 node unit/names.mjs ... writes them again
import assert from "node:assert/strict";
import { readFileSync, writeFileSync } from "node:fs";
import { pathToFileURL } from "node:url";
import { resolve } from "node:path";

const from = (name) => import(pathToFileURL(resolve(process.argv[2], name, "index.js")));
const { learned, called, invitedTo, groupCalled, showOfficial, offName } = await from("Reactivegas.Model");
const { Nothing, Just } = await from("Data.Maybe");

// the group is called as the invitation calls it until an admin calls it
// otherwise, also by who came with an earlier version; a name the reader wrote
// stays
{
  const nobody = (groupName) => ({ members: [], supply: { called: [], groupName } });
  const now = (names, groupName) => groupCalled(learned("group")(nobody(groupName))(names))("group");
  const invited = invitedTo("group")(Just.create("GAS Borgo"));
  for (const names of [{}, { "group group": "GAS Borgo" }]) {
    assert.equal(now(invited(names), Nothing.value), "GAS Borgo");
    assert.equal(now(invited(names), Just.create("Borgo")), "Borgo");
  }
  const later = invited(learned("group")(nobody(Just.create("Borgo")))(invited({})));
  assert.equal(now(later, Just.create("Nuovo")), "Nuovo");
  assert.equal(now(invited({ "group group": "mine" }), Just.create("Borgo")), "mine (Borgo)");
  // the official one follows, is not said twice, and can be hidden or used again
  const mine = learned("group")(nobody(Just.create("Borgo")))({ "group group": "mine" });
  assert.equal(now(mine, Just.create("Nuovo")), "mine (Nuovo)");
  assert.equal(now(mine, Just.create("Mine")), "mine");
  assert.equal(now(mine, Nothing.value), "mine");
  assert.equal(now(showOfficial(false)(mine), Just.create("Nuovo")), "mine");
  assert.equal(now(showOfficial(true)(showOfficial(false)(mine)), Just.create("Nuovo")), "mine (Nuovo)");
  assert.equal(groupCalled(offName("group group")(mine))("group"), "Borgo");
  assert.equal(now(offName("group group")(mine), Just.create("Nuovo")), "Nuovo");
  assert.deepEqual(offName("group group")({ "group group": "mine" }), {});
}

let seed = 7;
const upTo = (n) => (seed = (seed * 48271) % 2147483647) % n;
const one = (xs) => xs[upTo(xs.length)];
// as one sees it: without the spaces and what is not drawn
const plain = (s) => [...s].filter((c) => !" \u200b\u3164\ufe0f\u2800".includes(c)).join("").toLowerCase().replaceAll("ς", "σ").replace(/[l1|]/g, "i").replaceAll("0", "o").replaceAll("’", "'");

const letters = () => {
  // few beginnings, some shared for more than ten letters
  const start = one(["EABCDE", "EABCDEFGHIJ", "EABCDEFGHIJK", "EBCDEF", "EX"]);
  return (start + Array.from({ length: 44 }, () => one(["A", "B"])).join("")).slice(0, 44);
};
let told = 0;
const kept = [];
{
  // the reader calls three others by what somebody would be told apart with
  const [a, ...others] = ["A", "B", "C", "D"].map((c) => "E" + c.repeat(43));
  const mine = Object.fromEntries(others.map((m, i) => [m, `me (${a.slice(0, [6, 14, 44][i])})`]));
  const view = { members: [a, ...others], supply: { called: [{ member: a, name: "me" }], groupName: Nothing.value } };
  const shown = view.members.map(called(learned("group")(view)(mine)));
  assert.equal(new Set(shown.map(plain)).size, 4, JSON.stringify(shown));
  kept.push({ members: view.members, says: view.supply.called, mine, shown });
}
{
  // a name that can pass for another has some letters of the identifier
  const people = ["Zoé", "Zoe\u0301", "Z\u043eé", "Nicolò", "D’Angelo", "Ştefan 🌸", "Анна", "Ⓐnna", "Li\u0131a", "Anna‐Maria", "CarIa", "Carla", "Anna", "Te"];
  const view = { members: people.map((_, i) => "E" + String.fromCharCode(97 + i).repeat(43)), supply: { called: [], groupName: Nothing.value } };
  view.supply.called = view.members.map((member, i) => ({ member, name: people[i] }));
  const shown = view.members.map(called(learned("group")(view)({})));
  const bare = shown.filter((s) => !s.includes("("));
  assert.deepEqual(bare, ["Zoé", "Nicolò", "D’Angelo", "Ştefan 🌸", "Anna"], JSON.stringify(shown));
  kept.push({ members: view.members, says: view.supply.called, mine: {}, shown });
}
for (let round = 0; round < 20000; round++) {
  const members = [...new Set(Array.from({ length: 2 + upTo(4) }, letters))];
  const names = ["Sam", "sam ", "Sam\u200b", "\u3164Sam", "Sa\u2800m\ufe0f", "Sam (EABCDE)", "Sam(EABCDE\u200b)", "Sam (EBCDEF)", "sam (eabcdef)", "me", "tu", "EABCDE", "EABCDEFGHI", "EBCDEFAAAA", "ΝΙΚΟΣ", "νικος", "νικοσ",
    ...[6, 10, 11, 14, 20, 44].flatMap((n) => [members[0].slice(0, n), `Sam (${members[0].slice(0, n)})`])];
  const says = members.filter(() => upTo(3) > 0).map((member) => ({ member, name: one(names) }));
  const mine = Object.fromEntries(members.filter(() => upTo(4) === 0).map((member) => [member, one(names)]));
  const view = { members, supply: { called: says, groupName: Nothing.value } };
  const seen = learned("group")(view)(mine);
  if (round < 400) kept.push({ members, says, mine, shown: members.map(called(seen)) });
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
const text = "[" + kept.map((k) => JSON.stringify(k)).join("\n,") + "]\n";
if (process.env.UPDATE_NAMES) writeFileSync(process.argv[3], text);
else assert.ok(readFileSync(process.argv[3], "utf8") === text, "the cases kept for the command line are others: UPDATE_NAMES=1 writes them");
