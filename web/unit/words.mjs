// How many admins a purchase needs is a part of those who are active together
// with those who have already voted on it, and the page says so wherever it
// says how many, in both languages. Run with the folder the compiled modules
// are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

const output = path.resolve(process.argv[2]);
const load = (name) => import(pathToFileURL(path.join(output, name, "index.js")));

for (const [language, module, voted] of [
  ["en", "Reactivegas.Words.En", /already voted/],
  ["it", "Reactivegas.Words.It", /già votato/],
]) {
  const { settings } = (await load(module))[language];
  for (const [which, said] of [
    ["the rule", settings.aPurchaseNeeds("1/2")],
    ["the short line", settings.needsShort],
    ["the explanation", settings.needsHelp],
  ])
    assert.match(said, voted, language + ", " + which + ": " + said);
}
console.log("words: the two languages say who is counted");

// Where the only admin is told how to get a second one, every button they
// have to press is named
for (const [language, module] of [["en", "Reactivegas.Words.En"], ["it", "Reactivegas.Words.It"]]) {
  const words = (await load(module))[language];
  const advice = words.missing.emptyAccountOnlyAdmin;
  for (const button of [words.members.grant, words.proposals.approve])
    assert.ok(advice.includes(button), language + ": the advice does not say " + button + ": " + advice);
}
console.log("words: the only admin is told every press");
