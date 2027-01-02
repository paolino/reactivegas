// The days of a purchase, where the reader's clock is not that of whoever chose
// them: node web/unit/days.mjs OUTPUT
import assert from "node:assert/strict";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const load = (name) => import(pathToFileURL(resolve(process.argv[2], name, "index.js")));
const days = await load("Reactivegas.Days"), words = await load("Reactivegas.Days.Words");
const overAt = (day) => days.overAt(day).value0;
const until = (seconds) => words.en.until(days.lastDay("en")(seconds))(days.wholeDay(seconds));

const at = (zone, check) => {
  process.env.TZ = zone;
  check();
};
let tokyo;
at("Asia/Tokyo", () => {
  tokyo = overAt("2027-02-10");
  assert.equal(until(tokyo).endsWith("10 February, that day included.") || until(tokyo).endsWith("10 February 2027, that day included."), true, until(tokyo));
});
// Chosen in Tokyo and read elsewhere it is over in the middle of a day: the hour
// is said, and not that the day counts
for (const zone of ["Etc/UTC", "America/New_York", "Europe/Rome"])
  at(zone, () => {
    assert.equal(days.wholeDay(tokyo), false, zone);
    assert.match(until(tokyo), /10 February.*, \d\d:00( [AP]M)?\.$/, zone);
  });
// Where the clocks change at midnight, the day after starts at one
at("Africa/Cairo", () => {
  const over = overAt("2027-04-29");
  assert.equal(new Date(over * 1000).getHours(), 1);
  assert.equal(days.wholeDay(over), true);
  assert.match(until(over), /29 April.*, that day included\.$/);
});
// No day is lost nor said twice across either change of the hour
for (const zone of ["Europe/Rome", "Australia/Sydney", "America/New_York"])
  at(zone, () => {
    for (const day of ["2027-03-13", "2027-03-14", "2027-03-27", "2027-03-28", "2027-04-03", "2027-04-04", "2027-10-02", "2027-10-31", "2027-11-07"])
      assert.match(until(overAt(day)), new RegExp(` ${Number(day.slice(8))} .*, that day included\\.$`), zone + " " + day);
  });
// In Italian the article goes with how the number is said
const { theDay, toDay } = await load("Reactivegas.Past.Words");
for (const [word, day, said] of [["al", "11 gen", "all'11 gen"], ["del", "8 gen 2027", "dell'8 gen 2027"], ["dal", "18 gen", "dal 18 gen"]]) assert.equal(toDay(word)(day), said);
for (const [day, said] of [["1 gen", "il 1 gen"], ["8 gen", "l'8 gen"], ["11 gen", "l'11 gen"], ["18 gen", "il 18 gen"], ["28 gen", "il 28 gen"]]) assert.equal(theDay(day), said);
console.log("days: said where they were chosen, elsewhere, and where the clocks change");
