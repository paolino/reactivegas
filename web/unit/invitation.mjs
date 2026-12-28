// The links by which somebody joins a group, made and read back, and the three
// ways of passing one on. Run with the folder the compiled modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

const output = path.resolve(process.argv[2]);
const load = (name) => import(pathToFileURL(path.join(output, name, "index.js")));
const Invitation = await load("Reactivegas.Invitation");
const Maybe = await load("Data.Maybe");
const Aff = await load("Effect.Aff");

const page = "https://gas.example.org/";
const group = "FJFA7XohgKuXxK3WBYoRz4CgQu5tsBbyJx6gl4WKdr0A";
const other = "ELTc5HhjYlqDdBFNoaLAH_q0HBvjqrGTr8nhHFAAAwqs";
const maybe = (x) => (x === undefined ? Maybe.Nothing.value : Maybe.Just.create(x));
const plain = (m) => (m instanceof Maybe.Just ? m.value0 : undefined);

// what was read, as plain values
const read = (fragment) => {
  const got = Invitation.read(fragment);
  if (!(got instanceof Maybe.Just)) return undefined;
  const link = got.value0;
  const v = link.value0;
  return link instanceof Invitation.Invited
    ? { invited: true, group: v.group, name: plain(v.name), by: plain(v.by), ...(plain(v.from) && { from: plain(v.from) }) }
    : { asking: true, group: v.group, request: v.request, who: plain(v.who) };
};
const fragment = (link) => link.slice(link.indexOf("#"));
const invitation = (name, by, from) =>
  Invitation.invitation(page)({ group, name: maybe(name), by: maybe(by), from: maybe(from) });
const coded = (value) => "reactivegas-request:" + Buffer.from(JSON.stringify(value)).toString("base64url");
const request = coded({ group, event: { t: "icp", i: other, k: ["D" + "a".repeat(43)] }, introduction: null });
const asking = (who, r = request) => Invitation.asking(page)({ group, request: r, who: maybe(who) });

const checks = [];
const check = (name, run) => checks.push([name, run]);

const names = [
  "Gas del Borgo",
  "Niccolò d'Àncona",
  'the "good" group',
  "Salt & pepper #1",
  "100% = a+b?c/d;e",
  "Orto 🍅👨‍👩‍👧 insieme",
  "request=no&by=nobody",
];

check("every invitation is read back the same", () => {
  for (const name of names)
    for (const by of names)
      assert.deepEqual(read(fragment(invitation(name, by))), { invited: true, group, name, by });
  assert.deepEqual(read(fragment(invitation(undefined, "Anna"))), { invited: true, group, name: undefined, by: "Anna" });
  assert.deepEqual(read(fragment(invitation("Gas", undefined))), { invited: true, group, name: "Gas", by: undefined });
});

check("the inviter's identifier goes with their name", () => {
  assert.deepEqual(read(fragment(invitation("Gas", "Anna", other))), { invited: true, group, name: "Gas", by: "Anna", from: other });
});

check("what is no identifier is dropped, and the rest is read", () => {
  const today = { invited: true, group, name: "Gas", by: "Anna" };
  for (const from of ["", "short", other.slice(1), other + "x", other.slice(1) + "%20", "<" + other.slice(1)])
    assert.deepEqual(read(fragment(invitation("Gas", "Anna")).replace("&end=", "&from=" + from + "&end=")), today, from);
});

check("every request link is read back the same", () => {
  for (const who of [...names, undefined])
    assert.deepEqual(read(fragment(asking(who))), { asking: true, group, request, who });
});

check("a link is one unbroken word of the page's address", () => {
  for (const link of [invitation(names[5], names[1]), asking(names[3])]) {
    assert.ok(link.startsWith(page + "#group=" + group), link);
    assert.match(link, /^[\x21-\x7e]+$/);
  }
});

check("the address as it is today keeps its meaning", () => {
  assert.deepEqual(read("#group=" + group), { invited: true, group, name: undefined, by: undefined });
  assert.equal(invitation(undefined, undefined), page + "#group=" + group);
  assert.equal(read(""), undefined);
});

check("a wrong link gives nothing", () => {
  const wrong = [
    "#group=",
    "#group=short",
    "#group=" + group + "x",
    "#group=" + group.slice(0, 43) + "%20",
    "#name=Gas&by=Anna",
    "#group=" + group + "&request=&end=1",
    "#group=" + group + "&request=nothing&end=1",
    "#group=" + group + "&request=reactivegas-request:&end=1",
    "#group=" + group + "&request=reactivegas-request:!!!!&end=1",
    "#group=" + group + "&request=" + Buffer.from("x").toString("base64url") + "&end=1",
    "#group=" + group + "&request=" + coded("a text") + "&end=1",
    "#group=" + group + "&request=" + coded({ group }) + "&end=1",
    "#group=" + group + "&request=" + coded({ group: other, event: {} }) + "&end=1",
    "#group=" + group + "&somethingElse=1&end=1",
    "#group=" + group + "&by=Anna",
    "#group=" + group + "&by=Anna&end=",
  ];
  for (const w of wrong) assert.equal(read(w), undefined, w);
});

// Cut right after the group it is the group's address, which invites too
check("a link that was cut anywhere gives nothing, or the group alone", () => {
  for (const whole of [fragment(asking("Niccolò 🍅")), fragment(asking(undefined)), fragment(invitation("Orto è 🍅 bello", "Niccolò", other))])
    for (let n = 0; n < whole.length; n++) {
      const alone = n >= ("#group=" + group).length && n <= ("#group=" + group + "&").length;
      assert.deepEqual(read(whole.slice(0, n)), alone ? { invited: true, group, name: undefined, by: undefined } : undefined, "cut at " + n);
    }
});

// The address of a page says what is open in the group: sent to somebody who is
// not in it yet, it invites as the group's own address does, cut or not
check("the address of what is open in a group is the group's", () => {
  const whole = "#group=" + group + "&view=purchases/purchase/farina%20e%20uova/order";
  for (let n = ("#group=" + group).length; n <= whole.length; n++) {
    const got = read(whole.slice(0, n));
    if (n > ("#group=" + group + "&").length && n < ("#group=" + group + "&view").length) assert.equal(got, undefined, "cut at " + n);
    else assert.deepEqual(got, { invited: true, group, name: undefined, by: undefined }, "cut at " + n);
  }
  assert.equal(read("#group=" + group + "&view=money&by=Anna"), undefined);
});

check("a name is one short line of plain text", () => {
  const by = (given) => read("#group=" + group + "&by=" + encodeURIComponent(given) + "&end=1").by;
  assert.equal(by("  Anna  "), "Anna");
  assert.equal(by("Anna\n\tof the\r\nvalley"), "Anna of the valley");
  assert.equal(by("\u202Eanna\u0007\u2066"), "anna");
  assert.equal(by("   "), undefined);
  assert.equal(by("x".repeat(100)), "x".repeat(40));
  assert.equal(by("🍅".repeat(100)), "🍅".repeat(40));
  assert.equal(by("x".repeat(39) + " yes"), "x".repeat(39));
  assert.equal(read(fragment(invitation("x".repeat(100), "a\nb"))).name, "x".repeat(40));
});

// What a browser would offer, for the functions that ask it
const browser = (given) => {
  for (const [name, value] of Object.entries(given))
    Object.defineProperty(globalThis, name, { value, configurable: true, writable: true });
};

check("once read, the request and the names leave the address bar", () => {
  const at = (hash) => {
    const location = { hash, pathname: "/", search: "" };
    const history = {
      replaceState: (_s, _t, url) => {
        location.hash = url.startsWith("#") ? url : "";
      },
    };
    browser({ location, history });
    const got = Invitation.take();
    return { got: got instanceof Maybe.Just, left: location.hash };
  };
  assert.deepEqual(at(fragment(asking("Carla"))), { got: true, left: "#group=" + group });
  assert.deepEqual(at(fragment(invitation("Gas", "Anna"))), { got: true, left: "#group=" + group });
  assert.deepEqual(at("#group=" + group), { got: true, left: "#group=" + group });
  assert.deepEqual(at("#group=" + group + "&request=reactivegas-request:eyJ"), { got: false, left: "#group=" + group });
  assert.deepEqual(at(""), { got: false, left: "" });
});

const link = invitation("Gas", "Anna");
const shared = (navigator) => {
  browser({ navigator });
  return new Promise((resolve, reject) =>
    Aff.runAff_((r) => () => (r.constructor.name === "Right" ? resolve(r.value0.constructor.name) : reject(r.value0)))(
      Invitation.share("Join us:")(link),
    )(),
  );
};
const menu = (answer, seen = {}) => ({
  share: (data) => {
    seen.data = data;
    return answer === "" ? Promise.resolve() : Promise.reject(Object.assign(new Error(answer), { name: answer }));
  },
});
const clipboard = (works, seen = {}) => ({
  clipboard: {
    writeText: (text) => {
      seen.text = text;
      return works ? Promise.resolve() : Promise.reject(new Error("no"));
    },
  },
});

check("a link is passed on by the share menu, the clipboard or the eye", async () => {
  const seen = {};
  assert.equal(await shared({ ...menu("", seen), ...clipboard(true, seen) }), "SentByMenu");
  assert.deepEqual(seen, { data: { text: "Join us:", url: link } });
  assert.equal(await shared({ ...menu("AbortError", seen), ...clipboard(true, seen) }), "MenuClosed");
  assert.equal(seen.text, undefined);
  assert.equal(await shared({ ...menu("NotAllowedError"), ...clipboard(true, seen) }), "Copied");
  assert.equal(seen.text, link);
  assert.equal(await shared({ ...menu(""), canShare: () => false, ...clipboard(true) }), "Copied");
  assert.equal(await shared(clipboard(true)), "Copied");
  assert.equal(await shared(clipboard(false)), "ToSelect");
  assert.equal(await shared({}), "ToSelect");
});

let failed = 0;
for (const [name, run] of checks) {
  try {
    await run();
    console.log("ok   " + name);
  } catch (e) {
    failed++;
    console.log("FAIL " + name + "\n" + e.message.split("\n").slice(0, 12).join("\n"));
  }
}
console.log(`${checks.length} checks, ${failed} failed`);
process.exit(failed === 0 ? 0 : 1);
