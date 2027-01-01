// Which server the page talks to: the one it came from, or the one that its
// index.html names. The files of the page stay where the page is. Run with the
// folder the compiled modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { pathToFileURL } from "node:url";

const load = (...file) => import(pathToFileURL(path.join(path.resolve(process.argv[2]), ...file)));
globalThis.addEventListener ??= () => {};
globalThis.location = new URL("https://page.example/");
let named = "";
globalThis.document = { querySelector: (what) => (what === "meta[name=server]" && named !== null ? { content: named } : null) };
const asked = [];
globalThis.fetch = async (url) => {
  asked.push(String(new URL(url, location.href)));
  return new Response("here");
};
const Browser = await load("Reactivegas.Browser", "index.js");
const { launchAff_ } = await load("Effect.Aff", "index.js");

const went = async (request) => {
  asked.length = 0;
  launchAff_(request)();
  await new Promise((done) => setTimeout(done, 10));
  return asked.join();
};
const requests = {
  get: () => Browser.get("/new-groups"),
  getAs: () => Browser.getAs("session")("/groups/g"),
  post: () => Browser.post("/challenges")("{}"),
  postAs: () => Browser.postAs("session")("/alerts")("{}"),
};
const paths = { get: "/new-groups", getAs: "/groups/g", post: "/challenges", postAs: "/alerts" };
const talksTo = async (server) => {
  const at = new URL(server);
  assert.equal(Browser.origin(), at.origin);
  assert.equal(Browser.host(), at.host, "what a sign-in names");
  for (const [how, request] of Object.entries(requests)) assert.equal(await went(request()), at.origin + paths[how], how);
};

// nothing is named, as in every page a server gives; or there is no place for it
await talksTo("https://page.example");
named = null;
await talksTo("https://page.example");

named = "https://gas.example.org:8443";
await talksTo("https://gas.example.org:8443");
// written as a person may: what follows the address is no part of it
named = "https://gas.example.org/";
await talksTo("https://gas.example.org");

// the files of the page, and another server asked by its address
assert.equal(await went(Browser.file("help/en.json")), "https://page.example/help/en.json");
assert.equal(await went(Browser.getFrom("https://other.example")("/server")), "https://other.example/server");

// what is no web address is no server, and the page does not go on with another
// than the one that was meant
for (const wrong of ["gas.example.org", "javascript:alert(1)", "/"]) {
  named = wrong;
  assert.throws(() => Browser.origin(), /no address of a server/, wrong);
}
console.log("ok   the page talks to one server, and its files stay with it");
