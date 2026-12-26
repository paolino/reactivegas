// A minute of silence is no answer; a slow answer is waited for. Run with the
// folder the compiled modules are in.
import assert from "node:assert/strict";
import path from "node:path";
import { mock } from "node:test";
import { pathToFileURL } from "node:url";

globalThis.addEventListener ??= () => {};
const { fetchImpl } = await import(pathToFileURL(path.join(path.resolve(process.argv[2]), "Reactivegas.Browser", "foreign.js")));
mock.timers.enable({ apis: ["setTimeout"] });
const settle = () => new Promise((ok) => setImmediate(ok));

// One request, and the server's end of it
const request = async (body = "") => {
  const end = { said: [] };
  globalThis.fetch = (_url, { signal }) => new Promise((ok, no) => {
    let pipe;
    signal.addEventListener("abort", () => { no(signal.reason); pipe?.error(signal.reason); });
    end.begin = () => ok(new Response(new ReadableStream({ start: (c) => { pipe = c; } })));
    end.piece = (bytes) => pipe.enqueue(bytes);
    end.close = () => pipe.close();
  });
  fetchImpl("POST")("/x")("")(body)((e) => () => end.said.push("failed: " + e.message))((r) => () => end.said.push(r.body))();
  await settle();
  return end;
};
const pass = async (ms) => { mock.timers.tick(ms); await settle(); };
const late = ["failed: no answer in time"];

const never = await request();
await pass(59999);
assert.deepEqual(never.said, []);
await pass(1);
assert.deepEqual(never.said, late);

// minutes of pieces, one of them ending inside a letter
const slow = await request();
await pass(50000);
slow.begin();
await settle();
const bytes = new TextEncoder().encode("però basta");
for (const [from, to] of [[0, 4], [4, 7], [7, 11]]) {
  await pass(59000);
  slow.piece(bytes.slice(from, to));
  await settle();
}
await pass(59000);
assert.deepEqual(slow.said, []);
slow.close();
await settle();
assert.deepEqual(slow.said, ["però basta"]);

// begun, and then silent
const cut = await request();
cut.begin();
await settle();
cut.piece(bytes);
await settle();
await pass(60000);
assert.deepEqual(cut.said, late);

// a long thing to send has the time a slow line needs
const long = await request("x".repeat(2000000));
await pass(1059999);
assert.deepEqual(long.said, []);
await pass(1);
assert.deepEqual(long.said, late);
console.log("ok   a slow answer is waited for, a silent server is not");
