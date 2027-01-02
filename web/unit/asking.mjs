// The member's own assistant is called as OpenRouter wants to be called, and what
// goes wrong there has a word the page knows. A small server here stands for it:
// nobody outside is called.
// Run with the folder the compiled modules are in.
import assert from "node:assert/strict";
import http from "node:http";
import path from "node:path";
import { pathToFileURL } from "node:url";

const load = (module, file) => import(pathToFileURL(path.join(path.resolve(process.argv[2]), module, file)));
const { modelsImpl, modelImpl, answerImpl } = await load("Reactivegas.Assistant.Asking", "foreign.js");
const { spoken, costs } = await load("Reactivegas.Assistant.Asking", "index.js");
const { Just } = await load("Data.Maybe", "index.js");

let replies, heard;
const server = http.createServer((q, r) => {
  let body = "";
  q.on("data", (d) => (body += d)).on("end", () => {
    heard = { url: q.url, method: q.method, key: q.headers.authorization, body: body && JSON.parse(body) };
    const reply = replies.length > 1 ? replies.shift() : replies[0];
    r.writeHead(reply.status ?? 200, { "Content-Type": "application/json" }).end(typeof reply.body === "string" ? reply.body : JSON.stringify(reply.body));
  });
});
await new Promise((go) => server.listen(0, "127.0.0.1", go));
const to = { address: `http://127.0.0.1:${server.address().port}/api/v1`, key: "a-key" };
const run = (go) => new Promise((done) => go((e) => () => done({ refused: e }))((a) => () => done({ answer: a }))());
const talk = [{ mine: true, text: "two eggs" }, { mine: false, text: "done" }, { mine: true, text: "three" }];
const ask = () => run(answerImpl(to)("m/one")("how")(talk));

// an answer
replies = [{ body: { choices: [{ finish_reason: "stop", message: { content: "Three eggs." } }] } }];
assert.deepEqual(await ask(), { answer: "Three eggs." });
assert.deepEqual(heard, { url: "/api/v1/chat/completions", method: "POST", key: "Bearer a-key", body: { model: "m/one", messages: [
  { role: "system", content: "how" }, { role: "user", content: "two eggs" }, { role: "assistant", content: "done" }, { role: "user", content: "three" }] } });

// the most used: one of each maker, no second way to sell the same, no pictures
const priced = (id, prompt, completion, output = ["text"]) => ({ id, name: id.toUpperCase(), pricing: { prompt, completion }, architecture: { output_modalities: output } });
const many = [priced("a/1", "0.000004", "0.00002"), priced("a/2", "0", "0"), priced("b/1:batch", "0", "0"), priced("c/1", "0", "0", ["image"]), priced("b/1", "0", "0"),
  ...Array.from({ length: 20 }, (_, n) => priced(`m${n}/1`, "0", "0"))];
replies = [{ body: { data: {} } }, { body: { data: many } }];
const { answer: found } = await run(modelsImpl(to));
assert.deepEqual(found.map((m) => m.id).slice(0, 3), ["a/1", "b/1", "m0/1"]);
assert.equal(found.length, 10);
assert.match(heard.url, /sort=most-popular/);
assert(Math.abs(found[0].cost - 5.4) < 1e-9);
assert.equal(costs(found[0]).cents.value0, "5.4");
assert(costs(found[1]).free);
assert(!(costs({ cost: 0.04 }).cents instanceof Just));

// one more, by its name or by its page
replies = [{ body: { data: priced("far/exotic-1.2", "0", "0") } }];
for (const written of ["far/exotic-1.2", " https://openrouter.ai/far/exotic-1.2/ ", "openrouter.ai/far/exotic-1.2?tab=apps#top"]) {
  assert.equal((await run(modelImpl(to)(written))).answer.id, "far/exotic-1.2");
  assert.equal(heard.url, "/api/v1/model/far/exotic-1.2");
}
for (const written of ["exotic", "https://example.org/a/b", "a/b/c"]) assert.equal((await run(modelImpl(to)(written))).refused.why, "model");

// what goes wrong
const why = async (answer) => ((replies = [answer]), (await ask()).refused);
const error = (code, message = "") => ({ error: { code, message } });
assert.deepEqual(await why({ status: 401, body: error(401, "User not found.") }), { why: "key", said: "User not found." });
assert.equal((await why({ status: 402, body: error(402) })).why, "limit");
assert.equal((await why({ status: 429, body: {} })).why, "limit");
assert.equal((await why({ status: 404, body: "not found" })).why, "model");
assert.equal((await why({ status: 400, body: error(400, "m/one is not a valid model ID") })).why, "model");
assert.equal((await why({ body: error(402) })).why, "limit");
assert.equal((await why({ body: { choices: [{ error: { code: 502, message: "down" } }] } })).said, "down");
assert.equal((await why({ body: "<html>" })).why, "other");
assert.equal((await why({ body: { choices: [{ finish_reason: "stop", message: { content: null } }] } })).why, "other");
assert.equal((await why({ body: { choices: [{ finish_reason: "length", message: { content: "{ \"ste" } }] } })).why, "cut");
assert.equal((await why({ body: { choices: [{ finish_reason: "content_filter", message: {} }] } })).why, "unwilling");
server.close();
server.closeAllConnections();
assert.equal((await why({ body: {} })).why, "unreached");

// what is read of an answer, apart from what there is to sign
const names = { "member-1": "Anna", "member-12": "Luca" };
const it = spoken(names)("Ask member-12, not member-1.\n\n```json\n{ \"steps\": [] }\n```");
assert.equal(it.says, "Ask Luca, not Anna.");
assert(it.prepared instanceof Just && /^\{ "steps": \[\] \}/.test(it.prepared.value0));
assert(!(spoken(names)("Which flour?").prepared instanceof Just));
console.log("one's own assistant is asked as it wants to be");
