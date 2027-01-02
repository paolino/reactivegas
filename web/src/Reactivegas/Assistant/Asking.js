// The member's own assistant, called from this page with their own key at
// OpenRouter, which has the models of everybody: nothing of it goes through the
// group's server.

// An answer may take minutes to think out; longer than this is no answer.
const PATIENCE = 300000;

// Why it did not work, as a word the page has a sentence for, with what
// OpenRouter itself said.
class Refused extends Error {
  constructor(why, said = "") {
    super(why);
    this.why = why;
    this.said = said;
  }
}

const whyOf = (status) =>
  status === 401 || status === 403 ? "key" : status === 402 || status === 429 ? "limit" : status === 404 ? "model" : "other";

const call = async ({ address, key }, path, body) => {
  let r;
  try {
    r = await fetch(address + path, {
      method: body ? "POST" : "GET",
      headers: { Authorization: "Bearer " + key, ...(body && { "Content-Type": "application/json" }) },
      body: body && JSON.stringify(body),
      signal: AbortSignal.timeout(PATIENCE),
      referrerPolicy: "no-referrer",
      credentials: "omit",
    });
  } catch (e) {
    throw new Refused(e.name === "TimeoutError" ? "late" : "unreached");
  }
  const text = await r.text().catch(() => "");
  let answer;
  try {
    answer = JSON.parse(text);
  } catch {
    throw new Refused(r.ok ? "other" : whyOf(r.status));
  }
  // what goes wrong once it has begun to answer comes as if all were well
  const error = answer.error ?? answer.choices?.[0]?.error;
  if (!r.ok || error) {
    const said = String(error?.message ?? "");
    const why = whyOf(r.ok ? error.code : r.status);
    throw new Refused(why === "other" && /valid model/i.test(said) ? "model" : why, said);
  }
  return answer;
};

const running = (go) => (fail) => (done) => () => {
  go().then((a) => done(a)(), (e) => fail({ why: e.why ?? "other", said: e.said ?? "" })());
};

// What one answer costs, more or less, in hundredths of a dollar: the group and
// the instructions are some 6000 of the units a model counts in, and an answer,
// with what it thinks first, some 1500.
const costOf = ({ pricing = {} }) => 100 * (6000 * Number(pricing.prompt ?? 0) + 1500 * Number(pricing.completion ?? 0));

const shown = (m) => ({ id: m.id, name: m.name ?? m.id, cost: costOf(m) });

// The models people use most now, one for each of those who make them: of one
// that is much used there are many versions, one beside the other. Before that,
// whether the key is good.
const MANY = 10;
export const modelsImpl = (to) =>
  running(async () => {
    await call(to, "/key");
    const { data = [] } = await call(to, "/models?sort=most-popular&limit=100");
    const makers = new Set();
    return data
      .filter((m) => !m.id.includes(":") && (m.architecture?.output_modalities ?? ["text"]).join() === "text")
      .filter((m) => {
        const maker = m.id.split("/")[0];
        return !makers.has(maker) && makers.add(maker);
      })
      .slice(0, MANY)
      .map(shown);
  });

// One more, that the person found by themselves: as its name or as the address
// of its page.
export const modelImpl = (to) => (written) =>
  running(async () => {
    const name = written.trim().replace(/^(https?:\/\/)?(www\.)?openrouter\.ai\//i, "").replace(/[?#].*$/, "").replace(/\/+$/, "");
    if (!/^[^/\s]+\/[^/\s]+$/.test(name)) throw new Refused("model");
    const { data } = await call(to, "/model/" + name.split("/").map(encodeURIComponent).join("/"));
    return shown(data);
  });

// What it answers. `how` is what it is told before the talk begins.
export const answerImpl = (to) => (model) => (how) => (talk) =>
  running(async () => {
    const said = talk.map(({ mine, text }) => ({ role: mine ? "user" : "assistant", content: text }));
    const r = await call(to, "/chat/completions", { model, messages: [{ role: "system", content: how }, ...said] });
    const choice = r.choices?.[0];
    if (choice?.finish_reason === "length") throw new Refused("cut");
    if (choice?.finish_reason === "content_filter" || choice?.message?.refusal) throw new Refused("unwilling");
    const text = choice?.message?.content;
    if (!text) throw new Refused("other");
    return text;
  });
