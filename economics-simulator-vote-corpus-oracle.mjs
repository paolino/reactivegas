/*
 * economics-simulator-vote-corpus-oracle.mjs — replay of a Lean vote corpus
 * (lean/corpus/vote.json and vote.more-than-half.json) through the simulator's
 * integrated root. The sidecar lean/corpus/vote.context.json binds both by
 * digest; the threshold of each is the rule its own founding action chose.
 *
 *   validateContext(contextBytes, corpusBytes)  pre-replay checks of the sidecar
 *   foundingRule(corpusBytes)                   the rule of the founding action,
 *                                               refused when it is not one a
 *                                               group can have
 *   ruleThreshold(rule)                         n -> approvals needed
 *   replayCorpus(corpus, theta, core)           one core call per step, compared
 *                                               with what Lean recorded
 *   verifyCorpus(corpusBytes, contextBytes)     the three, in order
 *
 * An outcome is one of three tagged values: PRE-REPLAY REFUSAL (the sidecar or
 * the founding rule was refused before any step), CONFORMANCE MISMATCH (a step
 * disagreed) or PASS. The sidecar's labels, sources and generatedFrom are
 * provenance and are never read.
 */

import { createHash } from 'node:crypto';
import * as defaultCore from './economics-simulator-core.mjs';

export const TAGS = { refusal: 'PRE-REPLAY REFUSAL',
  mismatch: 'CONFORMANCE MISMATCH', pass: 'PASS' };

const SCHEMA = 'reactivegas.replay-context';
const VERSION = 2;
const AUTH_SEMANTICS = ['always-refuse'];

/* an event the corpus encodes in a form the transcription has no reading for */
class EncodingError extends Error {}

const sha256 = b => createHash('sha256').update(b).digest('hex');
const refuse = (rules, detail) => ({ refusal: { rules, detail } });
const INTEGER_TOKEN = /^(0|[1-9][0-9]*)$/;
/* numbers keep their source text, so a float spelled as an integer value is
   still a float */
const parseExact = bytes => JSON.parse(Buffer.from(bytes).toString('utf8'),
  (_, v, c) => typeof v === 'number' ? { number: v, source: c.source } : v);
const plain = v => (v !== null && typeof v === 'object' && 'number' in v && 'source' in v) ? v.number : v;
const at = (o, ...path) => path.reduce((x, k) => (x !== null && typeof x === 'object') ? x[k] : undefined, o);

/* the sidecar before replay: schema, version, the digest of the corpus bytes
   among the corpora it binds, and the backdonateAuth semantics token */
export function validateContext(contextBytes, corpusBytes) {
  let ctx;
  try { ctx = parseExact(contextBytes); }
  catch (e) { return refuse(['json'], 'the sidecar is not JSON: ' + e.message); }
  if (at(ctx, 'schema') !== SCHEMA) return refuse(['schema'], `unrecognised schema ${JSON.stringify(plain(at(ctx, 'schema')))}`);
  if (plain(at(ctx, 'version')) !== VERSION) return refuse(['version'], `unrecognised version ${JSON.stringify(plain(at(ctx, 'version')))}`);
  const bound = at(ctx, 'corpora'), actual = sha256(Buffer.from(corpusBytes));
  if (!Array.isArray(bound) || !bound.some(c => at(c, 'contentSha256') === actual))
    return refuse(['digest'], `no corpora entry binds the SHA-256 of the corpus bytes ${actual}`);
  const semantics = at(ctx, 'policies', 'backdonateAuth', 'semantics');
  if (!AUTH_SEMANTICS.includes(semantics))
    return refuse(['semantics'], `unknown backdonateAuth.semantics ${JSON.stringify(plain(semantics))}`);
  return { context: { semantics } };
}

/* KelGroups.Sovereign.ThresholdRule: the two rules and when each is valid */
const RULES = {
  atLeast: { valid: (num, den) => 0 < num && num <= den,
    count: (num, den) => n => Math.floor((n * num + den - 1) / den) },
  moreThan: { valid: (num, den) => num < den,
    count: (num, den) => n => Math.floor(n * num / den) + 1 },
};

/* the rule the founding action of the corpus chose for application questions */
export function foundingRule(corpusBytes) {
  let corpus;
  try { corpus = parseExact(corpusBytes); }
  catch (e) { return refuse(['json'], 'the corpus is not JSON: ' + e.message); }
  const stated = at(corpus, 'steps', 0, 'event', 'genesis', 'threshold');
  const kinds = stated && typeof stated === 'object' ? Object.keys(stated) : [];
  const bad = () => refuse(['founding-rule'],
    'the founding action states no threshold rule a group can have: ' + JSON.stringify(stated));
  if (kinds.length !== 1 || !(kinds[0] in RULES)) return bad();
  const { num, den } = stated[kinds[0]] || {};
  const exact = x => x !== null && typeof x === 'object' && INTEGER_TOKEN.test(x.source) && Number.isSafeInteger(x.number);
  if (!exact(num) || !exact(den) || !RULES[kinds[0]].valid(num.number, den.number)) return bad();
  return { rule: { kind: kinds[0], num: num.number, den: den.number } };
}

/* the rule as a threshold function; every n asked is logged */
export function ruleThreshold(rule) {
  const count = RULES[rule.kind].count(rule.num, rule.den);
  const theta = n => { theta.queries.push(n); return count(n); };
  theta.queries = [];
  return theta;
}

/* corpus event -> the integrated root's event; the only translation is
   encoding. The corpus names a person inside an event by the number the chain
   signs with; which key that number stands for is read from the corpus itself,
   from the recorded change of the step that admits them. An approval recorded
   as 0 approves the newest open proposal. */
function coreEvent(step, names) {
  const e = step.event;
  if (e === 'leave') return e;
  if (e && typeof e === 'object') {
    if ('genesis' in e) return 'genesis';
    if ('app' in e) return { app: e.app };
    if ('add' in e) {
      const added = (step.changes || []).find(c => c.memberAdded);
      if (added && !names.has(e.add)) names.set(e.add, added.memberAdded.key);
      if (names.has(e.add)) return { add: { key: names.get(e.add) } };
    }
    if ('propose' in e) {
      const [kind, value] = Object.entries(e.propose)[0];
      const x = value && value.x;
      if (names.has(x)) return { propose: { [kind]: { key: names.get(x) } } };
    }
    if (e.approve === 0) return 'approve';
  }
  throw new EncodingError('event not readable by the transcription: ' + JSON.stringify(e).slice(0, 120));
}

/* the roster the recorded changes add up to, newest first: the corpus stores
   the chain and the changes of each step, not the lists. The founder is a
   responsabile by founding the group; nobody is ever silent here, so everyone
   is present. */
function rosterAfter(roster, step) {
  return (step.changes || []).reduce((r, change) => {
    const [kind, value] = Object.entries(change)[0];
    const k = value.key, without = l => l.filter(x => x !== k);
    if (kind === 'memberAdded') return { members: [k, ...r.members],
      adminKeys: step.event.genesis ? [k, ...r.adminKeys] : r.adminKeys,
      presentKeys: [k, ...r.presentKeys] };
    if (kind === 'memberRemoved') return { members: without(r.members),
      adminKeys: without(r.adminKeys), presentKeys: without(r.presentKeys) };
    if (kind === 'adminGranted') return { ...r, adminKeys: [k, ...r.adminKeys] };
    if (kind === 'adminRevoked') return { ...r, adminKeys: without(r.adminKeys) };
    throw new EncodingError('change not readable by the transcription: ' + kind);
  }, roster);
}

const sorted = v => JSON.stringify(v, (_, x) => x !== null && typeof x === 'object' && !Array.isArray(x)
  ? Object.fromEntries(Object.keys(x).sort().map(k => [k, x[k]])) : x);

const changesOf = list => (list || []).map(c =>
  Object.fromEntries(Object.entries(c).map(([k, v]) => [k, typeof v === 'string' ? { key: v } : v])));

/* the vote validator's error name, when the refusal came from it */
const voteErrorOf = det => {
  for (const f of det.failed || []) {
    const m = /validateVoteEvent = \.error \.(\w+)/.exec(f.code);
    if (m) return m[1];
  }
  return null;
};

export function replayCorpus(corpus, theta, core = defaultCore) {
  const queries = [];
  const mismatch = (step, field, expected, actual) =>
    ({ tag: TAGS.mismatch, step, field, expected, actual });
  const init = corpus.initial;
  if ((init.chain || []).length) return mismatch(-1, 'initial', [], init.chain);
  let gs = { ...core.emptyAggregate(), appFold: init.appFold };
  const names = new Map();
  let roster = { members: [], adminKeys: [], presentKeys: [] };
  for (let i = 0; i < corpus.steps.length; i++) {
    const s = corpus.steps[i];
    const asked = theta.queries ? theta.queries.length : 0;
    let det;
    try { det = core.applyIntegrated(gs, s.signer, coreEvent(s, names), theta); }
    catch (e) {
      if (e instanceof EncodingError) return mismatch(i, 'event', s.event, e.message);
      throw e;
    }
    if (theta.queries) for (const n of theta.queries.slice(asked)) queries.push({ step: i, n });
    const accepted = !det.refused;
    if (accepted !== s.accepted) return mismatch(i, 'accepted', s.accepted, accepted);
    if (sorted(changesOf(accepted ? det.changes : [])) !== sorted(changesOf(s.changes)))
      return mismatch(i, 'changes', s.changes, accepted ? det.changes : []);
    const next = accepted ? det.gs : gs;
    try { roster = rosterAfter(roster, s); }
    catch (e) { if (e instanceof EncodingError) return mismatch(i, 'changes', s.changes, e.message); throw e; }
    const recorded = { ...roster, appFold: s.state.appFold };
    if (core.canonAggregate(next) !== core.canonAggregate(recorded))
      return mismatch(i, 'state', core.canonAggregate(recorded), core.canonAggregate(next));
    const verr = accepted ? null : voteErrorOf(det);
    if (verr !== s.voteError) return mismatch(i, 'voteError', s.voteError, verr);
    gs = next;
  }
  return { tag: TAGS.pass, steps: corpus.steps.length, queries };
}

export function verifyCorpus(corpusBytes, contextBytes, core = defaultCore) {
  const v = validateContext(contextBytes, corpusBytes);
  if (v.refusal) return { tag: TAGS.refusal, ...v.refusal };
  const founded = foundingRule(corpusBytes);
  if (founded.refusal) return { tag: TAGS.refusal, ...founded.refusal };
  return replayCorpus(JSON.parse(Buffer.from(corpusBytes).toString('utf8')),
    ruleThreshold(founded.rule), core);
}
