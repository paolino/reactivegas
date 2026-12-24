#!/usr/bin/env node
/*
 * economics-simulator-vote-corpus-oracle-gate.mjs — the simulator replays the
 * two Lean vote corpora (lean/corpus/vote.json, vote.more-than-half.json) step
 * by step through its own integrated root, each under the threshold rule of its
 * founding action, and agrees with every step Lean recorded.
 *
 *   O-REPLAY         both committed corpora replay to PASS: per step, accepted,
 *                    post-state, changes and voteError equal the corpus's,
 *                    through applyIntegrated (the code the page runs)
 *   O-ONE-ROOT       exactly one applyIntegrated call per replayed step
 *   O-THRESHOLD-ROUTES  the integrated root takes the threshold on the vote
 *                    route and on the membership route: a constant-zero
 *                    threshold changes both
 *   O-FOUNDING-ONLY  a core whose named threshold throws replays both to PASS,
 *                    and the founding rule was queried: no named threshold
 *                    takes part
 *   O-WITNESS        the two corpora are founded with different rules, hold the
 *                    same events after the founding, and record different
 *                    results; with none the pair is inadequate
 *   O-CONTROLS       mutations of in-memory copies of the corpus and sidecar
 *   O-PRE-REPLAY     digest, founding rule, schema, version and semantics:
 *                    refused before any step runs, naming the rule
 *   O-MISMATCH       a mismatch names the step and the field
 *   O-DISTINCT       refusal, mismatch and pass carry distinct tags
 *   O-BUDGET         the run fits the stated wall budget
 *
 * Usage:
 *   node economics-simulator-vote-corpus-oracle-gate.mjs
 *   node economics-simulator-vote-corpus-oracle-gate.mjs --selftest
 *
 * --selftest edits the core's source in a scratch copy (a removal keeping the
 * admin role, a threshold dropped on the hook route, dropped on the vote route,
 * ignored in the verdict) and requires the matching row RED for its stated
 * reason. An edit that does not apply exactly once is a broken control, not a
 * caught mutant. The tracked corpora, sidecar and page are only read.
 */

import { readFileSync, writeFileSync, mkdtempSync, rmSync } from 'node:fs';
import { createHash } from 'node:crypto';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { tmpdir } from 'node:os';

const REPO = dirname(fileURLToPath(import.meta.url));
const CORE_PATH = join(REPO, 'economics-simulator-core.mjs');
const ORACLE_PATH = join(REPO, 'economics-simulator-vote-corpus-oracle.mjs');
const CORPUS_PATH = join(REPO, 'lean', 'corpus', 'vote.json');
const OTHER_PATH = join(REPO, 'lean', 'corpus', 'vote.more-than-half.json');
const CONTEXT_PATH = join(REPO, 'lean', 'corpus', 'vote.context.json');
const BUDGET_MS = 10000;   // each of the run and the selftest; the two add at most 20 s
const sha256 = b => createHash('sha256').update(b).digest('hex');

let oracle = null, oracleError = null;
try { oracle = await import(pathToFileURL(ORACLE_PATH).href); }
catch (e) { oracleError = e; }

const TAGS = { refusal: 'PRE-REPLAY REFUSAL',
  mismatch: 'CONFORMANCE MISMATCH', pass: 'PASS' };

/* --- scratch copies of the core ------------------------------------------- */

function rmQuiet(p) { try { rmSync(p, { recursive: true, force: true }); } catch { /* housekeeping */ } }

/* a core module built from source text; an edit is applied exactly once */
function edited(source, needle, replacement, what) {
  if (source.split(needle).length !== 2)
    throw new Error(`selftest: la modifica «${what}» non si applica esattamente una volta`);
  return source.replace(needle, replacement);
}
let scratchSeq = 0;
async function loadSource(work, source) {
  const p = join(work, `core-${scratchSeq++}.mjs`);
  writeFileSync(p, source);
  return import(pathToFileURL(p).href);
}
/* the machine's named threshold throws when reached */
const TRIPWIRE_NEEDLE = 'const vtTheta = VT_THRESHOLDS[VT_THRESHOLD_NAME];';
const tripwired = source => edited(source, TRIPWIRE_NEEDLE,
  "const vtTheta = () => { throw new Error('NAMED-THRESHOLD-REACHED'); };", 'named threshold throws');

/* the core, counting the integrated-root calls */
function counted(core) {
  let calls = 0;
  return { core: { ...core, applyIntegrated: (...a) => { calls++; return core.applyIntegrated(...a); } },
    calls: () => calls };
}

/* --- mutations of the bytes the replay reads (in memory only) ------------- */

const mutateContext = (bytes, f) => {
  const ctx = JSON.parse(Buffer.from(bytes).toString('utf8'));
  f(ctx);
  const out = Buffer.from(JSON.stringify(ctx));
  if (out.equals(Buffer.from(bytes))) throw new Error('mutazione non applicata: i byte sono invariati');
  return out;
};

/* --- the rows ------------------------------------------------------------- */

async function runAll(core, source, work) {
  const rows = [];
  const add = (id, ok, text) => { rows.push({ id, ok, text }); };
  const absent = () => `nessuna riproduzione del corpus voto: ${oracleError ? oracleError.message : 'modulo assente'}`;
  const row = async (id, f) => {
    if (!oracle) return add(id, false, absent());
    try { const r = await f(); add(id, r.ok, r.text); }
    catch (e) { add(id, false, 'eccezione: ' + String(e && e.stack || e).split('\n').slice(0, 3).join(' | ')); }
  };
  const corpusBytes = readFileSync(CORPUS_PATH);
  const otherBytes = readFileSync(OTHER_PATH);
  const contextBytes = readFileSync(CONTEXT_PATH);
  const tracked = () => sha256(readFileSync(CORPUS_PATH)) + sha256(readFileSync(OTHER_PATH)) +
    sha256(readFileSync(CONTEXT_PATH));
  const onDisk = tracked();
  const verify = (c, x, theCore) => { const k = counted(theCore || core);
    return { outcome: oracle.verifyCorpus(c, x, k.core), calls: k.calls() }; };
  const describe = o => o.tag + (o.rules ? ' ' + o.rules.join(',') : '') +
    (o.step !== undefined ? ` step=${o.step}` : '') + (o.field ? ` field=${o.field}` : '') +
    (o.expected !== undefined ? ` expected=${JSON.stringify(o.expected).slice(0, 60)}` : '');
  const stepsOf = bytes => JSON.parse(bytes.toString('utf8')).steps;
  const both = theCore => [corpusBytes, otherBytes].map(bytes => {
    const { outcome, calls } = verify(bytes, contextBytes, theCore);
    return { outcome, calls, steps: stepsOf(bytes).length };
  });
  const said = runs => runs.map(r => `${describe(r.outcome)} steps=${r.outcome.steps} ` +
    `rule-queries=${r.outcome.queries ? r.outcome.queries.length : 0} root-calls=${r.calls}`).join(' ; ');
  const passed = r => r.outcome.tag === TAGS.pass && r.outcome.queries.length > 0 &&
    r.steps > 1 && r.outcome.steps === r.steps;
  let witnessInfo = null;

  await row('O-REPLAY', () => { const runs = both(); return { ok: runs.every(passed), text: said(runs) }; });

  await row('O-ONE-ROOT', () => {
    const runs = both();
    return { ok: runs.every(r => passed(r) && r.calls === r.steps), text: said(runs) };
  });

  /* the integrated root takes the threshold: the same event under the default and under a
     constant-zero threshold closes a question on the vote route and on the base-hook route */
  const routes = () => {
    const gs0 = core.bootAggregate();
    const open = { app: { openQuestion: { kind: 'collective', questionId: 'q:route' } } };
    const admit = { add: { key: 'zoe' } };
    const zero = () => 0;
    const closed = det => det.refused ? 'refused:' + det.refused : det.gs.appFold.votes.closed.length;
    const voteDefault = closed(core.applyIntegrated(gs0, 'anna', open));
    const voteZero = closed(core.applyIntegrated(gs0, 'anna', open, zero));
    const opened = core.applyIntegrated(gs0, 'anna', open).gs;
    const hookDefault = closed(core.applyIntegrated(opened, 'anna', admit));
    const hookZero = closed(core.applyIntegrated(opened, 'anna', admit, zero));
    return { ok: voteDefault === 0 && voteZero === 1 && hookDefault === 0 && hookZero === 1,
      text: `closed questions, default vs zero threshold — vote route ${voteDefault}/${voteZero}, hook route ${hookDefault}/${hookZero}` };
  };
  try { const r = routes(); add('O-THRESHOLD-ROUTES', r.ok, r.text); }
  catch (e) { add('O-THRESHOLD-ROUTES', false, 'eccezione: ' + String(e && e.stack || e).split('\n').slice(0, 3).join(' | ')); }

  await row('O-FOUNDING-ONLY', async () => {
    const runs = both(await loadSource(work, tripwired(source)));
    return { ok: runs.every(passed), text: `named threshold throwing: ${said(runs)}` };
  });

  await row('O-WITNESS', () => {
    const a = stepsOf(corpusBytes), b = stepsOf(otherBytes);
    const rules = [corpusBytes, otherBytes].map(x => JSON.stringify(oracle.foundingRule(x).rule));
    if (rules[0] === rules[1]) return { ok: false, text: 'coppia inadeguata: stessa regola di fondazione ' + rules[0] };
    const sameEvents = a.length === b.length && a.slice(1).every((s, i) =>
      s.signer === b[i + 1].signer && JSON.stringify(s.event) === JSON.stringify(b[i + 1].event));
    if (!sameEvents) return { ok: false, text: 'coppia inadeguata: gli eventi dopo la fondazione differiscono' };
    const result = s => JSON.stringify([s.accepted, s.changes, s.state.appFold, s.voteError]);
    const step = a.findIndex((s, i) => result(s) !== result(b[i]));
    if (step < 0) return { ok: false, text: 'coppia inadeguata: stessi risultati con regole diverse' };
    witnessInfo = { step };
    return { ok: true, text: `regole ${rules.join(' e ')}, stessi eventi, primo risultato diverso al passo ${step}` };
  });

  /* inputs a control reads: the corpus and the sidecar, either of them a mutated in-memory copy;
     a mutated corpus carries a sidecar re-bound to its digest, so the digest check stays out of
     the way of what is being judged */
  const bound = corpus => ({ corpus,
    context: mutateContext(contextBytes, x => { x.corpora[0].contentSha256 = sha256(corpus); }) });
  const mutateCorpus = mut => {
    const c = JSON.parse(corpusBytes.toString('utf8'));
    mut(c);
    const corpus = Buffer.from(JSON.stringify(c));
    if (corpus.equals(corpusBytes)) throw new Error('mutazione non applicata: i byte sono invariati');
    return bound(corpus);
  };
  const outcomes = {};
  const control = (id, name, inputs, expect) => row(id, () => {
    const i = typeof inputs === 'function' ? inputs() : inputs;
    const { outcome, calls } = verify(i.corpus || corpusBytes, i.context || contextBytes);
    outcomes[id] = outcome;
    const r = expect(outcome, calls);
    return { ok: r.ok, text: `${name}: ${describe(outcome)}${r.note ? ' — ' + r.note : ''}` };
  });
  const needWitness = () => { if (!witnessInfo) throw new Error('nessun testimone della politica: controllo non valutabile'); return witnessInfo; };
  const ctxWith = f => ({ context: mutateContext(contextBytes, f) });
  const refusedBefore = rule => (o, calls) => ({ ok: o.tag === TAGS.refusal && calls === 0 &&
    o.rules.includes(rule), note: `steps-run=${calls}` });
  const otherRule = () => mutateCorpus(c => { c.steps[0].event.genesis.threshold =
    JSON.parse(otherBytes.toString('utf8')).steps[0].event.genesis.threshold; });
  const founding = threshold => () => mutateCorpus(c => { c.steps[0].event.genesis.threshold = threshold; });

  await control('O-CONTROLS.1', 'none', {}, o => ({ ok: o.tag === TAGS.pass }));
  await control('O-CONTROLS.2', 'founding rule replaced by the other corpus rule', otherRule,
    o => { const w = needWitness(); return { ok: o.tag === TAGS.mismatch && o.step === w.step,
      note: `witnessed step ${w.step}` }; });
  await control('O-CONTROLS.3', 'digest corrupted', () => ctxWith(c => {
    const d = c.corpora[0].contentSha256; c.corpora[0].contentSha256 = (d[0] === '0' ? '1' : '0') + d.slice(1); }),
  refusedBefore('digest'));
  await control('O-CONTROLS.6', 'float rule value', founding({ atLeast: { den: 2, num: 1.5 } }),
    refusedBefore('founding-rule'));
  await control('O-CONTROLS.6b', 'integer rule value spelled as a float', () => {
    const raw = corpusBytes.toString('utf8'), needle = /("threshold"\s*:\s*\{\s*"atLeast"\s*:\s*\{\s*"den"\s*:\s*2)/;
    if (!needle.test(raw)) throw new Error('mutazione non applicabile: la regola di fondazione non è nella forma attesa');
    return bound(Buffer.from(raw.replace(needle, '$1.0')));
  }, refusedBefore('founding-rule'));
  await control('O-CONTROLS.7', 'unknown semantics', () => ctxWith(
    c => { c.policies.backdonateAuth.semantics = 'always-allow'; }),
  refusedBefore('semantics'));
  await control('O-CONTROLS.8', 'labels, source and provenance changed', () => ctxWith(c => {
    c.policies.backdonateAuth.source.gitBlobOid = '0'.repeat(40);
    c.policies.backdonateAuth.label = 'renamed'; c.generatedFrom.sourceInputDigest = '0'.repeat(64);
    c.generatedFrom.exporter = 'elsewhere'; }),
  o => ({ ok: o.tag === TAGS.pass }));
  await control('O-CONTROLS.9', 'restored', {}, o => {
    const same = tracked() === onDisk;
    return { ok: o.tag === TAGS.pass && same, note: `tracked bytes unchanged=${same}` };
  });

  /* the remaining refusal classes of O-PRE-REPLAY, one control each */
  await control('O-PRE-REPLAY.schema', 'unrecognised schema', () => ctxWith(c => { c.schema = 'other.schema'; }),
    refusedBefore('schema'));
  await control('O-PRE-REPLAY.version', 'unrecognised version', () => ctxWith(c => { c.version = 1; }),
    refusedBefore('version'));
  await control('O-PRE-REPLAY.invalid-rule', 'a rule asking more approvals than voters',
    founding({ atLeast: { den: 2, num: 3 } }), refusedBefore('founding-rule'));
  await control('O-PRE-REPLAY.unknown-rule', 'a rule of an unknown kind',
    founding({ exactly: { den: 2, num: 1 } }), refusedBefore('founding-rule'));

  /* the field a mismatch names: one step of the corpus changed in one field, at a step and field
     chosen from the corpus itself */
  const steps = JSON.parse(corpusBytes.toString('utf8')).steps;
  const at = pred => { const i = steps.findIndex(pred); if (i < 0) throw new Error('nessun passo adatto nel corpus'); return i; };
  const mismatchAt = (id, field, pick, mut) => control(id, `step ${field} changed`, () => {
    const k = pick();
    return mutateCorpus(c => mut(c.steps[k]));
  }, o => { const k = pick(); return { ok: o.tag === TAGS.mismatch && o.step === k && o.field === field,
    note: `expected step ${k} field ${field}` }; });
  await mismatchAt('O-MISMATCH.accepted', 'accepted', () => steps.length - 1, s => { s.accepted = !s.accepted; });
  await mismatchAt('O-MISMATCH.state', 'state', () => Math.floor(steps.length / 2),
    s => { s.state.appFold.conti[0][1] += 1; });
  await mismatchAt('O-MISMATCH.changes', 'changes', () => at(s => s.changes.length > 0), s => { s.changes = []; });
  await mismatchAt('O-MISMATCH.voteError', 'voteError', () => at(s => s.voteError !== null),
    s => { s.voteError = s.voteError === 'notProposer' ? 'notDesignee' : 'notProposer'; });

  const ctl = id => rows.find(r => r.id === id);
  const grouped = (id, ids, what) => add(id, ids.every(x => ctl(x) && ctl(x).ok),
    `${what}: ` + ids.map(x => `${x.replace(/^O-/, '')} ${ctl(x) && ctl(x).ok ? 'ok' : 'FAILED'}`).join(', '));
  if (oracle) {
    grouped('O-PRE-REPLAY', ['O-CONTROLS.3', 'O-CONTROLS.6', 'O-CONTROLS.6b', 'O-CONTROLS.7',
      'O-PRE-REPLAY.schema', 'O-PRE-REPLAY.version', 'O-PRE-REPLAY.invalid-rule', 'O-PRE-REPLAY.unknown-rule'],
    'refused before any step, naming the rule');
    grouped('O-MISMATCH', ['O-CONTROLS.2', 'O-MISMATCH.accepted', 'O-MISMATCH.state',
      'O-MISMATCH.changes',
      'O-MISMATCH.voteError'], 'mismatch names step and field');
    const tags = ['O-CONTROLS.2', 'O-CONTROLS.3', 'O-CONTROLS.1'].map(id => outcomes[id] && outcomes[id].tag);
    const found = [TAGS.mismatch, TAGS.refusal, TAGS.pass];
    add('O-DISTINCT', found.every((t, i) => tags[i] === t) && new Set(tags).size === 3, 'tags: ' + tags.join(' | '));
  } else for (const id of ['O-PRE-REPLAY', 'O-MISMATCH', 'O-DISTINCT']) add(id, false, absent());
  return rows;
}

function report(rows, ms) {
  for (const r of rows) console.log(`${r.ok ? 'ROW-PASS' : 'ROW-FAIL'} ${r.id} ${r.text}`);
  const budget = ms <= BUDGET_MS;
  console.log(`${budget ? 'ROW-PASS' : 'ROW-FAIL'} O-BUDGET ${Math.round(ms)} ms of ${BUDGET_MS} ms`);
  return rows.every(r => r.ok) && budget;
}

/* --- selftest: each mutant core must turn its row RED for its reason ------- */

async function selftest(work, source) {
  if (!oracle) { console.error('SELFTEST RED: ' + (oracleError ? oracleError.message : 'modulo assente')); return 1; }
  const mutants = [
    { name: 'removal keeps the admin role',
      needle: 'presentKeys: without(r.presentKeys), adminKeys: without(r.adminKeys) };',
      to: 'presentKeys: without(r.presentKeys) };',
      expect: [['O-REPLAY', 'field=state']] },
    { name: 'hook route drops the threshold',
      needle: 'const swept = vtSweep(theta, post, departed);', to: 'const swept = vtSweep(vtTheta, post, departed);',
      expect: [['O-FOUNDING-ONLY', 'NAMED-THRESHOLD-REACHED']] },
    { name: 'vote route drops the threshold',
      needle: 'const det = vtApply(view, s.votes, signer, ev, theta);', to: 'const det = vtApply(view, s.votes, signer, ev);',
      expect: [['O-FOUNDING-ONLY', 'NAMED-THRESHOLD-REACHED']] },
    { name: 'verdict ignores the threshold value',
      needle: 'const required = theta(vtFranchiseSize(view));',
      to: 'const required = Math.floor((vtFranchiseSize(view) + 1) / 2);',
      expect: [['O-REPLAY', 'CONFORMANCE MISMATCH'], ['O-CONTROLS.2', 'PASS']] },
  ];
  let bad = 0;
  const t0 = performance.now();
  const production = await runAll(await import(pathToFileURL(CORE_PATH).href), source, work);
  if (!production.every(r => r.ok)) { console.error('SELFTEST RED: la produzione non torna GREEN'); return 1; }
  for (const m of mutants) {
    const src = edited(source, m.needle, m.to, m.name);
    const rows = await runAll(await loadSource(work, src), src, work);
    for (const [id, why] of m.expect) {
      const r = rows.find(x => x.id === id);
      const ok = r && !r.ok && r.text.includes(why);
      console.log(`${ok ? 'CONTROL-RED' : 'CONTROL-NOT-RED'} ${m.name} -> ${id} (${r ? r.text.slice(0, 110) : 'riga assente'})`);
      if (!ok) bad++;
    }
  }
  const ms = performance.now() - t0;
  if (ms > BUDGET_MS) { console.error(`SELFTEST RED: ${Math.round(ms)} ms oltre il budget ${BUDGET_MS} ms`); bad++; }
  console.log(bad ? `SELFTEST RED: ${bad} controlli non rossi` :
    `selftest GREEN: ${mutants.length} mutanti RED per il motivo atteso; produzione GREEN; ${Math.round(ms)} ms`);
  return bad ? 1 : 0;
}

if (process.argv[1] && pathToFileURL(process.argv[1]).href === import.meta.url) {
  const work = mkdtempSync(join(tmpdir(), 'rg-vote-oracle-'));
  let code = 1;
  try {
    const source = readFileSync(CORE_PATH, 'utf8');
    if (process.argv.includes('--selftest')) code = await selftest(work, source);
    else {
      const t0 = performance.now();
      const core = await import(pathToFileURL(CORE_PATH).href);
      const rows = await runAll(core, source, work);
      const ok = report(rows, performance.now() - t0);
      console.log(ok ? `GREEN: ${rows.length} righe, riproduzione del corpus voto` : 'RED: righe fallite');
      code = ok ? 0 : 1;
    }
  } finally { rmQuiet(work); }
  process.exit(code);
}
