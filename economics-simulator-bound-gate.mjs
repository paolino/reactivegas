#!/usr/bin/env node
/*
 * economics-simulator-bound-gate.mjs — what the page shows of #76's bound
 * questions and live authorizations, #118's direct membership actions and #81's
 * refund path.
 *
 * Every row is judged on the real page, driven through its own controls in
 * headless Chromium (the browser client is the teaching gate's), and every
 * displayed value is compared with the core state the page holds at that
 * moment (window.RG.state): the expected value is read from the producer at
 * run time, never typed here. A row whose journey cannot reach its control is
 * RED naming the missing control; a row that checked nothing is RED.
 *
 *   S5B-BOUND-SHOWN     each open question shows what it is bound to (a
 *                       purchase's permission, or a quota) and its proposer; a
 *                       question opened without a target shows none
 *   S5B-LIVE-SHOWN      the live authorizations shown are exactly the core's,
 *                       each with verdict and target; spending one removes it
 *                       in the same step; an unbound closure adds none
 *   S5B-DIRECT          a membership change is one action with no approval
 *                       step; a member leaves without a role; only a
 *                       responsabile is offered the signature for another; the
 *                       only responsabile is offered neither exit nor
 *                       revocation
 *   S5B-PROPOSAL        what an approval did is read from the proposal list: a
 *                       proposal that fell without effect is not called open,
 *                       and one that a departure brings into effect is not
 *                       told as an approval's doing
 *   S5B-STALL-CURE      a responsabile removed while holding cash leaves the
 *                       comune below zero: a withdrawal is refused, a
 *                       donation is taken from the page, the same withdrawal
 *                       is then accepted
 *   S5B-L7-RENOUNCE     the proposer renounces a question bound to a purchase
 *                       holding pledges: closed negative and shown as no
 *                       decision, the deny refused; asked again and voted
 *                       down, the deny refunds every pledger
 *   S5B-L7-DEPART       the same after the proposer's departure, whether or
 *                       not the proposer is the purchase's referente
 *   S5B-REACH           each story above ran from the page's controls or from
 *                       a committed scenario the page loads
 *   S5B-FIDELITY        no shown value differs from the core state
 *
 * Usage:
 *   node economics-simulator-bound-gate.mjs [--html PATH]   production run
 *   node economics-simulator-bound-gate.mjs --selftest      controls that the
 *                                                           rows can fail
 */

import { mkdtempSync, readFileSync, readdirSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { tmpdir } from 'node:os';
import { Browser, findChromium, sleep, rmQuiet } from './economics-simulator-teaching-gate.mjs';

const REPO = dirname(fileURLToPath(import.meta.url));
const argVal = flag => {
  const i = process.argv.indexOf(flag);
  return i >= 0 && process.argv[i + 1] ? process.argv[i + 1] : null;
};
const HTML = argVal('--html') || join(REPO, 'economics-simulator.html');
const SCENARIOS = join(REPO, 'economics-simulator-scenarios');

/* --- injected helpers: real clicks, as the other gates do ------------------ */

const HELPERS = `
window.__rgClick = async sel => {
  const el = document.querySelector(sel);
  if (!el) throw new Error('controllo mancante: ' + sel);
  if (el.disabled) throw new Error('controllo disabilitato: ' + sel);
  const r = el.getBoundingClientRect();
  el.dispatchEvent(new MouseEvent('click', { bubbles: true,
    clientX: r.x + r.width / 2, clientY: r.y + r.height / 2 }));
  await new Promise(x => setTimeout(x, 70));
};
window.__rgHome = async () => {
  const el = document.querySelector('#crumbs [data-crumb="0"]');
  if (el && !el.disabled) await __rgClick('#crumbs [data-crumb="0"]');
};
window.__rgAmount = async v => {
  const n = document.getElementById('am-n');
  if (!n) throw new Error('controllo mancante: importo');
  n.value = String(v);
  n.dispatchEvent(new Event('input', { bubbles: true }));
  await __rgClick('#am-ok');
};
window.__rgAddNamed = async name => {
  await __rgClick('#gtasks [data-task="admitMember"]');
  const n = document.getElementById('un-n');
  if (!n) throw new Error('controllo mancante: nome');
  n.value = name;
  n.dispatchEvent(new Event('input', { bubbles: true }));
  await __rgClick('#un-ok');
  await __rgClick('#pop .chip[data-id="anna"]');
};
'helpers-ok';
`;

const C = sel => `await __rgClick(${JSON.stringify(sel)});`;
const CHIP = id => C(`#pop .chip[data-id="${id}"]`);
const HOME = 'await __rgHome();';
const DEPOSIT = (cassiere, user, v) =>
  C(`[data-key="member:${cassiere}"]`) + C('[data-hat="cassiere"]') +
  C('#hat-cassiere [data-task="deposit"]') + CHIP(user) + `await __rgAmount(${v});` + HOME;
/* the only open proposal, approved by one responsabile */
const APPROVE = approver =>
  C('#gtasks [data-task="approve"]') + C('#pop .chip[data-id]') + CHIP(approver);
/* a role is proposed and then approved: by the proposer when they are alone */
const ELECT = (target, signer, approver = signer) =>
  C('#gtasks [data-task="elect"]') + CHIP(target) + CHIP(signer) + APPROVE(approver);
const PLEDGE = (c, user, v) =>
  C(`[data-key="pile:${c}"]`) + C('#view [data-task="pledge"]') + CHIP(user) + CHIP(user) +
  `await __rgAmount(${v});` + HOME;

/* the shared fixture: two responsabili (anna, bruno), two other members with
   funds, one purchase (Olio, referente bruno) holding an accepted pledge of
   carla (30) and a pending one of dora (20) */
const FIXTURE =
  `await __rgAddNamed('Bruno');` + ELECT('bruno', 'anna') +
  `await __rgAddNamed('Carla');` + `await __rgAddNamed('Dora');` +
  DEPOSIT('anna', 'carla', 100) + DEPOSIT('anna', 'dora', 100) +
  C('[data-key="cassa:bruno"]') + C('[data-hat="cassiere"]') +
  C('#hat-cassiere [data-task="openPurchase"]') + C('#pop [data-l="Olio"]') + HOME +
  PLEDGE(1, 'carla', 30) +
  C('[data-key="pile:1"]') + C('#refpanel [data-act="accept"][data-u="carla"]') + HOME +
  PLEDGE(1, 'dora', 20);
const OPEN_BOUND = proposer =>
  C('[data-key="pile:1"]') + C('#view [data-kgpropose]') + CHIP(proposer);

/* --- observation: the core state and what the page shows of it ------------- */

const OBSERVE = `(() => {
  const st = RG.state;
  const txt = el => el.textContent.replace(/\\s+/g, ' ').trim();
  const lastEntry = document.querySelector('#log .entry');
  return JSON.stringify({
    conti: st.conti,
    collections: st.collections.map(c => ({ id: c.id, referente: c.referente,
      accepted: c.accepted, pending: c.pending })),
    open: st.votes.openQuestions.map(([qid, q]) => ({ qid, proposer: q.proposer })),
    closed: st.votes.closed.map(r => ({ qid: r.questionId, verdict: r.verdict, cause: r.cause })),
    bindings: st.bindings, live: st.live,
    members: RG.bg.members,
    admins: RG.bg.adminKeys,
    questions: [...document.querySelectorAll('[data-qid]')].map(el => ({
      qid: el.dataset.qid, inGov: !!el.closest('#govcard'),
      bind: el.querySelector('.qbind') ? txt(el.querySelector('.qbind')) : null,
      prop: el.querySelector('.qprop') ? txt(el.querySelector('.qprop')) : null,
      renounce: [...el.querySelectorAll('[data-kgrenounce]')].map(b => b.dataset.kgsigner) })),
    lives: [...document.querySelectorAll('#govcard .liveauth')].map(txt),
    approvalControls: document.querySelectorAll('[data-bgapprove]').length,
    proposals: RG.bg.proposals.length,
    toast: (() => { const t = [...document.querySelectorAll('.toast')].pop();
      return t ? txt(t) : ''; })(),
    revokeOff: (() => { const b = document.querySelector('#gtasks [data-task="revoke"]');
      return !!b && (b.disabled || b.classList.contains('off')); })(),
    govText: document.getElementById('govcard') ? txt(document.getElementById('govcard')) : '',
    last: lastEntry ? { rej: lastEntry.classList.contains('rej'), text: txt(lastEntry) } : null,
    shownConti: Object.fromEntries(RG.bg.members.map(k => {
      const el = document.querySelector('[data-key="conto:' + k + '"]');
      const m = el && txt(el).match(/(-?\\d+)\\s*€/);
      return [k, m ? Number(m[1]) : null];
    })),
    nm: Object.fromEntries(RG.bg.members.map(k => [k, nm(k)])),
    lbl: Object.fromEntries(st.collections.map(c => [c.id, lbl(c.id)])),
  });
})()`;

/* --- rows ------------------------------------------------------------------ */

const ROWS = ['S5B-BOUND-SHOWN', 'S5B-LIVE-SHOWN', 'S5B-DIRECT', 'S5B-PROPOSAL', 'S5B-STALL-CURE', 'S5B-L7-RENOUNCE',
  'S5B-L7-DEPART', 'S5B-REACH', 'S5B-FIDELITY'];

function newLedger() {
  const reds = new Map(ROWS.map(r => [r, []]));
  const checks = new Map(ROWS.map(r => [r, 0]));
  return {
    reds, checks,
    ok(rows, cond, why) {
      for (const row of [].concat(rows)) {
        checks.set(row, checks.get(row) + 1);
        if (!cond) reds.get(row).push(why);
      }
    },
  };
}

const parse = raw => JSON.parse(raw);
const targetWords = (t, snap) => 'permission' in t
  ? ['permesso', `«${snap.lbl[t.permission.c]}»`]
  : ['quota', String(t.backdonation.w)];
const tkey = t => 'permission' in t ? `permission:${t.permission.c}` : `backdonation:${t.backdonation.w}`;
const verdictWord = v => v === 'positive' ? 'positiva' : 'negativa';

/* every open question is shown with what the core binds it to (or nothing),
   and its proposer */
function checkQuestions(L, snap, where) {
  const bound = new Map(snap.bindings.map(([q, t]) => [q, t]));
  L.ok('S5B-BOUND-SHOWN', snap.open.length > 0, `${where}: nessuna domanda aperta da giudicare`);
  for (const q of snap.open) {
    const shown = snap.questions.filter(x => x.qid === q.qid);
    L.ok('S5B-BOUND-SHOWN', shown.length > 0, `${where}: «${q.qid}» aperta ma non mostrata`);
    for (const x of shown) {
      const t = bound.get(q.qid);
      if (t) {
        const words = targetWords(t, snap);
        L.ok(['S5B-BOUND-SHOWN', 'S5B-FIDELITY'], x.bind !== null && words.every(w => x.bind.includes(w)),
          `${where}: «${q.qid}» è legata a ${tkey(t)} ma la pagina mostra «${x.bind}» (attese: ${words.join(' + ')})`);
      } else {
        L.ok(['S5B-BOUND-SHOWN', 'S5B-FIDELITY'], x.bind === null,
          `${where}: «${q.qid}» non ha un bersaglio ma la pagina mostra «${x.bind}»`);
      }
      L.ok('S5B-BOUND-SHOWN', x.prop !== null && x.prop.includes(snap.nm[q.proposer]),
        `${where}: «${q.qid}» non mostra chi l'ha aperta (${snap.nm[q.proposer]}): «${x.prop}»`);
    }
  }
  for (const [qid] of bound)
    L.ok('S5B-FIDELITY', snap.open.some(q => q.qid === qid),
      `${where}: legame di «${qid}» nello stato ma la domanda non è aperta`);
}

/* the authorizations shown are the core's, in order, with verdict and target */
/* the balances the page shows are the core's */
function checkConti(L, snap, row, where) {
  for (const k of snap.members) {
    const v = (snap.conti.find(([u]) => u === k) || [null, 0])[1];
    L.ok([row, 'S5B-FIDELITY'], snap.shownConti[k] === v,
      `${where}: conto di ${k} mostrato ${snap.shownConti[k]}, nello stato ${v}`);
  }
}

function checkLive(L, snap, where, extra) {
  const rows = ['S5B-LIVE-SHOWN', 'S5B-FIDELITY', ...(extra || [])];
  L.ok(rows, snap.lives.length === snap.live.length,
    `${where}: autorizzazioni vive nello stato ${snap.live.length}, mostrate ${snap.lives.length}`);
  snap.live.forEach((a, i) => {
    const shown = snap.lives[i] || '';
    const words = [verdictWord(a.verdict), ...targetWords(a.target, snap)];
    L.ok(rows, words.every(w => shown.includes(w)),
      `${where}: autorizzazione ${a.verdict} ${tkey(a.target)} mostrata come «${shown}» (attese: ${words.join(' + ')})`);
  });
}

function checkClosure(L, snap, qid, cause, word, row, where) {
  const r = snap.closed.find(x => x.qid === qid);
  L.ok(row, !!r && r.verdict === 'negative' && r.cause === cause,
    `${where}: lo stato non ha «${qid}» chiusa negativa con causa ${cause}: ${JSON.stringify(r)}`);
  // the cause shown beside this closure, so that the word is not borrowed from the rules
  const shown = (snap.govText.split(`«${qid}» — NEGATIVA (`)[1] || '').split(')')[0];
  L.ok([row, 'S5B-FIDELITY'], shown.includes(word),
    `${where}: la chiusura negativa «${qid}» (${cause}) non è mostrata con «${word}»`);
}

/* the purchase's own card says why its question closed, from the record: one
   taken back, or whose asker went, decided nothing. The denial stays off, and
   the question can be asked again */
async function cardClosure(L, ev, row, where, word) {
  const seen = parse(await ev(`(async () => { ${HOME} ${C('[data-key="pile:1"]')}
    const deny = document.querySelector('#view [data-task="denyPermission"]');
    const seen = { text: document.getElementById('view').textContent.replace(/\\s+/g, ' '),
      denyOff: deny.disabled || deny.classList.contains('off'),
      again: !!document.querySelector('#view [data-kgpropose]') };
    ${HOME} return JSON.stringify(seen); })()`));
  const told = (seen.text.split('— CHIUSA SENZA DECISIONE')[1] || '').split('nessuno ha votato no')[0];
  L.ok([row, 'S5B-FIDELITY'], told.includes(word) && !told.includes('dissenso'),
    `${where}: la scheda dell'acquisto spiega la chiusura con «${told.trim().slice(0, 90)}», attesa «${word}»`);
  L.ok(row, seen.denyOff, `${where}: il diniego è offerto senza un no votato`);
  L.ok(row, seen.again, `${where}: la domanda non si può rifare`);
  // and the core itself refuses it, with the page out of the way
  const forced = parse(await ev(`JSON.stringify(appFold(curView(), RG.state, 'anna', { denyPermission: { c: 1 } }))`));
  L.ok(row, forced.ok === false, `${where}: la macchina applica un diniego che nessuno ha votato`);
}

/* asked again and voted down: only then is there a no to spend */
async function askAgainAndVoteNo(L, ev, row, where, signer) {
  const again = 'permesso:1:2';
  if (!await drive(L, row, `${where}: la domanda rifatta`, ev, HOME + OPEN_BOUND(signer) +
    C(`#view [data-kgcast="${again}"][data-kgsigner="${signer}"][data-kgballot="dissent"]`))) return false;
  const voted = parse(await ev(`(async () => { ${HOME} return ${OBSERVE}; })()`));
  checkClosure(L, voted, again, 'tally', 'soglia', row, `${where}: il no votato`);
  checkLive(L, voted, `${where}: il no votato`, [row]);
  return true;
}

/* one click further than the card: the denial's label and its confirmation
   give the recorded cause and cite what closed the question that is spent */
async function denialConfirm(L, ev, row, where, word, claim) {
  const seen = parse(await ev(`(async () => { ${HOME} ${C('[data-key="pile:1"]')}
    const label = document.querySelector('#view [data-task="denyPermission"]').textContent;
    ${C('#view [data-task="denyPermission"]')}
    const box = document.getElementById('pop');
    const seen = { label, text: box.textContent.replace(/\\s+/g, ' '),
      claims: [...box.querySelectorAll('[data-claims]')].flatMap(b => b.dataset.claims.split(',')) };
    ${C('#pop .xbtn2')} ${HOME} return JSON.stringify(seen); })()`));
  const said = (seen.label + ' ' + seen.text).toLowerCase();
  L.ok([row, 'S5B-FIDELITY'], seen.text.includes(word) && !said.includes('dissenso'),
    `${where}: etichetta «${seen.label.trim()}», conferma «${seen.text.trim().slice(0, 120)}», attesa la causa «${word}»`);
  L.ok([row, 'S5B-FIDELITY'], seen.claims.includes(claim) && !seen.claims.includes('vote-renounce'),
    `${where}: la conferma cita ${seen.claims}, attesa ${claim} e non la rinuncia`);
}

/* spend the negative authorization on c through the page, then judge the
   refund against the balances read before the step */
async function denyAndCheck(L, ev, row, where, expectLiveGone) {
  const pre = parse(await ev(OBSERVE));
  const col = pre.collections.find(c => c.id === 1);
  const pledged = new Map();
  if (col) for (const p of [...col.accepted, ...col.pending])
    pledged.set(p.user, (pledged.get(p.user) || 0) + p.amount);
  L.ok(row, pledged.size > 0, `${where}: l'acquisto non tiene impegni da rimborsare`);
  await ev(`(async () => { ${HOME} ${C('[data-key="pile:1"]')} ${C('#view [data-task="denyPermission"]')}
    ${C('#ext-apply')} ${HOME} return 'denied'; })()`);
  const post = parse(await ev(OBSERVE));
  const bal = (s, u) => (s.conti.find(([k]) => k === u) || [null, 0])[1];
  for (const [u, v] of pledged)
    L.ok(row, bal(post, u) === bal(pre, u) + v,
      `${where}: conto di ${u} ${bal(pre, u)} → ${bal(post, u)}, atteso +${v}`);
  L.ok(row, !post.collections.some(c => c.id === 1), `${where}: l'acquisto 1 esiste ancora`);
  L.ok(row, !post.live.some(a => 'permission' in a.target && a.target.permission.c === 1),
    `${where}: un'autorizzazione per l'acquisto 1 sopravvive al diniego`);
  checkLive(L, post, `${where} dopo il diniego`, [row]);
  checkConti(L, post, row, `${where} dopo il diniego`);
  if (expectLiveGone) L.ok(['S5B-LIVE-SHOWN', row], pre.lives.length > post.lives.length,
    `${where}: spendere l'autorizzazione non l'ha tolta dalla pagina (${pre.lives.length} → ${post.lives.length})`);
}

async function freshPage(b, url) {
  const s = await b.page(url, 1280, 900);
  await b.eval(s, `localStorage.clear(); 'cleared'`);
  await b.send('Page.navigate', { url }, s);
  await sleep(900);
  await b.eval(s, HELPERS);
  return s;
}

/* a journey step that cannot reach its control is a RED row, never a throw */
async function drive(L, row, what, ev, body) {
  try { await ev(`(async () => { ${body} return 'ok'; })()`); return true; }
  catch (e) {
    L.ok('S5B-REACH', false, `${what}: ${e.message.split('\n')[0]}`);
    L.ok(row, false, `${what}: storia non raggiungibile — ${e.message.split('\n')[0]}`);
    return false;
  }
}

/* --- journeys -------------------------------------------------------------- */

/* the committed scenario that carries a quota-bound question and an unbound
   one, discovered from the scenario files, loaded through the page */
function discoverScenario() {
  for (const f of readdirSync(SCENARIOS).filter(x => x.endsWith('.json')).sort()) {
    const sc = JSON.parse(readFileSync(join(SCENARIOS, f), 'utf8'));
    const apps = sc.wrap.steps.map(s => s.event.app).filter(Boolean);
    const quota = apps.some(a => a.openBound && 'backdonation' in a.openBound.target);
    const plain = apps.some(a => a.openQuestion);
    if (quota && plain) return { file: f, wrap: sc.wrap };
  }
  return null;
}

async function scenarioJourney(L, b, url) {
  const sc = discoverScenario();
  L.ok('S5B-REACH', !!sc, 'nessuno scenario committato apre una domanda legata a una quota e una libera');
  if (!sc) return;
  const s = await freshPage(b, url);
  const ev = e => b.eval(s, e);
  await ev(`importText(${JSON.stringify(JSON.stringify(sc.wrap))}); presSet(pres.n.env.steps.length); 'loaded'`);
  await sleep(300);
  const snap = parse(await ev(OBSERVE));
  const hasQuota = snap.bindings.some(([, t]) => 'backdonation' in t);
  const hasPlain = snap.open.some(q => !snap.bindings.some(([id]) => id === q.qid));
  L.ok('S5B-REACH', hasQuota && hasPlain,
    `${sc.file}: caricato, lo stato non ha insieme una domanda aperta legata a una quota e una libera`);
  checkQuestions(L, snap, `scenario ${sc.file}`);
  checkLive(L, snap, `scenario ${sc.file}`);
  L.ok('S5B-LIVE-SHOWN', snap.live.length > 0,
    `${sc.file}: nessuna autorizzazione viva da mostrare nello scenario`);
  L.ok('S5B-LIVE-SHOWN', snap.closed.some(r => !snap.live.some(a => a.questionId === r.qid)),
    `${sc.file}: nessuna chiusura senza autorizzazione (domanda libera chiusa)`);
}

async function renounceJourney(L, b, url) {
  const s = await freshPage(b, url);
  const ev = e => b.eval(s, e);
  if (!await drive(L, 'S5B-L7-RENOUNCE', 'preparazione', ev, FIXTURE)) return;
  if (!await drive(L, 'S5B-L7-RENOUNCE', 'apertura della domanda legata', ev, OPEN_BOUND('anna'))) return;
  const opened = parse(await ev(OBSERVE));
  checkQuestions(L, opened, 'domanda sul permesso aperta');
  L.ok('S5B-BOUND-SHOWN', opened.bindings.length === 1 &&
    opened.questions.some(x => x.bind && x.bind.includes('«Olio»')),
    'la domanda sul permesso di «Olio» non mostra «Olio» come bersaglio');
  const mine = opened.questions.flatMap(x => x.renounce);
  L.ok('S5B-L7-RENOUNCE', mine.length > 0 && mine.every(k => k === 'anna'),
    `la rinuncia è offerta a ${JSON.stringify(mine)}, non solo a chi ha proposto (anna)`);
  if (!await drive(L, 'S5B-L7-RENOUNCE', 'rinuncia di chi ha proposto', ev,
    C('[data-kgrenounce="permesso:1"][data-kgsigner="anna"]'))) return;
  const closed = parse(await ev(`(async () => { ${HOME} return ${OBSERVE}; })()`));
  checkClosure(L, closed, 'permesso:1', 'renounced', 'rinuncia', 'S5B-L7-RENOUNCE', 'dopo la rinuncia');
  L.ok('S5B-L7-RENOUNCE', closed.live.length === 1 && closed.live[0].verdict === 'negative' &&
    'permission' in closed.live[0].target && closed.live[0].target.permission.c === 1,
    `dopo la rinuncia manca l'autorizzazione negativa per l'acquisto 1: ${JSON.stringify(closed.live)}`);
  checkLive(L, closed, 'dopo la rinuncia', ['S5B-L7-RENOUNCE']);
  await cardClosure(L, ev, 'S5B-L7-RENOUNCE', 'dopo la rinuncia', 'ha rinunciato');
  if (!await askAgainAndVoteNo(L, ev, 'S5B-L7-RENOUNCE', 'dopo la rinuncia', 'anna')) return;
  await denialConfirm(L, ev, 'S5B-L7-RENOUNCE', 'conferma dopo il voto', 'i no hanno raggiunto la soglia', 'vote-verdict');
  await denyAndCheck(L, ev, 'S5B-L7-RENOUNCE', 'diniego dopo il voto', true);
  const end = parse(await ev(OBSERVE));
  L.ok('S5B-REACH', end.closed.some(r => r.cause === 'renounced') && end.collections.length === 0,
    'la storia della rinuncia non è arrivata fino al rimborso con i controlli della pagina');
}

async function departJourney(L, b, url, proposer, row, label) {
  const s = await freshPage(b, url);
  const ev = e => b.eval(s, e);
  if (!await drive(L, row, `${label}: preparazione`, ev, FIXTURE)) return;
  if (!await drive(L, row, `${label}: apertura della domanda legata`, ev, OPEN_BOUND(proposer))) return;
  const other = proposer === 'anna' ? 'bruno' : 'anna';
  // the proposer goes in one action: removed by the other responsabile when
  // not the referente, leaving by their own signature when they are
  const signer = proposer === 'bruno' ? proposer : other;
  if (!await drive(L, row, `${label}: uscita`, ev,
    HOME + C('#gtasks [data-task="departure"]') + CHIP(proposer) + CHIP(signer) +
    // removing the other of two responsabili needs their own approval
    (signer === proposer ? '' : APPROVE(proposer)))) return;
  const after = parse(await ev(OBSERVE));
  L.ok(row, !after.members.includes(proposer), `${label}: ${proposer} è ancora nel gruppo dopo la decisione`);
  checkClosure(L, after, 'permesso:1', 'proposerDeparted', 'uscita', row, `${label}: dopo l'uscita`);
  checkLive(L, after, `${label}: dopo l'uscita`, [row]);
  const refIsProposer = after.collections.length === 0;
  if (proposer === 'bruno') {
    // the referente left: refunded inside the departure step; nothing outlives the purchase
    L.ok(row, refIsProposer, `${label}: l'acquisto del referente uscito esiste ancora`);
    L.ok(row, after.live.length === 0, `${label}: un'autorizzazione sopravvive all'acquisto: ${JSON.stringify(after.live)}`);
    const bal = u => (after.conti.find(([k]) => k === u) || [null, 0])[1];
    L.ok(row, bal('carla') === 100 && bal('dora') === 100,
      `${label}: rimborsi nello stesso passo: carla ${bal('carla')}, dora ${bal('dora')}, attesi 100 e 100`);
  } else {
    L.ok(row, !refIsProposer, `${label}: l'acquisto è sparito pur con il referente ancora nel gruppo`);
    L.ok(row, after.live.length === 1 && after.live[0].verdict === 'negative',
      `${label}: manca l'autorizzazione negativa per l'acquisto 1: ${JSON.stringify(after.live)}`);
    await cardClosure(L, ev, row, `${label}: dopo l'uscita`, 'è uscito');
    if (!await askAgainAndVoteNo(L, ev, row, `${label}: dopo l'uscita`, other)) return;
    await denialConfirm(L, ev, row, `${label}: conferma dopo il voto`, 'i no hanno raggiunto la soglia', 'vote-verdict');
    await denyAndCheck(L, ev, row, `${label}: diniego dopo il voto`, true);
  }
  const end = parse(await ev(OBSERVE));
  L.ok('S5B-REACH', end.closed.some(r => r.cause === 'proposerDeparted') && end.collections.length === 0,
    `${label}: la storia dell'uscita non è arrivata fino al rimborso con i controlli della pagina`);
}

/* a spent positive authorization leaves the display in the same step */
async function grantJourney(L, b, url) {
  const s = await freshPage(b, url);
  const ev = e => b.eval(s, e);
  if (!await drive(L, 'S5B-LIVE-SHOWN', 'preparazione del permesso', ev, FIXTURE + OPEN_BOUND('anna') +
    C('#view [data-kgcast="permesso:1"][data-kgsigner="anna"][data-kgballot="assent"]'))) return;
  const live = parse(await ev(`(async () => { ${HOME} return ${OBSERVE}; })()`));
  L.ok('S5B-LIVE-SHOWN', live.live.length === 1 && live.live[0].verdict === 'positive',
    `dopo il sì manca l'autorizzazione positiva: ${JSON.stringify(live.live)}`);
  checkLive(L, live, 'dopo il sì');
  if (!await drive(L, 'S5B-LIVE-SHOWN', 'spesa del permesso', ev,
    C('[data-key="pile:1"]') + C('#view [data-task="grantPermission"]') + C('#ext-apply') + HOME)) return;
  const spent = parse(await ev(OBSERVE));
  L.ok('S5B-LIVE-SHOWN', spent.live.length === 0 && spent.lives.length === 0,
    `spesa l'autorizzazione resta mostrata: stato ${spent.live.length}, pagina ${spent.lives.length}`);
}

/* #118: membership is one action each, admitted by the roster rules */
const CHIPS = `JSON.stringify([...document.querySelectorAll('#pop .chips .chip')]
  .map(b => ({ text: b.textContent.replace(/\\s+/g, ' ').trim(), off: b.disabled })))`;

async function directJourney(L, b, url) {
  const s = await freshPage(b, url);
  const ev = e => b.eval(s, e);
  const row = 'S5B-DIRECT';
  const chips = async (what, body) => parse(await ev(
    `(async () => { ${body} const seen = ${CHIPS}; await __rgClick('#pop .xbtn2'); return seen; })()`));
  const off = (list, name) => list.some(c => c.text.includes(name) && c.off);
  const offered = (list, name) => list.some(c => c.text.includes(name) && !c.off);
  const observe = async () => parse(await ev(OBSERVE));
  const applied = (snap, what) => L.ok(row, snap.approvalControls === 0 && snap.last && !snap.last.rej,
    `${what}: non è un atto solo: controlli di assenso ${snap.approvalControls}, «${snap.last && snap.last.text}»`);

  if (!await drive(L, row, 'preparazione', ev, `await __rgAddNamed('Bruno');`)) return;
  const solo = await observe();
  L.ok(row, solo.revokeOff, 'con un solo responsabile la revoca è offerta');
  const exit = await chips('uscita', C('#gtasks [data-task="departure"]'));
  L.ok(row, off(exit, 'Anna') && offered(exit, 'Bruno'),
    `con un solo responsabile la sua uscita è offerta: ${JSON.stringify(exit)}`);

  if (!await drive(L, row, 'nomina', ev, ELECT('bruno', 'anna') + `await __rgAddNamed('Carla');`)) return;
  const named = await observe();
  applied(named, 'nomina');
  L.ok(row, named.admins.includes('bruno'), `la nomina non ha effetto nello stesso passo: ${named.admins}`);
  const signers = await chips('firma per un altro',
    C('#gtasks [data-task="departure"]') + CHIP('anna'));
  L.ok(row, off(signers, 'Carla') && offered(signers, 'Anna') && offered(signers, 'Bruno'),
    `chi può firmare l'uscita di Anna non è chi può farlo: ${JSON.stringify(signers)}`);

  if (!await drive(L, row, 'uscita senza ruolo', ev,
    C('#gtasks [data-task="departure"]') + CHIP('carla') + CHIP('carla'))) return;
  const left = await observe();
  applied(left, 'uscita');
  L.ok(row, !left.members.includes('carla'), 'chi esce con la propria firma è ancora nel gruppo');

  if (!await drive(L, row, 'revoca', ev,
    C('#gtasks [data-task="revoke"]') + CHIP('bruno') + CHIP('anna') + APPROVE('bruno'))) return;
  const revoked = await observe();
  applied(revoked, 'revoca');
  L.ok(row, !revoked.admins.includes('bruno') && revoked.members.includes('bruno'),
    `la revoca non ha effetto nello stesso passo: ${revoked.admins} / ${revoked.members}`);
  L.ok('S5B-REACH', !revoked.members.includes('carla') && !revoked.admins.includes('bruno'),
    'la storia degli atti sul gruppo non è arrivata in fondo con i controlli della pagina');
}

const DEPART = (target, signer) =>
  HOME + C('#gtasks [data-task="departure"]') + CHIP(target) + CHIP(signer);

/* the one approval is given after its subject has already left */
async function fallenJourney(L, b, url) {
  const s = await freshPage(b, url);
  const ev = e => b.eval(s, e);
  const row = 'S5B-PROPOSAL';
  if (!await drive(L, row, 'proposta su chi poi esce', ev,
    `await __rgAddNamed('Bruno');` + DEPART('bruno', 'anna') + DEPART('bruno', 'bruno'))) return;
  const waiting = parse(await ev(OBSERVE));
  L.ok(row, waiting.proposals === 1 && !waiting.members.includes('bruno'),
    `la proposta non aspetta dopo l'uscita: ${waiting.proposals} proposte, ${waiting.members}`);
  if (!await drive(L, row, 'approvazione tardiva', ev, APPROVE('anna'))) return;
  const after = parse(await ev(OBSERVE));
  L.ok(row, after.proposals === 0, `la proposta resta in elenco: ${after.proposals}`);
  for (const [what, text] of [['la storia', after.last && after.last.text], ['il riquadro', after.toast]])
    L.ok([row, 'S5B-FIDELITY'], !!text && !text.includes('resta aperta') && text.includes('non è più nel gruppo'),
      `${what} di una proposta caduta dice «${text}»`);
  L.ok('S5B-REACH', after.proposals === 0, 'la proposta caduta non è stata raggiunta con i controlli della pagina');
}

/* three responsabili; a departure lowers the number needed and the proposal
   passes without any approval in that step */
async function enactedByDepartureJourney(L, b, url) {
  const s = await freshPage(b, url);
  const ev = e => b.eval(s, e);
  const row = 'S5B-PROPOSAL';
  if (!await drive(L, row, 'tre responsabili e una proposta', ev,
    `await __rgAddNamed('Bruno'); await __rgAddNamed('Carlo'); await __rgAddNamed('Dora');` +
    ELECT('bruno', 'anna') + ELECT('carlo', 'anna', 'bruno') + DEPOSIT('anna', 'dora', 19) +
    DEPART('dora', 'anna') + APPROVE('bruno'))) return;
  const open = parse(await ev(OBSERVE));
  L.ok([row, 'S5B-FIDELITY'], open.proposals === 1 && open.members.includes('dora') &&
    !!open.last && open.last.text.includes('resta aperta'),
    `con un'approvazione di due la proposta non è detta aperta: ${open.proposals}, «${open.last && open.last.text}»`);
  L.ok(row, open.govText.includes('chi propone resta nel conto'),
    'la scheda del gruppo non dice che chi propone resta nel conto dei responsabili');
  if (!await drive(L, row, 'uscita di un responsabile', ev, DEPART('carlo', 'carlo'))) return;
  const after = parse(await ev(OBSERVE));
  const comune = (after.conti.find(([k]) => k === 'comune') || [null, 0])[1];
  L.ok(row, after.proposals === 0 && !after.members.includes('dora') && comune === 19,
    `l'uscita di Carlo non ha fatto passare la proposta: ${after.members}, comune ${comune}`);
  L.ok([row, 'S5B-FIDELITY'], after.govText.includes('anche con un’uscita') &&
    !after.govText.includes('nel passo dell’approvazione'),
    'la scheda del gruppo lega gli effetti di una proposta alla sola approvazione');
  L.ok('S5B-REACH', !after.members.includes('dora'), 'la proposta non è passata con l\'uscita');
}

/* a negative common fund stops a withdrawal until a donation cures it */
async function stallJourney(L, b, url) {
  const s = await freshPage(b, url);
  const ev = e => b.eval(s, e);
  const row = 'S5B-STALL-CURE';
  const state = async () => parse(await ev(`JSON.stringify({ conti: RG.state.conti,
    last: (() => { const e = document.querySelector('#log .entry'); return e && !e.classList.contains('rej'); })() })`));
  const bal = (snap, k) => (snap.conti.find(([u]) => u === k) || [null, 0])[1];
  const offered = async () => parse(await ev(`(async () => { ${HOME} ${C('[data-key="member:carla"]')}
    const b = document.querySelector('#hat-member [data-task="withdraw"]');
    const seen = { off: b.classList.contains('off'), text: b.textContent.replace(/\\s+/g, ' ').trim() };
    ${HOME} return JSON.stringify(seen); })()`));
  if (!await drive(L, row, 'preparazione', ev,
    `await __rgAddNamed('Bruno'); await __rgAddNamed('Carla');` + ELECT('bruno', 'anna') +
    DEPOSIT('bruno', 'carla', 30) + DEPOSIT('anna', 'carla', 30) +
    C('#gtasks [data-task="departure"]') + CHIP('bruno') + CHIP('anna') + APPROVE('bruno'))) return;
  const under = await state();
  L.ok(row, bal(under, 'comune') === -30, `il comune dopo l'uscita è ${bal(under, 'comune')}, atteso -30`);
  const refused = await offered();
  L.ok(row, refused.off && refused.text.includes('STALL'),
    `con il comune sotto zero il prelievo è offerto: ${JSON.stringify(refused)}`);
  if (!await drive(L, row, 'donazione', ev,
    HOME + C('#gtasks [data-task="donate"]') + CHIP('carla') + 'await __rgAmount(30);')) return;
  const cured = await state();
  L.ok(row, cured.last && bal(cured, 'comune') === 0, `dopo la donazione il comune è ${bal(cured, 'comune')}`);
  const again = await offered();
  L.ok(row, !again.off, `dopo la donazione il prelievo resta spento: ${again.text}`);
  if (!await drive(L, row, 'prelievo', ev, C('[data-key="member:carla"]') +
    C('#hat-member [data-task="withdraw"]') + CHIP('anna') + 'await __rgAmount(10);' + HOME)) return;
  const paid = await state();
  L.ok(row, paid.last && bal(paid, 'carla') === 20, `il prelievo non è accettato: conto ${bal(paid, 'carla')}`);
  L.ok('S5B-REACH', bal(paid, 'carla') === 20,
    'la storia dello stallo non è arrivata in fondo con i controlli della pagina');
}

/* --- run ------------------------------------------------------------------- */

async function runRows(html, only) {
  const L = newLedger();
  const profile = mkdtempSync(join(tmpdir(), 'rg-bound-profile-'));
  const b = new Browser(findChromium(), profile);
  const url = 'file://' + html;
  const want = k => !only || only.includes(k);
  try {
    await sleep(400);
    const journeys = {
      scenario: () => scenarioJourney(L, b, url),
      renounce: () => renounceJourney(L, b, url),
      'depart-other': () => departJourney(L, b, url, 'anna', 'S5B-L7-DEPART', 'uscita di chi non è referente'),
      'depart-referente': () => departJourney(L, b, url, 'bruno', 'S5B-L7-DEPART', 'uscita del referente'),
      grant: () => grantJourney(L, b, url),
      direct: () => directJourney(L, b, url),
      fallen: () => fallenJourney(L, b, url),
      'enacted-by-departure': () => enactedByDepartureJourney(L, b, url),
      stall: () => stallJourney(L, b, url),
    };
    for (const [name, run] of Object.entries(journeys)) {
      if (!want(name)) continue;
      try { await run(); }
      catch (e) { L.ok('S5B-REACH', false, `percorso ${name}: ${e.message.split('\n')[0]}`); }
    }
  } finally {
    b.close();
    rmQuiet(profile);
  }
  return L;
}

function report(L, required) {
  let bad = 0;
  for (const row of ROWS) {
    const n = L.checks.get(row);
    const reds = [...new Set(L.reds.get(row))];
    if (required.includes(row) && n === 0) reds.push('riga mai valutata: nessun controllo eseguito');
    if (reds.length) {
      bad += 1;
      console.error(`ROW-RED ${row}`);
      reds.forEach(r => console.error(`  - ${r}`));
    } else if (required.includes(row)) {
      console.log(`ROW-OK ${row} (${n} controlli)`);
    }
  }
  return bad;
}

async function main() {
  const L = await runRows(HTML, null);
  const bad = report(L, ROWS);
  if (bad) { console.error(`RED: ${bad} righe`); process.exit(1); }
  console.log(`GREEN: ${ROWS.length} righe giudicate sulla pagina, mostrato = stato del core`);
}

/* --- selftest: each displayed row can fail --------------------------------
   A mutant is an edit of the built page that removes or falsifies one
   display or effect. It must apply exactly once (an edit that matched
   nothing would report "caught" while testing nothing), and the journeys
   that judge its rows must go red on exactly those rows; the unmutated page
   is the control and must be green on the same journeys. */

const once = (text, from, to) => {
  const n = text.split(from).length - 1;
  if (n !== 1) throw new Error(`mutante non applicato: ${n} occorrenze di «${from.slice(0, 70)}»`);
  return text.replace(from, () => to);
};

const MUTANTS = [
  { id: 'binding-not-shown', journeys: ['renounce', 'scenario'], rows: ['S5B-BOUND-SHOWN'],
    edit: h => once(h, '${bindingHtml(qid)}', '') },
  { id: 'binding-shown-without-target', journeys: ['scenario'], rows: ['S5B-BOUND-SHOWN'],
    edit: h => once(h, "return t === null ? '' : `<div class=\"tiny qbind\">", "return t === null ? '<div class=\"tiny qbind\">decide: nulla</div>' : `<div class=\"tiny qbind\">") },
  { id: 'quota-shown-wrong', journeys: ['scenario'], rows: ['S5B-BOUND-SHOWN', 'S5B-FIDELITY'],
    edit: h => once(h, ': `quota ${t.backdonation.w}`;\n\n/* the question', ': `quota ${t.backdonation.w + 1}`;\n\n/* the question') },
  { id: 'proposer-not-shown', journeys: ['scenario'], rows: ['S5B-BOUND-SHOWN'],
    edit: h => once(h, '<div class="tiny qprop">aperta da ${esc(nm(q.proposer))}</div>', '') },
  { id: 'live-not-shown', journeys: ['scenario', 'grant'], rows: ['S5B-LIVE-SHOWN', 'S5B-FIDELITY'],
    edit: h => once(h, 'function liveAuthHtml(list) {\n  return list.length', 'function liveAuthHtml(list) {\n  return false') },
  { id: 'live-stays-after-spend', journeys: ['grant'], rows: ['S5B-LIVE-SHOWN'],
    edit: h => once(h, '${liveAuthHtml(withAuth(state).live)}', '${liveAuthHtml(window.__seen = (withAuth(state).live.length ? withAuth(state).live : (window.__seen || [])))}') },
  { id: 'live-verdict-swapped', journeys: ['scenario'], rows: ['S5B-LIVE-SHOWN', 'S5B-FIDELITY'],
    edit: h => once(h, "`autorizzazione viva ${a.verdict === 'positive' ? 'positiva' : 'negativa'}:", "`autorizzazione viva ${a.verdict === 'positive' ? 'negativa' : 'positiva'}:") },
  { id: 'only-responsabile-offered-to-leave', journeys: ['direct'], rows: ['S5B-DIRECT'],
    edit: h => once(h, "if (resp(k) && adm.length === 1 && mem.length > 1) ch.dis = 'unico ★';", '') },
  { id: 'signature-offered-to-anyone', journeys: ['direct'], rows: ['S5B-DIRECT'],
    edit: h => once(h, "if (k !== p.target && !resp(k)) ch.dis = 'AUTH';", '') },
  { id: 'leaving-sent-as-removal', journeys: ['direct'], rows: ['S5B-DIRECT'],
    edit: h => once(h, "signer === args.target\n      ? 'leave' : { propose: { remove: { key: args.target } } }", '{ propose: { remove: { key: args.target } } }') },
  { id: 'naming-sends-revocation', journeys: ['direct'], rows: ['S5B-DIRECT'],
    edit: h => once(h, "[tag === 'elect' ? 'grant' : 'revoke']", "['revoke']") },
  { id: 'donation-control-removed', journeys: ['stall'], rows: ['S5B-STALL-CURE'],
    edit: h => once(h, "\n      ${taskBtn('donate')}", '') },
  { id: 'stalled-withdrawal-offered', journeys: ['stall'], rows: ['S5B-STALL-CURE'],
    edit: h => once(h, "if (['withdraw', 'pledge', 'acceptPledge', 'closePurchase'].includes(tag) && stalled(state))", 'if (false)') },
  { id: 'renounce-control-removed', journeys: ['renounce'], rows: ['S5B-L7-RENOUNCE', 'S5B-REACH'],
    edit: h => once(h, '${castButtonsHtml(qid, q)}${renounceHtml(qid, q)}', '${castButtonsHtml(qid, q)}') },
  { id: 'renounce-offered-to-another', journeys: ['renounce'], rows: ['S5B-L7-RENOUNCE'],
    edit: h => once(h, 'data-kgsigner="${esc(q.proposer)}" title=".renounce"', 'data-kgsigner="${esc(vtFranchise(curView()).find(k => k !== q.proposer) || q.proposer)}" title=".renounce"') },
  { id: 'renounce-cause-not-named', journeys: ['renounce'], rows: ['S5B-L7-RENOUNCE', 'S5B-FIDELITY'],
    edit: h => once(h, "renounced: 'rinuncia di chi l’ha proposta'", "renounced: 'soglia'") },
  { id: 'departure-cause-not-named', journeys: ['depart-other'], rows: ['S5B-L7-DEPART', 'S5B-FIDELITY'],
    edit: h => once(h, "proposerDeparted: 'uscita di chi l’ha proposta'", "proposerDeparted: 'soglia'") },
  { id: 'approval-outcome-inferred', journeys: ['fallen'], rows: ['S5B-PROPOSAL', 'S5B-FIDELITY'],
    edit: h => once(h, "const stillOpen = det.gs.proposals.some(q => q.id === p.id);", 'const stillOpen = !det.changes.length;') },
  { id: 'effects-tied-to-approval', journeys: ['enacted-by-departure'], rows: ['S5B-PROPOSAL', 'S5B-FIDELITY'],
    edit: h => once(h, 'anche con un’uscita', 'nel passo dell’approvazione') },
  { id: 'closure-read-as-dissent', journeys: ['renounce', 'depart-other'], rows: ['S5B-L7-RENOUNCE', 'S5B-L7-DEPART', 'S5B-FIDELITY'],
    edit: h => once(h, '${closedWhy(qid)}: nessuno ha votato no', 'il dissenso ha raggiunto la soglia: nessuno ha votato no') },
  { id: 'question-taken-back-denies', journeys: ['renounce', 'depart-other'], rows: ['S5B-L7-RENOUNCE', 'S5B-L7-DEPART'],
    edit: h => once(h, 's.votes.closed.some(r => r.questionId === a.questionId && votesDecided(r.cause)));',
      's.votes.closed.some(r => r.questionId === a.questionId));') },
  { id: 'question-never-asked-again', journeys: ['renounce', 'depart-other'], rows: ['S5B-L7-RENOUNCE', 'S5B-L7-DEPART', 'S5B-REACH'],
    edit: h => once(h, 'next: undecided(qid) ? `${permQid(c)}:${n + 1}` : qid', 'next: qid') },
  { id: 'denial-named-dissent', journeys: ['renounce'], rows: ['S5B-L7-RENOUNCE', 'S5B-FIDELITY'],
    edit: h => once(h, "it: 'Diniego: acquisto negato'", "it: 'Dissenso: acquisto negato'") },
  { id: 'confirmation-reads-dissent', journeys: ['renounce', 'depart-other'], rows: ['S5B-L7-RENOUNCE', 'S5B-L7-DEPART', 'S5B-FIDELITY'],
    edit: h => once(h, 'const why = closedWhy(qid);', "const why = 'il dissenso ha raggiunto la soglia';") },
  { id: 'confirmation-cites-the-renunciation', journeys: ['renounce', 'depart-other'], rows: ['S5B-L7-RENOUNCE', 'S5B-L7-DEPART', 'S5B-FIDELITY'],
    edit: h => once(h, 'pkGlyph(closureClaims(closed.cause))', "pkGlyph(['vote-renounce'])") },
  { id: 'deny-refunds-nobody', journeys: ['renounce', 'depart-other'], rows: ['S5B-L7-RENOUNCE', 'S5B-L7-DEPART'],
    edit: h => once(h, 'live: pulled[1], conti: refundAll(s.conti, ps), collections: rest', 'live: pulled[1], conti: s.conti, collections: rest') },
  { id: 'authorization-outlives-purchase', journeys: ['depart-referente'], rows: ['S5B-L7-DEPART'],
    edit: h => once(h, 'live: s.live.filter(a => targetPresent(s, a.target)) });', 'live: s.live });') },
];

async function selftest() {
  const doc = readFileSync(HTML, 'utf8');
  const work = mkdtempSync(join(tmpdir(), 'rg-bound-selftest-'));
  const bad = [];
  try {
    const journeys = [...new Set(MUTANTS.flatMap(m => m.journeys))];
    const base = await runRows(HTML, journeys);
    const judged = [...new Set(MUTANTS.flatMap(m => m.rows))];
    const baseReds = judged.filter(r => base.reds.get(r).length);
    if (baseReds.length) bad.push(`controllo: la pagina non mutata è rossa su ${baseReds.join(', ')}`);
    else console.log(`controllo: pagina non mutata verde su ${journeys.join(', ')}`);
    for (const m of MUTANTS) {
      let html;
      try { html = m.edit(doc); } catch (e) { bad.push(`${m.id}: ${e.message}`); continue; }
      if (html === doc) { bad.push(`${m.id}: la modifica non ha cambiato la pagina`); continue; }
      const path = join(work, m.id + '.html');
      writeFileSync(path, html);
      const L = await runRows(path, m.journeys);
      for (const row of m.rows) {
        if (L.reds.get(row).length) console.log(`mutante ${m.id}: ${row} rossa come atteso — ${L.reds.get(row)[0].slice(0, 110)}`);
        else bad.push(`${m.id}: ${row} è rimasta verde sulla pagina mutata`);
      }
    }
  } finally { rmQuiet(work); }
  if (bad.length) { console.error(`RED: selftest, ${bad.length} problemi`); bad.forEach(x => console.error(' - ' + x)); return 1; }
  console.log(`GREEN: selftest, ${MUTANTS.length} mutanti, ogni riga giudicata è diventata rossa`);
  return 0;
}

if (process.argv.includes('--selftest')) {
  process.exit(await selftest());
} else {
  await main();
}
