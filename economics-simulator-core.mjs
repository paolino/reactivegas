/*
 * economics-simulator-core.mjs — THE machine core of the Reactivegas
 * simulator: the single source of the three Lean-machine transcriptions
 * (economic Step.lean, KelGroups base proposals, KelGroups.Vote), the
 * frozen trace verifiers and Lean-emitted fixtures, the claim manifest and
 * its receipt, and the composition routing/governance walk of the accepted
 * pin.
 *
 * Consumed by BOTH production surfaces, with no second transcription:
 *   - economics-simulator.html embeds these exact slices between
 *     @@CORE:<id>@@ markers; economics-simulator-build.mjs regenerates the
 *     page from this file, and the scenario gate REDs when the embedded
 *     copy is stale or forked (byte compare per slice);
 *   - economics-simulator-scenario-gate.mjs imports this module directly.
 *
 * The boundary is a pure functional surface (state in → result out, no DOM,
 * no storage, no clock): a future core.wasm implementing the same exported
 * contract can replace this file without changing the page or the runner.
 * The only host-provided hooks are the toy naming pools defined here.
 */

/* @@CORE:names@@ */
/* Identity is the substrate KelGroups.Key (a string). Toy display names are
   decoration keyed by the key itself; the pool below only seeds suggestions. */
const NAMES = ['Anna', 'Bruno', 'Elena', 'Carlo', 'Dora', 'Enzo',
               'Febe', 'Gaia', 'Hugo', 'Irma', 'Luca', 'Mara'];
let userLabels = {};
const nm = k => userLabels[k] !== undefined ? userLabels[k]
  : (NAMES.find(n => n.toLowerCase() === k) || String(k));
const PRESETS = ['Olio', 'Vino', 'Farina', 'Caffè', 'Miele', 'Pasta', 'Riso', 'Sale'];
let colLabels = {};                       // CollId -> toy label
const lbl = c => colLabels[c] !== undefined ? colLabels[c] : '?';

/* @@CORE:names:END@@ */

/* @@CORE:machine@@ */
/* --- State.lean helpers ------------------------------------------------
   State.empty := ⟨[], [], [], emptyVoteState, [], []⟩ — conti, casse,
   collections, votes, and #76's bindings (targets of open bound questions)
   and live (unspent closure-derived authorizations). Membership and roles
   live ONLY in the canonical GroupView handed to every transition
   (Reactivegas.State after #62); the payload has no second store to
   disagree with it. */

function emptyState() {
  // votes literal = KelGroups.Vote.emptyVoteState (inlined: this runs at
  // boot, before the vote slice below is evaluated)
  return { conti: [], casse: [], collections: [],
    votes: { openQuestions: [], closed: [] }, bindings: [], live: [] };
}

// bal: first matching entry, absent means zero
function bal(m, u) {
  for (const [k, v] of m) if (k === u) return v;
  return 0;
}

// bump: add d to the first entry of u, appending a fresh entry when absent
function bump(m, u, d) {
  const out = [];
  let done = false;
  for (const [k, v] of m) {
    if (!done && k === u) { out.push([k, v + d]); done = true; }
    else out.push([k, v]);
  }
  if (!done) out.push([u, d]);
  return out;
}

function sumBal(m) { return m.reduce((a, [, v]) => a + v, 0); }
function sumPledges(l) { return l.reduce((a, p) => a + p.amount, 0); }
function escrowOf(c) { return sumPledges(c.accepted) + sumPledges(c.pending); }
function escrowSum(cols) { return cols.reduce((a, c) => a + escrowOf(c), 0); }

// placePledge: the buyer's own pledge is accepted at once, any other waits
function placePledge(col, u, v) {
  const row = { user: u, amount: v };
  return col.referente === u
    ? { ...col, accepted: [row, ...col.accepted] }
    : { ...col, pending: [row, ...col.pending] };
}

// splitUser: first pledge of u, and the list without it; null when absent
function splitUser(u, l) {
  const i = l.findIndex(p => p.user === u);
  if (i < 0) return null;
  return [l[i].amount, l.slice(0, i).concat(l.slice(i + 1))];
}

// refundAll: foldl bump
function refundAll(m, l) {
  return l.reduce((acc, p) => bump(acc, p.user, p.amount), m);
}

// pullCollection: the collection with id c, and the list without it
function pullCollection(c, cols) {
  const i = cols.findIndex(x => x.id === c);
  if (i < 0) return null;
  return [cols[i], cols.slice(0, i).concat(cols.slice(i + 1))];
}

// stripCollections: remove collections whose referente is r; collect their
// pledges (accepted ++ pending, in list order) for refunding
function stripCollections(r, cols) {
  const rest = [], ps = [];
  for (const c of cols) {
    if (c.referente === r) { ps.push(...c.accepted, ...c.pending); }
    else rest.push(c);
  }
  return [rest, ps];
}

/* --- KelGroups.GroupView: the one readable membership --------------------
   What kelgroups computes from the chain, under the keys the application
   names identities with: the member keys and the keys listed as admins.
   Read-only, no path back to a writable store. Every guard below reads
   membership from the view handed to the transition — never from the
   payload, never from a cache. */
// KelGroups.GroupView.isMember u view
const isMemberView = (u, view) => view.members.includes(u);
// KelGroups.GroupView.isAdmin u view: listed as admin, and a member
const isAdminView = (u, view) => view.adminKeys.includes(u) && isMemberView(u, view);
// Reactivegas.memberKeys: member keys of the canonical view, in roster order
const memberKeys = view => view.members;
// KelGroups.GroupView.admins: the franchise
const groupAdmins = view => view.adminKeys.filter(k => isMemberView(k, view));

/* Reactivegas.isResponsabile view u := KelGroups.GroupView.isAdmin u view */
const isResponsabile = (view, u) => isAdminView(u, view);

/* Reserved non-member comune account inside conti (issue #48).
   Reactivegas.comuneId : KelGroups.Key := "comune" — no numeric sentinel,
   no Nat↔String bridge. It is never a standalone State field. */
const COMUNE_KEY = 'comune';
const comuneBal = s => bal(s.conti, COMUNE_KEY);
/* State.lean: stalled s := comuneBal s < 0 */
const stalled = s => comuneBal(s) < 0;
/* Step.lean payee: what is given back to u goes to their own account while
   they are a member, to the common fund once they have left or been removed */
const payee = (view, u) => isMemberView(u, view) ? u : COMUNE_KEY;
const toPayees = (view, l) => l.map(p => ({ ...p, user: payee(view, p.user) }));

/* --- The consequences of a membership change (Reactivegas.baseHook) ------
   Derived from the exact views before and after the action. There is no
   separately signable cleanup: a membership action and its consequences are
   one transition, and the consequences cannot refuse it. */

// absorbConto: the leaver's account moves to the comune, whatever it holds
function absorbConto(s, key) {
  return { ...s,
    conti: bump(bump(s.conti, key, -bal(s.conti, key)), COMUNE_KEY, bal(s.conti, key)) };
}

// windUpAdmin: open collections cancelled, every pledge refunded to its
// pledger, the cash box charged to the comune
function windUpAdmin(view, s, key) {
  const [rest, ps] = stripCollections(key, s.collections);
  return { ...s,
    conti: bump(refundAll(s.conti, toPayees(view, ps)), COMUNE_KEY, -bal(s.casse, key)),
    casse: bump(s.casse, key, -bal(s.casse, key)),
    collections: rest };
}

/* economicCleanup — exhaustive over KelGroups.BaseChange, total: a state
   comes back for every change, whatever the common fund holds. An addition
   settles nothing; a member removed or leaving who was an admin
   is wound up first, then their own account moves to the fund; a revoked
   admin is wound up. */
function economicCleanup(change, pre, post, s) {
  if ('memberAdded' in change || 'adminGranted' in change) return s;
  if ('memberRemoved' in change) {
    const key = change.memberRemoved;
    return absorbConto(isAdminView(key, pre) ? windUpAdmin(pre, s, key) : s, key);
  }
  if ('adminRevoked' in change) {
    const key = change.adminRevoked;
    return isAdminView(key, pre) && !isAdminView(key, post) ? windUpAdmin(pre, s, key) : s;
  }
  throw new Error('BaseChange sconosciuto: ' + JSON.stringify(change));
}

/* baseHook θ: money first; on a removal the removed member's open questions
   close negatively with cause proposerDeparted (V-5,
   closeProposerQuestions); then the recomputation every membership change
   owes the question set — all open questions re-evaluated against the
   franchise after the change (a question can close because the electorate
   changed and no ballot was cast). Closures of bound questions mint their
   authorizations here, and a collection the cleanup dissolved takes its
   authorizations with it (#76). */
function baseHook(change, pre, post, s, theta = vtTheta) {
  const cleaned = economicCleanup(change, pre, post, withAuth(s));
  const departed = 'memberRemoved' in change
    ? vtCloseProposerQuestions(change.memberRemoved, cleaned.votes) : cleaned.votes;
  const swept = vtSweep(theta, post, departed);
  return pruneAuth(syncAuth(cleaned, swept));
}

/* --- Guard labels (canonical Lean code + toy-side why text) ------------ */

const g = (code, why, law) => ({ code, why, law: law || null });
const AUTH = a => g('isResponsabile view a', `${nm(a)} non è responsabile`, 'AUTH');
const MEMBER = u => g('GroupView.isMember u view', `${nm(u)} non è nel gruppo`);
const PULL = c => g('pullCollection c = none', `nessun acquisto aperto «${lbl(c)}»`);

/* --- Step.lean: the rejecting transition, with named guards ------------
   attempt(s,e) → {ok:true, state, flow} | {ok:false, failed:[guard]}
   The accept/reject decision is exactly the Lean conjunction; `failed`
   lists every failing guard that is evaluable (guards depending on a
   failed pullCollection/splitUser cannot be evaluated and are skipped). */

/* The toy's BackdonateAuth exhibit. Step.lean takes authorization as an
   explicit caller-supplied argument and chooses no product policy (#47); the
   toy supplies ⊤ here and refuses backdonate at the governance boundary
   instead — the event↔vote bridge is NON PROVATO and is never invented. */
const TOY_AUTH = () => true;

/* --- Step.lean: the rejecting transition, with named guards ------------
   attempt(view, s, e, auth) → {ok:true, state, flow} | {ok:false, failed:[guard]}
   The accept/reject decision is exactly the Lean conjunction; `failed`
   lists every failing guard that is evaluable (guards depending on a
   failed pullCollection/splitUser cannot be evaluated and are skipped). */

function attempt(view, s, e, auth = TOY_AUTH) {
  const fails = [];
  const need = (cond, guard) => { if (!cond) fails.push(guard); return cond; };
  const rej = () => ({ ok: false, failed: fails });

  switch (e.tag) {

    case 'openPurchase': {
      need(isResponsabile(view, e.author), AUTH(e.author));
      need(!s.collections.some(x => x.id === e.c),
        g('!(s.collections.any (x.id == c))', `acquisto «${lbl(e.c)}» già aperto`));
      if (fails.length) return rej();
      return { ok: true,
        flow: `apre l'acquisto «${lbl(e.c)}» — referente ${nm(e.author)}, permesso: no, impegni 0`,
        state: { ...s, collections:
          [{ id: e.c, referente: e.author, permitted: false, accepted: [], pending: [] },
           ...s.collections] } };
    }

    case 'grantPermission': {
      const pulled = pullCollection(e.c, s.collections);
      need(pulled !== null, PULL(e.c));
      need(isResponsabile(view, e.author), AUTH(e.author));
      if (fails.length) return rej();
      const [col, rest] = pulled;
      return { ok: true, flow: `«${lbl(e.c)}»: assenso del gruppo — permesso di chiusura concesso (L2 ✓)`,
        state: { ...s, collections: [{ ...col, permitted: true }, ...rest] } };
    }

    case 'denyPermission': {
      const pulled = pullCollection(e.c, s.collections);
      need(pulled !== null, PULL(e.c));
      need(isResponsabile(view, e.author), AUTH(e.author));
      if (fails.length) return rej();
      const [col, rest] = pulled;
      const ps = toPayees(view, [...col.accepted, ...col.pending]);
      return { ok: true,
        flow: `acquisto «${lbl(e.c)}» negato e chiuso · rimborsi: ` +
          (ps.length ? ps.map(p => `conto ${nm(p.user)} +${p.amount}`).join(', ') : 'nessuno'),
        state: { ...s, conti: refundAll(s.conti, ps), collections: rest } };
    }

    case 'deposit': {
      need(isResponsabile(view, e.author), AUTH(e.author));
      need(isMemberView(e.user, view), MEMBER(e.user));
      need(e.author !== e.user,
        g('a != u', 'autore e utente devono essere diversi'));
      need(0 <= e.v, g('0 ≤ v', `importo negativo (${e.v})`));
      if (fails.length) return rej();
      return { ok: true, flow: `accredito: conto ${nm(e.user)} +${e.v} · cassa ${nm(e.author)} +${e.v}`,
        state: { ...s, conti: bump(s.conti, e.user, e.v), casse: bump(s.casse, e.author, e.v) } };
    }

    case 'withdraw': {
      need(isResponsabile(view, e.author), AUTH(e.author));
      need(isMemberView(e.user, view), MEMBER(e.user));
      need(e.author !== e.user,
        g('a != u', 'autore e utente devono essere diversi'));
      need(bal(s.conti, e.user) >= e.v,
        g('bal s.conti u ≥ v',
          `credito insufficiente: conto ${nm(e.user)} = ${bal(s.conti, e.user)} < ${e.v}`,
          'COVERED (L7)'));
      need(!stalled(s), g('!(decide (stalled s))',
        `il comune è in stallo (${comuneBal(s)}) — una donazione lo cura`, 'STALL'));
      if (fails.length) return rej();
      return { ok: true, flow: `prelievo: conto ${nm(e.user)} −${e.v} · cassa ${nm(e.author)} −${e.v}`,
        state: { ...s, conti: bump(s.conti, e.user, -e.v), casse: bump(s.casse, e.author, -e.v) } };
    }

    case 'transferCassa': {
      need(isResponsabile(view, e.author), AUTH(e.author));
      need(isResponsabile(view, e.from_),
        g('isResponsabile s f', `${nm(e.from_)} non è responsabile`, 'AUTH'));
      need(e.author !== e.from_,
        g('a != f', 'autore e mittente devono essere diversi'));
      need(e.v > 0, g('v > 0', `l'importo deve essere positivo (${e.v})`));
      if (fails.length) return rej();
      return { ok: true, flow: `cassa ${nm(e.from_)} −${e.v} → cassa ${nm(e.author)} +${e.v}`,
        state: { ...s, casse: bump(bump(s.casse, e.from_, -e.v), e.author, e.v) } };
    }

    case 'pledge': {
      const pulled = pullCollection(e.c, s.collections);
      need(pulled !== null, PULL(e.c));
      need(e.author === e.user,
        g('a == u', `solo ${nm(e.user)} può impegnarsi a proprio nome`, 'AUTH'));
      need(isMemberView(e.user, view), MEMBER(e.user));
      if (pulled) {
        const [col] = pulled;
        need(!col.accepted.some(p => p.user === e.user),
          g('!(col.accepted.any (p.user == u))',
            `${nm(e.user)} ha già un impegno accettato in «${lbl(e.c)}»`, 'L8'));
        need(!col.pending.some(p => p.user === e.user),
          g('!(col.pending.any (p.user == u))',
            `${nm(e.user)} ha già un impegno pendente in «${lbl(e.c)}»`, 'L8'));
      }
      need(0 < e.v, g('0 < v', `l'impegno deve essere positivo (${e.v})`, 'COVERED (L7)'));
      need(bal(s.conti, e.user) >= e.v,
        g('bal s.conti u ≥ v',
          `credito insufficiente: conto ${nm(e.user)} = ${bal(s.conti, e.user)} < ${e.v}`,
          'COVERED (L7)'));
      need(!stalled(s), g('!(decide (stalled s))',
        `il comune è in stallo (${comuneBal(s)}) — una donazione lo cura`, 'STALL'));
      if (fails.length) return rej();
      const [col, rest] = pulled;
      return { ok: true,
        flow: `impegno: conto ${nm(e.user)} −${e.v} → impegni di «${lbl(e.c)}» (${col.referente === e.user ? 'accettato' : 'pendente'})`,
        state: { ...s, conti: bump(s.conti, e.user, -e.v),
          collections: [placePledge(col, e.user, e.v), ...rest] } };
    }

    case 'acceptPledge': {
      const pulled = pullCollection(e.c, s.collections);
      need(pulled !== null, PULL(e.c));
      let split = null;
      if (pulled) {
        split = splitUser(e.user, pulled[0].pending);
        need(split !== null,
          g('splitUser u col.pending = none',
            `${nm(e.user)} non ha un impegno pendente in «${lbl(e.c)}»`));
        need(pulled[0].referente === e.author,
          g('col.referente == a',
            `solo il referente (${nm(pulled[0].referente)}) può accettare`, 'REFERENTE'));
      }
      need(isResponsabile(view, e.author), AUTH(e.author));
      need(!stalled(s), g('!(decide (stalled s))',
        `il comune è in stallo (${comuneBal(s)}) — una donazione lo cura`, 'STALL'));
      if (fails.length) return rej();
      const [col, rest] = pulled;
      const [v, pend2] = split;
      return { ok: true,
        flow: `«${lbl(e.c)}»: impegno di ${nm(e.user)} (${v}) pendente → accettato`,
        state: { ...s, collections:
          [{ ...col, pending: pend2, accepted: [{ user: e.user, amount: v }, ...col.accepted] },
           ...rest] } };
    }

    case 'refusePledge': {
      const pulled = pullCollection(e.c, s.collections);
      need(pulled !== null, PULL(e.c));
      let split = null, from = 'pending';
      if (pulled) {
        split = splitUser(e.user, pulled[0].pending);
        // the buyer takes their own pledge out, which waited for nobody
        if (split === null && e.author === e.user) {
          from = 'accepted';
          split = splitUser(e.user, pulled[0].accepted);
        }
        need(split !== null,
          g('splitUser u col.pending = none',
            `${nm(e.user)} non ha un impegno pendente in «${lbl(e.c)}»`));
        need(pulled[0].referente === e.author,
          g('col.referente == a',
            `solo il referente (${nm(pulled[0].referente)}) può rifiutare`, 'REFERENTE'));
      }
      need(isResponsabile(view, e.author), AUTH(e.author));
      if (fails.length) return rej();
      const [col, rest] = pulled;
      const [v, left] = split;
      return { ok: true,
        flow: `rimborso: impegni di «${lbl(e.c)}» −${v} → conto ${nm(payee(view, e.user))} +${v}`,
        state: { ...s, conti: bump(s.conti, payee(view, e.user), v),
          collections: [{ ...col, [from]: left }, ...rest] } };
    }

    case 'correctPledge': {
      const pulled = pullCollection(e.c, s.collections);
      need(pulled !== null, PULL(e.c));
      /* G-ACC: the accepted row is looked up first. Its owner no longer
         corrects it; the referente does, exactly as before. G-PEND: with no
         accepted row, the owner of the pending row corrects it; G-NONE: no
         row of either kind is refused. */
      let split = null;
      let accepted = false;
      if (pulled) {
        split = splitUser(e.user, pulled[0].accepted);
        accepted = split !== null;
        if (accepted) {
          need(pulled[0].referente === e.author,
            g('col.referente == a',
              `solo il referente (${nm(pulled[0].referente)}) può correggere`, 'REFERENTE'));
          need(isResponsabile(view, e.author), AUTH(e.author));
        } else {
          split = splitUser(e.user, pulled[0].pending);
          need(split !== null,
            g('splitUser u col.pending = none',
              `${nm(e.user)} non ha un impegno in «${lbl(e.c)}»`));
          need(e.author === e.user,
            g('a == u',
              `solo ${nm(e.user)} può correggere il proprio impegno pendente`, 'AUTH'));
        }
      }
      need(0 <= e.v, g("0 ≤ v'", `il nuovo importo non può essere negativo (${e.v})`, 'COVERED (L7)'));
      if (split) {
        const v = split[0];
        need(bal(s.conti, e.user) + (v - e.v) >= 0,
          g("bal s.conti u + (v − v') ≥ 0",
            `il conguaglio manderebbe conto ${nm(e.user)} a ${bal(s.conti, e.user) + (v - e.v)} < 0`,
            'COVERED (L7)'));
      }
      if (fails.length) return rej();
      const [col, rest] = pulled;
      const [v, others] = split;
      const d = v - e.v;
      const to = payee(view, e.user);
      const flow = (accepted ? `impegno di ${nm(e.user)}: ` : `impegno pendente di ${nm(e.user)}: `) +
        `${v} → ${e.v} · conto ${nm(to)} ` + (d >= 0 ? `+${d}` : `${d}`);
      if (accepted)
        return { ok: true, flow,
          state: { ...s, conti: bump(s.conti, to, d),
            collections: [{ ...col, accepted: [{ user: e.user, amount: e.v }, ...others] },
                          ...rest] } };
      return { ok: true,
        flow: e.v === 0 ? `impegno pendente di ${nm(e.user)} ritirato: ${v} → conto ${nm(to)} +${v}` : flow,
        state: { ...s, conti: bump(s.conti, to, d),
          collections: [{ ...col,
            pending: e.v === 0 ? others : [{ user: e.user, amount: e.v }, ...others] },
                        ...rest] } };
    }

    case 'closePurchase': {
      const pulled = pullCollection(e.c, s.collections);
      need(pulled !== null, PULL(e.c));
      need(isResponsabile(view, e.author), AUTH(e.author));
      if (pulled) {
        const [col] = pulled;
        need(col.referente === e.author,
          g('col.referente == a',
            `solo il referente (${nm(col.referente)}) può chiudere`, 'REFERENTE'));
        need(col.permitted,
          g('col.permitted', 'il gruppo non ha concesso il permesso di chiusura', 'PERMITTED (L2)'));
        need(col.pending.length === 0,
          g('col.pending.isEmpty',
            `restano ${col.pending.length} impegni pendenti`, 'NO-PENDING (L4)'));
        need(!stalled(s), g('!(decide (stalled s))',
          `il comune è in stallo (${comuneBal(s)}) — una donazione lo cura`, 'STALL'));
      }
      if (fails.length) return rej();
      const [col, rest] = pulled;
      const tot = sumPledges(col.accepted);
      return { ok: true,
        flow: `acquisto «${lbl(e.c)}» chiuso: cassa ${nm(col.referente)} −${tot} · impegni −${tot} (spesi)`,
        state: { ...s, casse: bump(s.casse, col.referente, -tot), collections: rest } };
    }

    case 'failPurchase': {
      const pulled = pullCollection(e.c, s.collections);
      need(pulled !== null, PULL(e.c));
      need(isResponsabile(view, e.author), AUTH(e.author));
      if (pulled) {
        const [col] = pulled;
        need(col.referente === e.author,
          g('col.referente == a',
            `solo il referente (${nm(col.referente)}) può farla fallire`, 'REFERENTE'));
        need(col.pending.length === 0,
          g('col.pending.isEmpty',
            `restano ${col.pending.length} impegni pendenti`, 'NO-PENDING (L4)'));
      }
      if (fails.length) return rej();
      const [col, rest] = pulled;
      const ps = toPayees(view, [...col.accepted, ...col.pending]);
      return { ok: true,
        flow: `acquisto «${lbl(e.c)}» fallito · rimborsi: ` +
          (ps.length ? ps.map(p => `conto ${nm(p.user)} +${p.amount}`).join(', ') : 'nessuno'),
        state: { ...s, conti: refundAll(s.conti, ps), collections: rest } };
    }

    case 'donate': {
      need(isMemberView(e.author, view), MEMBER(e.author));
      need(0 < e.v, g('0 < v', `l'importo deve essere positivo (${e.v})`));
      need(bal(s.conti, e.author) >= e.v,
        g('bal s.conti a ≥ v',
          `credito insufficiente: conto ${nm(e.author)} = ${bal(s.conti, e.author)} < ${e.v}`,
          'COVERED (L7)'));
      if (fails.length) return rej();
      return { ok: true,
        flow: `donazione: conto ${nm(e.author)} −${e.v} · comune +${e.v}`,
        state: { ...s, conti: bump(bump(s.conti, e.author, -e.v), COMUNE_KEY, e.v) } };
    }

    case 'backdonate': {
      const members = memberKeys(view);
      const n = members.length;
      need(isResponsabile(view, e.author), AUTH(e.author));
      need(0 < e.w, g('0 < w', `la quota deve essere positiva (${e.w})`));
      need(comuneBal(s) >= n * e.w,
        g('comuneBal s ≥ n * w',
          `comune insufficiente: ${comuneBal(s)} < ${n * e.w}`));
      need(auth(s, e.w),
        g('auth s w', 'nessuna evidenza di voto per la redistribuzione'));
      if (fails.length) return rej();
      let conti = bump(s.conti, COMUNE_KEY, -(n * e.w));
      for (const u of members) conti = bump(conti, u, e.w);
      return { ok: true,
        flow: `redistribuzione: comune −${n * e.w} · ${n} conti +${e.w}`,
        state: { ...s, conti } };
    }
  }
  throw new Error('unknown event tag: ' + e.tag);
}

/* --- Closure-derived economic authorization (Reactivegas.Step, #76) -------
   grantPermission, denyPermission and backdonate are app-decided: at the
   production root each spends one unspent authorization (live) naming its
   exact target under the verdict it needs, atomically with its effect, and
   is refused without one. An authorization exists only because the vote
   step closed a question opened with openBound, whose target its proposer
   fixed at opening, before any ballot. attempt() above is the economic core
   step: it holds no authorization of its own. A target is
   {permission: {c}} (a collection) or {backdonation: {w}} (the share). */

const permT = c => ({ permission: { c } });
const backT = w => ({ backdonation: { w } });
const canonTarget = t => 'permission' in t
  ? { permission: { c: t.permission.c } } : { backdonation: { w: t.backdonation.w } };
const sameTarget = (a, b) => JSON.stringify(canonTarget(a)) === JSON.stringify(canonTarget(b));
// a payload read from a Lean trace omits empty bindings/live
const withAuth = s => ({ ...s, bindings: s.bindings || [], live: s.live || [] });

const NOLIVE = (target, verdict) => g('pullLive target verdict s.live = none',
  'permission' in target
    ? `nessuna chiusura ${verdict === 'positive' ? 'positiva' : 'negativa'} legata a «${lbl(target.permission.c)}» da spendere`
    : `nessuna chiusura positiva legata alla quota ${target.backdonation.w} da spendere`);
const NOTVOTED = c => g('votedNo s c = false',
  `il gruppo non ha votato no su «${lbl(c)}»: una domanda ritirata, o di chi è uscito, non decide nulla`);
const UNBINDABLE = qid => g('bindable s qid target = false',
  `«${qid}» non si può legare: è già aperta o chiusa, o il bersaglio non c'è`);

/* State.lean pullLive: the first unspent authorization for exactly this
   target and verdict, and the list without it */
function pullLive(target, verdict, live) {
  const i = live.findIndex(a => sameTarget(a.target, target) && a.verdict === verdict);
  return i < 0 ? null : [live[i], live.slice(0, i).concat(live.slice(i + 1))];
}

/* bindable: a fresh id — neither open nor ever closed — and, for a
   permission, a present collection; a share must be positive */
function bindable(s, qid, target) {
  return vtLookup(qid, s.votes.openQuestions) === null
    && !s.votes.closed.some(r => r.questionId === qid)
    && ('permission' in target
      ? s.collections.some(col => col.id === target.permission.c)
      : 0 < target.backdonation.w);
}

/* votesDecided: a closure is the group's answer when the votes reached the
   threshold; a withdrawn question, or one whose asker left, is not */
const votesDecided = cause => cause === 'tally' || cause === 'franchiseChange';

/* supersede: an answer the votes decided replaces the unused one about the
   same thing; one nobody voted on is held only when nothing is */
const supersede = (live, [a, decided]) => decided || !live.some(b => sameTarget(b.target, a.target))
  ? live.filter(b => !sameTarget(b.target, a.target)).concat([a])
  : live;

/* syncAuth: install a vote step's payload, minting one authorization for
   every question it closed that was opened bound (the record's own id and
   verdict, the bound target), and dropping the bindings of questions no
   longer open; each is installed in the order of the closure log */
function syncAuth(s, votes) {
  const fresh = votes.closed.filter(r => !s.votes.closed.some(p => p.questionId === r.questionId));
  const minted = [];
  for (const r of fresh) {
    const target = vtLookup(r.questionId, s.bindings);
    if (target !== null) minted.push([{ questionId: r.questionId, target, verdict: r.verdict },
      votesDecided(r.cause)]);
  }
  return { ...s, votes,
    bindings: s.bindings.filter(([q]) => vtLookup(q, votes.openQuestions) !== null),
    live: minted.reduce(supersede, s.live) };
}

/* pruneAuth: a permission target stands while its collection is present, a
   share always; bindings and authorizations of a collection that left go,
   so a reused collection id never inherits them */
const targetPresent = (s, t) =>
  'permission' in t ? s.collections.some(col => col.id === t.permission.c) : true;
const pruneAuth = s => ({ ...s,
  bindings: s.bindings.filter(([, t]) => targetPresent(s, t)),
  live: s.live.filter(a => targetPresent(s, a.target)) });

/* spendThen: spend one authorization for target under verdict, then run the
   economic effect on the remainder; refuse, changing nothing, unless both
   succeed */
function spendThen(target, verdict, s, effect) {
  const pulled = pullLive(target, verdict, s.live);
  if (pulled === null) return { ok: false, failed: [NOLIVE(target, verdict)] };
  return effect({ ...s, live: pulled[1] });
}

/* votedNo: the group voted no on purchase c and the answer is unused — the
   negative authorization held comes from a question the votes decided. A
   question taken back, or whose asker went, closes as a no that decides
   nothing: nobody dissolves a purchase with it */
const votedNo = (s, c) => s.live.some(a => sameTarget(a.target, permT(c)) && a.verdict === 'negative' &&
  s.votes.closed.some(r => r.questionId === a.questionId && votesDecided(r.cause)));

/* denyByClosure — the negative permission continuation: spend a negative
   authorization for c and dissolve c, refunding every accepted and pending
   pledge to its owner. It reads neither who signs nor what closed the
   question: the root adds both guards, the responsabile and votedNo */
function denyByClosure(view, s, c) {
  const pulled = pullLive(permT(c), 'negative', s.live);
  if (pulled === null) return null;
  const taken = pullCollection(c, s.collections);
  if (taken === null) return null;
  const [col, rest] = taken;
  const ps = toPayees(view, [...col.accepted, ...col.pending]);
  return { ok: true, state: { ...s, live: pulled[1], conti: refundAll(s.conti, ps), collections: rest },
    flow: `acquisto «${lbl(c)}» negato dalla chiusura spesa · rimborsi: ` +
      (ps.length ? ps.map(p => `conto ${nm(p.user)} +${p.amount}`).join(', ') : 'nessuno') };
}

/* voteApply: the vote fold's single validation decision, then its effect
   and sweep; the closures of bound questions mint their authorizations */
function voteApply(view, s, signer, ev, theta) {
  const verr = vtValidate(view, s.votes, signer, ev);
  if (verr) return { ok: false, verr, failed: [g('KelGroups.Vote.validateVoteEvent = .error .' + verr,
    'validazione del voto: ' + verr)] };
  const det = vtApply(view, s.votes, signer, ev, theta);
  return { ok: true, state: syncAuth(s, det.state), closedDelta: det.closedDelta };
}

/* Reactivegas.appFoldCore: the vote constructors run voteApply, openBound
   binds then opens, the three app-decided constructors spend, every other
   economic constructor runs the core step. ae is the Lean app event
   {ctor: args}; the signer arrives apart from it. */
function appFoldCore(view, s, signer, ae, theta) {
  const tag = Object.keys(ae)[0], args = ae[tag];
  if (tag === 'openQuestion' || tag === 'cast' || tag === 'renounce')
    return voteApply(view, s, signer, ae, theta);
  if (tag === 'openBound') {
    const { questionId, kind, target } = args;
    if (!bindable(s, questionId, target)) return { ok: false, failed: [UNBINDABLE(questionId)] };
    return voteApply(view, { ...s, bindings: [[questionId, target], ...s.bindings] }, signer,
      { openQuestion: { questionId, kind } }, theta);
  }
  if (tag === 'grantPermission')
    return spendThen(permT(args.c), 'positive', s, s1 => attempt(view, s1, { tag, author: signer, ...args }));
  if (tag === 'denyPermission') {
    if (!isResponsabile(view, signer)) return { ok: false, failed: [AUTH(signer)] };
    if (!votedNo(s, args.c)) return { ok: false, failed: [NOTVOTED(args.c)] };
    return denyByClosure(view, s, args.c) || { ok: false, failed: [NOLIVE(permT(args.c), 'negative')] };
  }
  if (tag === 'backdonate')
    return spendThen(backT(args.w), 'positive', s, s1 => attempt(view, s1, { tag, author: signer, ...args }));
  return attempt(view, s, { tag, author: signer, ...args });
}

/* Reactivegas.appFold: the payload or a refusal, authorizations pruned */
function appFold(view, s, signer, ae, theta = vtTheta) {
  const res = appFoldCore(view, withAuth(s), signer, ae, theta);
  return res.ok ? { ...res, state: pruneAuth(res.state) } : res;
}

/* @@CORE:machine:END@@ */

/* @@CORE:events@@ */
const EV = {
  openPurchase:       { it: 'Apri un acquisto',        roles: ['label', 'author'] },
  // interface outcomes: the vote happens in the OTHER machine (KelGroups.Vote)
  // and only its closed verdict crosses the unproved bridge into this one;
  // the responsabile carrier required by Step.lean stays inside the adapter
  grantPermission:    { it: 'Assenso: permesso concesso', roles: ['coll'], external: true },
  denyPermission:     { it: 'Diniego: acquisto negato',  roles: ['coll'], external: true },
  deposit:            { it: 'Accredito',               roles: ['user', 'author'], amount: true },
  withdraw:           { it: 'Prelievo',                roles: ['user', 'author'], amount: true },
  transferCassa:      { it: 'Giro di cassa',           roles: ['from', 'author'], amount: true },
  pledge:             { it: 'Impegno su un acquisto',  roles: ['user', 'coll', 'author'], amount: true },
  acceptPledge:       { it: 'Accetta impegno',         roles: ['coll', 'pendUser', 'author'] },
  refusePledge:       { it: 'Rifiuta impegno',         roles: ['coll', 'pendUser', 'author'] },
  correctPledge:      { it: 'Correggi impegno',        roles: ['coll', 'accUser', 'author'], amount: true },
  closePurchase:      { it: 'Chiudi acquisto',         roles: ['coll', 'author'] },
  failPurchase:       { it: 'Fallisci acquisto',       roles: ['coll', 'author'] },
  donate:             { it: 'Donazione al comune',     roles: ['author'], amount: true },
};

/* @@CORE:events:END@@ */

/* @@CORE:claims@@ */
/* --- Claim manifest: every interface assertion bound to a Lean proof -----
   One row per claim the UI makes. kind: 'teorema' (proved property),
   'definizione' (definitional effect of the cited declaration), or
   'NON PROVATO' (no Lean backing — marked locally where the user meets it).
   file:line points at the declaration in the accepted source snapshot and is
   verified mechanically (CHECK_RECEIPT below + external resolution receipt).
   The browser executes a JavaScript transcription: the binding is mechanical
   (this manifest + Lean-generated trace conformance), not Lean-in-browser —
   that honest limit is itself row 'js-transcription'. */

const CLAIMS = {
  'auth':              { c: 'Ogni evento accolto è dichiarato da un responsabile, salvo l\'impegno e la correzione di un impegno pendente, dichiarati dal titolare dell\'impegno (AUTH)', k: 'teorema', d: 'step_authorized', f: 'lean/Reactivegas/Invariants.lean', l: 728 },
  'referente':         { c: 'Passare la guardia del referente significa essere responsabile ed essere il referente dell\'acquisto', k: 'teorema', d: 'auth_referente_guard_inv', f: 'lean/Reactivegas/Invariants.lean', l: 172 },
  'permitted':         { c: 'La chiusura positiva richiede il permesso del gruppo (L2)', k: 'teorema', d: 'close_permission_to_close', f: 'lean/Reactivegas/Invariants.lean', l: 819 },
  'nopending':         { c: 'La chiusura richiede zero impegni pendenti', k: 'teorema', d: 'close_permission_to_close', f: 'lean/Reactivegas/Invariants.lean', l: 819 },
  'nopending-fail':    { c: 'Anche il fallimento richiede zero impegni pendenti', k: 'teorema', d: 'step_fail_inv', f: 'lean/Reactivegas/Invariants.lean', l: 478 },
  'covered':           { c: 'Da uno stato raggiungibile a gruppo invariato, nessun evento accolto manda sotto zero il conto di un membro (COVERED, L7)', k: 'teorema', d: 'solvent_preserved', f: 'lean/Reactivegas/Invariants.lean', l: 1393 },
  'covered-guards':    { c: 'Passare la guardia dell\'impegno significa autorità, unicità, importo positivo e copertura, come in Lean', k: 'teorema', d: 'pledge_guard_inv', f: 'lean/Reactivegas/Invariants.lean', l: 154 },
  'l8':                { c: 'Un impegno duplicato nello stesso acquisto è rifiutato (L8)', k: 'teorema', d: 'pledge_rejected_when_member', f: 'lean/Reactivegas/Invariants.lean', l: 1479 },
  'l8-preserved':      { c: 'Un impegno accolto conserva l\'unicità degli impegni', k: 'teorema', d: 'pledge_preserves_allUnique', f: 'lean/Reactivegas/Invariants.lean', l: 1507 },
  'exists-coll':       { c: 'Un evento su un acquisto inesistente è rifiutato', k: 'definizione', d: 'pullCollection', f: 'lean/Reactivegas/State.lean', l: 107 },
  'exists-impegno':    { c: "Accettare/rifiutare/correggere richiede che l'impegno esista", k: 'definizione', d: 'splitUser', f: 'lean/Reactivegas/State.lean', l: 89 },
  'atomic':            { c: 'Un tentativo è un passo atomico: rifiutato = stato invariato', k: 'definizione', d: 'step', f: 'lean/Reactivegas/Step.lean', l: 77 },
  'conservation':      { c: 'Ogni evento accolto conserva Σ casse − Σ conti − Σ impegni = 0, se valeva prima (L6)', k: 'teorema', d: 'conservation_preserved', f: 'lean/Reactivegas/Invariants.lean', l: 586 },
  'solvency':          { c: 'Nessun conto di un membro va sotto zero in nessuno stato raggiungibile a gruppo invariato (L7)', k: 'teorema', d: 'not_insolvent_of_reach', f: 'lean/Reactivegas/Invariants.lean', l: 1413 },
  'solvency-reach':    { c: 'La solvibilità vale dallo stato iniziale lungo ogni esecuzione a gruppo invariato', k: 'teorema', d: 'reach_solvent', f: 'lean/Reactivegas/Invariants.lean', l: 1406 },
  'nonneg-impegni':    { c: 'Da uno stato raggiungibile a gruppo invariato, ogni impegno resta non negativo dopo un evento accolto (L7)', k: 'teorema', d: 'solvent_preserved', f: 'lean/Reactivegas/Invariants.lean', l: 1393 },
  'unique':            { c: 'In ogni acquisto, al più un impegno per persona (L8)', k: 'definizione', d: 'uniquePledges', f: 'lean/Reactivegas/Predicates.lean', l: 40 },
  'accredito':         { c: "L'accredito muove insieme conto della persona e cassa del cassiere (+v, +v)", k: 'teorema', d: 'deposit_double_entry', f: 'lean/Reactivegas/Invariants.lean', l: 869 },
  'prelievo':          { c: 'Il prelievo è speculare: conto −v e cassa −v insieme', k: 'teorema', d: 'withdraw_double_entry', f: 'lean/Reactivegas/Invariants.lean', l: 879 },
  'giro':              { c: "Il giro sposta v dalla cassa del mittente a quella dell'autore", k: 'definizione', d: 'step', f: 'lean/Reactivegas/Step.lean', l: 77 },
  'impegno-escrow':    { c: "All'impegno il denaro lascia subito il conto ed entra negli impegni dell'acquisto; il totale del gruppo non cambia (L3)", k: 'teorema', d: 'pledge_escrow_debit', f: 'lean/Reactivegas/Invariants.lean', l: 831 },
  'accept-effect':     { c: 'Un\'accettazione accolta sposta l\'impegno da pendente ad accettato', k: 'teorema', d: 'step_accept_inv', f: 'lean/Reactivegas/Invariants.lean', l: 284 },
  'refuse-refund':     { c: "Il rifiuto restituisce l'impegno pendente, o quello del referente stesso nel proprio acquisto: sul conto della persona finché è un membro, al fondo comune se nel frattempo è uscita o è stata tolta", k: 'definizione', d: 'step', f: 'lean/Reactivegas/Step.lean', l: 77 },
  'correct-conguaglio':{ c: 'La correzione di un impegno accettato conguaglia la differenza sul conto e non può mandarlo sotto zero', k: 'teorema', d: 'step_correct_inv', f: 'lean/Reactivegas/Invariants.lean', l: 414 },
  'close-payout':      { c: 'La chiusura addebita l\'intero raccolto sulla cassa del referente (L4)', k: 'teorema', d: 'close_spends_referente', f: 'lean/Reactivegas/Invariants.lean', l: 851 },
  'close-gone':        { c: "L'acquisto chiuso, negato o fallito sparisce dallo stato: la storia vive solo nel log", k: 'definizione', d: 'step', f: 'lean/Reactivegas/Step.lean', l: 77 },
  'cassa-negativa':    { c: 'La cassa può andare sotto zero (ha pagato il fornitore): la solvibilità copre i conti, non le casse', k: 'definizione', d: 'solvent', f: 'lean/Reactivegas/Predicates.lean', l: 30 },
  'remove-refund-sum': { c: "Alla revoca il totale rimborsato è esattamente l'escrow degli acquisti chiusi", k: 'teorema', d: 'stripCollections_sum', f: 'lean/Reactivegas/State.lean', l: 365 },
  'open-referente':    { c: "Chi apre l'acquisto ne è il referente", k: 'definizione', d: 'step', f: 'lean/Reactivegas/Step.lean', l: 77 },
  'inv-pledge':        { c: 'Un impegno passa solo se le sue guardie Lean valgono (inversione): il rifiuto indica quella che manca', k: 'teorema', d: 'step_pledge_inv', f: 'lean/Reactivegas/Invariants.lean', l: 262 },
  'inv-accept':        { c: 'Un\'accettazione passa solo se le sue guardie Lean valgono (inversione): il rifiuto indica quella che manca', k: 'teorema', d: 'step_accept_inv', f: 'lean/Reactivegas/Invariants.lean', l: 284 },
  'inv-refuse':        { c: 'Il rifiuto di un impegno passa solo se le sue guardie Lean valgono (inversione): l\'esito negato indica quella che manca', k: 'teorema', d: 'step_refuse_inv', f: 'lean/Reactivegas/Invariants.lean', l: 347 },
  'inv-grant':         { c: 'Un assenso passa solo se le sue guardie Lean valgono (inversione): il rifiuto indica quella che manca', k: 'teorema', d: 'step_grant_inv', f: 'lean/Reactivegas/Invariants.lean', l: 197 },
  'inv-deny':          { c: 'Un dissenso passa solo se le sue guardie Lean valgono (inversione): il rifiuto indica quella che manca', k: 'teorema', d: 'step_deny_inv', f: 'lean/Reactivegas/Invariants.lean', l: 211 },
  'refusal-unproved':  { c: 'Per questo rifiuto il toy non lega un lemma di inversione: la spiegazione del rifiuto è NON PROVATA', k: 'NON PROVATO', d: null, f: null, l: null },
  'vote-wellformed':   { c: 'A gruppo invariato, ogni stato raggiunto dal fold di voto è ben formato', k: 'teorema', d: 'KelGroups.Vote.foldVote_wellFormed', f: 'lean/GroupContract/Vote/Invariants.lean', l: 815 },
  'vote-clean':        { c: 'A gruppo invariato, una posizione per persona: sì e no mai insieme, mai duplicati', k: 'teorema', d: 'KelGroups.Vote.ballots_nodup_disjoint', f: 'lean/GroupContract/Vote/Invariants.lean', l: 946 },
  'vote-nostale':      { c: 'A gruppo invariato, nessuna domanda aperta ha già un verdetto: lo sweep chiude tutto ciò che è deciso, nello stesso passo', k: 'teorema', d: 'KelGroups.Vote.open_questions_are_open', f: 'lean/GroupContract/Vote/Invariants.lean', l: 954 },
  'vote-partition':    { c: 'A gruppo invariato, aperte e chiuse partizionano le domande: nessuna sparisce in silenzio e ogni record chiuso ha un verdetto deciso', k: 'teorema', d: 'KelGroups.Vote.questions_partition', f: 'lean/GroupContract/Vote/Invariants.lean', l: 962 },
  'vote-noexpiry':     { c: 'A elettorato invariato, un evento che lascia una domanda com’è la lascia aperta: non c’è una scadenza che la chiuda. Un cambio di elettorato può chiuderla senza nuove schede', k: 'teorema', d: 'KelGroups.Vote.no_expiry', f: 'lean/GroupContract/Vote/Invariants.lean', l: 1021 },
  'vote-franchise':    { c: 'A gruppo invariato, ogni voto registrato fu espresso da un responsabile', k: 'teorema', d: 'KelGroups.Vote.franchise_of_tallies', f: 'lean/GroupContract/Vote/Invariants.lean', l: 1282 },
  'vote-policyfree':   { c: 'Il verdetto dipende dalla soglia solo attraverso il suo valore al numero di chi conta in quella domanda', k: 'teorema', d: 'KelGroups.Vote.verdictOf_threshold_congr', f: 'lean/GroupContract/Vote/Invariants.lean', l: 389 },
  'vote-verdict':      { c: 'Lo sweep decide una domanda collettiva su tutte le schede registrate, anche di chi tace dopo aver votato, con la soglia letta su chi conta, cioè i responsabili presenti e quelli che tacciono avendo votato: sì contro soglia, poi no contro la stessa soglia, altrimenti aperta, e aperta se tacciono tutti. Una domanda di permesso la decide la sola persona designata, con il suo sì o il suo no. La rinuncia e l’uscita di chi l’ha proposta chiudono senza passare di qui', k: 'definizione', d: 'KelGroups.Vote.verdictOf', f: 'lean/GroupContract/Vote/State.lean', l: 112 },
  'vote-threshold-exhibit': { c: 'La soglia scelta dal toy è l’esibizione legacy (n+1)/2 — parametro esplicito, mai un default, consultata solo per le domande collettive: con quattro votanti bastano due sì (o due no: il primo lato a soglia chiude). Una domanda di permesso la decide la sola persona designata', k: 'definizione', d: 'KelGroups.Vote.legacyThreshold', f: 'lean/GroupContract/Vote/Types.lean', l: 43 },
  'vote-place':        { c: 'Cambiare voto sposta la posizione; ripetere lo stesso voto non conta mai doppio', k: 'definizione', d: 'KelGroups.Vote.placeBallot', f: 'lean/GroupContract/Vote/Fold.lean', l: 50 },
  'vote-sweep':        { c: 'Dopo ogni evento di voto accettato lo sweep rivaluta ogni domanda aperta contro l’elettorato attuale e chiude ciò che è deciso; un evento rifiutato non lo esegue', k: 'definizione', d: 'KelGroups.Vote.sweepClosures', f: 'lean/GroupContract/Vote/Fold.lean', l: 73 },
  'vote-apply':        { c: 'Un passo del fold è: validazione; se l’evento è accettato, il suo effetto e poi lo sweep; se è rifiutato, lo stato resta com’è, senza sweep', k: 'definizione', d: 'KelGroups.Vote.applyVoteEvent', f: 'lean/GroupContract/Vote/Fold.lean', l: 138 },
  'vote-validate':     { c: 'Ogni rifiuto del voto è un errore distinto della macchina (notResponsabile, questionNotFound, notProposer, notDesignee)', k: 'definizione', d: 'KelGroups.Vote.validateVoteEvent', f: 'lean/GroupContract/Vote/Validate.lean', l: 56 },
  'vote-renounce':     { c: 'Solo chi ha proposto una domanda può rinunciarvi: la domanda si chiude NEGATIVA con causa rinuncia, il record la conserva com’era', k: 'definizione', d: 'KelGroups.Vote.effectedState', f: 'lean/GroupContract/Vote/Fold.lean', l: 88 },
  'vote-proposer-departed': { c: 'Chi esce dal gruppo porta con sé le sue domande aperte: si chiudono NEGATIVE con causa uscita, nello stesso passo dell’uscita, prima della ricomputazione', k: 'definizione', d: 'KelGroups.Vote.closeProposerQuestions', f: 'lean/GroupContract/Vote/Fold.lean', l: 116 },
  'vote-open-empty':   { c: 'Una domanda si apre con conteggi VUOTI: chi propone non è contato come sì (divergenza deliberata dal legacy)', k: 'definizione', d: 'KelGroups.Vote.applyVoteEvent', f: 'lean/GroupContract/Vote/Fold.lean', l: 138 },
  'vote-admit-plain':  { c: 'Ammettere un membro è un evento semplice, mai una domanda e mai un voto (R-66)', k: 'definizione', d: 'KelGroups.Vote.VoteEvent', f: 'lean/GroupContract/Vote/Event.lean', l: 23 },
  'vote-permission-kind': { c: 'Una domanda-permesso ha esattamente un designato e solo il SUO voto la decide', k: 'definizione', d: 'KelGroups.Vote.QuestionKind', f: 'lean/GroupContract/Vote/Types.lean', l: 62 },
  'vote-closure-cause':{ c: 'Quando è lo sweep a chiudere, la causa registrata è «cambio di elettorato» se sul lato che decide c’è la scheda di chi non conta più, altrimenti «soglia», anche quando è stata la soglia a scendere. La rinuncia e l’uscita di chi ha proposto chiudono con una causa propria, fuori da questa definizione', k: 'definizione', d: 'KelGroups.Vote.closureCause', f: 'lean/GroupContract/Vote/State.lean', l: 137 },
  'comp-routing':      { c: 'Instradamento TOTALE e senza wildcard dei 14 costruttori accettati: voteDerived e = true ↔ route e ≠ direct — provato al pin accettato della composizione', k: 'teorema', d: 'Reactivegas.Composition.voteDerived_iff_not_direct', f: 'lean/Reactivegas/Composition.lean', l: 73, g: 'adea43d922abf1b1eaeecc0c92e1d557d18abb15' },
  'comp-app-verdict':  { c: 'Canale app: l’eliminazione del verdetto è ESAUSTIVA — un ClosureRecord permette un evento esattamente quando chiuse positive o negative; open non permette nulla', k: 'teorema', d: 'Reactivegas.Composition.appDecided_verdict_exhaustive', f: 'lean/Reactivegas/Composition.lean', l: 93, g: 'adea43d922abf1b1eaeecc0c92e1d557d18abb15' },
  'comp-witness':      { c: 'Testimone di raggiungibilità (anti-vacuità) del canale app: usa zeroThreshold, quindi NON è MAI evidenza della forza reale della soglia', k: 'definizione', d: 'Reactivegas.Composition.productionVerdictWitness', f: 'lean/Reactivegas/Composition.lean', l: 106, g: 'adea43d922abf1b1eaeecc0c92e1d557d18abb15' },
  'kg-admission':      { c: 'Appartenenza: date le verifiche del server su firma, registro e testa del gruppo, con contratto e server che identificano le azioni allo stesso modo e, alla fondazione, con il gruppo nominato dal fondatore, la cui identità è stata creata per quel gruppo, e contando come ospitate le identità create per il gruppo, il contratto ammette un’azione esattamente quando la ammette il server di kelgroups. Il toy non modella firme, legami né identità senza registro ospitato', k: 'teorema', d: 'KelGroups.admits_iff_admissible', f: 'lean/GroupContract/Invariants.lean', l: 200 },
  'kg-last-admin':     { c: 'Un gruppo con membri ha sempre almeno un responsabile', k: 'teorema', d: 'KelGroups.history_keeps_an_admin', f: 'lean/GroupContract/Invariants.lean', l: 174 },
  'kg-listed-once':    { c: 'Ogni membro compare una volta sola nel gruppo che l’applicazione legge, se i nomi distinguono le identità', k: 'teorema', d: 'KelGroups.history_view_listed_once', f: 'lean/GroupContract/Invariants.lean', l: 182 },
  'kg-same-step':      { c: 'Le conseguenze di un cambio di appartenenza avvengono nello stesso passo e non possono rifiutarlo', k: 'teorema', d: 'KelGroups.action_runs_hooks', f: 'lean/GroupContract/Invariants.lean', l: 69 },
  'kg-refused-event':  { c: 'Un evento che le regole dell’applicazione rifiutano, o non sanno leggere, sta nella catena del gruppo ma non conta: lo stato dell’applicazione è quello che danno i soli fatti del gruppo. Chi scrive con il programma non lo spedisce: il registro di sessione di questo toy conserva solo i passi applicati', k: 'teorema', d: 'KelGroups.refused_event_counts_nothing', f: 'lean/GroupContract/Invariants.lean', l: 135 },
  'kg-comune':         { c: 'Se nessuna identità è nominata come il fondo comune, il fondo non è mai un membro', k: 'teorema', d: 'Reactivegas.history_comune_not_a_member', f: 'lean/Reactivegas/Invariants.lean', l: 2045 },
  'kg-solvency':       { c: 'Se nessuna identità è nominata come il fondo comune, lungo ogni storia del gruppo, ingressi e uscite compresi, il conto di un membro non va mai sotto zero', k: 'teorema', d: 'Reactivegas.member_accounts_never_negative', f: 'lean/Reactivegas/Invariants.lean', l: 2054 },
  'ev-donate':         { c: 'donate è direct: passa solo se l\'autore è un membro, v è positivo e il suo conto lo copre, e sposta v dal suo conto al conto comune riservato (inversione)', k: 'teorema', d: 'Reactivegas.step_donate_inv', f: 'lean/Reactivegas/Invariants.lean', l: 553 },
  'ev-backdonate':     { c: 'backdonate passa solo se l\'autore è responsabile, w è positivo, il comune copre la quota di ogni membro elencato e il veto consente: ogni membro riceve w e il comune la paga (inversione). Alla radice spende una chiusura legata a w (riga auth-backdonate); il cammino di governo del toy rifiuta comunque un backdonate importato — limite del toy', k: 'teorema', d: 'Reactivegas.step_backdonate_inv', f: 'lean/Reactivegas/Invariants.lean', l: 566 },
  'kg-setinsert':      { c: 'L’inserimento di posizione è idempotente per costruzione (substrato condiviso)', k: 'definizione', d: 'KelGroups.setInsert', f: 'lean/GroupContract/Types.lean', l: 14 },
  'kg-majority':       { c: 'Soglia legacy (n+1)/2 dei responsabili: 0,1,1,2,2,3 per 0–5', k: 'teorema', d: 'Reactivegas.legacyThreshold_table', f: 'lean/Reactivegas/Invariants.lean', l: 2198 },
  'kg-tie':            { c: 'Con un numero pari di responsabili la soglia (n+1)/2 non è una maggioranza stretta: 2·soglia ≤ n', k: 'teorema', d: 'Reactivegas.legacyThreshold_not_strict_on_even', f: 'lean/Reactivegas/Invariants.lean', l: 2202 },
  'join-vote-econ':    { c: 'PONTE voto → economia alla radice (#76): se la radice di produzione applica grantPermission c, dopo aver elaborato ciò che era già scaduto prima dell’azione c’era un’autorizzazione viva positiva legata all’acquisto c, e subito dopo la spesa le autorizzazioni vive sono tratte dalle restanti; poi si applicano le conseguenze di ciò che l’azione causa. Senza quell’autorizzazione non lo applica. Il browser ne esegue la trascrizione (riga js-transcription)', k: 'teorema', d: 'Reactivegas.Composition.apply_grant_spends', f: 'lean/Reactivegas/CompositionRoot.lean', l: 316 },
  'auth-deny':         { c: 'Se la radice applica denyPermission c, dopo aver elaborato ciò che era già scaduto prima dell’azione c’era un’autorizzazione viva negativa legata all’acquisto c, e subito dopo la spesa le autorizzazioni vive sono tratte dalle restanti; poi si applicano le conseguenze di ciò che l’azione causa. Senza, non lo applica (#76)', k: 'teorema', d: 'Reactivegas.Composition.apply_deny_spends', f: 'lean/Reactivegas/CompositionRoot.lean', l: 377 },
  'auth-deny-voted':   { c: 'Se la radice applica denyPermission c, l’autorizzazione negativa che incontra viene da una domanda decisa dai voti: non da una ritirata da chi l’ha posta, né da una di chi è uscito', k: 'teorema', d: 'Reactivegas.Composition.deny_needs_votes', f: 'lean/Reactivegas/CompositionRefund.lean', l: 1168 },
  'auth-backdonate':   { c: 'Se la radice applica backdonate w, dopo aver elaborato ciò che era già scaduto prima dell’azione c’era un’autorizzazione viva positiva legata alla quota w stessa, e subito dopo la spesa le autorizzazioni vive sono tratte dalle restanti; poi si applicano le conseguenze di ciò che l’azione causa. Senza, non lo applica (#76)', k: 'teorema', d: 'Reactivegas.Composition.apply_backdonate_spends', f: 'lean/Reactivegas/CompositionRoot.lean', l: 336 },
  'auth-provenance':   { c: 'In ogni storia di produzione (dalla catena vuota, per azioni ammesse), ogni autorizzazione viva ha fra le chiusure registrate (votes.closed) un record con lo stesso id di domanda e lo stesso verdetto (#76)', k: 'teorema', d: 'Reactivegas.Composition.liveBacked_of_history', f: 'lean/Reactivegas/CompositionRoot.lean', l: 696 },
  'auth-latest':       { c: 'Dopo un passo di voto, per ogni acquisto e per ogni quota l’autorizzazione viva è quella dell’ultima domanda su quella cosa che i voti del passo hanno deciso. Se i voti non ne hanno decisa nessuna resta quella che c’era: una domanda ritirata, o di chi è uscito, non toglie nulla, e lascia il proprio no soltanto se non c’era niente (#136). Il browser ne esegue la trascrizione (riga js-transcription)', k: 'teorema', d: 'Reactivegas.Composition.syncAuth_about', f: 'lean/Reactivegas/CompositionRoot.lean', l: 155 },
  'auth-one':          { c: 'In ogni storia di produzione c’è al più un’autorizzazione viva per ciascun acquisto e per ciascuna quota (#136)', k: 'teorema', d: 'Reactivegas.Composition.oneAnswerPerThing_of_history', f: 'lean/Reactivegas/CompositionRoot.lean', l: 809 },
  'vote-model-status': { c: 'Lungo il fold, a elettorato invariato e con i soli eventi di voto (apertura, scheda, rinuncia: l’uscita di chi propone non è fra questi), gli stati del modello di voto richiesto (#54) sono ben formati: prova senza sorry', k: 'teorema', d: 'KelGroups.Vote.foldVote_wellFormed', f: 'lean/GroupContract/Vote/Invariants.lean', l: 815 },
  'done-list':         { c: "L'elenco «acquisti completati» è ricostruzione del toy: la macchina non conserva gli acquisti chiusi", k: 'NON PROVATO', d: null, f: null, l: null },
  'toy-cap':           { c: 'Il limite 500 su accrediti e giri è del toy: la macchina Lean non ha limite superiore', k: 'NON PROVATO', d: null, f: null, l: null },
  'names':             { c: 'Nomi ed etichette sono decorazione del toy, fuori dallo stato macchina', k: 'NON PROVATO', d: null, f: null, l: null },
  'js-transcription':  { c: 'Il browser esegue una trascrizione JavaScript: il legame con Lean è meccanico (manifesto + tracce generate da Lean), non esecuzione Lean', k: 'NON PROVATO', d: null, f: null, l: null },
};

/* Bound mechanically by the committed gate at the repository root:
   `node economics-simulator-claim-gate.mjs` (add `--selftest` for the three
   negative controls). `decls` must equal the citation set the gate extracts
   from CLAIMS above (no second hand-copied list), and `sha` must equal the
   sha256 of the output of the #check driver the gate GENERATES from that
   extraction and runs fresh in the repository lake environment. The gate
   exits nonzero on any dangling citation, hash drift, or binding mismatch. */
const CHECK_RECEIPT = {
  sha: 'f28583132e0fa371c4a84b4edc83ca892a3ee8c0bc3b4a72e963d3d2b38be206',
  decls: [
    'KelGroups.Vote.QuestionKind', 'KelGroups.Vote.VoteEvent',
    'KelGroups.Vote.applyVoteEvent', 'KelGroups.Vote.ballots_nodup_disjoint',
    'KelGroups.Vote.closeProposerQuestions', 'KelGroups.Vote.closureCause',
    'KelGroups.Vote.effectedState', 'KelGroups.Vote.foldVote_wellFormed',
    'KelGroups.Vote.franchise_of_tallies', 'KelGroups.Vote.legacyThreshold',
    'KelGroups.Vote.no_expiry', 'KelGroups.Vote.open_questions_are_open',
    'KelGroups.Vote.placeBallot', 'KelGroups.Vote.questions_partition',
    'KelGroups.Vote.sweepClosures', 'KelGroups.Vote.validateVoteEvent',
    'KelGroups.Vote.verdictOf', 'KelGroups.Vote.verdictOf_threshold_congr',
    'KelGroups.admits_iff_admissible',
    'KelGroups.history_keeps_an_admin', 'KelGroups.history_view_listed_once',
    'KelGroups.action_runs_hooks',
    'KelGroups.refused_event_counts_nothing', 'KelGroups.setInsert',
    'Reactivegas.Composition.apply_backdonate_spends',
    'Reactivegas.Composition.apply_deny_spends',
    'Reactivegas.Composition.deny_needs_votes',
    'Reactivegas.Composition.oneAnswerPerThing_of_history',
    'Reactivegas.Composition.syncAuth_about',
    'Reactivegas.Composition.apply_grant_spends',
    'Reactivegas.Composition.liveBacked_of_history',
    'Reactivegas.history_comune_not_a_member',
    'Reactivegas.legacyThreshold_not_strict_on_even',
    'Reactivegas.legacyThreshold_table',
    'Reactivegas.member_accounts_never_negative',
    'Reactivegas.step_backdonate_inv', 'Reactivegas.step_donate_inv',
    'auth_referente_guard_inv', 'close_permission_to_close',
    'close_spends_referente', 'conservation_preserved', 'deposit_double_entry',
    'not_insolvent_of_reach', 'pledge_escrow_debit', 'pledge_guard_inv',
    'pledge_preserves_allUnique', 'pledge_rejected_when_member',
    'pullCollection', 'reach_solvent', 'solvent', 'solvent_preserved',
    'splitUser', 'step', 'step_accept_inv', 'step_authorized',
    'step_correct_inv', 'step_deny_inv', 'step_fail_inv', 'step_grant_inv',
    'step_pledge_inv', 'step_refuse_inv', 'stripCollections_sum',
    'uniquePledges', 'withdraw_double_entry',
  ],
  /* The accepted composition pin: an immutable COMMIT, never a branch. The
     gate resolves it fresh, requires exactly this tree, verifies the cited
     declarations' file:line inside the pinned source, and re-derives each
     status by elaborating the pinned module in a scratch checkout on every
     run (#print axioms; the #guard witnesses fail the build if false). The
     three theorems are separate statements about separate premises — never
     one join, never machine equivalence, never proof that every economic
     event originated from a vote. */
  composition: {
    commit: 'adea43d922abf1b1eaeecc0c92e1d557d18abb15',
    tree: '01aa57f0aef7c7524dcc1310612d17e22be4a9f9',
    decls: {
      'Reactivegas.Composition.voteDerived_iff_not_direct': 'provato',
      'Reactivegas.Composition.appDecided_verdict_exhaustive': 'provato',
      'Reactivegas.Composition.productionVerdictWitness': 'provato',
    },
  },
  /* Derived, never hand-assigned: for every citation above the gate runs
     `#print axioms <decl>` fresh and classifies it `provato` (no sorryAx)
     or `enunciato` (depends on sorryAx: stated, not yet proved). This map
     must equal that fresh derivation or the gate exits RED. The UI renders
     the three states (provato / enunciato, non dimostrato / NON PROVATO)
     from here — a sorry-backed citation can never render as proved. */
  axioms: {
    'KelGroups.Vote.QuestionKind': 'provato',
    'KelGroups.Vote.VoteEvent': 'provato',
    'KelGroups.Vote.applyVoteEvent': 'provato',
    'KelGroups.Vote.ballots_nodup_disjoint': 'provato',
    'KelGroups.Vote.closeProposerQuestions': 'provato',
    'KelGroups.Vote.closureCause': 'provato',
    'KelGroups.Vote.effectedState': 'provato',
    'KelGroups.Vote.foldVote_wellFormed': 'provato',
    'KelGroups.Vote.franchise_of_tallies': 'provato',
    'KelGroups.Vote.legacyThreshold': 'provato',
    'KelGroups.Vote.no_expiry': 'provato',
    'KelGroups.Vote.open_questions_are_open': 'provato',
    'KelGroups.Vote.placeBallot': 'provato',
    'KelGroups.Vote.questions_partition': 'provato',
    'KelGroups.Vote.sweepClosures': 'provato',
    'KelGroups.Vote.validateVoteEvent': 'provato',
    'KelGroups.Vote.verdictOf': 'provato',
    'KelGroups.Vote.verdictOf_threshold_congr': 'provato',
    'KelGroups.action_runs_hooks': 'provato',
    'KelGroups.admits_iff_admissible': 'provato',
    'KelGroups.history_keeps_an_admin': 'provato',
    'KelGroups.history_view_listed_once': 'provato',
    'KelGroups.refused_event_counts_nothing': 'provato',
    'KelGroups.setInsert': 'provato',
    'Reactivegas.Composition.apply_backdonate_spends': 'provato',
    'Reactivegas.Composition.apply_deny_spends': 'provato',
    'Reactivegas.Composition.deny_needs_votes': 'provato',
    'Reactivegas.Composition.apply_grant_spends': 'provato',
    'Reactivegas.Composition.liveBacked_of_history': 'provato',
    'Reactivegas.Composition.oneAnswerPerThing_of_history': 'provato',
    'Reactivegas.Composition.syncAuth_about': 'provato',
    'Reactivegas.history_comune_not_a_member': 'provato',
    'Reactivegas.legacyThreshold_not_strict_on_even': 'provato',
    'Reactivegas.legacyThreshold_table': 'provato',
    'Reactivegas.member_accounts_never_negative': 'provato',
    'Reactivegas.step_backdonate_inv': 'provato',
    'Reactivegas.step_donate_inv': 'provato',
    'auth_referente_guard_inv': 'provato',
    'close_permission_to_close': 'provato',
    'close_spends_referente': 'provato',
    'conservation_preserved': 'provato',
    'deposit_double_entry': 'provato',
    'not_insolvent_of_reach': 'provato',
    'pledge_escrow_debit': 'provato',
    'pledge_guard_inv': 'provato',
    'pledge_preserves_allUnique': 'provato',
    'pledge_rejected_when_member': 'provato',
    'pullCollection': 'provato',
    'reach_solvent': 'provato',
    'solvent': 'provato',
    'solvent_preserved': 'provato',
    'splitUser': 'provato',
    'step': 'provato',
    'step_accept_inv': 'provato',
    'step_authorized': 'provato',
    'step_correct_inv': 'provato',
    'step_deny_inv': 'provato',
    'step_fail_inv': 'provato',
    'step_grant_inv': 'provato',
    'step_pledge_inv': 'provato',
    'step_refuse_inv': 'provato',
    'stripCollections_sum': 'provato',
    'uniquePledges': 'provato',
    'withdraw_double_entry': 'provato',
  },
  sources: {
    'lean/Reactivegas/Types.lean': '7c302178b3ab9bf1968a04dd93a5556b364c6a23ffa48ebdd82ad4c5ae7f3df7',
    'lean/Reactivegas/State.lean': '3701418a7cb91543309f708ab187c49ea6655411bc83c4fa4aa1c28f86b430b6',
    'lean/Reactivegas/Step.lean': '4ec86aed767d2a6c48bf94762f7a647cdff292b2e2422a9063c8ce427b975e77',
    'lean/Reactivegas/Predicates.lean': '661871259b70d69183e5c8fde672ac6c164dccc22432914a4f7d900b1f97458e',
    'lean/Reactivegas/Invariants.lean': 'a882f51c346ac6869e93a8b49a92952b34e3aff189b707460bf0f7567de134ef',
    'lean/Reactivegas/Composition.lean': 'f0adb7ffedce293b46797b626bde1dcb077fa7fd4a30d4a3077b9ffd54a0b754',
    'lean/Reactivegas/Mirrors.lean': '5e3a86692f8e91dff294ceaefc6cce81933227d647c8405939b339711f9cd81e',
    'lean/Reactivegas/CompositionRoot.lean': 'c627540b681468b7ec655e0c2aea7be3742b3138976287a9f80d8bb9db2fd0e2',
    'lean/Reactivegas/CompositionRefund.lean': '00a7c950433ef073f97bdf28b723c49c768f597417fead76747e77a24338302a',
    'lean/GroupContract.lean': '38c11dbe83bfdccf86523eb131c98726ad1803b989ede1bd4adaab4d72c4cad0',
    'lean/GroupContract/Integration.lean': 'af23a8b33d53dbda5cd1ccfa1c6132f7cbb5f7186e78dd7733d95157ff727c09',
    'lean/GroupContract/Invariants.lean': 'c0a637c1696ded27ea7d8b6d8f52984a614c9647974be2a588475c51b4107661',
    'lean/GroupContract/Mirrors.lean': 'd53a2bf222b5cca98bdddc61dc13d28539bf5cbfcfaef27424dc95888c221ee2',
    'lean/GroupContract/Reading.lean': 'bd9e758314902b6e23ab3e9d75db97274c73c19339cca20bb8536a393e486acd',
    'lean/GroupContract/AlwaysRead.lean': '17fb71d82342a1c3aafee22ae570a1ceed9a4c4202148bc152d9f53369788dbb',
    'lean/GroupContract/NeverBack.lean': '29f409fa12c2e9645ee8014ff56f5ac64a1e35f45e5084a125a4670337d08305',
    'lean/GroupContract/Ready.lean': 'bcd5bb9b2602939c3aed36016e10e1474378e378184aab989a2c224ab72aff9a',
    'lean/GroupContract/Versions.lean': '979ab45ad43bfb56f3cbe6986d4c4e1bcc4a096fb41176a13a82c76a6c20a9f8',
    'lean/GroupContract/Types.lean': 'd3ec71bc17b94e6706fc4f5e8657e2f837ffba57e161b6d3293087dd798dc011',
    'lean/GroupContract/View.lean': '9712cfd5f894c1ace862b1d000f7a975268963e4c1f2da0338eec369c65d05da',
    'lean/GroupContract/Vote/BallotCast.lean': '0ea08ba5c70ac1d951e0e3875f3d8bad54eadb77f6413f2f302a9c259a661bbf',
    'lean/GroupContract/Vote/Event.lean': 'dc6d949a06839b034df2cbe1b48a81760efd63ae2893a58c708a2f81f0ad9d65',
    'lean/GroupContract/Vote/Fold.lean': '99a68a229dda71f46bdebe8e9f8b30ab9837520644d2f5b7131dcbd936091a2e',
    'lean/GroupContract/Vote/Invariants.lean': '4332b68384aad09af699a4b1d80f544f8f61acab52befbe75a35709b1cff56a5',
    'lean/GroupContract/Vote/State.lean': 'd84778df0d83582e70608aa99724141cffd424ae8e11753e58f9a35d1c191b4d',
    'lean/GroupContract/Vote/Tests.lean': 'f337bd09c8f277fe29b229deb8459a11488ae4e0ece906c7caa9e5e401299470',
    'lean/GroupContract/Vote/Types.lean': 'fc5c8501d4ffbf2a05f8f66229904b11997dcdd5d72793d3af469ba0180de98f',
    'lean/GroupContract/Vote/Validate.lean': '804838f65b090ff94ca63d979efa6fb17a4c115c2940f7152311005f4e473374',
  },
  /* Per-source immutable commit pins. Each pin is a commit HEAD descends from,
     whose blob sha256 equals the recorded source hash. Citation permalinks
     must use these SHAs, never a branch. Derived independently from the
     receipt hashes; not copied from a guessed branch tip. */
  sourcePins: {
    'lean/Reactivegas/Types.lean': '5050e88e2f45f9ce0affd8f9840d4b3d55860345',
    'lean/Reactivegas/State.lean': 'c45f58072dddcdfd6e64d043aba4d58b1fbbef85',
    'lean/Reactivegas/Step.lean': '90b2c6b393d49844ad5bd4cf33a5dcfa36782e5f',
    'lean/Reactivegas/Predicates.lean': '73b029ed3bcbf1a60fe5d561bdc3e66dc1a42e2b',
    'lean/Reactivegas/Invariants.lean': '90b2c6b393d49844ad5bd4cf33a5dcfa36782e5f',
    'lean/Reactivegas/Composition.lean': 'adea43d922abf1b1eaeecc0c92e1d557d18abb15',
    'lean/Reactivegas/Mirrors.lean': 'd0805ae909887785035ba3feecce1bf438c2222d',
    'lean/Reactivegas/CompositionRoot.lean': '73b029ed3bcbf1a60fe5d561bdc3e66dc1a42e2b',
    'lean/Reactivegas/CompositionRefund.lean': '9d80fb3e1e58eb29dd2c0bd3c4c574903251a3da',
    'lean/GroupContract.lean': '0f4cc5043c2b29c59a01bd6a82ed38f0cc4879b3',
    'lean/GroupContract/Integration.lean': 'a5961841b7e2c52d819e1311707831b992cc8bdf',
    'lean/GroupContract/Invariants.lean': 'b5b12be0233faf13633ee12136fa435c822fdfe6',
    'lean/GroupContract/Mirrors.lean': '95f55102e92847ea512bafc9f0f656a324b2e641',
    'lean/GroupContract/Reading.lean': '47a5e036cc2b7278d392f38ddd8f6fdd211f1347',
    'lean/GroupContract/AlwaysRead.lean': '0f4cc5043c2b29c59a01bd6a82ed38f0cc4879b3',
    'lean/GroupContract/NeverBack.lean': '47a5e036cc2b7278d392f38ddd8f6fdd211f1347',
    'lean/GroupContract/Ready.lean': 'fad723dfa3f110b299ba6ab50341d1d87964231b',
    'lean/GroupContract/Versions.lean': '0f4cc5043c2b29c59a01bd6a82ed38f0cc4879b3',
    'lean/GroupContract/Types.lean': 'adea43d922abf1b1eaeecc0c92e1d557d18abb15',
    'lean/GroupContract/View.lean': 'adea43d922abf1b1eaeecc0c92e1d557d18abb15',
    'lean/GroupContract/Vote/BallotCast.lean': '95f55102e92847ea512bafc9f0f656a324b2e641',
    'lean/GroupContract/Vote/Event.lean': '2fb994b3816996df26cf347ad81bce1e101d66fe',
    'lean/GroupContract/Vote/Fold.lean': '2fb994b3816996df26cf347ad81bce1e101d66fe',
    'lean/GroupContract/Vote/Invariants.lean': '95f55102e92847ea512bafc9f0f656a324b2e641',
    'lean/GroupContract/Vote/State.lean': 'ff1b70a5ed09a4264978ec5f383897b7d64a6435',
    'lean/GroupContract/Vote/Tests.lean': 'ff1b70a5ed09a4264978ec5f383897b7d64a6435',
    'lean/GroupContract/Vote/Types.lean': 'adea43d922abf1b1eaeecc0c92e1d557d18abb15',
    'lean/GroupContract/Vote/Validate.lean': 'dfefd4b6aea8bf7aca83b0ccaf6e1de8a5e601c5',
  },
};

// guard badge label → claim id
const GUARD_CLAIMS = {
  'AUTH': 'auth', 'REFERENTE': 'referente', 'PERMITTED (L2)': 'permitted',
  'NO-PENDING (L4)': 'nopending', 'COVERED (L7)': 'covered', 'L8': 'l8',
};
// event constructor → effect claim ids. This is the CLAIM COVERAGE table
// over the accepted pin's constructors:
// claimAudit and the committed gate require every pinned constructor to
// carry rows, with route-appropriate composition rows on the non-direct
// ones (an omitted constructor or a hand-trimmed route is RED).
const TAG_CLAIMS = {
  openPurchase: ['open-referente'],
  grantPermission: ['join-vote-econ', 'auth-provenance', 'auth-latest', 'auth-one', 'comp-routing', 'comp-app-verdict'],
  denyPermission: ['join-vote-econ', 'auth-deny', 'auth-deny-voted', 'auth-provenance', 'auth-latest', 'auth-one', 'comp-routing', 'comp-app-verdict', 'close-gone'],
  deposit: ['accredito'], withdraw: ['prelievo'], transferCassa: ['giro', 'conservation'],
  donate: ['ev-donate'],
  backdonate: ['ev-backdonate', 'comp-routing', 'comp-app-verdict', 'join-vote-econ', 'auth-backdonate', 'auth-provenance', 'auth-latest', 'auth-one'],
  pledge: ['impegno-escrow'], acceptPledge: ['accept-effect'],
  refusePledge: ['refuse-refund'], correctPledge: ['correct-conguaglio'],
  closePurchase: ['close-payout', 'cassa-negativa', 'close-gone'],
  failPurchase: ['close-gone'],
};

/* Three derived proof states, never hand-assigned per row:
   'npv'  — NON PROVATO: no Lean declaration at all;
   'enun' — enunciato, non dimostrato: the citation exists and typechecks but
            `#print axioms` shows it depends on sorryAx (CHECK_RECEIPT.axioms,
            derived fresh by the committed gate on every run);
   'ok'   — provato: the citation exists and is sorry-free.
   A citation missing from the axioms map counts as 'enun', never 'ok':
   inability to classify must not render as proved (claimAudit flags it). */
function proofState(id) {
  const r = CLAIMS[id];
  if (!r || r.k === 'NON PROVATO' || !r.d) return 'npv';
  // rows carrying `g` cite the accepted composition PIN, whose status the
  // gate re-derives by elaborating the pinned module fresh
  if (r.g) return CHECK_RECEIPT.composition.decls[r.d] === 'provato' ? 'ok' : 'enun';
  return CHECK_RECEIPT.axioms[r.d] === 'provato' ? 'ok' : 'enun';
}

/* @@CORE:claims:END@@ */

/* @@CORE:audit@@ */
/* selftest gate: the manifest cannot be fictional or unmarked */
function claimAudit() {
  const bad = [];
  const KINDS = ['teorema', 'definizione', 'NON PROVATO'];
  for (const [id, r] of Object.entries(CLAIMS)) {
    if (!r.c || !KINDS.includes(r.k)) { bad.push(id + ': forma non valida'); continue; }
    if (r.k === 'NON PROVATO') {
      if (r.d !== null) bad.push(id + ': NON PROVATO con dichiarazione');
    } else if (r.g) {
      // a pinned-commit citation: bound to the accepted composition pin
      if (r.g !== CHECK_RECEIPT.composition.commit)
        bad.push(id + ': pin diverso dalla composizione accettata');
      if (!r.d || !['provato', 'enunciato'].includes(CHECK_RECEIPT.composition.decls[r.d]))
        bad.push(id + ': stato non derivato al pin per ' + r.d);
      if (!r.f || !Number.isInteger(r.l) || r.l <= 0)
        bad.push(id + ': sorgente/riga non validi');
    } else {
      if (!r.d || !CHECK_RECEIPT.decls.includes(r.d))
        bad.push(id + ': dichiarazione senza ricevuta di verifica');
      if (!r.f || !Number.isInteger(r.l) || r.l <= 0 || !CHECK_RECEIPT.sources[r.f])
        bad.push(id + ': sorgente/riga non validi');
      if (!['provato', 'enunciato'].includes(CHECK_RECEIPT.axioms[r.d]))
        bad.push(id + ': stato assiomi non derivato per ' + r.d);
    }
  }
  // the axioms map may not invent entries the citation set does not contain
  for (const d of Object.keys(CHECK_RECEIPT.axioms))
    if (!CHECK_RECEIPT.decls.includes(d))
      bad.push('assiomi per dichiarazione non citata: ' + d);
  // exhaustive constructor coverage over the ACCEPTED pin's route table:
  // every constructor carries claim rows; every non-direct constructor
  // carries the routing theorem, its route-form theorem, and the vote → economy
  // join row (#76's root spend); the witness row must keep its zeroThreshold caveat
  for (const [tag2, route] of Object.entries(EVENT_ROUTES)) {
    const ids2 = TAG_CLAIMS[tag2] || [];
    if (!ids2.length) { bad.push('costruttore senza righe di manifesto: ' + tag2); continue; }
    if (route !== 'direct') {
      const need = ['comp-routing', 'join-vote-econ', 'comp-app-verdict'];
      for (const nid of need)
        if (!ids2.includes(nid)) bad.push(`costruttore ${tag2} (${route}) senza riga ${nid}`);
    }
  }
  for (const tag2 of Object.keys(TAG_CLAIMS))
    if (!EVENT_ROUTES[tag2]) bad.push('riga di copertura per costruttore non instradato: ' + tag2);
  for (const tag2 of Object.keys(EV))
    if (!EVENT_ROUTES[tag2]) bad.push('evento della macchina fuori dall\'instradamento accettato: ' + tag2);
  if (!CLAIMS['comp-witness'].c.includes('zeroThreshold'))
    bad.push('riga del testimone senza l\'avvertenza zeroThreshold');
  for (const g of Object.values(GUARD_CLAIMS))
    if (!CLAIMS[g]) bad.push('guardia senza riga: ' + g);
  for (const ids of Object.values(TAG_CLAIMS))
    for (const i of ids) if (!CLAIMS[i]) bad.push('tag senza riga: ' + i);
  // derived refusal coverage: a binding without a verified inversion theorem
  // is a claim about Lean that Lean was not asked to confirm
  for (const [tag, rowId] of Object.entries(REFUSAL_PROOFS)) {
    const row = CLAIMS[rowId];
    if (!EV[tag]) bad.push('inversione per evento inesistente: ' + tag);
    if (!row || row.k !== 'teorema' || !row.d || !CHECK_RECEIPT.decls.includes(row.d))
      bad.push('inversione non verificata per: ' + tag);
  }
  const inv = refusalInventory();
  if (inv.proven.length + inv.missing.length !== inv.events.length)
    bad.push('inventario inversioni incoerente');
  return bad;
}

/* @@CORE:audit:END@@ */

/* @@CORE:laws@@ */
function lawViolations(s) {
  const out = [];
  // conservation: sumBal casse − sumBal conti − escrowSum collections = 0
  if (sumBal(s.casse) - sumBal(s.conti) - escrowSum(s.collections) !== 0)
    out.push('conservation (L6)');
  // solvent, first conjunct (Predicates.solvent): every MEMBER conto ≥ 0.
  // The reserved comune conto may legitimately go negative — that is the
  // stall the machine refuses to spend from, not an insolvency.
  if (s.conti.some(([k, v]) => k !== COMUNE_KEY && v < 0)) out.push('solvent (L7): conto negativo');
  for (const col of s.collections) {
    const all = [...col.accepted, ...col.pending];
    // solvent, second conjunct: every pledged amount non-negative
    if (all.some(p => p.amount < 0)) out.push(`solvent (L7): impegno negativo in «${lbl(col.id)}»`);
    // uniquePledges: p.user = q.user → p = q
    outer:
    for (let i = 0; i < all.length; i++)
      for (let j = i + 1; j < all.length; j++)
        if (all[i].user === all[j].user && all[i].amount !== all[j].amount) {
          out.push(`uniquePledges (L8) in «${lbl(col.id)}»`);
          break outer;
        }
  }
  return out;
}

/* @@CORE:laws:END@@ */

/* @@CORE:trace@@ */
/* --- Trace interchange (reactivegas-integrated.trace, version 2) -----------
   LEAN_TRACES_V1 below is the verbatim output of the COMMITTED producer
   lean/TraceDriverV1.lean: the seed envelopes emitted by the production step
   Reactivegas.apply from the empty chain, the founding being a step like any
   other. Reproduce from a clean checkout with:
   `cd lean && lake env lean TraceDriverV1.lean`; the committed verifier at
   the repository root, `node economics-simulator-trace-gate.mjs`,
   regenerates it fresh, compares byte/structure against this fixture, and
   replays every envelope through THIS page's own production
   `traceConformance` (add `--selftest` for the negative controls).
   Raw output sha256:
   99a75b2ce9e031e044c5c45b523b3958908d8fbe33bfdafcdb44d420c213a73e
   Each step carries its input aggregate, the signer, the event and what the
   production step left: the aggregate with the roster and responsabili
   kelgroups computes from the chain, or the refusal. Nothing here is
   hand-written or JS-generated. Trace A is the membership journey; traces B
   (#76: grant, deny and backdonation each spending a closure of a question
   bound to its target, and the refused unbound, spent, mis-targeted and
   wrong-verdict spends and binds), C (the #81 V-5 closures and S-12
   refusals, on the Reactivegas.Lifecycle departure fixture), D (the
   membership refusals and a member's own leave), E (the sole founder's
   leave) and F (what a negative common fund holds back and what it does
   not): B, C, D and F also record
   refused steps, replayed with { withRefusals: true }: the transcription
   must refuse them too and leave the aggregate unchanged. A removal or a
   change of role is a proposal and its approvals; its consequences run in the
   step of the approval that carries it. */


const LEAN_TRACES_V1 = {"A":{"initial":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"schema":"reactivegas-integrated.trace","steps":[{"event":"genesis","input":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"result":{"aggregate":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"changes":[{"memberAdded":"anna"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"bruno"}},"input":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"memberAdded":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"bruno"}}},"input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"adminGranted":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"app":{"deposit":{"user":"bruno","v":100}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[],"conti":[["bruno",100]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"openPurchase":{"c":10}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[],"conti":[["bruno",100]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",100]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":10,"user":"bruno","v":30}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",100]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",70]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openPurchase":{"c":11}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",70]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",70]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":11,"user":"bruno","v":20}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",70]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"add":{"key":"elena"}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","bruno","anna"]},"changes":[{"memberAdded":"elena"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"elena"}}},"input":{"adminKeys":["bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","bruno","anna"]},"changes":[{"adminGranted":"elena"}],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openQuestion":{"kind":"collective","questionId":"q:sconto"}}},"input":{"adminKeys":["elena","bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[["q:sconto",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["elena","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"q:sconto"}}},"input":{"adminKeys":["elena","bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[["q:sconto",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["elena","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[["q:sconto",{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["elena","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"remove":{"key":"bruno"}}},"input":{"adminKeys":["elena","bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[["q:sconto",{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["elena","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[["q:sconto",{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["elena","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["elena","bruno","anna"],"members":["elena","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":11,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":30,"user":"bruno"}],"id":10,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[["q:sconto",{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["elena","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","anna"],"members":["elena","anna"],"payload":{"casse":[["anna",100],["bruno",0]],"collections":[],"conti":[["bruno",0],["comune",100]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","anna"]},"changes":[{"memberRemoved":"bruno"}],"tag":"applied"},"signer":"elena"}],"version":2},"B":{"initial":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"schema":"reactivegas-integrated.trace","steps":[{"event":"genesis","input":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"result":{"aggregate":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"changes":[{"memberAdded":"anna"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"bruno"}},"input":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"memberAdded":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"bruno"}}},"input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"adminGranted":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"app":{"deposit":{"user":"bruno","v":50}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50]],"collections":[],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"deposit":{"user":"anna","v":25}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50]],"collections":[],"conti":[["bruno",50]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[],"conti":[["bruno",50],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openPurchase":{"c":7}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[],"conti":[["bruno",50],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":7,"user":"bruno","v":20}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",30],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"correctPledge":{"c":7,"user":"bruno","v":35}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":20,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",30],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":35,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",15],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"correctPledge":{"c":7,"user":"bruno","v":5}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":35,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",15],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:permesso:7","target":{"permission":{"c":7}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:permesso:7",{"permission":{"c":7}}]],"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[],"openQuestions":[["q:permesso:7",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:permesso:7","target":{"permission":{"c":7}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:permesso:7",{"permission":{"c":7}}]],"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[],"openQuestions":[["q:permesso:7",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:permesso:7","target":{"permission":{"c":7}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:permesso:7",{"permission":{"c":7}}]],"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[],"openQuestions":[["q:permesso:7",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"q:permesso:7"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:permesso:7",{"permission":{"c":7}}]],"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[],"openQuestions":[["q:permesso:7",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"live":[{"questionId":"q:permesso:7","target":{"permission":{"c":7}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:permesso:7","target":{"permission":{"c":7}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"live":[{"questionId":"q:permesso:7","target":{"permission":{"c":7}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"grantPermission":{"c":7}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"live":[{"questionId":"q:permesso:7","target":{"permission":{"c":7}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"grantPermission":{"c":7}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"closePurchase":{"c":7}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",25]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":7,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openPurchase":{"c":8}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[],"id":8,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":8,"user":"bruno","v":10}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[],"id":8,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":8,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",35],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":8,"user":"anna","v":15}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":8,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",35],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":8,"pending":[{"amount":15,"user":"anna"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",35],["anna",10]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:permesso:8","target":{"permission":{"c":8}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":8,"pending":[{"amount":15,"user":"anna"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",35],["anna",10]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:permesso:8",{"permission":{"c":8}}]],"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":8,"pending":[{"amount":15,"user":"anna"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",35],["anna",10]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[["q:permesso:8",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"dissent","questionId":"q:permesso:8"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:permesso:8",{"permission":{"c":8}}]],"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":8,"pending":[{"amount":15,"user":"anna"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",35],["anna",10]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"}],"openQuestions":[["q:permesso:8",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":8,"pending":[{"amount":15,"user":"anna"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",35],["anna",10]],"live":[{"questionId":"q:permesso:8","target":{"permission":{"c":8}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"denyPermission":{"c":8}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":8,"pending":[{"amount":15,"user":"anna"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",35],["anna",10]],"live":[{"questionId":"q:permesso:8","target":{"permission":{"c":8}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"deposit":{"user":"anna","v":40}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",20]],"collections":[],"conti":[["bruno",45],["anna",25]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",65]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"donate":{"v":40}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",65]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",25],["comune",40]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:quota:5","target":{"backdonation":{"w":5}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",25],["comune",40]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:quota:5",{"backdonation":{"w":5}}]],"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",25],["comune",40]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[["q:quota:5",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"backdonate":{"w":5}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:quota:5",{"backdonation":{"w":5}}]],"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",25],["comune",40]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[["q:quota:5",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"q:quota:5"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:quota:5",{"backdonation":{"w":5}}]],"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",25],["comune",40]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"}],"openQuestions":[["q:quota:5",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",25],["comune",40]],"live":[{"questionId":"q:quota:5","target":{"backdonation":{"w":5}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"backdonate":{"w":7}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",25],["comune",40]],"live":[{"questionId":"q:quota:5","target":{"backdonation":{"w":5}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"backdonate":{"w":5}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",45],["anna",25],["comune",40]],"live":[{"questionId":"q:quota:5","target":{"backdonation":{"w":5}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",30]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"backdonate":{"w":5}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",30]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:quota:3","target":{"backdonation":{"w":3}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",30]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:quota:3",{"backdonation":{"w":3}}]],"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",30]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"}],"openQuestions":[["q:quota:3",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"dissent","questionId":"q:quota:3"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:quota:3",{"backdonation":{"w":3}}]],"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",30]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"}],"openQuestions":[["q:quota:3",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"backdonate":{"w":3}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"openPurchase":{"c":9}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":9,"user":"bruno","v":10}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openQuestion":{"kind":"collective","questionId":"q:permesso:9"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[["q:permesso:9",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"q:permesso:9"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"}],"openQuestions":[["q:permesso:9",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"grantPermission":{"c":9}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"openPurchase":{"c":10}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:negato:9","target":{"permission":{"c":9}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:negato:9",{"permission":{"c":9}}]],"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"}],"openQuestions":[["q:negato:9",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"dissent","questionId":"q:negato:9"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:negato:9",{"permission":{"c":9}}]],"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"}],"openQuestions":[["q:negato:9",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:permesso:10","target":{"permission":{"c":10}}}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:permesso:10",{"permission":{"c":10}}]],"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"}],"openQuestions":[["q:permesso:10",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"q:permesso:10"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"bindings":[["q:permesso:10",{"permission":{"c":10}}]],"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"}],"openQuestions":[["q:permesso:10",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"},{"questionId":"q:permesso:10","target":{"permission":{"c":10}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"grantPermission":{"c":9}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"},{"questionId":"q:permesso:10","target":{"permission":{"c":10}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"denyPermission":{"c":10}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"},{"questionId":"q:permesso:10","target":{"permission":{"c":10}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"grantPermission":{"c":10}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"},{"questionId":"q:permesso:10","target":{"permission":{"c":10}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"denyPermission":{"c":9}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[{"amount":10,"user":"bruno"}],"id":9,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",40],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"},{"questionId":"q:negato:9","target":{"permission":{"c":9}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"revoke":{"key":"bruno"}}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",60]],"collections":[{"accepted":[],"id":10,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",50],["anna",30],["comune",30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[["anna",50],["bruno",0]],"collections":[],"conti":[["bruno",50],["anna",30],["comune",-30]],"live":[{"questionId":"q:quota:3","target":{"backdonation":{"w":3}},"verdict":"negative"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:7","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:8","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:quota:5","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:quota:3","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:9","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"anna"},"questionId":"q:negato:9","verdict":"negative"},{"cause":"tally","question":{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso:10","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"adminRevoked":"bruno"}],"tag":"applied"},"signer":"bruno"}],"version":2},"C":{"initial":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"schema":"reactivegas-integrated.trace","steps":[{"event":"genesis","input":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"result":{"aggregate":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"changes":[{"memberAdded":"anna"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"bruno"}},"input":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"memberAdded":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"bruno"}}},"input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"adminGranted":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"carlo"}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[{"memberAdded":"carlo"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"carlo"}}},"input":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[{"adminGranted":"carlo"}],"tag":"applied"},"signer":"bruno"},{"event":{"add":{"key":"dora"}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"changes":[{"memberAdded":"dora"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"dora"}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":"approve","input":{"adminKeys":["carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["dora","carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"changes":[{"adminGranted":"dora"}],"tag":"applied"},"signer":"carlo"},{"event":{"add":{"key":"elena"}},"input":{"adminKeys":["dora","carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[{"memberAdded":"elena"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"elena"}}},"input":{"adminKeys":["dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":"approve","input":{"adminKeys":["dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[{"adminGranted":"elena"}],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"openQuestion":{"kind":"collective","questionId":"qc"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[["qc",{"assents":[],"dissents":[],"kind":"collective","proposer":"elena"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"elena"},{"event":{"app":{"cast":{"ballot":"dissent","questionId":"qc"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[["qc",{"assents":[],"dissents":[],"kind":"collective","proposer":"elena"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[["qc",{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"elena"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"cast":{"ballot":"dissent","questionId":"qc"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[["qc",{"assents":[],"dissents":["bruno"],"kind":"collective","proposer":"elena"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[["qc",{"assents":[],"dissents":["carlo","bruno"],"kind":"collective","proposer":"elena"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"cast":{"ballot":"dissent","questionId":"qc"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[["qc",{"assents":[],"dissents":["carlo","bruno"],"kind":"collective","proposer":"elena"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"elena"},{"event":{"app":{"openQuestion":{"kind":"collective","questionId":"qd1"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qd1",{"assents":[],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"dora"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"qd1"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qd1",{"assents":[],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qd1",{"assents":["dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"dora"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"qd1"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qd1",{"assents":["dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"openQuestion":{"kind":{"permission":{"designee":"bruno"}},"questionId":"qd2"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"dora"},{"event":{"app":{"openQuestion":{"kind":"collective","questionId":"qx"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qx",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"qx"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qx",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qx",{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"qx"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qx",{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"dora"},{"event":{"app":{"openQuestion":{"kind":"collective","questionId":"qy"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":[],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"cast":{"ballot":"dissent","questionId":"qy"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":[],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"qy","target":{"backdonation":{"w":1}}}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"qd2"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"carlo"},{"event":{"app":{"renounce":{"questionId":"qd1"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"app":{"openQuestion":{"kind":"collective","questionId":"qz"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qz",{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"}],["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"renounce":{"questionId":"qz"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"}],"openQuestions":[["qz",{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"}],["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"carlo"},{"event":{"propose":{"remove":{"key":"dora"}}},"input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":"approve","input":{"adminKeys":["elena","dora","carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}],["qx",{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"}],["qd2",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"}],["qd1",{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["elena","carlo","bruno","anna"],"members":["elena","carlo","bruno","anna"],"payload":{"casse":[["dora",0]],"collections":[],"conti":[["comune",0],["dora",0]],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"},{"cause":"proposerDeparted","question":{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"},"questionId":"qd2","verdict":"negative"},{"cause":"proposerDeparted","question":{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"},"questionId":"qd1","verdict":"negative"},{"cause":"franchiseChange","question":{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"qx","verdict":"positive"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}]]}},"presentKeys":["elena","carlo","bruno","anna"]},"changes":[{"memberRemoved":"dora"}],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"qy"}}},"input":{"adminKeys":["elena","carlo","bruno","anna"],"members":["elena","carlo","bruno","anna"],"payload":{"casse":[["dora",0]],"collections":[],"conti":[["comune",0],["dora",0]],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"},{"cause":"proposerDeparted","question":{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"},"questionId":"qd2","verdict":"negative"},{"cause":"proposerDeparted","question":{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"},"questionId":"qd1","verdict":"negative"},{"cause":"franchiseChange","question":{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"qx","verdict":"positive"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}]]}},"presentKeys":["elena","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"dora"},{"event":"leave","input":{"adminKeys":["elena","carlo","bruno","anna"],"members":["elena","carlo","bruno","anna"],"payload":{"casse":[["dora",0]],"collections":[],"conti":[["comune",0],["dora",0]],"votes":{"closed":[{"cause":"tally","question":{"assents":[],"dissents":["elena","carlo","bruno"],"kind":"collective","proposer":"elena"},"questionId":"qc","verdict":"negative"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"carlo"},"questionId":"qz","verdict":"negative"},{"cause":"proposerDeparted","question":{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"dora"},"questionId":"qd2","verdict":"negative"},{"cause":"proposerDeparted","question":{"assents":["anna","dora"],"dissents":[],"kind":"collective","proposer":"dora"},"questionId":"qd1","verdict":"negative"},{"cause":"franchiseChange","question":{"assents":["dora","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"qx","verdict":"positive"}],"openQuestions":[["qy",{"assents":[],"dissents":["carlo"],"kind":"collective","proposer":"bruno"}]]}},"presentKeys":["elena","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"dora"}],"version":2},"D":{"initial":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"schema":"reactivegas-integrated.trace","steps":[{"event":"genesis","input":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"result":{"aggregate":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"changes":[{"memberAdded":"anna"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"bruno"}},"input":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"memberAdded":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"carlo"}},"input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[{"memberAdded":"carlo"}],"tag":"applied"},"signer":"anna"},{"event":"leave","input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"propose":{"remove":{"key":"anna"}}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"propose":{"revoke":{"key":"anna"}}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"add":{"key":"dora"}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"add":{"key":"bruno"}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"dora"}}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"anna"}}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"propose":{"remove":{"key":"carlo"}}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"propose":{"revoke":{"key":"bruno"}}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"carlo"}}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"propose":{"remove":{"key":"dora"}}},"input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"anna"},{"event":"genesis","input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"dora"},{"event":"leave","input":{"adminKeys":["anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[["carlo",0],["comune",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"memberRemoved":"carlo"}],"tag":"applied"},"signer":"carlo"},{"event":{"propose":{"grant":{"key":"bruno"}}},"input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[["carlo",0],["comune",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[["carlo",0],["comune",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[["carlo",0],["comune",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[["carlo",0],["comune",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"adminGranted":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"carlo"}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[["carlo",0],["comune",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[["carlo",0],["comune",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[{"memberAdded":"carlo"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"revoke":{"key":"bruno"}}},"input":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[["carlo",0],["comune",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"carlo"}],"version":2},"E":{"initial":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"schema":"reactivegas-integrated.trace","steps":[{"event":"genesis","input":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"result":{"aggregate":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"changes":[{"memberAdded":"anna"}],"tag":"applied"},"signer":"anna"},{"event":"leave","input":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"result":{"aggregate":{"adminKeys":[],"members":[],"payload":{"casse":[["anna",0]],"collections":[],"conti":[["comune",0],["anna",0]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"changes":[{"memberRemoved":"anna"}],"tag":"applied"},"signer":"anna"}],"version":2},"F":{"initial":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"schema":"reactivegas-integrated.trace","steps":[{"event":"genesis","input":{"adminKeys":[],"members":[],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":[]},"result":{"aggregate":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"changes":[{"memberAdded":"anna"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"bruno"}},"input":{"adminKeys":["anna"],"members":["anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"memberAdded":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"bruno"}}},"input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"changes":[{"adminGranted":"bruno"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"carlo"}},"input":{"adminKeys":["bruno","anna"],"members":["bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[{"memberAdded":"carlo"}],"tag":"applied"},"signer":"anna"},{"event":{"propose":{"grant":{"key":"carlo"}}},"input":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":"approve","input":{"adminKeys":["bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[{"adminGranted":"carlo"}],"tag":"applied"},"signer":"bruno"},{"event":{"add":{"key":"dora"}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"changes":[{"memberAdded":"dora"}],"tag":"applied"},"signer":"anna"},{"event":{"add":{"key":"elena"}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[{"memberAdded":"elena"}],"tag":"applied"},"signer":"anna"},{"event":{"app":{"deposit":{"user":"bruno","v":100}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[],"collections":[],"conti":[],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[],"conti":[["bruno",100]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"deposit":{"user":"carlo","v":70}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",100]],"collections":[],"conti":[["bruno",100]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",170]],"collections":[],"conti":[["bruno",100],["carlo",70]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"deposit":{"user":"dora","v":30}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",170]],"collections":[],"conti":[["bruno",100],["carlo",70]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[],"conti":[["bruno",100],["carlo",70],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"openPurchase":{"c":1}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[],"conti":[["bruno",100],["carlo",70],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[],"id":1,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",100],["carlo",70],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":1,"user":"carlo","v":10}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[],"id":1,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",100],["carlo",70],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",100],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"openPurchase":{"c":2}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",100],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",100],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":2,"user":"bruno","v":5}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",100],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"openBound":{"kind":"collective","questionId":"q:permesso:2","target":{"permission":{"c":2}}}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"bindings":[["q:permesso:2",{"permission":{"c":2}}]],"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[["q:permesso:2",{"assents":[],"dissents":[],"kind":"collective","proposer":"bruno"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"q:permesso:2"}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"bindings":[["q:permesso:2",{"permission":{"c":2}}]],"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[["q:permesso:2",{"assents":[],"dissents":[],"kind":"collective","proposer":"bruno"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"bindings":[["q:permesso:2",{"permission":{"c":2}}]],"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[["q:permesso:2",{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"bruno"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"cast":{"ballot":"assent","questionId":"q:permesso:2"}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"bindings":[["q:permesso:2",{"permission":{"c":2}}]],"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"votes":{"closed":[],"openQuestions":[["q:permesso:2",{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"bruno"}]]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"live":[{"questionId":"q:permesso:2","target":{"permission":{"c":2}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"anna"},{"event":{"app":{"grantPermission":{"c":2}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"live":[{"questionId":"q:permesso:2","target":{"permission":{"c":2}},"verdict":"positive"}],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"deposit":{"user":"elena","v":15}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200],["carlo",15]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",15]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"openPurchase":{"c":3}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200],["carlo",15]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",15]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",15]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"pledge":{"c":3,"user":"dora","v":12}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",15]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"dora"},{"event":{"propose":{"revoke":{"key":"anna"}}},"input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":"approve","input":{"adminKeys":["carlo","bruno","anna"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",200],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[{"adminRevoked":"anna"}],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"withdraw":{"user":"carlo","v":1}}},"input":{"adminKeys":["carlo","bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":1,"user":"bruno","v":5}}},"input":{"adminKeys":["carlo","bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"app":{"acceptPledge":{"c":1,"user":"carlo"}}},"input":{"adminKeys":["carlo","bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"app":{"closePurchase":{"c":2}}},"input":{"adminKeys":["carlo","bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"error":"notAdmitted","tag":"refused"},"signer":"bruno"},{"event":{"propose":{"revoke":{"key":"carlo"}}},"input":{"adminKeys":["carlo","bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["carlo","bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":"approve","input":{"adminKeys":["carlo","bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",15]],"collections":[{"accepted":[],"id":3,"pending":[{"amount":12,"user":"dora"}],"permitted":false,"referente":"carlo"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",18],["elena",15],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",15],["comune",-215]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"changes":[{"adminRevoked":"carlo"}],"tag":"applied"},"signer":"carlo"},{"event":"leave","input":{"adminKeys":["bruno"],"members":["elena","dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",15],["comune",-215]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["elena","dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",0],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"changes":[{"memberRemoved":"elena"}],"tag":"applied"},"signer":"elena"},{"event":{"propose":{"remove":{"key":"dora"}}},"input":{"adminKeys":["bruno"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",0],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",0],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":"approve","input":{"adminKeys":["bruno"],"members":["dora","carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",30],["elena",0],["comune",-200]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["dora","carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",0],["elena",0],["comune",-170]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[{"memberRemoved":"dora"}],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"deposit":{"user":"carlo","v":500}}},"input":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",0],["elena",0],["comune",-170]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",500]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",560],["dora",0],["elena",0],["comune",-170]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"donate":{"v":500}}},"input":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",500]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",560],["dora",0],["elena",0],["comune",-170]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",500]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"carlo"},{"event":{"app":{"withdraw":{"user":"carlo","v":1}}},"input":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",500]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",60],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",499]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",59],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"pledge":{"c":1,"user":"bruno","v":5}}},"input":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",499]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"},{"accepted":[],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"}],"conti":[["bruno",95],["carlo",59],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",499]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",90],["carlo",59],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"acceptPledge":{"c":1,"user":"carlo"}}},"input":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",499]],"collections":[{"accepted":[{"amount":5,"user":"bruno"}],"id":1,"pending":[{"amount":10,"user":"carlo"}],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",90],["carlo",59],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",499]],"collections":[{"accepted":[{"amount":10,"user":"carlo"},{"amount":5,"user":"bruno"}],"id":1,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",90],["carlo",59],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"},{"event":{"app":{"closePurchase":{"c":2}}},"input":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",499]],"collections":[{"accepted":[{"amount":10,"user":"carlo"},{"amount":5,"user":"bruno"}],"id":1,"pending":[],"permitted":false,"referente":"bruno"},{"accepted":[{"amount":5,"user":"bruno"}],"id":2,"pending":[],"permitted":true,"referente":"bruno"}],"conti":[["bruno",90],["carlo",59],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"result":{"aggregate":{"adminKeys":["bruno"],"members":["carlo","bruno","anna"],"payload":{"casse":[["anna",0],["carlo",0],["bruno",494]],"collections":[{"accepted":[{"amount":10,"user":"carlo"},{"amount":5,"user":"bruno"}],"id":1,"pending":[],"permitted":false,"referente":"bruno"}],"conti":[["bruno",90],["carlo",59],["dora",0],["elena",0],["comune",330]],"votes":{"closed":[{"cause":"tally","question":{"assents":["anna","bruno"],"dissents":[],"kind":"collective","proposer":"bruno"},"questionId":"q:permesso:2","verdict":"positive"}],"openQuestions":[]}},"presentKeys":["carlo","bruno","anna"]},"changes":[],"tag":"applied"},"signer":"bruno"}],"version":2}};

/* Lean ToJson event shape {"tag":{...fields}} ↔ machine event {tag, ...} */
const leanEventOf = ej => {
  const tag = Object.keys(ej)[0];
  return { tag, ...ej[tag] };
};
const leanEventJson = e => {
  const { tag, ...fields } = e;
  return { [tag]: stripAuthor(fields) };
};

/* The economic stream's canonical projection: conti, casse, collections.
   The votes field is carried by the payload but NOT here — it evolves through
   the vote stream (and the base-hook sweep), which has its own envelope and
   its own continuity contract (canonVoteState). attempt() never reads it. */
const canonState = s => JSON.stringify({
  conti: s.conti, casse: s.casse,
  collections: s.collections.map(c => ({ id: c.id, referente: c.referente,
    permitted: c.permitted,
    accepted: c.accepted.map(p => ({ user: p.user, amount: p.amount })),
    pending: c.pending.map(p => ({ user: p.user, amount: p.amount })) })) });

/* Refusal explanations: DERIVED coverage, never a frozen list. An event's
   refusal is proved iff its entry below binds a manifest row of kind
   'teorema' whose declaration is mechanically verified in the Lean source
   snapshot (CHECK_RECEIPT). Every event without such a verified binding
   renders NON PROVATO locally — including any constructor a future Lean
   amendment adds (#48's accepted surface carries events this snapshot does
   not; they are discovered by inventory, not by a copied list). Never assume
   future proof names. */
const REFUSAL_PROOFS = {
  pledge: 'inv-pledge', acceptPledge: 'inv-accept', refusePledge: 'inv-refuse',
  correctPledge: 'correct-conguaglio', closePurchase: 'nopending',
  failPurchase: 'nopending-fail', grantPermission: 'inv-grant',
  denyPermission: 'inv-deny',
};

/* is this event's refusal explanation bound to a verified inversion theorem?
   A sorry-backed (enunciato) theorem never counts: proved means proved. */
function refusalProven(tag) {
  const row = CLAIMS[REFUSAL_PROOFS[tag]];
  return !!(row && row.k === 'teorema' && row.d && CHECK_RECEIPT.decls.includes(row.d)
    && CHECK_RECEIPT.axioms[row.d] === 'provato');
}
/* claim ids to show for a refusal/guard encounter on this event */
function refusalClaims(tag) {
  return refusalProven(tag) ? [REFUSAL_PROOFS[tag]] : ['refusal-unproved'];
}
/* live inventory: event constructors vs verified inversion bindings */
function refusalInventory() {
  const events = Object.keys(EV);
  const proven = events.filter(refusalProven);
  const missing = events.filter(t => !refusalProven(t));
  return { events, proven, missing };
}

/* v1 consumer: validate + replay one envelope through the JS transcription.
   Enforces every frozen-contract rejection: schema, version, shape,
   input continuity from `initial` (stored inputs are never authority),
   outcome match, post-state match, and refusal-guard validity. Returns
   { steps, states } or throws with a precise reason. */
function verifyTraceV1(env, opts) {
  return verifyIntegratedV1(env, opts);
}

/* Subtle-drift net: replay the Lean seed envelopes through the JS `attempt`
   and compare every post-state. Fails loudly on any divergence — and on an
   EMPTY corpus: a conformance check that passes because it found no traces
   is the failure this goal exists to prevent. The corpus below is the LOCAL
   seed generated from this checkout's production root: traces A and E are
   applied-only, the others also record refused steps, judged by refusal class
   (the vote identity is judged on the vote stream). It is not the
   forthcoming accepted #48 emitter corpus, and per-guard ids of economic
   refusals stay NON PROVATO until that lands. */
function traceConformance() {
  const names = Object.keys(LEAN_TRACES_V1);
  let steps = 0;
  for (const name of names) {
    try {
      steps += verifyTraceV1(LEAN_TRACES_V1[name], { withRefusals: true }).steps;
    } catch (e) {
      throw new Error(name + ' — ' + e.message);
    }
  }
  if (!names.length || steps === 0)
    throw new Error('corpus di conformità vuoto: nessuna traccia, nessuna prova');
  return { steps, corpus: 'seme-locale-con-rifiuti' };
}

/* @@CORE:trace:END@@ */

/* @@CORE:vote-a@@ */
/* --- Required Vote machine core: transcription of lean/GroupContract/Vote/ ----
   Second machine, MODEL-FAITHFUL to the required vote model (#54 slice A,
   REQUIRED-OF-SUBSTRATE): three-way verdicts with `open` as a real outcome,
   dissent, per-person permission questions, explicit threshold parameter,
   one-position-per-responsabile ballots, the unconditional recompute-and-
   close sweep, and append-only closure records. Its contractual theorems are
   currently STATED WITH UNPROVED BODIES (sorry): the manifest renders them
   «enunciato, non dimostrato», never «provato» — the three-state
   classification is derived from `#print axioms` by the committed claim
   gate, not asserted here. Toy decoration (names, question phrasing) stays
   outside. The economic↔vote JOIN is #76's root: an app-decided event spends
   a closure-derived authorization ('join-vote-econ', 'auth-*'). */

/* the threshold is a machine PARAMETER (R-46); the toy's explicit choice is
   the named legacy exhibit (n+1)/2 — declared, never a hidden default */
const VT_THRESHOLDS = {
  legacyThreshold: n => Math.floor((n + 1) / 2),
  zeroThreshold: () => 0,
};
const VT_THRESHOLD_NAME = 'legacyThreshold';
const vtTheta = VT_THRESHOLDS[VT_THRESHOLD_NAME];

const vtEmpty = () => ({ openQuestions: [], closed: [] });
const vtLookup = (k, l) => { for (const [c, v] of l) if (c === k) return v; return null; };
const vtErase = (k, l) => { const i = l.findIndex(e => e[0] === k);
  return i < 0 ? l.slice() : l.slice(0, i).concat(l.slice(i + 1)); };
const vtInsert = (k, v, l) => [[k, v], ...vtErase(k, l)];
const vtAdjust = (k, f, l) => { const i = l.findIndex(e => e[0] === k);
  if (i < 0) return l.slice(); const out = l.slice(); out[i] = [k, f(out[i][1])]; return out; };
const vtSetInsert = (v, l) => l.includes(v) ? l.slice() : [v, ...l];
const vtListErase = (v, l) => { const i = l.indexOf(v);
  return i < 0 ? l.slice() : l.slice(0, i).concat(l.slice(i + 1)); };
/* franchise: read from the canonical view (R62-11) — the payload keeps no
   copy of it, so a tally can never be evaluated against stale membership */
const vtFranchise = view => groupAdmins(view);
const vtFranchiseSize = view => vtFranchise(view).length;
const vtIsResp = (k, view) => isAdminView(k, view);

/* a QuestionKind is either the string 'collective' (fieldless ctor) or
   { permission: { designee } }; this is the one place that distinction lives */
const vtPermKind = k =>
  (k !== null && typeof k === 'object' && k.permission) ? k.permission : null;

/* verdictOf — the single verdict site (State.lean): collective tallies are
   compared to θ(franchise(view)), assents first; a permission verdict is
   decided ONLY by the designee's own recorded ballot */
function vtVerdictOf(view, q, theta = vtTheta) {
  const perm = vtPermKind(q.kind);
  if (perm) {
    const d = perm.designee;
    if (q.assents.includes(d)) return 'positive';
    if (q.dissents.includes(d)) return 'negative';
    return 'open';
  }
  const required = theta(vtFranchiseSize(view));
  if (q.assents.length >= required) return 'positive';
  if (q.dissents.length >= required) return 'negative';
  return 'open';
}

function vtClosureCause(view, q, verdict) {
  if (verdict === 'positive')
    return q.assents.every(k => vtIsResp(k, view)) ? 'tally' : 'franchiseChange';
  if (verdict === 'negative')
    return q.dissents.every(k => vtIsResp(k, view)) ? 'tally' : 'franchiseChange';
  return 'tally';
}

/* placeBallot — one position per responsabile: inserting into one list
   erases from the other; re-casting the same position changes neither */
function vtPlaceBallot(voter, ballot, q) {
  if (ballot === 'assent')
    return { ...q, assents: vtSetInsert(voter, q.assents),
      dissents: vtListErase(voter, q.dissents) };
  return { ...q, dissents: vtSetInsert(voter, q.dissents),
    assents: vtListErase(voter, q.assents) };
}

/* sweepClosures — unconditional on every step: close every open question
   whose verdict under the CURRENT canonical view is decided; removal plus an
   appended closure record, as one operation */
function vtSweep(theta, view, gs) {
  const resolved = [], remaining = [];
  for (const [qid, q] of gs.openQuestions) {
    const v = vtVerdictOf(view, q, theta);
    if (v === 'open') remaining.push([qid, q]);
    else resolved.push({ questionId: qid, question: q, verdict: v,
      cause: vtClosureCause(view, q, v) });
  }
  return { ...gs, openQuestions: remaining, closed: gs.closed.concat(resolved) };
}

/* closeProposerQuestions (V-5 departure): every open question the departing
   proposer opened closes negatively with cause proposerDeparted, in open-set
   order, the record carrying the question as it stood; no other question is
   touched. Not a tally: it reads no view and no threshold. */
function vtCloseProposerQuestions(proposer, gs) {
  const mine = gs.openQuestions.filter(([, q]) => q.proposer === proposer);
  return { openQuestions: gs.openQuestions.filter(([, q]) => q.proposer !== proposer),
    closed: gs.closed.concat(mine.map(([questionId, question]) =>
      ({ questionId, question, verdict: 'negative', cause: 'proposerDeparted' }))) };
}

/* applyVoteEventChecked: validate, effect, then the unconditional sweep —
   the view is a per-step parameter (the integrated caller hands the
   post-transition canonical view) */
function vtApply(view, gs, signer, ev, theta = vtTheta) {
  let effected = gs;
  if ('openQuestion' in ev) {
    const { questionId, kind } = ev.openQuestion;
    if (vtLookup(questionId, gs.openQuestions) === null &&
        !gs.closed.some(r => r.questionId === questionId))
      effected = { ...gs, openQuestions: vtInsert(questionId,
        { kind, proposer: signer, assents: [], dissents: [] }, gs.openQuestions) };
  } else if ('cast' in ev) {
    const { questionId, ballot } = ev.cast;
    if (vtIsResp(signer, view)) {
      const q = vtLookup(questionId, gs.openQuestions);
      if (q) effected = { ...gs, openQuestions:
        vtInsert(questionId, vtPlaceBallot(signer, ballot, q), gs.openQuestions) };
    }
  } else if ('renounce' in ev) {
    /* V-5: admitted only for the proposer (vtValidate); the question closes
       negatively with cause renounced, the record carrying it as it stood */
    const { questionId } = ev.renounce;
    const q = vtLookup(questionId, gs.openQuestions);
    if (q) effected = { openQuestions: vtErase(questionId, gs.openQuestions),
      closed: gs.closed.concat([{ questionId, question: q, verdict: 'negative', cause: 'renounced' }]) };
  }
  const swept = vtSweep(theta, view, effected);
  return { state: swept, closedDelta: swept.closed.length - gs.closed.length };
}

/* validateVoteEvent transcription — returns null or the VoteError ctor name,
   the SAME identifiers Lean emits and the corpus compares exactly */
function vtValidate(view, gs, signer, ev) {
  if ('openQuestion' in ev)
    return vtIsResp(signer, view) ? null : 'notResponsabile';
  if ('cast' in ev) {
    if (!vtIsResp(signer, view)) return 'notResponsabile';
    const q = vtLookup(ev.cast.questionId, gs.openQuestions);
    if (!q) return 'questionNotFound';
    const perm = vtPermKind(q.kind);
    return perm && signer !== perm.designee ? 'notDesignee' : null;
  }
  if ('renounce' in ev) {
    if (!vtIsResp(signer, view)) return 'notResponsabile';
    const q = vtLookup(ev.renounce.questionId, gs.openQuestions);
    if (!q) return 'questionNotFound';
    return signer === q.proposer ? null : 'notProposer';
  }
  return null;
}

const vtCanonKind = k => { const p = vtPermKind(k);
  return p ? { permission: { designee: p.designee } } : 'collective'; };
const vtCanonQ = q => ({ kind: vtCanonKind(q.kind), proposer: q.proposer,
  assents: q.assents.slice(), dissents: q.dissents.slice() });
const canonVoteState = gs => JSON.stringify({
  openQuestions: gs.openQuestions.map(([qid, q]) => [qid, vtCanonQ(q)]),
  closed: gs.closed.map(r => ({ questionId: r.questionId, question: vtCanonQ(r.question),
    verdict: r.verdict, cause: r.cause })) });

/* crude net — transcription of the STATED invariants QuestionClean,
   partition, no-stale-open: this runtime check detects transcription drift
   between the Lean sources and this transcription. It does not itself
   establish any Lean proof; the cited declarations' proof states are
   whatever the claim receipt reports (CHECK_RECEIPT.axioms), which covers
   the cited declarations only, not every Lean statement. */
/* @@CORE:vote-a:END@@ */

/* @@CORE:vote-b@@ */
function kgLawViolations(view, gs) {
  const out = [];
  const clean = (q, where) => {
    if (new Set(q.assents).size !== q.assents.length ||
        new Set(q.dissents).size !== q.dissents.length)
      out.push(`QuestionClean nodup violato (${where})`);
    if (q.assents.some(k => q.dissents.includes(k)))
      out.push(`QuestionClean disgiunzione violata (${where})`);
  };
  for (const [qid, q] of gs.openQuestions) {
    clean(q, qid);
    if (vtVerdictOf(view, q) !== 'open')
      out.push(`domanda aperta con verdetto deciso (${qid}) — sweep mancato`);
  }
  const openIds = gs.openQuestions.map(([qid]) => qid);
  const closedIds = gs.closed.map(r => r.questionId);
  if (new Set(openIds).size !== openIds.length) out.push('id aperti duplicati');
  if (new Set(closedIds).size !== closedIds.length) out.push('id chiusi duplicati');
  if (openIds.some(i => closedIds.includes(i))) out.push('partizione aperte/chiuse violata');
  for (const r of gs.closed) {
    clean(r.question, r.questionId + ' (chiusa)');
    if (r.verdict === 'open') out.push(`record di chiusura con verdetto open (${r.questionId})`);
  }
  return out;
}
/* @@CORE:vote-b:END@@ */

/* @@CORE:vote-c@@ */
function verifyKelTraceV1(env, opts) {
  opts = opts || {};
  const short = x => { const j = typeof x === 'string' ? x : JSON.stringify(x);
    return j.length > 200 ? j.slice(0, 200) + '…' : j; };
  const fail = m => { throw new Error('voto: ' + m); };
  if (!env || typeof env !== 'object') fail('non è un oggetto');
  if (env.schema !== 'kelgroups-vote.trace') fail('schema sconosciuto');
  if (env.version !== 1) fail('versione non supportata: ' + env.version);
  if (!VT_THRESHOLDS[env.threshold]) fail('soglia sconosciuta: ' + env.threshold);
  if (env.threshold !== VT_THRESHOLD_NAME)
    fail('soglia diversa dal parametro scelto dal toy: ' + env.threshold);
  if (!env.initial || !Array.isArray(env.steps)) fail('forma non valida');
  let gs = env.initial;
  if (canonVoteState(gs) !== canonVoteState(vtEmpty()))
    fail('stato iniziale non è emptyVoteState');
  const states = [JSON.parse(canonVoteState(gs))];
  env.steps.forEach((st, i) => {
    if (!st || !st.input || !st.view || !Array.isArray(st.view.members) || typeof st.signer !== 'string' ||
        !st.event || !st.result)
      fail(`passo ${i}: forma non valida`);
    if (canonVoteState(st.input) !== canonVoteState(gs))
      fail(`passo ${i}: input discontinuo — derivato=${short(canonVoteState(gs))} memorizzato=${short(canonVoteState(st.input))}`);
    const view = st.view;
    const verr = vtValidate(view, JSON.parse(canonVoteState(gs)), st.signer, st.event);
    if (st.result.tag === 'applied') {
      if (verr) fail(`passo ${i}: registrato applicato, la validazione rifiuta (${verr})`);
      const det = vtApply(view, JSON.parse(canonVoteState(gs)), st.signer, st.event);
      if (canonVoteState(det.state) !== canonVoteState(st.result.state))
        fail(`passo ${i}: post-stato divergente — atteso=${short(canonVoteState(st.result.state))} osservato=${short(canonVoteState(det.state))}`);
      if (typeof st.result.closedCount === 'number' &&
          det.state.closed.length !== st.result.closedCount)
        fail(`passo ${i}: conteggio chiusure divergente — atteso=${st.result.closedCount} osservato=${det.state.closed.length}`);
      const viol = kgLawViolations(view, det.state);
      if (viol.length) fail(`passo ${i}: ${viol.join(' · ')}`);
      gs = det.state;
    } else if (st.result.tag === 'refused') {
      if (opts.appliedOnly) fail(`passo ${i}: rifiuto in un log di sessione`);
      if (!verr) fail(`passo ${i}: registrato rifiutato, la validazione applica`);
      const errId = typeof st.result.error === 'string'
        ? st.result.error : Object.keys(st.result.error || {})[0];
      if (errId !== verr)
        fail(`passo ${i}: errore di validazione divergente — atteso=${errId} osservato=${verr}`);
    } else fail(`passo ${i}: result.tag sconosciuto`);
    states.push(JSON.parse(canonVoteState(gs)));
  });
  return { steps: env.steps.length, states };
}

function kelTraceConformance() {
  const names = Object.keys(VOTE_TRACES_V1);
  let steps = 0;
  for (const name of names) {
    try { steps += verifyKelTraceV1(VOTE_TRACES_V1[name]).steps; }
    catch (e) { throw new Error(name + ' — ' + e.message + ' | stack: ' + (e.stack || '').split('\n').slice(1, 3).join(' | ')); }
  }
  if (!names.length || steps === 0)
    throw new Error('corpus di voto vuoto: nessuna traccia, nessuna prova');
  return { steps, corpus: 'seme-locale-vote-richiesto' };
}

/* VOTE_TRACES_V1: verbatim output of the COMMITTED producer
   lean/KelTraceDriverV1.lean over the authoritative KelGroups.Vote fold
   (applyVoteEvent θ view gs signer ev, legacyThreshold as the declared
   parameter). Reproduce with `cd lean && lake env lean KelTraceDriverV1.lean`;
   the committed verifier `node economics-simulator-vote-trace-gate.mjs`
   regenerates it fresh, compares with this fixture, and replays both through
   THIS page's production Vote transcription.
   Vote raw output sha256:
   b1f711bcf9444b514815a184847d9ab4e54b794b571bb7a072fda7111f549d33
   Local schema kelgroups-vote.trace v1 (no shared proved schema with the
   frozen economic contract is claimed). The payload holds no membership
   (R62-11): the franchise is a parameter of every step, recorded per step.
   Seed: empty-tally opening (no proposer auto-assent), refused casts
   (notResponsabile, questionNotFound), position switch closing at threshold,
   idempotent re-cast, dissent-driven NEGATIVE verdict, per-person permission
   where another responsabile's ballot is refused notDesignee and the
   designee's ballot decides, renounce refused in first-error order
   (notResponsabile, questionNotFound, notProposer), the proposer's renounce
   closing NEGATIVE with cause renounced while an unrelated question stays as
   it stood, and that question OPEN (undecided) in the final state. */

const VOTE_TRACES_V1 = {"V":{"initial":{"closed":[],"openQuestions":[]},"schema":"kelgroups-vote.trace","steps":[{"event":{"openQuestion":{"kind":"collective","questionId":"q:permesso-olio"}},"input":{"closed":[],"openQuestions":[]},"result":{"closedCount":0,"state":{"closed":[],"openQuestions":[["q:permesso-olio",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"anna","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"assent","questionId":"q:permesso-olio"}},"input":{"closed":[],"openQuestions":[["q:permesso-olio",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"error":"notResponsabile","tag":"refused"},"signer":"dora","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"assent","questionId":"q:nessuna"}},"input":{"closed":[],"openQuestions":[["q:permesso-olio",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"error":"questionNotFound","tag":"refused"},"signer":"anna","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"assent","questionId":"q:permesso-olio"}},"input":{"closed":[],"openQuestions":[["q:permesso-olio",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":0,"state":{"closed":[],"openQuestions":[["q:permesso-olio",{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"anna","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"dissent","questionId":"q:permesso-olio"}},"input":{"closed":[],"openQuestions":[["q:permesso-olio",{"assents":["anna"],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":0,"state":{"closed":[],"openQuestions":[["q:permesso-olio",{"assents":["anna"],"dissents":["bruno"],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"bruno","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"assent","questionId":"q:permesso-olio"}},"input":{"closed":[],"openQuestions":[["q:permesso-olio",{"assents":["anna"],"dissents":["bruno"],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":1,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"}],"openQuestions":[]},"tag":"applied"},"signer":"bruno","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"openQuestion":{"kind":"collective","questionId":"q:sconto"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"}],"openQuestions":[]},"result":{"closedCount":1,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"}],"openQuestions":[["q:sconto",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"anna","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"dissent","questionId":"q:sconto"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"}],"openQuestions":[["q:sconto",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":1,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"}],"openQuestions":[["q:sconto",{"assents":[],"dissents":["elena"],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"elena","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"dissent","questionId":"q:sconto"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"}],"openQuestions":[["q:sconto",{"assents":[],"dissents":["elena"],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":1,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"}],"openQuestions":[["q:sconto",{"assents":[],"dissents":["elena"],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"elena","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"dissent","questionId":"q:sconto"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"}],"openQuestions":[["q:sconto",{"assents":[],"dissents":["elena"],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":2,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"}],"openQuestions":[]},"tag":"applied"},"signer":"carlo","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"openQuestion":{"kind":{"permission":{"designee":"bruno"}},"questionId":"q:incarico"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"}],"openQuestions":[]},"result":{"closedCount":2,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"}],"openQuestions":[["q:incarico",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"}]]},"tag":"applied"},"signer":"anna","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"assent","questionId":"q:incarico"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"}],"openQuestions":[["q:incarico",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"}]]},"result":{"error":"notDesignee","tag":"refused"},"signer":"elena","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"assent","questionId":"q:incarico"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"}],"openQuestions":[["q:incarico",{"assents":[],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"}]]},"result":{"closedCount":3,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[]},"tag":"applied"},"signer":"bruno","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"openQuestion":{"kind":"collective","questionId":"q:aperta"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[]},"result":{"closedCount":3,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"anna","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"openQuestion":{"kind":"collective","questionId":"q:altra"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":3,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:altra",{"assents":[],"dissents":[],"kind":"collective","proposer":"bruno"}],["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"bruno","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"cast":{"ballot":"assent","questionId":"q:altra"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:altra",{"assents":[],"dissents":[],"kind":"collective","proposer":"bruno"}],["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":3,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:altra",{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"bruno"}],["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"tag":"applied"},"signer":"bruno","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"renounce":{"questionId":"q:aperta"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:altra",{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"bruno"}],["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"error":"notResponsabile","tag":"refused"},"signer":"dora","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"renounce":{"questionId":"q:nessuna"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:altra",{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"bruno"}],["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"error":"questionNotFound","tag":"refused"},"signer":"elena","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"renounce":{"questionId":"q:aperta"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:altra",{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"bruno"}],["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"error":"notProposer","tag":"refused"},"signer":"elena","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}},{"event":{"renounce":{"questionId":"q:aperta"}},"input":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"}],"openQuestions":[["q:altra",{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"bruno"}],["q:aperta",{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"}]]},"result":{"closedCount":4,"state":{"closed":[{"cause":"tally","question":{"assents":["bruno","anna"],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:permesso-olio","verdict":"positive"},{"cause":"tally","question":{"assents":[],"dissents":["carlo","elena"],"kind":"collective","proposer":"anna"},"questionId":"q:sconto","verdict":"negative"},{"cause":"tally","question":{"assents":["bruno"],"dissents":[],"kind":{"permission":{"designee":"bruno"}},"proposer":"anna"},"questionId":"q:incarico","verdict":"positive"},{"cause":"renounced","question":{"assents":[],"dissents":[],"kind":"collective","proposer":"anna"},"questionId":"q:aperta","verdict":"negative"}],"openQuestions":[["q:altra",{"assents":["bruno"],"dissents":[],"kind":"collective","proposer":"bruno"}]]},"tag":"applied"},"signer":"anna","view":{"adminKeys":["anna","bruno","elena","carlo"],"members":["anna","bruno","elena","carlo"],"presentKeys":["anna","bruno","elena","carlo"]}}],"threshold":"legacyThreshold","version":1}};

/* @@CORE:vote-c:END@@ */

/* @@CORE:roster-a@@ */
/* The membership side of the toy's aggregate: the group kelgroups replays from
   the chain. The roster (members and responsabili, newest first), the members
   present, and the proposals still open, oldest first. The page does not model
   time, so nobody goes silent and every member stays present. The app payload
   lives beside it and is touched by the application rules and the
   consequences of a membership change only. */
const rosterEmpty = () =>
  ({ members: [], adminKeys: [], presentKeys: [], proposals: [], opened: 0 });
/* @@CORE:roster-a:END@@ */

/* @@CORE:roster-b@@ */
/* A membership action, in the shape the trace producer writes: 'genesis',
   'leave', {add: {key}}, {propose: {remove|grant|revoke: {key}}}, or an
   approval: 'approve' for the newest open proposal, {approve: {id}} for a
   chosen one. Anything with an `app` field is an application event. */
const membershipTag = ev => typeof ev === 'string' ? ev : Object.keys(ev)[0];
const mutationTag = m => Object.keys(m)[0];
const mutationKey = m => m[mutationTag(m)].key;

/* the open proposal an approval is about, or undefined */
const approvedProposal = (r, ev) => typeof ev === 'string'
  ? r.proposals[r.proposals.length - 1]
  : r.proposals.find(p => p.id === ev.approve.id);

/* KelGroups.Sovereign.Mutation.apply on the roster */
function applyMutation(r, m) {
  const x = mutationKey(m), without = l => l.filter(k => k !== x);
  switch (mutationTag(m)) {
    case 'remove': return { ...r, members: without(r.members),
      presentKeys: without(r.presentKeys), adminKeys: without(r.adminKeys) };
    case 'grant': return { ...r, adminKeys: [x, ...r.adminKeys] };
    case 'revoke': return { ...r, adminKeys: without(r.adminKeys) };
  }
  throw new Error('proposta sconosciuta: ' + JSON.stringify(m));
}

/* guardOk: the roster has no members, or has an admin */
const guardOk = r => !r.members.length || r.adminKeys.length > 0;

/* why a proposal does not make sense on the roster (Mutation.validAt), or
   null: checked when it is proposed and again when it takes effect */
function mutationRefusal(r, m) {
  const x = mutationKey(m), tag = mutationTag(m);
  if (tag === 'remove' && !r.members.includes(x)) return 'notMember';
  if (tag === 'grant' && !r.members.includes(x)) return 'notMember';
  if (tag === 'grant' && r.adminKeys.includes(x)) return 'alreadyAdmin';
  if (tag === 'revoke' && !r.adminKeys.includes(x)) return 'notAdmin';
  return guardOk(applyMutation(r, m)) ? null : 'lastAdmin';
}

const presentAdmins = r => r.adminKeys.filter(k => r.presentKeys.includes(k));

/* KelGroups.Sovereign.majority */
const majority = n => Math.floor((n + 1) / 2);

/* Group.withSay: with three or more admins, the admin a removal or a
   revocation is about has no say */
const withSay = (r, m, voters) =>
  (mutationTag(m) !== 'grant' && r.adminKeys.length >= 3)
    ? voters.filter(k => k !== mutationKey(m)) : voters;

/* passesFull: present admins approve by a majority of all admins, both counted
   among those with a say. The proposer's own approval counts only when they
   are the only admin. */
function passes(r, p) {
  const all = withSay(r, p.mutation, r.adminKeys);
  const own = r.adminKeys.every(k => k === p.proposer);
  const counted = withSay(r, p.mutation, presentAdmins(r)).filter(k =>
    p.approvals.includes(k) && (k !== p.proposer || own)).length;
  return all.length > 0 && majority(all.length) <= counted;
}

/* cleanup: a proposal stays open while its proposer is an admin, and only
   admins' approvals stay on it */
const cleanupProposals = r => ({ ...r, proposals: r.proposals
  .filter(p => r.adminKeys.includes(p.proposer))
  .map(p => ({ ...p, approvals: p.approvals.filter(k => r.adminKeys.includes(k)) })) });

/* KelGroups.Admits — kelgroups' signer rule, membership rules and last-admin
   guard, without the signature, chain and clock checks the toy does not
   model: every identity is hosted. null when the action is admitted, else the
   name of the rule that refuses it (an explanation of this transcription:
   kelgroups reports no reason). */
function admissionRefusal(r, signer, ev) {
  const app = typeof ev !== 'string' && 'app' in ev;
  const tag = app ? 'app' : membershipTag(ev);
  const member = k => r.members.includes(k), admin = k => r.adminKeys.includes(k);
  if (tag !== 'genesis' && !member(signer)) return 'signerNotMember';
  switch (tag) {
    case 'genesis': return r.founded || r.members.length ? 'alreadyFounded' : null;
    case 'add': return !admin(signer) ? 'signerNotAdmin'
      : member(ev.add.key) ? 'alreadyMember' : null;
    case 'propose': return !admin(signer) ? 'signerNotAdmin'
      : mutationRefusal(r, ev.propose);
    case 'approve': {
      const p = approvedProposal(r, ev);
      if (!p) return 'noProposal';
      if (p.approvals.includes(signer)) return 'alreadyApproved';
      if (!admin(signer)) return 'signerNotAdmin';
      const alone = presentAdmins(r).length === 1 && presentAdmins(r)[0] === signer;
      return signer === p.proposer && !alone ? 'ownProposal' : null;
    }
    case 'leave': return guardOk({ members: r.members.filter(k => k !== signer),
      adminKeys: r.adminKeys.filter(k => k !== signer) }) ? null : 'lastAdmin';
    case 'app': return null;
  }
  throw new Error('azione di appartenenza sconosciuta: ' + JSON.stringify(ev));
}

/* what the application is shown of a roster */
const viewOf = r => ({ members: r.members, adminKeys: r.adminKeys,
  presentKeys: r.presentKeys });

/* Group.step on an admitted membership action: its direct effect, then every
   open proposal judged, and those a majority approved enacted one at a time.
   Returns the roster left and what happened, in order, each with the views
   just before and just after it. */
function membershipStep(r, signer, ev) {
  const happenings = [];
  const happened = (change, before, after) =>
    happenings.push({ change, before: viewOf(before), after: viewOf(after) });
  const without = (l, x) => l.filter(k => k !== x);
  let g = cleanupProposals(r);
  const tag = membershipTag(ev);
  if (tag === 'genesis') {
    const next = { ...g, members: [signer], adminKeys: [signer], presentKeys: [signer] };
    happened({ memberAdded: signer }, g, next);
    g = next;
  } else if (tag === 'add') {
    const x = ev.add.key;
    const next = { ...g, members: [x, ...g.members], presentKeys: [x, ...g.presentKeys] };
    happened({ memberAdded: x }, g, next);
    g = next;
  } else if (tag === 'leave') {
    const next = { ...g, members: without(g.members, signer),
      adminKeys: without(g.adminKeys, signer), presentKeys: without(g.presentKeys, signer) };
    happened({ memberRemoved: signer }, g, next);
    g = next;
  } else if (tag === 'propose') {
    g = { ...g, opened: g.opened + 1, proposals: [...g.proposals,
      { id: g.opened, proposer: signer, mutation: ev.propose, approvals: [] }] };
  } else if (tag === 'approve') {
    const chosen = approvedProposal(g, ev);
    g = { ...g, proposals: g.proposals.map(p => p === chosen
      ? { ...p, approvals: [...p.approvals, signer] } : p) };
  } else throw new Error('azione di appartenenza sconosciuta: ' + JSON.stringify(ev));
  g = cleanupProposals(g);
  for (let p = g.proposals.find(q => passes(g, q)); p;
       p = g.proposals.find(q => passes(g, q))) {
    const rest = { ...g, proposals: g.proposals.filter(q => q.id !== p.id) };
    if (mutationRefusal(rest, p.mutation)) { g = rest; continue; }
    const next = applyMutation(rest, p.mutation);
    const kind = { remove: 'memberRemoved', grant: 'adminGranted',
      revoke: 'adminRevoked' }[mutationTag(p.mutation)];
    happened({ [kind]: mutationKey(p.mutation) }, rest, next);
    g = cleanupProposals(next);
  }
  return { roster: g, happenings };
}

const canonRoster = r => JSON.stringify({ members: r.members, adminKeys: r.adminKeys });
/* @@CORE:roster-b:END@@ */

/* @@CORE:roster-c@@ */
/* Crude-drift net for the roster: KelGroups.history_listed_once and the
   last-admin guard, asserted after every applied step. A violation means this
   transcription diverged from the model. */
function rosterLawViolations(r) {
  const out = [];
  if (new Set(r.members).size !== r.members.length) out.push('membro elencato due volte');
  if (new Set(r.adminKeys).size !== r.adminKeys.length) out.push('responsabile elencato due volte');
  if (r.members.length && !r.adminKeys.length) out.push('gruppo senza responsabili');
  return out;
}

/* --- Composition routing (merged surface) ---------------------------------
   The 14-constructor route table of Composition.lean at the accepted pin:
   11 direct + 3 appDecided + 0 baseEnacted. The committed claim gate
   re-derives this table by parsing the pinned source fresh on every run and
   REDs on any divergence (route-list drift), so this literal cannot silently
   drift from the accepted classifier. */
const EVENT_ROUTES = {
  openPurchase: 'direct', grantPermission: 'appDecided',
  denyPermission: 'appDecided', deposit: 'direct', withdraw: 'direct',
  transferCassa: 'direct', donate: 'direct', backdonate: 'appDecided',
  pledge: 'direct', acceptPledge: 'direct', refusePledge: 'direct',
  correctPledge: 'direct', closePurchase: 'direct', failPurchase: 'direct',
};

const voteDerivedTag = tag => EVENT_ROUTES[tag] !== undefined && EVENT_ROUTES[tag] !== 'direct';

/* --- The integrated transition (ONE aggregate, ONE step) ------------------
   Transcription of Reactivegas.apply over the toy aggregate
   {members, adminKeys, presentKeys, proposals, appFold}: admission decides
   first; an admitted membership action moves the group and runs the
   consequences of each change it enacts EXACTLY ONCE, inside the same
   transition, so there is no window in which the group has moved and its
   consequences have not, and no separately replayable step a log could forge,
   omit, duplicate or reorder. A removal or a change of role is enacted by the
   approval that carries its proposal. */

const permQid = c => 'permesso:' + c;

const canonAggregate = agg => {
  const gs = agg.payload !== undefined && agg.appFold === undefined
    ? { ...agg, appFold: agg.payload } : agg;
  return JSON.stringify({
    members: gs.members,
    adminKeys: gs.adminKeys,
    presentKeys: gs.presentKeys,
    payload: { conti: gs.appFold.conti, casse: gs.appFold.casse,
      collections: gs.appFold.collections.map(c => ({ id: c.id,
        referente: c.referente, permitted: c.permitted,
        accepted: c.accepted.map(p => ({ user: p.user, amount: p.amount })),
        pending: c.pending.map(p => ({ user: p.user, amount: p.amount })) })),
      votes: JSON.parse(canonVoteState(gs.appFold.votes)),
      bindings: (gs.appFold.bindings || []).map(([q, t]) => [q, canonTarget(t)]),
      live: (gs.appFold.live || []).map(a => ({ questionId: a.questionId,
        target: canonTarget(a.target), verdict: a.verdict })) }
    });
};

/* the app constructors that ride the vote step: openBound opens its question
   there, its target bound first (#76) */
const VOTE_TAGS = { openQuestion: 1, cast: 1, renounce: 1, openBound: 1 };

/* INV-3 actor binding (F-01 class): event arguments never carry the actor.
   Agreement control against actual Lean source, two sides: (1) imported
   application-event args ↔ AppEvent (lean/Reactivegas/Types.lean:75 — no
   ctor declares `author`, so one inside payload args is foreign); (2)
   constructed machine event ↔ legacy Event (Types.lean:43 — every ctor
   declares `author`, and the signer is its only source, supplied
   separately: appFold takes signer apart from the event,
   lean/Reactivegas/Step.lean:181). payloadAuthorOf reports a payload
   author for the mismatch refusal; stripAuthor drops it so such a field
   can neither override the recorded signer at a merge site nor leak into
   stored events. Equal-author payloads are stripped, not refused: every
   honest pre-fix page export carries author==signer (old leanEventJson
   kept all fields, commitFlow always set args.author, pushIntegratedStep
   used it as the step signer), so refusal there would break roundtrip
   without privilege delta. Honest traffic never carries a mismatching one. */
const payloadAuthorOf = a =>
  (a && typeof a === 'object' &&
    Object.prototype.hasOwnProperty.call(a, 'author')) ? a.author : undefined;
const stripAuthor = a => {
  if (!a || typeof a !== 'object' || Array.isArray(a) ||
    !Object.prototype.hasOwnProperty.call(a, 'author')) return a;
  const { author: _dropped, ...rest } = a;
  return rest;
};

/* one integrated event, from the LEAN event JSON: a membership action or
   {app:{<AppEvent ctor>}} — the app route is Reactivegas.appFold: the vote
   constructors and openBound, the closure-spending app-decided ones, and
   the economic core step. */
function applyIntegrated(gs, signer, ev, theta = vtTheta) {
  const why = admissionRefusal(gs, signer, ev);
  if (why) return { refused: 'notAdmitted', why };
  if (typeof ev !== 'string' && 'app' in ev) {
    const ae = ev.app;
    const tag = Object.keys(ae)[0];
    // a payload `author` mismatching the recorded signer is refused here,
    // at verification and replay alike (both run through applyIntegrated);
    // the merge below then only ever sees authorless args.
    const smuggled = payloadAuthorOf(ae[tag]);
    if (smuggled !== undefined && smuggled !== signer)
      return { refused: 'author-mismatch' };
    const args = stripAuthor(ae[tag]);
    const view = viewOf(gs);
    const res = appFold(view, gs.appFold, signer, { [tag]: args }, theta);
    if (!res.ok) return { refused: res.verr || 'rejected', failed: res.failed };
    return { gs: { ...gs, appFold: res.state }, payload: res.state, changes: [] };
  }
  const { roster, happenings } = membershipStep(gs, signer, ev);
  const payload = happenings.reduce((s, h) =>
    baseHook(h.change, h.before, h.after, s, theta), gs.appFold);
  return { gs: { ...roster, founded: true, appFold: payload }, payload,
    changes: happenings.map(h => h.change) };
}

/* the empty chain: every Lean history starts here */
const emptyAggregate = () => ({ ...rosterEmpty(), appFold: emptyState() });
/* the toy's session start: the step the founding admin takes from the empty
   chain, derived, never written by hand */
const bootAggregate = () => applyIntegrated(emptyAggregate(), 'anna', 'genesis').gs;

/* v1 consumer for the INTEGRATED stream: replay + verify each stored step
   against this transcription. The whole aggregate is the continuity
   contract: members, admins and payload — votes included — must match
   step for step, and every accepted step is the result of a signed event.
   There is no hook-only event to accept. A session log, an import and a
   presentation are applied-only; the Lean conformance corpus may also record
   refused steps ({ withRefusals: true }): the transcription must refuse
   them too, and the aggregate stays as it was. */
function verifyIntegratedV1(env, opts) {
  opts = opts || {};
  const short = x => { const j = typeof x === 'string' ? x : JSON.stringify(x);
    return j.length > 200 ? j.slice(0, 200) + '…' : j; };
  const fail = m => { throw new Error('integrato: ' + m); };
  if (!env || typeof env !== 'object') fail('non è un oggetto');
  if (env.schema !== 'reactivegas-integrated.trace') fail('schema sconosciuto');
  if (env.version !== 2) fail('versione non supportata: ' + env.version);
  if (!env.initial || !Array.isArray(env.steps)) fail('forma non valida');
  let gs = env.initial;
  if (gs.payload !== undefined && gs.appFold === undefined)
    gs = { ...gs, appFold: gs.payload };
  for (const req of ['members', 'adminKeys', 'presentKeys', 'appFold'])
    if (gs[req] === undefined) fail('aggregato iniziale senza ' + req);
  // a history starts from the empty chain, or from the founding step the toy
  // session takes from it
  const founded = canonAggregate(gs) === canonAggregate(bootAggregate());
  if (!founded && canonAggregate(gs) !== canonAggregate(emptyAggregate()))
    fail('aggregato iniziale non è la catena vuota né il gruppo appena fondato — osservato=' +
      short(canonAggregate(gs)));
  gs = { proposals: [], opened: 0, ...gs, founded };
  // a state to present: the compared aggregate and the proposals still open
  const stateOf = g => ({ ...JSON.parse(canonAggregate(g)),
    proposals: g.proposals, opened: g.opened });
  const states = [stateOf(gs)];
  env.steps.forEach((st, i) => {
    if (!st || !st.input || !st.event || !st.result || typeof st.signer !== 'string')
      fail(`passo ${i}: forma non valida (input, signer, event, result)`);
    if (typeof st.event !== 'string' && Object.keys(st.event).length !== 1)
      fail(`passo ${i}: più di un costruttore nell'evento integrato`);
    if (st.event.baseChange !== undefined)
      fail(`passo ${i}: un effetto del gancio non è un evento: deve nascere da una transizione firmata`);
    const stIn = st.input.payload !== undefined && st.input.appFold === undefined
      ? { ...st.input, appFold: st.input.payload } : st.input;
    if (canonAggregate(stIn) !== canonAggregate(gs))
      fail(`passo ${i}: input discontinuo — derivato=${short(canonAggregate(gs))} memorizzato=${short(canonAggregate(st.input))}`);
    if (st.result.tag === 'refused' && opts.withRefusals) {
      // the same choke point as an applied step: a payload author ≠ signer is
      // not a Lean event at all, so no recorded refusal can excuse it
      const det = applyIntegrated(gs, st.signer, st.event);
      if (det.refused === 'author-mismatch')
        fail(`passo ${i}: author-mismatch — autore incorporato diverso dal firmatario`);
      if (!det.refused)
        fail(`passo ${i}: registrato rifiutato, la transizione applica`);
      // Reactivegas.apply reports one refusal: the action is not admitted,
      // whether by the group rules or by the money rules it asks
      if (st.result.error !== 'notAdmitted')
        fail(`passo ${i}: rifiuto sconosciuto: ${short(st.result.error)}`);
      states.push(stateOf(gs));
      return;
    }
    if (st.result.tag !== 'applied')
      fail(`passo ${i}: rifiuto in un corpus di soli applicati`);
    const det = applyIntegrated(gs, st.signer, st.event);
    if (det.refused)
      fail(`passo ${i}: registrato applicato, la transizione rifiuta (${det.refused}` +
        `${det.failed ? ': ' + det.failed.map(f => f.code).join(', ') : ''})`);
    if (canonAggregate(det.gs) !== canonAggregate(st.result.aggregate))
      fail(`passo ${i}: post-aggregato divergente — atteso=${short(canonAggregate(st.result.aggregate))} osservato=${short(canonAggregate(det.gs))}`);
    if (JSON.stringify(det.changes) !== JSON.stringify(st.result.changes))
      fail(`passo ${i}: cambi divergenti — atteso=${short(st.result.changes)} osservato=${short(det.changes)}`);
    gs = det.gs;
    states.push(stateOf(gs));
  });
  return { steps: env.steps.length, states, final: gs };
}

/* governance over the integrated stream: every step must be one the
   production transition applies — an appDecided economic event therefore
   spends a closure of a question bound to its target (#76), checked by the
   transition itself, not by a question-id label; backdonate is refused
   outright. The replay itself binds every hook effect to its signed base
   transition — there is no standalone cleanup event to accept, so
   forged/omitted/duplicated/reordered consequences cannot pass verification
   at all. */
function verifyGovernedIntegrated(env) {
  let gs = { proposals: [], opened: 0, ...env.initial };
  if (gs.payload !== undefined && gs.appFold === undefined)
    gs = { ...gs, appFold: gs.payload };
  let ei = 0;
  for (const m of env.steps) {
    const st = env.steps[ei++];
    const stIn = st.input && st.input.payload !== undefined && st.input.appFold === undefined
      ? { ...st.input, appFold: st.input.payload } : st.input;
    const det = applyIntegrated(gs, st.signer, st.event);
    if (det.refused) throw new Error(`governo: evento integrato rifiutato (${det.refused})`);
    if (typeof st.event !== 'string' && 'app' in st.event && Object.keys(st.event.app)[0] === 'backdonate')
      throw new Error('governo: backdonate senza ponte evento-voto provato (NON PROVATO)');
    gs = det.gs;
  }
}

function integratedTraceConformance() {
  const names = Object.keys(LEAN_TRACES_V1);
  let steps = 0;
  for (const name of names) {
    try { steps += verifyIntegratedV1(LEAN_TRACES_V1[name], { withRefusals: true }).steps; }
    catch (e) { throw new Error(name + ' — ' + e.message); }
  }
  if (!names.length || steps === 0)
    throw new Error('corpus integrato vuoto: nessuna traccia, nessuna prova');
  return { steps, corpus: 'seme-locale-integrato-produzione' };
}
/* @@CORE:roster-c:END@@ */

/* @@EXPORTS@@ — module surface for the scenario runner (the page uses
   the inlined slices above in script scope; a future core.wasm adapter must
   provide exactly this surface) */
export {
  emptyState, attempt, isResponsabile, memberKeys, groupAdmins, economicCleanup, baseHook,
  COMUNE_KEY, comuneBal, stalled, bal, bump, canonState, leanEventOf, leanEventJson,
  verifyTraceV1, traceConformance, lawViolations, sumBal, escrowSum,
  EV, CLAIMS, CHECK_RECEIPT, GUARD_CLAIMS, TAG_CLAIMS, EVENT_ROUTES,
  claimAudit, proofState, refusalProven, refusalClaims, refusalInventory,
  vtEmpty, vtApply, vtValidate, vtSweep, vtTheta, vtFranchise, canonVoteState,
  verifyKelTraceV1, kelTraceConformance, kgLawViolations,
  rosterEmpty, emptyAggregate, admissionRefusal, membershipStep, approvedProposal,
  passes, canonRoster, rosterLawViolations, voteDerivedTag, verifyGovernedIntegrated, permQid, votedNo,
  applyIntegrated, verifyIntegratedV1, integratedTraceConformance, bootAggregate, canonAggregate,
  NAMES, PRESETS, nm, lbl, isAdminView, isMemberView,
};
