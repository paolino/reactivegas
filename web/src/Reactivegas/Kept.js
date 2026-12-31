// What this browser keeps of each group is in its database: what else a page may
// store is a few megabytes for everything together. A browser that allows none
// keeps none, and one that does not answer is not waited for.
//
// "kept"   what each group has come to, and what was signed since: one record
// "rows"   what only grows and is looked at now and then: a list for each
//          account, for each name of a purchase, and so on, each row by its
//          number there
// "log"    every signed event, for who is an admin: it is written and never
//          read, but to save it in a file
// "groups" whole copies, as pages of before kept them, until there is one of
//          what the group has come to
const PATIENCE = 4000;
const within = (stores, mode, act) => {
  let late;
  return Promise.race([
    work(stores, mode, act),
    new Promise((_, fail) => {
      late = setTimeout(() => fail(new Error("the browser's database does not answer")), PATIENCE);
    }),
  ]).finally(() => clearTimeout(late));
};

const work = async (stores, mode, act) => {
  const db = await new Promise((done, fail) => {
    const opening = indexedDB.open("reactivegas", 2);
    opening.onupgradeneeded = () => {
      const there = opening.result.objectStoreNames;
      for (const name of ["groups", "kept", "rows", "log"])
        if (!there.contains(name)) opening.result.createObjectStore(name);
    };
    opening.onsuccess = () => done(opening.result);
    opening.onerror = () => fail(opening.error);
  });
  // a page of a later release waits for this one to let go
  db.onversionchange = () => db.close();
  try {
    return await new Promise((done, fail) => {
      const all = db.transaction(stores, mode);
      let found;
      all.oncomplete = () => done(found);
      all.onabort = all.onerror = () => fail(all.error);
      act((name) => all.objectStore(name), (what) => (found = what));
    });
  } finally {
    db.close();
  }
};

const isObject = (it) => it !== null && typeof it === "object" && !Array.isArray(it);
const lists = (it) => isObject(it) && Object.values(it).every(Array.isArray);
// The names of checks may be damaged: what is not one is left, and made again
const names = (kept) => (Array.isArray(kept) ? kept.filter((name) => typeof name === "string") : []);

// What is damaged is as none: the group is read again from its history
const sound = (it) =>
  isObject(it) && isObject(it.from) && isObject(it.have) && isObject(it.tips) && lists(it.news)
    && typeof it.head === "string" && typeof it.latest === "string" && typeof it.count === "number" && typeof it.settled === "number";
const soundCopy = (copy) => typeof copy?.head === "string" && lists(copy.histories);

// The lists a row goes in: what moved money in that of each account it moved,
// and a purchase that is over also in that of its name, where its number says
// which of them it was
const listsOf = {
  movements: (row) => [...new Set(row.lines.map((line) => "of " + line.account))],
  over: (row) => ["over", "over " + row.purchase],
  notCounted: () => ["notCounted"],
};
const inList = (group, list) => IDBKeyRange.bound([group, list], [group, list, []]);
const ofGroup = (group) => IDBKeyRange.bound([group], [group, []]);

const putRows = (store, group, rows, afresh) => {
  const added = new Map();
  for (const [kind, lists] of Object.entries(listsOf))
    for (const row of rows[kind])
      for (const list of lists(row)) added.set(list, [...(added.get(list) ?? []), row]);
  for (const [list, more] of added) {
    const put = (n) => more.forEach((row, i) => store.put(row, [group, list, n + i]));
    if (afresh) put(0);
    else {
      const last = store.openKeyCursor(inList(group, list), "prev");
      last.onsuccess = () => put(last.result ? last.result.key[2] + 1 : 0);
    }
  }
};

export const keptImpl = (nothing) => (just) => (group) => (done) => () => {
  within(["kept", "groups"], "readonly", (store, tell) => {
    const asked = store("kept").get(group);
    asked.onsuccess = () => {
      const kept = asked.result;
      if (sound(kept)) return tell({ ...kept, checked: names(kept.checked) });
      const older = store("groups").get(group);
      older.onsuccess = () => {
        const copy = older.result;
        if (soundCopy(copy))
          tell({
            from: null, have: {}, tips: {}, head: "", latest: copy.head, count: 0, settled: 0, news: copy.histories,
            read: copy.read, movedTo: copy.movedTo ?? "", checked: names(copy.checked), logged: false,
          });
      };
    };
  }).then((found) => done(found === undefined ? nothing : just(found))(), () => done(nothing)());
};

// All that one reading changes is put away together or not at all, and only on
// what that reading went on from: another tab may have gone on meanwhile, and
// then this answers "moved", and nothing was written. A reading of the whole
// history takes the place of what is there, if it is of no fewer actions, or if
// the person gave up what is there because the admins chose another. Where nobody has made the key yet by which the group goes on, a whole copy is kept.
export const keepImpl = (group) => ({ begun, givenUp, base, rows, whole, log }) => (done) => () => {
  within(["kept", "rows", "log", "groups"], "readwrite", (store, tell) => {
    const asked = store("kept").get(group);
    asked.onsuccess = () => {
      const there = sound(asked.result) ? asked.result : null;
      const afresh = begun === "";
      if (afresh ? there && there.count > base.count && !givenUp.includes(there.latest) : there?.latest !== begun) return tell(false);
      if (base.from === null) {
        const { latest, news, read, movedTo, checked } = base;
        store("groups").put({ head: latest, histories: news, read, movedTo, checked }, group);
        for (const name of ["rows", "log"]) store(name).delete(ofGroup(group));
        store("kept").delete(group);
        return tell(true);
      }
      if (afresh) store("rows").delete(ofGroup(group));
      putRows(store("rows"), group, rows, afresh);
      rows.actions.forEach(([digest, time], i) =>
        store("rows").put([digest, time, (afresh ? 0 : there.settled) + i], [group, "actions", digest]));
      const logged = whole && (afresh || there.logged);
      if (afresh || !logged) store("log").delete(ofGroup(group));
      if (logged) for (const { of, sn, event } of log) store("log").put(event, [group, of, sn]);
      store("kept").put({ ...base, logged }, group);
      store("groups").delete(group);
      tell(true);
    };
  }).then((put) => done(put ? "kept" : "moved")(), () => done("not")());
};

// The latest rows of what the reader looks at, and how many there are of each
export const olderImpl = (group) => ({ own, fund, many, talked }) => (done) => () => {
  const none = { rows: [], count: 0 };
  const found = { own: none, fund: none, over: none, notCounted: none, talked: [] };
  within(["rows"], "readonly", (store, tell) => {
    tell(found);
    const latest = (name, list) => {
      const range = inList(group, list), rows = [];
      const counted = store("rows").count(range);
      counted.onsuccess = () => (found[name] = { rows, count: counted.result });
      const walking = store("rows").openCursor(range, "prev");
      walking.onsuccess = () => {
        const at = walking.result;
        if (!at) return;
        rows.unshift(at.value);
        if (rows.length < many) at.continue();
      };
    };
    latest("own", "of " + own);
    latest("fund", "of " + fund);
    latest("over", "over");
    latest("notCounted", "notCounted");
    for (const { purchase, time } of talked) {
      const asked = store("rows").get([group, "over " + purchase, time - 1]);
      asked.onsuccess = () => asked.result && found.talked.push(asked.result);
    }
  }).then(() => done(found)(), () => done(found)());
};

// Which of these actions, by digest, are among those that were read
export const amongImpl = (group) => (digests) => (done) => () => {
  const found = [];
  within(["rows"], "readonly", (store, tell) => {
    tell(found);
    for (const digest of digests) {
      const asked = store("rows").getKey([group, "actions", digest]);
      asked.onsuccess = () => asked.result && found.push(digest);
    }
  }).then(() => done(found)(), () => done([])());
};

// All of them, in their order
export const actionsImpl = (group) => (done) => () => {
  within(["rows"], "readonly", (store, tell) => {
    const asked = store("rows").getAll(inList(group, "actions"));
    asked.onsuccess = () => tell(asked.result.sort((a, b) => a[2] - b[2]).map(([digest, time]) => ({ digest, time })));
  }).then((found) => done(found)(), () => done([])());
};

export const loggedImpl = (nothing) => (just) => (group) => (done) => () => {
  within(["kept", "log", "groups"], "readonly", (store, tell) => {
    // a copy that a page of before kept has them all
    const older = store("groups").get(group);
    older.onsuccess = () => {
      if (soundCopy(older.result)) tell(older.result.histories);
    };
    const asked = store("kept").get(group);
    asked.onsuccess = () => {
      if (!asked.result?.logged) return;
      const histories = {};
      tell(histories);
      const walking = store("log").openCursor(ofGroup(group));
      walking.onsuccess = () => {
        const at = walking.result;
        if (!at) return;
        (histories[at.key[1]] ??= []).push(at.value);
        at.continue();
      };
    };
  }).then((found) => done(found === undefined ? nothing : just(found))(), () => done(nothing)());
};

export const dropImpl = (group) => (done) => () => {
  within(["kept", "rows", "log", "groups"], "readwrite", (store) => {
    store("kept").delete(group);
    store("groups").delete(group);
    store("rows").delete(ofGroup(group));
    store("log").delete(ofGroup(group));
  }).then(() => done(true)(), () => done(false)());
};
