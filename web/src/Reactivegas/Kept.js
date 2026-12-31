// The groups are in the browser's database: what else a page may store is a few
// megabytes for everything together. A browser that allows none keeps none, and
// one that does not answer is not waited for.
const PATIENCE = 4000;
const within = (mode, act) =>
  Promise.race([
    work(mode, act),
    new Promise((_, fail) => setTimeout(() => fail(new Error("the browser's database does not answer")), PATIENCE)),
  ]);

const work = async (mode, act) => {
  const db = await new Promise((done, fail) => {
    const opening = indexedDB.open("reactivegas", 1);
    opening.onupgradeneeded = () => opening.result.createObjectStore("groups");
    opening.onsuccess = () => done(opening.result);
    opening.onerror = () => fail(opening.error);
  });
  try {
    return await new Promise((done, fail) => {
      const all = db.transaction("groups", mode);
      const asked = act(all.objectStore("groups"));
      all.oncomplete = () => done(asked?.result);
      all.onabort = all.onerror = () => fail(all.error);
    });
  } finally {
    db.close();
  }
};

const size = ({ histories }) => Object.values(histories).reduce((sum, history) => sum + history.length, 0);

// A copy of before has no names of checks, and a damaged one may hold anything
// in their place: what is not the name of a check is left, and made again
const names = (kept) => (Array.isArray(kept) ? kept.filter((name) => typeof name === "string") : []);

// A damaged copy is as none: nothing can be read of it, and one read since takes
// its place
const sound = (copy) =>
  typeof copy?.head === "string" && copy.histories !== null && typeof copy.histories === "object"
    && Object.values(copy.histories).every(Array.isArray);

// Histories only grow: a copy with more is newer, whatever the clocks say, and
// another tab may have written it. It goes only by being dropped.
export const putImpl = (group) => (copy) => (done) => () => {
  within("readwrite", (groups) => {
    const before = groups.get(group);
    before.onsuccess = () => {
      if (!sound(before.result) || size(before.result) <= size(copy)) groups.put(copy, group);
    };
  }).then(() => done(true)(), () => done(false)());
};

export const getImpl = (none) => (some) => (group) => (done) => () => {
  within("readonly", (groups) => groups.get(group))
    .then((copy) => done(sound(copy) ? some({ ...copy, checked: names(copy.checked) }) : none)(), () => done(none)());
};

export const dropImpl = (group) => (done) => () => {
  within("readwrite", (groups) => groups.delete(group)).then(() => done(true)(), () => done(false)());
};
