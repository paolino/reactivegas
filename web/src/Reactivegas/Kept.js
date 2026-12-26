// The groups are in the browser's database: what else a page may store is a few
// megabytes for everything together. A browser that allows none keeps none.
const within = async (mode, act) => {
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

// A reading that ends after a newer one of another tab does not replace it.
export const putImpl = (group) => (copy) => (done) => () => {
  within("readwrite", (groups) => {
    const before = groups.get(group);
    before.onsuccess = () => {
      if (!(before.result?.read > copy.read)) groups.put(copy, group);
    };
  }).then(() => done(true)(), () => done(false)());
};

export const getImpl = (none) => (some) => (group) => (done) => () => {
  within("readonly", (groups) => groups.get(group))
    .then((copy) => done(copy ? some(copy) : none)(), () => done(none)());
};

export const dropImpl = (group) => (done) => () => {
  within("readwrite", (groups) => groups.delete(group)).then(() => done(true)(), () => done(false)());
};
