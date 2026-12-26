// The page comes from the group's own server. So that it still opens when that
// server does not answer, the browser keeps the files it is made of. The server
// is asked each time the page is opened. Nothing of a group passes here.
//
// The files of two releases do not go together: the rules of one and the page of
// the other would call a group false that is not. So they are kept, renewed and
// given as one set, and the page itself, which names its release, says which.
const PAGE = self.registration.scope;
const FILES = ["style.css", "start.js", "index.js", "rules.js", "rules.wasm", "words/en.txt", "words/it.txt", "offer-for-ai.txt"]
  .map((name) => new URL(name, PAGE).href);
// for the page to begin to arrive, and for all of a new release to be there
const PATIENCE = 8000, RENEWAL = 60000;

// A file, or nothing: what stands before a server says in its own words that
// the server is not there, and a request without an answer is given up
const ask = async (url, patience) => {
  try {
    const given = await fetch(url, { cache: "no-cache", signal: AbortSignal.timeout(patience) });
    if (!given.ok) return null;
    const body = await given.blob();
    // what the server says of the file goes with it, but how it was packed
    const headers = new Headers(given.headers);
    for (const name of ["content-encoding", "content-length", "transfer-encoding"]) headers.delete(name);
    return body.size ? new Response(body, { headers }) : null;
  } catch (e) {
    return null;
  }
};

// The whole of a release, or nothing: it is still the same when all has arrived
const renew = async (page) => {
  const files = await Promise.all(FILES.map((url) => ask(url, RENEWAL)));
  const after = await ask(PAGE, PATIENCE);
  if (files.includes(null) || !after || (await after.text()) !== (await page.clone().text())) return false;
  const kept = await caches.open("page");
  await Promise.all(FILES.map((url, i) => kept.put(url, files[i])));
  await kept.put(PAGE, page.clone());
  return true;
};

const release = async (page) => page && (await page.clone().text());

self.addEventListener("install", (e) => {
  self.skipWaiting();
  e.waitUntil(ask(PAGE, PATIENCE).then(async (page) => {
    if (!page || !(await renew(page))) throw new Error("the page is not whole");
  }));
});
self.addEventListener("activate", (e) => e.waitUntil(self.clients.claim()));

self.addEventListener("fetch", (e) => {
  const at = new URL(e.request.url), name = at.origin + at.pathname;
  if (e.request.method !== "GET") return;
  if (name === PAGE) e.respondWith(open(e));
  else if (FILES.includes(name)) e.respondWith(caches.match(name).then((file) => file ?? fetch(e.request)));
});

// The page: what is kept, unless the server has another release and all of it
// arrives. One that takes long arrives behind the page and shows the next time.
const open = async (e) => {
  const kept = await caches.match(PAGE);
  const given = await ask(PAGE, PATIENCE);
  if (!kept) return given ?? fetch(e.request);
  if (!given || (await release(given)) === (await release(kept))) return kept;
  const renewed = renew(given);
  e.waitUntil(renewed);
  const late = new Promise((done) => setTimeout(() => done(false), PATIENCE));
  return (await Promise.race([renewed, late])) ? given : kept;
};
