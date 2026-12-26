// The page comes from the group's own server. So that it still opens when that
// server does not answer, the browser keeps the files it is made of. The server
// is asked first, each time the page is opened: what is kept serves only when it
// gives nothing. Nothing of a group passes here.
const PAGE = self.registration.scope;
const FILES = ["", "style.css", "start.js", "index.js", "rules.js", "rules.wasm", "words/en.txt", "words/it.txt", "offer-for-ai.txt"]
  .map((name) => new URL(name, PAGE).href);
const PATIENCE = 8000;
// Until then the server is taken not to answer: it is waited for once, and not
// once for each file
let silent = 0;

// All of them or none: the files of two releases do not go together. The
// server says of a file that has not changed only that
const keepAll = () => caches.open("page").then((kept) => kept.addAll(FILES));

self.addEventListener("install", (e) => {
  self.skipWaiting();
  e.waitUntil(keepAll());
});
self.addEventListener("activate", (e) => e.waitUntil(self.clients.claim()));

self.addEventListener("fetch", (e) => {
  const at = new URL(e.request.url), name = at.origin + at.pathname;
  if (e.request.method === "GET" && FILES.includes(name)) e.respondWith(answer(e, name));
});

const answer = async (e, name) => {
  const before = await (await caches.open("page")).match(name);
  if (!before) return fetch(e.request);
  if (name !== PAGE && Date.now() < silent) return before;
  const given = await Promise.race([
    fetch(e.request).catch(() => null),
    new Promise((done) => setTimeout(() => done(null), PATIENCE)),
  ]);
  if (!given || given.status >= 500) {
    silent = Date.now() + 60000;
    return before;
  }
  if (name === PAGE) {
    silent = 0;
    if (given.ok) e.waitUntil(keepAll().catch(() => {}));
  }
  return given;
};
