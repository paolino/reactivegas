// The page comes from the group's own server. So that it still opens when that
// server does not answer, the browser keeps the files it is made of. The server
// is asked first, each time: what is kept serves only when it gives nothing.
// Nothing of a group passes here.
const FILES = ["", "style.css", "start.js", "index.js", "rules.js", "rules.wasm", "words/en.txt", "words/it.txt", "offer-for-ai.txt"]
  .map((name) => new URL(name, self.registration.scope).href);
const PATIENCE = 8000;

self.addEventListener("install", (e) => {
  self.skipWaiting();
  e.waitUntil(caches.open("page").then((kept) => kept.addAll(FILES)));
});
self.addEventListener("activate", (e) => e.waitUntil(self.clients.claim()));

self.addEventListener("fetch", (e) => {
  const at = new URL(e.request.url), name = at.origin + at.pathname;
  if (e.request.method === "GET" && FILES.includes(name)) e.respondWith(answer(e, name));
});

const answer = async (e, name) => {
  const kept = await caches.open("page");
  const asked = fetch(e.request).then((given) => {
    if (given.ok) {
      const copy = given.clone();
      e.waitUntil(kept.put(name, copy).catch(() => {}));
    }
    return given;
  });
  const before = await kept.match(name);
  if (!before) return asked;
  const late = new Promise((done) => setTimeout(() => done(before), PATIENCE));
  return Promise.race([asked.then((given) => (given.status < 500 ? given : before), () => before), late]);
};
