// The page comes from the group's own server. So that it still opens when that
// server does not answer, the browser keeps the files it is made of. The server
// is asked each time the page is opened. Nothing of a group passes here.
//
// The files of two releases do not go together: the rules of one and the page of
// the other would call a group false that is not. So each release is kept by
// itself, on a shelf of its own, and the page names its release in what it asks
// for. The last shelf is the one in use; the one before it stays for the pages
// that are still open.
const PAGE = self.registration.scope;
const FILES = ["style.css", "start.js", "index.js", "rules.js", "rules.wasm", "words/en.txt", "words/it.txt", "offer-for-ai.txt", "order-for-ai.txt", "help/en.json", "help/it.json"]
  .map((name) => new URL(name, PAGE).href);
const SHELF = "release ";
// for the page to begin to arrive, and for all of a new release to be there
const PATIENCE = 8000, RENEWAL = 60000;

// A file, or nothing: what stands before a server says in its own words that
// the server is not there, and a request without an answer is given up
const ask = async (url, patience) => {
  const giving = new AbortController();
  const up = setTimeout(() => giving.abort(), patience);
  try {
    const given = await fetch(url, { cache: "no-cache", signal: giving.signal });
    if (!given.ok) return null;
    const body = await given.blob();
    // what the server says of the file goes with it, but how it was packed
    const headers = new Headers(given.headers);
    for (const name of ["content-encoding", "content-length", "transfer-encoding"]) headers.delete(name);
    return body.size ? new Response(body, { headers }) : null;
  } catch (e) {
    return null;
  } finally {
    clearTimeout(up);
  }
};

// The shelf a page belongs to, by the release it names. What names none is not
// this page, whatever it is
const shelfOf = async (page) => {
  const named = page && /<meta name="release" content="([^"]+)">/.exec(await page.clone().text());
  return named ? SHELF + named[1] : null;
};

// The page is put on its shelf last: a shelf that has it is whole. The oldest
// comes first.
const whole = async () => {
  const shelves = (await caches.keys()).filter((name) => name.startsWith(SHELF));
  const pages = await Promise.all(shelves.map((name) => caches.match(PAGE, { cacheName: name })));
  return shelves.filter((_, i) => pages[i]);
};

// All of it, or nothing of it: a browser may have no room
const put = async (shelf, files, page) => {
  try {
    const kept = await caches.open(shelf);
    await Promise.all(FILES.map((url, i) => kept.put(url, files[i].clone())));
    await kept.put(PAGE, page.clone());
    return true;
  } catch (e) {
    await caches.delete(shelf).catch(() => {});
    return false;
  }
};

// What became of a release: kept, no room for it, or it did not arrive whole. It
// is still the same when all has arrived
const fetched = async (shelf, page) => {
  const files = await Promise.all(FILES.map((url) => ask(url, RENEWAL)));
  if (files.includes(null) || (await shelfOf(await ask(PAGE, PATIENCE))) !== shelf) return "broken";
  return (await put(shelf, files, page)) ? "kept" : "noRoom";
};
// once for all who open the page meanwhile
const running = new Map();
const renew = (shelf, page) => {
  if (!running.has(shelf)) running.set(shelf, fetched(shelf, page).catch(() => "broken").finally(() => running.delete(shelf)));
  return running.get(shelf);
};

self.addEventListener("install", (e) => {
  self.skipWaiting();
  e.waitUntil(ask(PAGE, PATIENCE).then(async (page) => {
    const shelf = await shelfOf(page);
    if (!shelf || !((await whole()).includes(shelf) || (await renew(shelf, page)) === "kept")) throw new Error("the page is not whole");
  }));
});
self.addEventListener("activate", (e) => e.waitUntil(self.clients.claim()));

self.addEventListener("fetch", (e) => {
  const at = new URL(e.request.url), name = at.origin + at.pathname;
  if (e.request.method !== "GET") return;
  if (name === PAGE) e.respondWith(open(e).catch(() => undefined).then((page) => page ?? fetch(e.request)));
  else if (FILES.includes(name))
    e.respondWith(file(name, at.searchParams.get("release")).catch(() => undefined).then((kept) => kept ?? fetch(e.request)));
});

// A page the server no longer takes asks for the server's release, and is told
// when all of it is here: opened then, it is the new one. Nothing is given up
// after a few seconds, as when a page is only opened.
self.addEventListener("message", (e) => {
  const [answer] = e.ports;
  if (e.data !== "newest" || !answer) return;
  answer.postMessage("coming");
  e.waitUntil(
    ask(PAGE, RENEWAL)
      .then(async (page) => {
        const shelf = await shelfOf(page);
        if (!shelf) return "broken";
        return (await whole()).includes(shelf) ? "kept" : renew(shelf, page);
      })
      .catch(() => "broken")
      .then((became) => answer.postMessage(became)),
  );
});

// A file of the release that is asked for; what is not kept is the server's
const file = async (name, release) => {
  const shelf = release ? SHELF + release : last(await whole());
  return shelf && caches.match(name, { cacheName: shelf });
};
const last = (shelves) => shelves[shelves.length - 1];
const pageOf = (shelf) => caches.match(PAGE, { cacheName: shelf });

// Only these shelves stay, and one that is being filled
const leave = async (shelves) => {
  const others = (await caches.keys()).filter((name) => name.startsWith(SHELF) && !shelves.includes(name) && !running.has(name));
  await Promise.all(others.map((name) => caches.delete(name)));
};

// The page: what is kept, unless the server has another release and all of it
// arrives. One that takes long arrives behind the page and shows the next time.
// Where there is no room for it the page is the server's own, and so are its
// files; what is kept waits for when the server does not answer.
const open = async (e) => {
  const given = await ask(PAGE, PATIENCE), shelf = await shelfOf(given), kept = await whole();
  if (!kept.length) return given;
  if (!shelf) return pageOf(last(kept));
  if (kept.includes(shelf)) {
    await leave(kept.slice(0, kept.indexOf(shelf) + 1));
    return pageOf(shelf);
  }
  await leave([last(kept)]);
  const renewed = renew(shelf, given);
  e.waitUntil(renewed);
  const late = new Promise((done) => setTimeout(() => done("late"), PATIENCE));
  const became = await Promise.race([renewed, late]);
  return became === "kept" ? pageOf(shelf) : became === "noRoom" ? given : pageOf(last(kept));
};

// Something waits for the reader in a group. What arrives names the group by its
// identifier alone; how to say it is kept here by the page, in the reader's
// language and with the name they give the group (Reactivegas.Alerts).
const waits = async (sent) => {
  let group = "", said = { groups: {}, other: "Reactivegas" };
  try {
    group = String(sent.json().group ?? "");
  } catch (e) {}
  try {
    said = await (await caches.match(new URL("alerts/said", PAGE).href, { cacheName: "alerts" })).json();
  } catch (e) {}
  const icon = new URL("icon-192.png", PAGE).href;
  await self.registration.showNotification((Object.hasOwn(said.groups, group) && said.groups[group]) || said.other, { tag: "waits " + group, renotify: true, icon, data: { group } });
};
self.addEventListener("push", (e) => e.waitUntil(waits(e.data)));

// The page opens on that group: the one that is open already, if there is one
const goThere = async (group) => {
  const there = PAGE + (/^[\w-]+$/.test(group) ? "#group=" + group : "");
  const open = (await self.clients.matchAll({ type: "window", includeUncontrolled: true })).find((one) => one.url.startsWith(PAGE));
  if (!open) return self.clients.openWindow(there);
  await open.focus().catch(() => {});
  return open.navigate(there).catch(() => self.clients.openWindow(there));
};
self.addEventListener("notificationclick", (e) => {
  e.notification.close();
  e.waitUntil(goThere(e.notification.data?.group ?? ""));
});
