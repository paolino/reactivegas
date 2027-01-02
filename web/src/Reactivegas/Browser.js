// An answer that never comes would keep the page waiting, and the group on show
// as it was: a minute of silence counts as no answer. A slow line is not silent:
// the minute begins again at every piece that arrives. Of what is sent nothing
// is heard on its way, so it has more time the longer it is, for a line of two
// kilobytes a second.
const SILENCE = 60000;
// Up to where this page reads, as the server asks of whoever signs or reads a
// group there (Reactivegas.Reads): it goes up in both places together.
const READS = "9";
// On a bad line one question is easily lost. What only reads is asked again,
// twice, before saying that the server does not answer; what is sent is not.
const AGAIN = [700, 1500];
export const fetchImpl = (method) => (url) => (session) => (body) => (fail) => (done) => () => {
  // named only of what is sent: another server answers a plain question alone
  const headers = body === "" ? {} : { "Content-Type": "application/json", "Reactivegas-Reads": READS };
  if (session !== "") headers.Authorization = "Bearer " + session;
  const ask = (lost) => {
    const silent = new AbortController();
    let timer;
    const wait = (ms) => {
      clearTimeout(timer);
      timer = setTimeout(() => silent.abort(new Error("no answer in time")), ms);
    };
    wait(SILENCE + body.length / 2);

    fetch(url, {
      method,
      headers,
      body: body === "" ? undefined : body,
      signal: silent.signal,
    }).then(async (r) => {
      hear(r);
      let text = "";
      if (r.body) {
        const reader = r.body.getReader(), decoder = new TextDecoder();
        for (;;) {
          wait(SILENCE);
          const { done: ended, value } = await reader.read();
          if (ended) break;
          text += decoder.decode(value, { stream: true });
        }
        text += decoder.decode();
      }
      clearTimeout(timer);
      done({ status: r.status, body: text })();
    }).catch((e) => {
      clearTimeout(timer);
      if (method === "GET" && !silent.signal.aborted && navigator.onLine !== false && lost < AGAIN.length) setTimeout(() => ask(lost + 1), AGAIN[lost]);
      else fail(e)();
    });
  };
  ask(0);
};

export const loadImpl = (key) => () => localStorage.getItem(key) ?? "";

// What only this tab keeps, until it is closed.
export const tabLoadImpl = (key) => () => sessionStorage.getItem(key) ?? "";
export const tabSave = (key) => (value) => () => sessionStorage.setItem(key, value);

export const save = (key) => (value) => () => localStorage.setItem(key, value);
export const remove = (name) => () => localStorage.removeItem(name);

// What is kept under names that begin alike. Each thing has an entry of its
// own, so that two tabs at once cannot undo each other.
export const under = (prefix) => () =>
  Object.keys(localStorage)
    .filter((name) => name.startsWith(prefix))
    .map((name) => ({ key: name.slice(prefix.length), value: localStorage.getItem(name) }));

// The server at an address that came from a file, a list or a server, as a
// link may use it: only a web address. Nothing else becomes a link, or a
// `javascript:` one would run here, with the keys.
export const webOrigin = (address) => {
  try {
    const at = new URL(address);
    return at.protocol === "http:" || at.protocol === "https:" ? at.origin : "";
  } catch {
    return "";
  }
};

// The server's address, and the part of it a sign-in names.
export const origin = () => location.origin;
export const host = () => location.host;

// The server takes nothing signed later than its own clock, and the clocks of
// phones are often a little ahead. What it said the time was, and when: a clock
// ahead by no more than this goes by that. Further ahead, the person is told.
// It can be a second or two late, never early: good to sign at, not to say that
// something comes from the future.
const AHEAD = 300;
let heard = null;
const hear = (answer) => {
  const at = Date.parse(answer.headers.get("date") ?? "");
  if (at && new URL(answer.url).origin === location.origin) heard = { at, when: performance.now() };
};
export const now = () => {
  const here = Math.floor(Date.now() / 1000);
  if (heard === null) return here;
  const there = Math.floor((heard.at + performance.now() - heard.when) / 1000);
  return here > there && here - there <= AHEAD ? there : here;
};

export const chance = () => Math.random();

export const addressGroup = () =>
  new URLSearchParams(location.hash.slice(1)).get("group") ?? "";

// Whether the page was opened by the link of a group that moved here: who comes
// by it was a member where the group stood.
// The address keeps the group alone, so it is read as the page opens.
const followed = (() => {
  // the checks run outside a page have no address
  const said = new URLSearchParams(globalThis.location?.hash.slice(1));
  return said.has("moved") ? said.get("group") : null;
})();
export const addressMoved = () => followed !== null && addressGroup() === followed;

// What is open in the group is in the address too, so that a link sent to
// another member opens the same purchase: the names of a screen, parted by `/`.
// The group's first screen has none, and the help beside it is not said.
const viewOf = (screen) => {
  const names = screen.split("\n").slice(screen.startsWith("help\n") ? 2 : 0);
  if (names.join() === "purchases") return "";
  const said = names.map((name) => name.replace(/[%/]/g, encodeURIComponent)).join("/");
  return "&view=" + encodeURIComponent(said).replaceAll("%2F", "/");
};
export const addressView = () => {
  const said = new URLSearchParams(location.hash.slice(1)).get("view") ?? "";
  try {
    return said.split("/").map(decodeURIComponent).join("\n");
  } catch {
    // cut in the middle of a name
    return "";
  }
};

// What an assistant wrote for its person to sign, in the link it gave them. The
// address the page writes does not keep it.
export const addressDraft = () => new URLSearchParams(location.hash.slice(1)).get("draft") ?? "";

// Each screen one goes to is an entry of the browser's history, so that its
// back button, and the phone's, goes to the screen before. An entry says which
// screen it is of, the one before it, and a number that grows along the history.
const ofScreen = () => (typeof history.state?.screen === "string" ? history.state : null);
const addressOf = ({ group, screen }) => (group === "" ? location.pathname : "#group=" + group + viewOf(screen));
const same = (one, other) => one.group === other.group && one.screen === other.screen;
// the entry in view, whether the page itself is going back to another, and
// whether a link was followed in the page and is being opened
let entry, returning = false, linked = false;
// a short link whose server did not answer: it stays in the address, where
// loading the page again opens it, until somebody goes elsewhere
let unheard = "";
export const stays = () => { unheard = location.href; };
// the address of the entry in view, as it was when it came into view
let address;
const inView = (n) => {
  entry = n;
  address = location.href;
};
// the browser went to another entry, whose screen is not in view yet
const elsewhere = () => entry !== undefined && ofScreen() !== null && history.state.n !== entry;
// `#owner`, and `#allow=…`: who asks for a group. That page writes its own
const ofOwner = () => /^#allow=([A-Za-z0-9_-]{44})$/.exec(location.hash) ?? (location.hash === "#owner" ? [] : null);

// This screen is in view: `Onward` it is a new one, `Backward` it is the one
// before if that was it, `Here` it is the one that was there, said better.
export const showingImpl = (way) => ({ group, screen }) => () => {
  if (returning || elsewhere() || ofOwner() !== null) return;
  const at = ofScreen(), to = { group, screen };
  if (way === "here" && unheard === location.href) return;
  unheard = "";
  // the address is that of a link still to be read. The same one asked for
  // again is no link: a browser may only have dropped what the entry said
  if (at === null && entry !== undefined && !linked && location.href !== address) return;
  linked = false;
  if (at !== null && same(at, to)) return inView(at.n);
  // a page just opened, or a link followed in it, has its entry already
  const anew = at !== null && entry !== undefined && way !== "here";
  if (anew && way === "backward" && at.before && same(at.before, to)) {
    returning = true;
    history.back();
    return;
  }
  const n = at !== null && !anew ? at.n : Math.max(Date.now(), (entry ?? 0) + 1);
  const before = anew ? { group: at.group, screen: at.screen } : (at?.before ?? null);
  history[anew ? "pushState" : "replaceState"]({ ...to, n, before }, "", addressOf(to));
  inView(n);
};

// The screen the browser went to, until it is in view.
export const wantedImpl = (nothing) => (just) => () => {
  if (returning || !elsewhere()) return nothing;
  const { group, screen } = ofScreen();
  return just({ group, screen });
};

// It is in view, or this one in its place, when it is no more. One that is no
// other than the screen left is passed over: a press that changes nothing would
// seem not to work.
export const reached = ({ group, screen }) => (changed) => () => {
  const { n, before } = ofScreen(), way = Math.sign(n - entry);
  history.replaceState({ group, screen, n, before }, "", addressOf({ group, screen }));
  inView(n);
  if (!changed) history.go(way);
};

export const onTravel = (act) => () =>
  addEventListener("popstate", () => {
    if (returning && ofScreen() !== null) {
      returning = false;
      inView(history.state.n);
    } else if (elsewhere()) act();
  });

// The screen this page was left at, when the browser comes back to it from
// another page or reads it again. Opened anew, it begins from its beginning.
export const leftAtImpl = (nothing) => (just) => () => {
  const at = ofScreen();
  if (at === null || !["back_forward", "reload"].includes(performance.getEntriesByType("navigation")[0]?.type)) return nothing;
  return just({ group: at.group, screen: at.screen });
};

export const pageAddress = () => location.href;

// The page of whoever runs the server has an address of its own, `#owner`, and
// `#allow=…` is the same page about one person who asks for a group.
export const ownerLink = () => {
  const owner = ofOwner();
  return { here: owner !== null, asks: owner?.[1] ?? "" };
};
export const setAddressPart = (part) => () => history.replaceState(null, "", "#" + part);
export const openAgain = () => location.reload();

// The server's own page, whole, in place of this one, which it no longer takes:
// what keeps the files gets all of them first, as long as that takes. Where
// nothing keeps them, or has room for them, the page comes from the server
// anyway. Said to have failed, if they do not arrive or the browser stops what
// was getting them. What keeps the files may be from before it could be asked:
// it does not answer, and the page is opened the way it was before.
export const openNewestImpl = (failed) => () => {
  const keeper = navigator.serviceWorker?.controller;
  if (!keeper) return location.reload();
  const { port1, port2 } = new MessageChannel();
  let stopped = setTimeout(() => location.reload(), 5000);
  port1.onmessage = ({ data }) => {
    clearTimeout(stopped);
    if (data === "coming") stopped = setTimeout(failed, 150000);
    else if (data === "broken") failed();
    else location.reload();
  };
  keeper.postMessage("newest", [port2]);
};

// The clipboard is there only over https and on the same computer, and may
// refuse: say whether the text is on it.
export const copyImpl = (text) => (done) => () => {
  if (!navigator.clipboard) return done(false)();
  navigator.clipboard.writeText(text).then(() => done(true)(), () => done(false)());
};

export const mailto = (to) => (subject) => (body) =>
  `mailto:${encodeURIComponent(to).replace("%40", "@")}?subject=${encodeURIComponent(subject)}&body=${encodeURIComponent(body.replace(/\n/g, "\r\n"))}`;

// Milliseconds since 1970.
export const nowExactly = () => Date.now();

// The same password typed on another keyboard is the same text.
export const plain = (text) => text.normalize("NFKC");

const later = (go) => (fail) => (done) => () => {
  go().then((a) => done(a)(), (e) => fail(e)());
};

// The name of the file chosen in the input of this name, empty if none is.
export const chosenName = (name) => () =>
  document.querySelector(`input[type=file][name="${name}"]`)?.files[0]?.name ?? "";

// The text of the file chosen in the input of this name; nothing if none is.
export const chosenFileImpl = (name) => later(async () =>
  (await document.querySelector(`input[type=file][name="${name}"]`)?.files[0]?.text()) ?? "");

export const saveFile = (name) => (text) => () => {
  const link = document.createElement("a");
  link.href = URL.createObjectURL(new Blob([text], { type: "application/json" }));
  link.download = name;
  link.click();
  setTimeout(() => URL.revokeObjectURL(link.href), 60000);
};

// Six words of 2048: as hard to guess as eleven random letters and numbers.
export const sixWordsImpl = later(async () => {
  const language = navigator.language.startsWith("it") ? "it" : "en";
  const words = (await (await fetch(`words/${language}.txt`)).text()).trim().split("\n");
  if (words.length !== 2048) throw new Error("the words are missing");
  return Array.from(crypto.getRandomValues(new Uint16Array(6)), (n) => words[n % 2048]).join(" ");
});

// What the browser asks to be spoken to in.
export const language = () => navigator.languages?.[0] ?? navigator.language;

export const setLanguage = (code) => () => {
  document.documentElement.lang = code;
};


// The page is drawn again around somebody who is typing. Where that moves the
// field with the cursor, the browser drops the cursor: it is given back, and
// stays at the same point of what is typed. Where somebody pressed elsewhere,
// it is not.
export const keepCursor = () => {
  let at = null;
  document.addEventListener("focusin", (e) => { at = e.target; }, true);
  document.addEventListener("pointerdown", (e) => { if (e.target !== at) at = null; }, true);
  new MutationObserver((changes) => {
    if (!at?.isConnected || document.activeElement === at) return;
    const moved = changes.some(({ removedNodes }) => [...removedNodes].some((node) => node.contains(at)));
    if (moved) at.focus({ preventScroll: true });
  }).observe(document.body, { childList: true, subtree: true });
};

// The keyboard's key presses the button, in the card of the field the key is
// pressed in, that says it answers that field. Where no button says so, nothing
// happens, nor while the hand holds something down
export const enterPresses = () => {
  // a form is there for who keeps passwords for the person: its buttons do
  // everything, and nothing is sent
  document.addEventListener("submit", (e) => e.preventDefault());
  document.addEventListener("keydown", (e) => {
    const field = e.target;
    if (e.key !== "Enter" || e.repeat || holding || e.isComposing || !(field instanceof HTMLInputElement)) return;
    const button = [...(field.closest("section")?.querySelectorAll("button[data-enter]") ?? [])]
      .find((b) => b.getClientRects().length && b.dataset.enter.split("\n").includes(field.name));
    if (!button) return;
    e.preventDefault();
    button.click();
  });
};

// Go where this link says: in a page already open there, only the address changes
export const follow = (url) => () => location.assign(url);

// Safari deletes what a page stored when it is not visited for a while. The
// browser is asked to keep it; what that gives is not known, so nothing is
// said. Firefox would put the question to the person, so it is not asked.
export const persist = () => {
  if (/Firefox\//.test(navigator.userAgent)) return;
  navigator.storage?.persist?.().catch(() => {});
};

// While the page is in view, look for news: every ten seconds, as soon as
// another screen has been opened, and at once when somebody comes back to it. Not while they are doing something: a card
// that arrives would move the button they are about to press. `thorough` is
// true when time alone may have changed what is shown. The time since the page
// was opened is what counts: the clock of the computer may be set back.
const HANDS_OFF = 3000, EVERY = 10000, THOROUGH = 600000;
const LONG_AGO = -Infinity;
let touched = LONG_AGO, looked = LONG_AGO;
export const still = () => performance.now() - touched >= HANDS_OFF;
// A finger already on its way down would press what has just arrived, and Enter
// too: for a moment nothing can be pressed. What is typed goes on. And a press
// counts only for what was there when it began, however long it is held: how
// many times the page has been drawn anew, and how many it had been when the
// press of the hand began, and when that of the key did. Each is kept by
// itself: one says nothing of the other. And a key pressed while the hand holds
// something down is a second press over the first: it presses nothing
let settling, drawn = 0, byHand, byKey, holding = false;
const NEVER = -1;
export const settle = () => {
  drawn += 1;
  document.body.style.pointerEvents = "none";
  // of two pauses that run into each other, the later one ends both
  clearTimeout(settling);
  settling = setTimeout(() => { document.body.style.pointerEvents = ""; settling = undefined; }, 700);
};
// the mouse, or the first finger: another finger changes nothing
addEventListener("pointerdown", (e) => {
  if (!e.isPrimary) return;
  byHand = drawn;
  holding = e.button === 0;
}, true);
addEventListener("pointerup", (e) => { if (e.isPrimary) holding = false; }, true);
addEventListener("pointercancel", (e) => { if (e.isPrimary) [byHand, holding] = [undefined, false]; }, true);
// a hand lifted over another window is not told here
addEventListener("blur", () => { holding = false; });
addEventListener("keydown", (e) => {
  if (e.key !== "Enter" && e.key !== " ") return;
  if (!(e.target instanceof Element && e.target.closest("button, a, summary, input[type=checkbox], input[type=radio]"))) return;
  // a key held down is one press: it would press again what has been drawn since
  if (e.repeat) e.preventDefault();
  else byKey = holding ? NEVER : drawn;
}, true);
addEventListener("click", (e) => {
  // a click the page makes itself has no press to compare; one that counts no
  // presses is the key's, any other the hand's
  let began;
  if (e.isTrusted && e.detail === 0) [began, byKey] = [byKey, undefined];
  else if (e.isTrusted) [began, byHand] = [byHand, undefined];
  if (settling === undefined && (began === undefined || began === drawn)) return;
  e.preventDefault();
  e.stopImmediatePropagation();
}, true);
// What was found could not be shown now: look again as soon as nobody is busy.
export const soon = () => { looked = LONG_AGO; };
// Another screen has just been opened: nobody has begun anything on it yet, and
// the page going to its top is not somebody's hand
let ours = LONG_AGO;
export const atOnce = () => { looked = touched = LONG_AGO; ours = performance.now() + 200; };
export const whileSeen = (look) => () => {
  let thorough = looked = performance.now(), back = false;
  for (const what of ["pointerdown", "keydown", "scroll", "input"])
    addEventListener(what, () => { if (what !== "scroll" || performance.now() > ours) touched = performance.now(); }, { passive: true, capture: true });
  const due = () => {
    if (document.visibilityState !== "visible") return;
    const now = performance.now();
    if (!back && (now - looked < EVERY || !still())) return;
    const all = back || now - thorough >= THOROUGH;
    looked = now;
    back = false;
    if (all) thorough = now;
    look(all)();
  };
  setInterval(due, 300);
  document.addEventListener("visibilitychange", () => {
    back = document.visibilityState === "visible";
    due();
  });
  // the line is there again: no need to wait for the next look
  addEventListener("online", () => {
    back = true;
    due();
  });
};

export const showFilled = (keys) => () => {
  // once the page is drawn, and has gone to the top of it
  setTimeout(() => {
    const shown = (all) => [...all].find((e) => e.closest("[hidden]") === null);
    const field = keys.map((key) => shown(document.getElementsByName(key))).find((e) => e);
    const button = shown(document.querySelectorAll("button.suggested"));
    for (const at of [field, button])
      for (let fold = at?.closest("details"); fold; fold = fold.parentElement.closest("details")) fold.open = true;
    (field ?? button)?.scrollIntoView({ block: "center" });
  }, 50);
};

export const toTop = (was) => (is) => () => {
  scrollTo(0, 0);
  if (was === is) return;
  const seen = (all) => [...document.querySelectorAll(all)].find((e) => e.getClientRects().length > 0);
  if (was.startsWith(is === "" ? "" : is + "/")) {
    // as far back as the line that leads there
    const line = [...document.querySelectorAll(".lines > button")]
      .find((b) => b.getClientRects().length > 0 && b.dataset.opens !== is && (was === b.dataset.opens || was.startsWith(b.dataset.opens + "/")));
    if (line) line.focus();
    return;
  }
  const screen = seen(`[data-thing="${CSS.escape(is)}"]`);
  const title = screen?.querySelector("h2, strong");
  if (title) {
    title.tabIndex = -1;
    title.focus({ preventScroll: true });
  }
};

// Not when it is the browser that goes back to a screen: that is no link. The
// owner's page has shown none, and is left for one by opening the page anew.
export const onAddress = (act) => () => addEventListener("hashchange", () => {
  if (ofScreen() !== null && entry !== undefined) return;
  act();
});
// It is opened now: until then its address is left as it is, to be read.
export const opening = () => { linked = true; };

export const toSection = (section) => () => {
  const pages = document.querySelector(".manual");
  const there = section && pages?.querySelector("#" + CSS.escape(section));
  if (there) there.scrollIntoView();
  else scrollTo(0, 0);
  const title = there || pages?.querySelector("h1");
  if (title) {
    title.tabIndex = -1;
    title.focus({ preventScroll: true });
  }
};
export const helpTarget = (event) => () => {
  const link = event.target.closest?.("a[data-help]");
  if (!link || event.ctrlKey || event.metaKey || event.shiftKey) return "";
  event.preventDefault();
  return link.dataset.help;
};
export const helpAsked = () => (/^#help=([\w/-]+(?::[\w-]+)?)$/.exec(location.hash)?.[1] ?? "").replace(":", "#");
