// A name in a link is shown to a person: one line, short, with nothing that
// hides letters or turns them round. Groups have longer names than people, and
// one that had to be cut says so.
const longest = { person: 40, group: 80 };
const tidy = (name, whose = "person") => {
  const letters = Array.from(
    name
      .replace(/[\p{Cc}\p{Cs}\u061C\u200E\u200F\u2028-\u202E\u2066-\u2069]/gu, " ")
      .replace(/\s+/g, " ")
      .trim(),
  );
  const most = longest[whose];
  return letters.length <= most ? letters.join("") : letters.slice(0, most - 1).join("").trim() + "…";
};

// What says more than the group closes with a mark: a link without it was cut
const written = ([group, ...more]) => {
  const said = more.filter(([, value]) => value !== "");
  return [group, ...said, ...(said.length ? [["end", "1"]] : [])]
    .map(([key, value]) => key + "=" + encodeURIComponent(value))
    .join("&");
};

export const invitationImpl = (page) => (group) => (name) => (by) => (from) =>
  page + "#" + written([["group", group], ["name", tidy(name, "group")], ["by", tidy(by)], ["from", from]]);

export const askingImpl = (page) => (group) => (request) => (who) =>
  page + "#" + written([["group", group], ["request", request], ["who", tidy(who)]]);

// The group comes first: a link cut short loses what follows it
const known = ["group", "name", "by", "from", "request", "who", "end"];

// What is open in the group is no more than that: cut, also in the middle of
// its key, less of it is opened
const ofView = (key) => key !== "" && "view".startsWith(key);

// The link a moved group leaves behind says so with this: it names the group
// and nobody, and cut short it still opens the group
const ofMove = (key) => key !== "" && "moved".startsWith(key);

// A group, and a member of one, is named by a digest, 44 letters
const identifier = /^[A-Za-z0-9_-]{44}$/;

const marker = "reactivegas-request:";

// Whether this is all of a request to this group: the rules decide what it is
// worth, this only that nothing of it is missing.
const whole = (request, group) => {
  const coded = request.startsWith(marker) ? request.slice(marker.length) : "";
  if (!/^[A-Za-z0-9_-]+$/.test(coded)) return false;
  try {
    const bytes = Uint8Array.from(atob(coded.replace(/-/g, "+").replace(/_/g, "/")), (c) => c.charCodeAt(0));
    const value = JSON.parse(new TextDecoder("utf-8", { fatal: true }).decode(bytes));
    return value.group === group && typeof value.event === "object" && value.event !== null;
  } catch {
    return false;
  }
};

export const readImpl = (nothing) => (invited) => (asks) => (fragment) => {
  const parts = new URLSearchParams(fragment.replace(/^#/, ""));
  const group = parts.get("group") ?? "";
  const others = [...parts.keys()].filter((key) => key !== "group" && !ofView(key) && !ofMove(key));
  if (!identifier.test(group) || others.some((key) => !known.includes(key))) return nothing;
  if (others.length > 0 && parts.get("end") !== "1") return nothing;
  const name = (key, whose) => {
    const value = parts.get(key) ?? "";
    return value.includes("\uFFFD") ? "" : tidy(value, whose);
  };
  const from = parts.get("from") ?? "";
  if (!parts.has("request")) return invited(group)(name("name", "group"))(name("by"))(identifier.test(from) ? from : "");
  const request = parts.get("request");
  return whole(request, group) ? asks(group)(request)(name("who")) : nothing;
};

// -- Short links ------------------------------------------------------------
// What a link says is left on the server locked, and the link is a code of
// sixteen letters, which gives the place and the key (Reactivegas.Short). The
// server never sees the code: it can neither read what it keeps nor change it.
const letters = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";
const code = new RegExp("^#?[" + letters + "]{16}$");
export const isShort = (fragment) => code.test(fragment);

const newCode = () => {
  let made = "";
  // those past the last whole run of the letters are thrown away, or some
  // letters would come more often
  while (made.length < 16)
    for (const n of crypto.getRandomValues(new Uint8Array(32)))
      if (n < 232 && made.length < 16) made += letters[n % 58];
  return made;
};

const digest = async (what, of) =>
  new Uint8Array(await crypto.subtle.digest("SHA-256", new TextEncoder().encode("reactivegas link " + what + " " + of)));
const placeOf = async (of) => Array.from(await digest("place", of), (b) => b.toString(16).padStart(2, "0")).join("");
const keyOf = async (of) => crypto.subtle.importKey("raw", await digest("key", of), "AES-GCM", false, ["encrypt", "decrypt"]);

const toText = (bytes) => btoa(String.fromCharCode(...bytes)).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
const toBytes = (text) => Uint8Array.from(atob(text.replace(/-/g, "+").replace(/_/g, "/")), (c) => c.charCodeAt(0));

const shorten = async (url) => {
  const [page, said] = url.split("#");
  const made = newCode(), nonce = crypto.getRandomValues(new Uint8Array(12));
  const locked = await crypto.subtle.encrypt({ name: "AES-GCM", iv: nonce }, await keyOf(made), new TextEncoder().encode(said));
  const answer = await fetch("links", {
    method: "POST",
    headers: { "Content-Type": "application/json" },
    body: JSON.stringify({ place: await placeOf(made), content: toText(new Uint8Array([...nonce, ...new Uint8Array(locked)])) }),
    signal: AbortSignal.timeout(3000),
  });
  if (!answer.ok || (await answer.json()).kept !== true) throw new Error("not kept");
  return page + "#" + made;
};

// The same link pressed again is the same short one
const made = new Map();

// A browser gives its share menu only soon after a press: where the server does
// not answer at once, or keeps none of these, the link goes as it is.
export const shortenImpl = (url) => (done) => () => {
  if (!made.has(url)) made.set(url, shorten(url));
  made.get(url).then(
    (short) => done(short)(),
    () => {
      made.delete(url);
      done(url)();
    },
  );
};

// What a short link stands for. Nothing if the server did not answer; empty for
// what nobody knows, or does not open.
const saidBy = async (short) => {
  const place = await placeOf(short);
  // on a bad line one question is easily lost: it is asked again twice
  const ask = (more) =>
    fetch("links/" + place, { signal: AbortSignal.timeout(15000) }).catch(async () => {
      if (more === 0) return null;
      await new Promise((go) => setTimeout(go, 700));
      return ask(more - 1);
    });
  const answer = await ask(2);
  if (answer === null) return null;
  if (answer.status >= 500 || answer.status === 429) return null;
  try {
    const bytes = toBytes((await answer.json()).content);
    const said = await crypto.subtle.decrypt({ name: "AES-GCM", iv: bytes.slice(0, 12) }, await keyOf(short), bytes.slice(12));
    const fragment = new TextDecoder("utf-8", { fatal: true }).decode(said);
    // passed on from here, it is the same short link
    const page = location.href.split("#")[0];
    made.set(page + "#" + fragment, Promise.resolve(page + "#" + short));
    return fragment.startsWith("group=") ? fragment : "";
  } catch {
    // nothing is there, or it was not locked by who made this link
    return "";
  }
};

// Put in the address what a short link stands for, as if it had been written
// there. False if the server did not answer: the address is left as it was, and
// so is that of a link not whole.
const open = async () => {
  const short = location.hash.slice(1);
  if (!isShort(short)) return true;
  const said = await saidBy(short);
  if (said && location.hash.slice(1) === short) history.replaceState(history.state, "", "#" + said);
  return said !== null;
};
// Whether the address is a short link, still to be opened
export const shortHere = () => isShort(location.hash);
export const openShortImpl = (done) => () => void open().then((heard) => done(heard)());

// What a link somebody pasted says, with whatever they pasted around it
const pasted = async (text) => {
  const link = /#([^\s<>"]+)/.exec(text);
  // its last part alone is as good
  if (!link) return isShort(text) ? saidBy(text) : undefined;
  const fragment = link[1].replace(/[.,;:!?)\]]+$/, "");
  return isShort(fragment) ? saidBy(fragment) : fragment;
};
export const pastedImpl = (text) => (none) => (unheard) => (said) => (done) => () =>
  void pasted(text).then((is) => done(is === undefined ? none : is === null ? unheard : said("#" + is))());

export const takeImpl = (read) => () => {
  const link = read(location.hash);
  const parts = new URLSearchParams(location.hash.slice(1));
  if ([...parts.keys()].some((key) => key !== "group" && key !== "view")) {
    const group = parts.get("group") ?? "";
    history.replaceState(null, "", group === "" ? location.pathname : "#group=" + encodeURIComponent(group));
  }
  return link;
};

export const shareImpl = (text) => (url) => (menu) => (closed) => (copied) => (select) => (done) => () => {
  const onClipboard = () => {
    if (!navigator.clipboard) return done(select)();
    navigator.clipboard.writeText(url).then(() => done(copied)(), () => done(select)());
  };
  const data = { text, url };
  if (!navigator.share || (navigator.canShare && !navigator.canShare(data))) return onClipboard();
  navigator.share(data).then(
    () => done(menu)(),
    // closed by the person: nothing went wrong, and nothing else is to be done
    (error) => (error.name === "AbortError" ? done(closed)() : onClipboard()),
  );
};
