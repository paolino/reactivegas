export const fetchImpl = (method) => (url) => (body) => (fail) => (done) => () => {
  fetch(url, {
    method,
    headers: { "Content-Type": "application/json" },
    body: body === "" ? undefined : body,
  }).then(async (r) => {
    const text = await r.text();
    done({ status: r.status, body: text })();
  }).catch((e) => fail(e)());
};

export const loadImpl = (key) => () => localStorage.getItem(key) ?? "";

export const save = (key) => (value) => () => localStorage.setItem(key, value);

// Each key has an entry of its own, which is only ever added: two tabs at
// once cannot undo each other.
const entry = (identity) => `key:${identity}:`;

export const addKey = (identity) => (key) => () =>
  localStorage.setItem(entry(identity) + key, "");

export const keysOf = (identity) => () =>
  Object.keys(localStorage)
    .filter((name) => name.startsWith(entry(identity)))
    .map((name) => name.slice(entry(identity).length));

export const now = () => Math.floor(Date.now() / 1000);

export const addressGroup = () =>
  new URLSearchParams(location.hash.slice(1)).get("group") ?? "";

export const setAddressGroup = (group) => () => {
  history.replaceState(null, "", group === "" ? location.pathname : "#group=" + group);
};

export const pageAddress = () => location.href;

// The clipboard is there only over https and on the same computer, and may
// refuse: say whether the text is on it.
export const copyImpl = (text) => (done) => () => {
  if (!navigator.clipboard) return done(false)();
  navigator.clipboard.writeText(text).then(() => done(true)(), () => done(false)());
};

export const mailto = (to) => (subject) => (body) =>
  `mailto:${encodeURIComponent(to).replace("%40", "@")}?subject=${encodeURIComponent(subject)}&body=${encodeURIComponent(body.replace(/\n/g, "\r\n"))}`;
