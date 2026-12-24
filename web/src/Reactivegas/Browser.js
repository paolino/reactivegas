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

