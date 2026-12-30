// The browser can be told something with the page closed: see sw.js, which
// shows it, and Reactivegas.Alerts of the server, which sends it.

// What is said of each group, where sw.js reads it: nothing of it is sent
const SAID = "alerts", AT = "alerts/said";

const worker = () =>
  Promise.race([
    navigator.serviceWorker.ready,
    new Promise((_, fail) => setTimeout(() => fail(new Error("no worker")), 8000)),
  ]);

const able = () => window.isSecureContext && "serviceWorker" in navigator && "PushManager" in window && "Notification" in window;
// an iPhone, or an iPad, which says it is a Mac: there a page has to be among
// the apps before it can tell anything
const apple = () => /iPhone|iPad|iPod/.test(navigator.userAgent) || (navigator.platform === "MacIntel" && navigator.maxTouchPoints > 1);
const installed = () => matchMedia("(display-mode: standalone)").matches || navigator.standalone === true;

const standing = async () => {
  if (!able()) return apple() && !installed() ? "install" : "unable";
  if (Notification.permission === "denied") return "denied";
  if (Notification.permission !== "granted") return "off";
  return (await (await worker()).pushManager.getSubscription()) ? "on" : "off";
};

const told = (promise) => (fail) => (done) => () => promise().then((r) => done(r)(), (e) => fail(e)());

export const standingImpl = told(() => standing().catch(() => "unable"));

// It is asked right after the press, or the browser does not ask at all
export const permitImpl = told(async () => (able() ? await Notification.requestPermission() : "denied"));

const bytes = (text) => Uint8Array.from(atob(text.replace(/-/g, "+").replace(/_/g, "/")), (c) => c.charCodeAt(0));
const letters = (buffer) =>
  btoa(String.fromCharCode(...new Uint8Array(buffer))).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");

// Where this browser is reached by the server with this key
export const hereImpl = (key) =>
  told(async () => {
    const { pushManager } = await worker();
    const wanted = bytes(key);
    let at = await pushManager.getSubscription();
    if (at?.options.applicationServerKey && letters(at.options.applicationServerKey) !== letters(wanted)) {
      await at.unsubscribe();
      at = null;
    }
    at = at ?? (await pushManager.subscribe({ userVisibleOnly: true, applicationServerKey: wanted }));
    return { endpoint: at.endpoint, key: letters(at.getKey("p256dh")), auth: letters(at.getKey("auth")) };
  });

export const offImpl = told(async () => {
  await (await (await worker()).pushManager.getSubscription())?.unsubscribe();
  return "off";
});

export const remember = (said) => () => {
  if (!("caches" in window)) return;
  caches
    .open(SAID)
    .then((shelf) => shelf.put(new URL(AT, document.baseURI).href.replace(/#.*/, ""), new Response(JSON.stringify(said))))
    .catch(() => {});
};
