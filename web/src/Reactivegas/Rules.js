// The Haskell rules run in a worker (static/rules.js), one question at a time.
// Chromium has been seen to stop for good, all its threads asleep, just after
// the program ran: in the page that froze the whole page. Here it stops the
// worker alone. One that is ready and does not take a question within PATIENCE
// is thrown away, and the question, which changes nothing, is put to another;
// each time with twice the patience, in case the computer is only slow. One that
// took a question is waited for without limit, as nobody can tell a stopped
// program from a long thought: there the page says that it is working, and
// loading it again starts anew.
const PATIENCE = 5000, TRIES = 4;
const waiting = [];
let worker = null, ready = false, asked = null, timer;

const drop = () => {
  worker?.terminate();
  worker = null;
  ready = false;
};

const done = (how, what) => {
  clearTimeout(timer);
  const { [how]: tell } = asked;
  asked = null;
  tell(what);
  next();
};

const put = () => {
  worker ??= start();
  // one that is still being fetched takes as long as the network does
  if (!ready) return;
  asked.tries++;
  timer = setTimeout(() => {
    drop();
    if (asked.tries === TRIES) return done("fail", new Error("The rules program does not answer."));
    console.warn("The rules program froze and is started again");
    put();
  }, PATIENCE * 2 ** (asked.tries - 1));
  worker.postMessage(asked.question);
};

const next = () => {
  if (asked || waiting.length === 0) return;
  asked = waiting.shift();
  put();
};

const start = () => {
  // the rules of this page's release: see static/sw.js
  const mine = new Worker("rules.js?release=" + document.querySelector("meta[name=release]").content);
  // what one thrown away still says is not listened to
  mine.onmessage = ({ data }) => {
    if (mine !== worker) return;
    if (data.ready) {
      ready = true;
      if (asked) put();
    } else if (data.taken) clearTimeout(timer);
    else if ("answer" in data) done("tell", data.answer);
    else done("fail", new Error(data.failed));
  };
  mine.onerror = (e) => {
    if (mine !== worker) return;
    drop();
    if (asked) done("fail", new Error(e.message || "The rules program could not be fetched."));
  };
  return mine;
};

export const askImpl = (question) => (fail) => (tell) => () => {
  waiting.push({ question, tries: 0, fail: (e) => fail(e)(), tell: (a) => tell(a)() });
  next();
};

export const randomHex = () =>
  Array.from(crypto.getRandomValues(new Uint8Array(32)), (b) =>
    b.toString(16).padStart(2, "0")).join("");
