// Runs the Haskell rules (rules.wasm) beside the page, in a worker: one question
// on standard input, one answer on standard output. The program is compiled once
// and started anew for every question, so nothing is remembered between two
// questions.
let compiled = null;

// A page that was open while its server went to another release asks for rules
// that are not there any more: these do not answer it, as they could call its
// group false. It says that it could not work it out, and to load it again
if (new URLSearchParams(self.location.search).get("release") !== "unreleased")
  throw new Error("These rules are of another release than the page.");

const load = () => {
  // what could not be fetched is fetched again at the next question
  compiled ??= WebAssembly.compileStreaming(fetch("rules.wasm" + self.location.search)).catch((e) => {
    compiled = null;
    throw e;
  });
  return compiled;
};

class Exit extends Error {
  constructor(code) {
    super("exit " + code);
    this.code = code;
  }
}

const once = async (question) => {
  const module = await load();
  const input = new TextEncoder().encode(question);
  let read = 0;
  const output = [];
  const errors = [];
  let memory;
  const view = () => new DataView(memory.buffer);
  const bytes = (at, size) => new Uint8Array(memory.buffer, at, size);
  const buffers = (at, count) =>
    Array.from({ length: count }, (_, i) =>
      bytes(view().getUint32(at + 8 * i, true), view().getUint32(at + 8 * i + 4, true)));
  const OK = 0, BAD_FILE = 8, NOT_SUPPORTED = 52;
  const offered = {
    args_sizes_get: (count, size) => {
      view().setUint32(count, 0, true);
      view().setUint32(size, 0, true);
      return OK;
    },
    args_get: () => OK,
    environ_sizes_get: (count, size) => {
      view().setUint32(count, 0, true);
      view().setUint32(size, 0, true);
      return OK;
    },
    environ_get: () => OK,
    clock_time_get: (_id, _precision, at) => {
      view().setBigUint64(at, BigInt(Date.now()) * 1000000n, true);
      return OK;
    },
    random_get: (at, size) => {
      crypto.getRandomValues(bytes(at, size));
      return OK;
    },
    fd_read: (fd, at, count, done) => {
      if (fd !== 0) return BAD_FILE;
      let n = 0;
      for (const target of buffers(at, count)) {
        const part = input.subarray(read, read + target.length);
        target.set(part);
        read += part.length;
        n += part.length;
      }
      view().setUint32(done, n, true);
      return OK;
    },
    fd_write: (fd, at, count, done) => {
      if (fd !== 1 && fd !== 2) return BAD_FILE;
      let n = 0;
      for (const source of buffers(at, count)) {
        (fd === 1 ? output : errors).push(source.slice());
        n += source.length;
      }
      view().setUint32(done, n, true);
      return OK;
    },
    fd_fdstat_get: (fd, at) => {
      if (fd > 2) return BAD_FILE;
      bytes(at, 24).fill(0);
      view().setUint8(at, 2); // a character device
      return OK;
    },
    fd_fdstat_set_flags: () => OK,
    fd_close: () => OK,
    fd_prestat_get: () => BAD_FILE,
    poll_oneoff: () => NOT_SUPPORTED,
    sched_yield: () => OK,
    proc_exit: (code) => {
      throw new Exit(code);
    },
  };
  const imports = {};
  for (const { module: from, name } of WebAssembly.Module.imports(module)) {
    imports[from] ??= {};
    imports[from][name] = offered[name] ?? (() => NOT_SUPPORTED);
  }
  const instance = await WebAssembly.instantiate(module, imports);
  memory = instance.exports.memory;
  // put together and decoded here: WebKit now and then fails to read back a Blob
  const text = (parts) => {
    const whole = new Uint8Array(parts.reduce((size, part) => size + part.length, 0));
    let at = 0;
    for (const part of parts) {
      whole.set(part, at);
      at += part.length;
    }
    return new TextDecoder().decode(whole);
  };
  try {
    instance.exports._start();
  } catch (e) {
    if (!(e instanceof Exit) || e.code !== 0)
      throw Object.assign(new Error(text(errors) || String(e)), {
        crashed: e instanceof WebAssembly.RuntimeError,
      });
  }
  return text(output);
};

// A question changes nothing, so a copy of the program that crashed is thrown
// away and the question asked once more. WebKit has been seen to stop one with
// an access out of bounds that the same question does not bring back.
const run = async (question) => {
  try {
    return await once(question);
  } catch (e) {
    if (!e.crashed) throw e;
    console.warn("The rules program crashed and is asked again: " + e.message);
    return once(question);
  }
};

onmessage = ({ data: question }) => {
  // said at once: a worker that does not say it is taken for frozen
  postMessage({ taken: true });
  run(question).then((answer) => postMessage({ answer }), (e) => postMessage({ failed: e.message }));
};
postMessage({ ready: true });
