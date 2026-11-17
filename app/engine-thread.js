// The engine's thread without JSPI: a worker of the engine's worker
// (ocaml/src/ffi/web/engine_thread.ml, the other side), where an instance
// of the engine runs synchronously and blocks in its imports.
//
// The engine is the build with JSPI, its wasm unchanged: here Suspending
// and promising are the identity, so its imports answer now and its
// exports return their value. An import asks the worker with a message
// ({t: 'request'}), then waits on the shared memory for the answer; while
// it waits, it does what the worker asks there (calls of the exports,
// reads and writes of the memory: what the worker does of an instance
// suspended by JSPI). Between runs, it waits there too.
//
// The shared memory (Int32 words, then two areas of CAP bytes: the
// worker's command, then the answer of this thread):
//   CMD   the number of the command, increased by the worker
//   DONE  that of the last one done, increased here
//   ATTN  1 when the worker waits for a command to be done: the next poll
//         stops for it
//   KIND  the command: CALL {f, a} (a function of the Module), WRITE {p}
//         and bytes, READ {p, n}, ANSWER {v} or {e} (to the import
//         waiting), START {f, a} (an export that runs: its result in a
//         message, {t: 'result', v} or {t: 'error'}), INSTANTIATE (a new
//         instance: {t: 'instantiated', names})
//   JLEN, BLEN  the lengths of its JSON and of its bytes, in the first area
//   RJLEN, RBLEN  those of the answer, in the second

const CMD = 0, DONE = 1, ATTN = 2, KIND = 3, JLEN = 4, BLEN = 5, RJLEN = 6, RBLEN = 7, HEADER = 64;
const CALL = 1, WRITE = 2, READ = 3, ANSWER = 4, START = 5, INSTANTIATE = 6;
// (as a poll of the worker yields, see yield_ms in worker.ml; enum
// poll_reason in rmain.c)
const YIELD_MS = 4, POLL_EXPANSION = 1;

WebAssembly.Suspending = function (f) { return f; };
WebAssembly.promising = f => f;

let i32, u8, cap, factory, compiled, M = null, seen = 0, lastPark = 0;
const encoder = new TextEncoder(), decoder = new TextDecoder();

// The next command: [kind, json, bytes] (bytes: a view of the shared
// memory, valid until done)
function next() {
  for (;;) {
    const n = Atomics.load(i32, CMD);
    if (n !== seen) { seen = n; break; }
    Atomics.wait(i32, CMD, n);
  }
  const jl = i32[JLEN], bl = i32[BLEN];
  const json = jl ? JSON.parse(decoder.decode(u8.slice(HEADER, HEADER + jl))) : null;
  return [i32[KIND], json, u8.subarray(HEADER + jl, HEADER + jl + bl)];
}

// The command done, with its answer
function done(value, bytes) {
  const at = HEADER + cap;
  const json = encoder.encode(JSON.stringify(value === undefined ? null : value));
  u8.set(json, at);
  i32[RJLEN] = json.length;
  if (bytes) u8.set(bytes, at + json.length);
  i32[RBLEN] = bytes ? bytes.length : 0;
  Atomics.store(i32, DONE, seen);
  Atomics.notify(i32, DONE);
}

const message = e => e && e.message !== undefined ? String(e.message) : String(e);

// Commands until the answer of an import (returned), or INSTANTIATE
// (between runs only: returns undefined)
function serve(waiting) {
  for (;;) {
    const [kind, json, bytes] = next();
    switch (kind) {
    case CALL: {
      let r;
      try {
        const v = json.f === 'heapLength' ? M.HEAPU8.length : M[json.f](...json.a);
        if (json.f === '_tex_set_version') M.session.given = json.a[0];
        r = { v };
      } catch (e) { r = { e: message(e) }; }
      done(r);
      break;
    }
    case WRITE: M.HEAPU8.set(bytes, json.p >>> 0); done({}); break;
    case READ: {
      const p = json.p >>> 0;
      done({}, M.HEAPU8.subarray(p, p + json.n));
      break;
    }
    case ANSWER:
      done({});
      if (!waiting) throw new Error('engine thread: an answer without a request');
      if (json.e !== undefined) throw new Error(json.e);
      return json.v;
    case START:
      done({});
      if (waiting) throw new Error('engine thread: a start while waiting');
      start(json.f, json.a);
      break;
    case INSTANTIATE:
      done({});
      if (waiting) throw new Error('engine thread: an instance while waiting');
      return undefined;
    default: throw new Error('engine thread: unknown command ' + kind);
    }
  }
}

function start(f, a) {
  try {
    postMessage({ t: 'result', v: M[f](...a) });
  } catch (e) {
    // (as the worker tells them apart: an unwind of the engine, a trap)
    if (e && e.unwind) postMessage({ t: 'error', unwind: true, reason: e.reason, message: e.message });
    else postMessage({ t: 'error', runtime: e instanceof WebAssembly.RuntimeError, message: message(e),
                       stack: e && e.stack ? String(e.stack) : '' });
  }
}

// An import of the engine: the worker answers
function request(op, args) {
  Atomics.store(i32, ATTN, 0);
  postMessage({ t: 'request', op, args });
  const v = serve(true);
  lastPark = performance.now();
  return v;
}

const host = {
  lookup: (path, exts) => request('lookup', [path, exts]),
  lookupNocase: (path, exts) => request('lookupNocase', [path, exts]),
  lookupSize: () => request('lookupSize', []),
  fetch: (path, exts, index, data, size) => request('fetch', [path, exts, index, data, size]),
  // (as the worker answers a poll of the expansion within YIELD_MS of
  // the last one it saw: go on, unless it waits for a command)
  poll: (reason, cycle) =>
    reason === POLL_EXPANSION && Atomics.load(i32, ATTN) === 0 && performance.now() - lastPark < YIELD_MS
      ? 0 : request('poll', [reason, cycle]),
  minted: (args, text) => request('minted', [args, text]),
  mintedFetch: (data, size) => request('mintedFetch', [data, size]),
};

// (the fatal error of the engine, Module.session.fatal: kept by the worker)
function session() {
  let fatal = null;
  return {
    given: 0,
    get fatal() { return fatal; },
    set fatal(v) { fatal = v; postMessage({ t: 'fatal', v }); },
  };
}

async function instantiate() {
  M = null;
  const m = await factory({
    print: text => postMessage({ t: 'stdout', text: String(text) }),
    printErr: text => postMessage({ t: 'stderr', text: String(text) }),
    instantiateWasm: (imports, receive) => {
      WebAssembly.instantiate(compiled, imports).then(receive);
      return {};
    },
  });
  m.host = host;
  m.session = session();
  m.Unwind = (reason, message) => ({ unwind: true, reason, message });
  M = m;
  // (the functions of the instance, for the worker's calls)
  const names = [];
  for (const k in m) if (typeof m[k] === 'function') names.push(k);
  return names;
}

// { sab, cap, glue (its URL), compiled }: then commands only
onmessage = async e => {
  onmessage = null;
  const d = e.data;
  i32 = new Int32Array(d.sab, 0, HEADER / 4);
  u8 = new Uint8Array(d.sab);
  cap = d.cap;
  compiled = d.compiled;
  try {
    factory = (await import(d.glue)).default;
  } catch (err) {
    postMessage({ t: 'failed', message: message(err) });
    return;
  }
  postMessage({ t: 'ready' });
  for (;;) {
    serve(false);
    try {
      postMessage({ t: 'instantiated', names: await instantiate() });
    } catch (err) {
      postMessage({ t: 'failed', message: message(err) });
    }
  }
};
