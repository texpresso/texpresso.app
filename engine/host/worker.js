// ---------------------------------------------------------------
// worker.js – **module worker** (loaded with `type: "module"`)
// ---------------------------------------------------------------
//
// The engine runs synchronously but needs files that only the main thread
// can provide. Two backends bridge that gap:
//
// - "jspi": the engine is linked with JSPI (dxetex-bin-jspi.js). Host
//   functions return Promises, the wasm stack is suspended while they are
//   pending, and the worker event loop keeps running, so requests and replies
//   are ordinary messages.
// - "atomics": the engine blocks in Atomics.wait until the main thread writes
//   the reply into a SharedArrayBuffer. Requires cross-origin isolation
//   (COOP/COEP headers).
//
// The backend can be forced with `worker.js?backend=jspi|atomics`.

function pickBackend() {
    const forced = new URLSearchParams(self.location.search).get('backend');
    if (forced) return forced;
    if (typeof WebAssembly.Suspending === 'function') return 'jspi';
    if (self.crossOriginIsolated) return 'atomics';
    throw new Error('Neither JSPI nor SharedArrayBuffer (cross-origin isolation) is available');
}

// -----------------------------------------------------------------
// Atomics backend
//
// ctrl[0] is the handshake flag: the worker resets it to 0 before posting a
// request and waits until the main thread sets it to 1. Waiting on the value
// (rather than on a notification) makes it safe for the reply to arrive
// before Atomics.wait is reached.
// ctrl[1], ctrl[2] carry the result.

function atomicsHost(M) {
    const ctrl = new Int32Array(new SharedArrayBuffer(3 * 4));
    let transfer = new SharedArrayBuffer(0);
    let lastSize = 0;

    function call(msg) {
        Atomics.store(ctrl, 0, 0);
        postMessage({ ...msg, ctrl: ctrl.buffer });
        while (Atomics.load(ctrl, 0) === 0)
            Atomics.wait(ctrl, 0, 0);
    }

    return {
        lookup(path, exts) {
            call({ cmd: 'stat', path, exts });
            lastSize = ctrl[2];
            return ctrl[1];
        },
        lookupSize() {
            return lastSize;
        },
        fetch(path, exts, index, ptr, size) {
            if (transfer.byteLength < size)
                transfer = new SharedArrayBuffer(size);
            call({ cmd: 'fetch', path, exts, index, buffer: transfer, size });
            M.HEAPU8.set(new Uint8Array(transfer, 0, size), ptr);
            return ctrl[1];
        },
    };
}

// -----------------------------------------------------------------
// JSPI backend

const pending = new Map(); // request id → resolve
let nextRequestId = 1;

function request(msg) {
    const id = nextRequestId++;
    return new Promise(resolve => {
        pending.set(id, resolve);
        postMessage({ ...msg, id });
    });
}

function jspiHost(M) {
    let lastSize = 0;
    return {
        async lookup(path, exts) {
            const result = await request({ cmd: 'stat', path, exts });
            if (!result) return -1;
            lastSize = result[1];
            return result[0];
        },
        lookupSize() {
            return lastSize;
        },
        async fetch(path, exts, index, ptr, size) {
            const data = await request({ cmd: 'fetch', path, exts, index, size });
            if (!data) return 0;
            // Read HEAPU8 only now: memory may have grown since the call.
            M.HEAPU8.set(data.subarray(0, size), ptr);
            return 1;
        },
    };
}

// -----------------------------------------------------------------
// Initialise the WASM module (factory returns a Promise)

const backend = pickBackend();
console.log(`🟢 Worker: using ${backend} backend`);

let format = fetch("txetex.fmt").then(response =>
    response.arrayBuffer().then(buffer =>
        new Uint8Array(buffer)
    ));

let wasm = import(backend === 'jspi' ? './dxetex-bin-jspi.js' : './dxetex-bin.js')
    .then(({ default: Module }) => Module())
    .then(Module => {
        Module.host = backend === 'jspi' ? jspiHost(Module) : atomicsHost(Module);
        console.log('🟢 Worker: WASM runtime ready');

        // Tell the main thread we are ready
        postMessage({ cmd: 'ready', backend });
        return Module;
    }).catch(err => {
        console.error('❌ Worker: WASM init failed', err);
        postMessage({ cmd: 'error', message: err.message });
    });

// -----------------------------------------------------------------
// Running the engine

// With JSPI the event loop keeps running while the engine is suspended, so a
// second 'start' could re-enter it.
let running = false;

async function start(Module, fmt, name) {
    const fmt_ptr = Module._alloc_buffer(fmt.length);
    if (fmt_ptr === 0) {
        throw new Error("Failed to allocate buffer for format.");
    }

    Module.HEAPU8.set(fmt, fmt_ptr);

    const name_bytes = new TextEncoder().encode(name);
    const name_len = name_bytes.length;
    const name_ptr = Module._alloc_buffer(name_len + 1);

    if (name_ptr === 0) {
        throw new Error("Failed to allocate buffer for job name.");
    }

    Module.HEAPU8.set(name_bytes, name_ptr);
    Module.HEAPU8[name_ptr + name_len] = 0; // Null terminator

    const time = Math.floor(Date.now() / 1000);
    console.log(`Current Unix Timestamp (time_t): ${time}`);

    // Returns a Promise with JSPI, a plain value otherwise.
    const success = await Module._tex_start(fmt_ptr, fmt.length, name_ptr, time);
    console.log(`Start function returned: ${success}`);
    return success;
}

// -----------------------------------------------------------------
// Message handling from the UI thread
self.onmessage = e => {
    const data = e.data;
    if (!data) return;

    switch (data.cmd) {
        case 'start':
            if (running) {
                postMessage({ cmd: 'error', id: data.id, message: 'Engine is already running' });
                return;
            }
            running = true;
            Promise.all([wasm, format])
                .then(([Module, fmt]) => start(Module, fmt, data.name))
                .then(success => postMessage({ cmd: 'result', id: data.id, success }))
                .catch(err => postMessage({ cmd: 'error', id: data.id, message: err.message }))
                .finally(() => { running = false; });
            break;

        case 'reply': {
            const resolve = pending.get(data.id);
            if (resolve) {
                pending.delete(data.id);
                resolve(data.result);
            }
            break;
        }

        default:
            console.warn('Worker: unknown command', data);
    }
};
