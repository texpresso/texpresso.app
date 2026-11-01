// ---------------------------------------------------------------
// worker.js – **module worker** (loaded with `type: "module"`)
// ---------------------------------------------------------------
//
// File lookups are resolved here, without involving the main thread:
// 1. user files, pushed by the driver with 'files' messages;
// 2. the bundle (files listed in bundle.lst, fetched from bundle/).
//
// The engine runs synchronously, so bundle fetches need one of:
// - "jspi": the engine is linked with JSPI (dxetex-bin-jspi.js). Lookups
//   return Promises and the wasm stack is suspended while they are pending.
// - "sync": the plain build, fetching with synchronous XHR (allowed in
//   workers). Works everywhere, but blocks the worker during fetches.
//
// The backend can be forced with `worker.js?backend=jspi|sync`.

function pickBackend() {
    const forced = new URLSearchParams(self.location.search).get('backend');
    if (forced) return forced;
    return typeof WebAssembly.Suspending === 'function' ? 'jspi' : 'sync';
}

// -----------------------------------------------------------------
// File sources

// User files: path → Uint8Array. Updated between runs only, so that a run
// sees a consistent snapshot (with JSPI, messages arrive during a run).
const userFiles = new Map();

function updateFiles({ put = {}, remove = [] }) {
    const encoder = new TextEncoder();
    for (const [path, contents] of Object.entries(put))
        userFiles.set(path, typeof contents === 'string' ? encoder.encode(contents) : contents);
    for (const path of remove)
        userFiles.delete(path);
}

const BUNDLE_URL = 'bundle/';

let bundleSet = fetch('bundle.lst')
    .then(resp => {
        if (!resp.ok) throw new Error(`bundle.lst: HTTP error ${resp.status}`);
        return resp.text();
    })
    .then(text => new Set(text.split('\n')));

function fetchBundleFileSync(name) {
    const xhr = new XMLHttpRequest();
    xhr.open('GET', BUNDLE_URL + name, false);
    xhr.responseType = 'arraybuffer';
    try {
        xhr.send();
    } catch (err) {
        console.warn(`Bundle fetch failed for "${name}":`, err.message);
        return null;
    }
    return xhr.status === 200 ? new Uint8Array(xhr.response) : null;
}

async function fetchBundleFileAsync(name) {
    try {
        const resp = await fetch(BUNDLE_URL + name);
        return resp.ok ? new Uint8Array(await resp.arrayBuffer()) : null;
    } catch (err) {
        console.warn(`Bundle fetch failed for "${name}":`, err.message);
        return null;
    }
}

// -----------------------------------------------------------------
// Host interface used by the engine (see fs_lookup/fs_fetch in dmain.c)
//
// lookup returns the index of the first matching candidate, user files
// first ([0, n)), then bundle ([n, 2n)), or -1. The contents are kept until
// the engine fetches them, so each bundle file is downloaded once.

function getCandidates(path, exts) {
    return [path, ...exts.map(ext => path + ext)];
}

function makeHost(M, set, fetchBundleFile) {
    let found = null;

    function tryBundle(candidates, i) {
        while (i < candidates.length && !set.has(candidates[i]))
            i++;
        if (i === candidates.length)
            return -1;
        const onData = data => {
            if (!data) return tryBundle(candidates, i + 1);
            found = data;
            return candidates.length + i;
        };
        // A Promise with JSPI, the contents otherwise.
        const data = fetchBundleFile(candidates[i]);
        return data instanceof Promise ? data.then(onData) : onData(data);
    }

    return {
        lookup(path, exts) {
            found = null;
            const candidates = getCandidates(path, exts);
            for (let i = 0; i < candidates.length; i++) {
                const data = userFiles.get(candidates[i]);
                if (data) {
                    found = data;
                    return i;
                }
            }
            return tryBundle(candidates, 0);
        },
        lookupSize() {
            return found ? found.byteLength : 0;
        },
        fetch(path, exts, index, ptr, size) {
            // The engine always fetches the file it just looked up.
            if (!found) return 0;
            M.HEAPU8.set(found.subarray(0, size), ptr);
            found = null;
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

// tex_start can only run once per instance, so each run gets a fresh one.
// The compiled module is shared: only instantiation is repeated.
const build = backend === 'jspi' ? 'dxetex-bin-jspi' : 'dxetex-bin';

let wasm = Promise.all([
    import(`./${build}.js`),
    WebAssembly.compileStreaming(fetch(`${build}.wasm`)),
    bundleSet,
]).then(([{ default: factory }, compiled, set]) => {
    const fetchBundleFile = backend === 'jspi' ? fetchBundleFileAsync : fetchBundleFileSync;
    const instantiate = () => factory({
        instantiateWasm(imports, receive) {
            WebAssembly.instantiate(compiled, imports).then(receive);
            return {};
        },
    }).then(Module => {
        Module.host = makeHost(Module, set, fetchBundleFile);
        return Module;
    });
    console.log('🟢 Worker: WASM runtime ready');

    // Tell the main thread we are ready
    postMessage({ cmd: 'ready', backend });
    return instantiate;
}).catch(err => {
    console.error('❌ Worker: WASM init failed', err);
    postMessage({ cmd: 'error', message: err.message });
});

// -----------------------------------------------------------------
// Running the engine

// With JSPI the event loop keeps running while the engine is suspended, so
// a second 'start' could re-enter it, and file updates must be deferred.
let running = false;
const deferredUpdates = [];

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
    // A fatal TeX error aborts the instance after setting Module.fatalError
    // (see tt_abort in dmain.c): the run is over, but it failed.
    let success, fatal = null;
    try {
        success = await Module._tex_start(fmt_ptr, fmt.length, name_ptr, time);
    } catch (err) {
        if (!Module.fatalError) throw err;
        success = 0;
        fatal = Module.fatalError;
    }
    console.log(`Start function returned: ${success}${fatal ? ` (fatal: ${fatal})` : ''}`);
    return { success, fatal };
}

// -----------------------------------------------------------------
// Message handling from the UI thread
//
// - { cmd: 'files', put: { path: string | Uint8Array }, remove: [path] }
// - { cmd: 'start', id, name }

self.onmessage = e => {
    const data = e.data;
    if (!data) return;

    switch (data.cmd) {
        case 'files':
            if (running)
                deferredUpdates.push(data);
            else
                updateFiles(data);
            break;

        case 'start':
            if (running) {
                postMessage({ cmd: 'error', id: data.id, message: 'Engine is already running' });
                return;
            }
            running = true;
            Promise.all([wasm, format])
                .then(async ([instantiate, fmt]) => start(await instantiate(), fmt, data.name))
                .then(({ success, fatal }) => postMessage({ cmd: 'result', id: data.id, success, fatal }))
                .catch(err => postMessage({ cmd: 'error', id: data.id, message: err.message }))
                .finally(() => {
                    running = false;
                    deferredUpdates.splice(0).forEach(updateFiles);
                });
            break;

        default:
            console.warn('Worker: unknown command', data);
    }
};
