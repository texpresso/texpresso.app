// ---------------------------------------------------------------
// worker.js – **module worker** (loaded with `type: "module"`)
// ---------------------------------------------------------------
//
// File lookups are resolved here, without involving the main thread:
// 1. user files, pushed by the driver with 'files' messages;
// 2. the bundle of the project (`worker.js?bundle=NAME`, the default
//    otherwise): the files of its list, fetched where config.js says.
//
// The engine runs synchronously, so bundle fetches need one of:
// - "jspi": the engine is linked with JSPI (dxetex-bin-jspi.js). Lookups
//   return Promises and the wasm stack is suspended while they are pending.
// - "sync": the plain build, fetching with synchronous XHR (allowed in
//   workers). Works everywhere, but blocks the worker during fetches.
//
// The backend can be forced with `worker.js?backend=jspi|sync`.
//
// With JSPI, runs are incremental: when the document is finished, the engine
// waits (suspended) for changes to the user files, rolls back to the latest
// snapshot before the first change, and continues from there. File changes
// are also applied while the engine runs: it polls regularly, yielding to the
// event loop. With the sync backend, each run starts from scratch.

import { BUNDLES, DEFAULT_BUNDLE } from './config.js';
import { Prefetcher, RETRY_DELAYS, STARTUP_DELAYS, retryable, fetchRetrying, unhash, forget, retryUrl, loadList, fileUrl as listUrl, parseDeps, preambleFiles } from './ui/prefetch.js';
import { sha256 } from './ui/sha256.js';
import { run as runMinted } from './minted.js';

function pickBackend() {
    const forced = new URLSearchParams(self.location.search).get('backend');
    if (forced) return forced;
    return typeof WebAssembly.Suspending === 'function' ? 'jspi' : 'sync';
}

// -----------------------------------------------------------------
// File sources

// User files: path → Uint8Array, looked up by the engine when it first
// needs them. Changes made during a session are also pushed to the engine.
const userFiles = new Map();
const encoder = new TextEncoder();
const decoder = new TextDecoder();

// The version of the texts in userFiles (of the last 'files' or 'patch')
let filesVersion = 0;

function updateFiles({ put = {}, remove = [] }) {
    for (const [path, contents] of Object.entries(put))
        userFiles.set(path, typeof contents === 'string' ? encoder.encode(contents) : contents);
    for (const path of remove)
        userFiles.delete(path);
}

// Edits of a text file: [from, to, bytes] replacing byte ranges of the
// current contents, in increasing order.
function patchFile(path, edits) {
    const old = userFiles.get(path);
    if (!old) throw new Error(`patch of an unknown file: ${path}`);
    let len = old.length;
    for (const [from, to, text] of edits) len += text.length - (to - from);
    const data = new Uint8Array(len);
    let src = 0, dst = 0;
    for (const [from, to, text] of edits) {
        data.set(old.subarray(src, from), dst);
        dst += from - src;
        data.set(text, dst);
        dst += text.length;
        src = to;
    }
    data.set(old.subarray(src), dst);
    userFiles.set(path, data);
}

const BUNDLE = BUNDLES.get(new URLSearchParams(self.location.search).get('bundle')) ?? BUNDLES.get(DEFAULT_BUNDLE);
// The engine (`worker.js?engine=luatex`: LuaLaTeX, with the format of the
// bundle for it; XeLaTeX otherwise)
const LUATEX = new URLSearchParams(self.location.search).get('engine') === 'luatex' && !!BUNDLE.luatexFormat;
console.log(`🟢 Worker: bundle ${BUNDLE.name}, ${LUATEX ? "LuaLaTeX" : "XeLaTeX"}`);

// name → address of its folder. Files are downloaded once it is known: TeX
// starts after it, prefetching waits for it.
let bundleList = new Map();
let bundleSet = loadList(BUNDLE, STARTUP_DELAYS).then(list => bundleList = list);
const fileUrl = name => listUrl(bundleList, name);

// Bundle files are listed in the bundle: a failure to download one is a
// network problem, not a missing file. Failures are tried again (see
// fetchRetrying); then the page is told, and the engine sees the file as
// missing.
function downloadFailed(name, detail) {
    console.error(`Bundle: ${fileUrl(name)}: ${detail}, after ${RETRY_DELAYS.length + 1} attempts`);
    postMessage({ cmd: 'network', name, detail });
}

// Downloads ahead (see ui/prefetch.js and make-prefetch.py): the startup
// set, the packages named in the preamble, and with each file the files it
// leads TeX to read.
//
// The page draws, with fonts: those TeX reads too are passed to it as they
// arrive, it downloads the others (Type 1 fonts, encodings, pdftex.map).
const prefetcher = new Prefetcher(async (name, background) => {
    const { data, detail } = await fetchRetrying(fileUrl(name), bundleList.hashed);
    // In the background, a failure is reported when TeX asks
    if (detail && !background) downloadFailed(name, detail);
    if (data) shareFont(name, data);
    return data;
}, 32);
// The page shows downloads in progress: at once when the file TeX waits for
// changes, or when they start or end; counts at most every REPORT_MS
const REPORT_MS = 200;
let reported = { name: null, count: 0 }, reportTimer = null;
function reportDownloads(state) {
    const now = state.name !== reported.name || !state.count !== !reported.count;
    reported = state;
    if (now) {
        clearTimeout(reportTimer);
        reportTimer = null;
        postMessage({ cmd: 'downloads', ...state });
    } else {
        reportTimer ??= setTimeout(() => {
            reportTimer = null;
            postMessage({ cmd: 'downloads', ...reported });
        }, REPORT_MS);
    }
}
prefetcher.onChange = reportDownloads;

const PAGE_ONLY = /\.(pfb|enc)$|^pdftex\.map$/;
const FONT = /\.(tfm|otf|ttf|ttc|otc)$/i;

function shareFont(name, data) {
    if (FONT.test(name)) postMessage({ cmd: 'file', name, data });
}

let deps = new Map();
let bundleDeps = (BUNDLE.deps ? fetch(BUNDLE.deps) : Promise.reject())
    .then(resp => resp.ok ? resp.text() : '')
    .catch(() => '')
    .then(text => {
        deps = parseDeps(text);
        if (!text) console.warn(`${BUNDLE.deps}: no prefetch lists`);
        prefetchList(deps.get('*'));
    });

// The sync backend blocks the worker while TeX runs, and downloads cannot
// complete then: its first run waits for the startup set.
const startupSet = () => bundleDeps.then(() => bundleSet).then(() => prefetcher.idle());

function prefetchList(files) {
    if (!files?.length) return;
    bundleSet.then(set => {
        files = files.filter(f => set.has(f));
        prefetcher.want(files.filter(f => !PAGE_ONLY.test(f)));
        const page = files.filter(f => PAGE_ONLY.test(f));
        if (page.length) postMessage({ cmd: 'prefetch', names: page });
    });
}

// A file TeX reads: download what it leads to, with it
function follow(name) {
    const files = deps.get(name);
    if (files) prefetchList(files);
}

// The packages of the documents among the user files
const scanned = new Map(); // path → files named in its preamble
function prefetchPreambles(put) {
    for (const [path, contents] of Object.entries(put)) {
        if (!/\.(tex|ltx)$/i.test(path)) continue;
        const text = typeof contents === 'string' ? contents : new TextDecoder().decode(contents.subarray(0, 65536));
        if (!/\\documentclass/.test(text)) continue;
        const files = preambleFiles(text);
        const key = files.join(' ');
        if (scanned.get(path) === key) continue;
        scanned.set(path, key);
        bundleDeps.then(() => {
            prefetchList(files);
            files.forEach(follow);
        });
    }
}

function fetchBundleFileSync(name) {
    follow(name);
    const ready = prefetcher.ready(name);
    if (ready) return ready;
    // Blocking: the page is told now (timers do not run until it returns)
    const others = reported.name === name ? reported.count - 1 : reported.count;
    postMessage({ cmd: 'downloads', name, count: others + 1 });
    try {
        return fetchSync(name);
    } finally {
        postMessage({ cmd: 'downloads', ...reported });
    }
}

function fetchSync(name) {
    let detail;
    for (let attempt = 0; ; attempt++) {
        const url = retryUrl(fileUrl(name), attempt);
        const xhr = new XMLHttpRequest();
        xhr.open('GET', url, false);
        xhr.responseType = 'arraybuffer';
        try {
            xhr.send();
            if (xhr.status === 200) {
                const bytes = new Uint8Array(xhr.response);
                const data = bundleList.hashed ? unhash(bytes, sha256) : bytes;
                if (data) {
                    prefetcher.put(name, data);
                    shareFont(name, data);
                    return data;
                }
                forget(url);
                detail = `contents (${bytes.length} bytes) do not match their sha256`;
            } else if (!retryable(xhr.status)) {
                return null;
            } else {
                detail = `HTTP ${xhr.status}`;
            }
        } catch (err) {
            detail = `${err.name}: ${err.message}`;
        }
        if (attempt === RETRY_DELAYS.length) break;
        console.warn(`Bundle: ${name}: ${detail}, trying again`);
        sleepSync(RETRY_DELAYS[attempt]);
    }
    downloadFailed(name, detail);
    return null;
}

// Waiting in the synchronous backend: the worker has nothing else to do
const sleeper = new Int32Array(new SharedArrayBuffer(4));
const sleepSync = ms => Atomics.wait(sleeper, 0, 0, ms);

function fetchBundleFileAsync(name) {
    follow(name);
    return prefetcher.get(name);
}

// -----------------------------------------------------------------
// Host interface used by the engine (see fs_lookup/fs_fetch in engine/src/rmain.c)
//
// lookup returns the index of the first matching candidate, user files
// first ([0, n)), then bundle ([n, 2n)), or -1. The contents are kept until
// the engine fetches them, so each bundle file is downloaded once.

// (/fonts/NAME: a font of the bundle, as the LuaTeX engine names them in
// the DVI, for xdvipdfmx; see lio.c)
function getCandidates(path, exts) {
    path = path.replace(/^\/fonts\//, '');
    return [path, ...exts.map(ext => path + ext)];
}

// Lower-case name → name, for case-insensitive lookups in the bundle
let bundleNocase = null;

function makeHost(M, set, fetchBundleFile, session) {
    let found = null, mintedAnswer = null;
    // (the export of the PDF has no session)
    const textOf = path => session ? session.textOf(path) : userFiles.get(path);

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
                const data = textOf(candidates[i]);
                if (data) {
                    found = data;
                    return i;
                }
            }
            // (the engine's files, as files of the bundle)
            for (let i = 0; i < candidates.length; i++) {
                const data = engineFiles.get(candidates[i]);
                if (data) {
                    found = data;
                    return candidates.length + i;
                }
            }
            return tryBundle(candidates, 0);
        },
        // After lookup failed: the name of a file matching a candidate when
        // ignoring case, user files first, or null.
        lookupNocase(path, exts) {
            const candidates = getCandidates(path, exts).map(c => c.toLowerCase());
            const user = new Map();
            for (const name of userFiles.keys()) {
                const lower = name.toLowerCase();
                if (!user.has(lower)) user.set(lower, name);
            }
            for (const c of candidates)
                if (user.has(c)) return user.get(c);
            if (!bundleNocase) {
                bundleNocase = new Map();
                for (const name of set.keys()) {
                    const lower = name.toLowerCase();
                    if (!bundleNocase.has(lower)) bundleNocase.set(lower, name);
                }
            }
            for (const c of candidates)
                if (bundleNocase.has(c)) return bundleNocase.get(c);
            return null;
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
        poll: (reason, cycle) => session.poll(reason, cycle),
        // latexminted (lio_system, minted.js): the size of the answer, which
        // mintedFetch copies: the status, the number of files, then each name,
        // contents and places (lengths in 4 bytes, little-endian). The places
        // (those of a highlight): the number of runs of the code in the data
        // file, then each (offset in the code, length, offset there); the
        // number of runs of the contents, then each (offset, length, offset
        // in the code, exact); all in 4 bytes
        minted(args, data) {
            const decoder = new TextDecoder();
            const { status, files } = runMinted(args, data, name => {
                const d = textOf(name.replace(/^\.\//, ''));
                return d ? decoder.decode(d) : null;
            });
            const encoder = new TextEncoder();
            const placesOf = p => {
                if (!p) return new Uint8Array(0);
                const words = [p.code.length, ...p.code.flat(), p.text.length, ...p.text.flatMap(([o, n, c, e]) => [o, n, c, e ? 1 : 0])];
                const b = new Uint8Array(4 * words.length), v = new DataView(b.buffer);
                words.forEach((w, i) => v.setUint32(4 * i, w, true));
                return b;
            };
            const parts = files.flatMap(([name, text, places]) => [encoder.encode(name), encoder.encode(text), placesOf(places)]);
            const out = new Uint8Array(8 + parts.reduce((n, p) => n + 4 + p.length, 0));
            const view = new DataView(out.buffer);
            view.setUint32(0, status, true);
            view.setUint32(4, files.length, true);
            let at = 8;
            for (const p of parts) {
                view.setUint32(at, p.length, true);
                out.set(p, at + 4);
                at += 4 + p.length;
            }
            mintedAnswer = out;
            return out.length;
        },
        mintedFetch(ptr, size) {
            M.HEAPU8.set(mintedAnswer.subarray(0, size), ptr);
            mintedAnswer = null;
        },
    };
}

// -----------------------------------------------------------------
// Initialise the WASM module (factory returns a Promise)

const backend = pickBackend();
console.log(`🟢 Worker: using ${backend} backend`);

// What the engine cannot start without is tried again for longer: over an
// unstable connection, the first attempts may fail (see STARTUP_DELAYS)
const FORMAT = LUATEX ? BUNDLE.luatexFormat : BUNDLE.format;
let format = fetchRetrying(FORMAT, false, STARTUP_DELAYS).then(({ data, detail }) => {
    if (!data) throw new Error(`${FORMAT}: ${detail ?? 'not found'}`);
    return data;
});

// name → contents: the files given to the engine before those of the bundle,
// the caches of luaotfload made with the LuaTeX format (luatexCache, an
// ustar archive: see deploy/luatex-format.sh)
const engineFiles = new Map();
function untar(tar, files) {
    const text = (at, n) => new TextDecoder().decode(tar.subarray(at, at + n)).replace(/\0.*$/s, '');
    for (let at = 0; at + 512 <= tar.length && tar[at]; ) {
        const prefix = text(at + 345, 155), name = text(at + 0, 100);
        const size = parseInt(text(at + 124, 12).trim() || '0', 8);
        const type = String.fromCharCode(tar[at + 156]);
        if (type === '0' || type === '\0')
            files.set(prefix ? `${prefix}/${name}` : name, tar.slice(at + 512, at + 512 + size));
        at += 512 + Math.ceil(size / 512) * 512;
    }
}
const engineCache = LUATEX && BUNDLE.luatexCache
    ? fetchRetrying(BUNDLE.luatexCache, false, STARTUP_DELAYS).then(({ data, detail }) => {
        if (!data) throw new Error(`${BUNDLE.luatexCache}: ${detail ?? 'not found'}`);
        untar(data, engineFiles);
    })
    : null;
async function compileRetrying(url) {
    for (let attempt = 0; ; attempt++) {
        try {
            return await WebAssembly.compileStreaming(fetch(retryUrl(url, attempt)));
        } catch (err) {
            // Not the network: the same again
            if (err instanceof WebAssembly.CompileError || attempt === STARTUP_DELAYS.length) throw err;
            console.warn(`${url}: ${err.message}, trying again`);
            await new Promise(resolve => setTimeout(resolve, STARTUP_DELAYS[attempt]));
        }
    }
}

// tex_start can only run once per instance, so each run gets a fresh one.
// The compiled module is shared: only instantiation is repeated.
// The last lines of the engine's stderr: when it aborts, the reason (in
// crash reports, see start).
const stderrTail = [];
const engineBuild = LUATEX ? 'dluatex-bin' : 'dxetex-bin';
const build = backend === 'jspi' ? `${engineBuild}-jspi` : engineBuild;

let wasm = Promise.all([
    import(`./${build}.js`),
    compileRetrying(`${build}.wasm`),
    bundleSet,
    format, // ready when the engine is
    engineCache,
]).then(([{ default: factory }, compiled, set]) => {
    const fetchBundleFile = backend === 'jspi' ? fetchBundleFileAsync : fetchBundleFileSync;
    const instantiate = () => factory({
        printErr(text) {
            console.error(text);
            stderrTail.push(text.slice(0, 200));
            if (stderrTail.length > 4) stderrTail.shift();
        },
        instantiateWasm(imports, receive) {
            WebAssembly.instantiate(compiled, imports).then(receive);
            return {};
        },
    }).then(Module => {
        Module.host = makeHost(Module, set, fetchBundleFile, Module.session = new Session(Module));
        return Module;
    });
    console.log('🟢 Worker: WASM runtime ready');

    // Tell the main thread we are ready
    postMessage({ cmd: 'ready', backend });
    return instantiate;
}).catch(err => {
    console.error('❌ Worker: WASM init failed', err);
    postMessage({ cmd: 'error', message: err.message, stack: err.stack });
});

// -----------------------------------------------------------------
// PDF export: xdvipdfmx (engine/src/xdvipdfmx), a module of its own,
// downloaded the first time. It keeps global state: an instance per export.
// Files are looked up as TeX's, bundle files fetched synchronously: the
// export blocks the worker for its duration (a run of TeX waits).

let xdvipdfmx = null;

async function exportPdf(xdv) {
    xdvipdfmx ??= Promise.all([import('./xdvipdfmx.js'), compileRetrying('xdvipdfmx.wasm')])
        .catch(err => { xdvipdfmx = null; throw err; });
    const [[{ default: factory }, compiled], set] = await Promise.all([xdvipdfmx, bundleSet]);
    const M = await factory({
        instantiateWasm(imports, receive) {
            WebAssembly.instantiate(compiled, imports).then(receive);
            return {};
        },
    });
    M.host = makeHost(M, set, fetchBundleFileSync, null);
    const ptr = M._malloc(xdv.length);
    M.HEAPU8.set(xdv, ptr);
    const failed = M._xdvipdfmx_export(ptr, xdv.length, Date.now() / 1000, 1);
    const log = M.UTF8ToString(M._xdvipdfmx_log());
    const at = M._xdvipdfmx_pdf();
    return { pdf: failed ? null : M.HEAPU8.slice(at, at + M._xdvipdfmx_pdf_size()), log };
}

// -----------------------------------------------------------------
// Running the engine

// enum poll_reason in engine/src/rmain.c
const POLL_STEP = 0, POLL_EXPANSION = 1, POLL_DONE = 2, POLL_FAILED = 3, POLL_PAGE = 4;
// enum unwind_reason of dmain.c, the former driver (rmain.c never unwinds:
// its steps return)
const UNWIND_FATAL = 3;

// Thrown through the wasm frames when the engine abandons the current
// cycle (dmain.c, the former driver); the run continues with tex_resume.
class Unwind {
    constructor(reason, message) {
        this.reason = reason;
        this.message = message;
    }
}
// Results of tex_start
const TEX_FAILED = 0, TEX_DONE = 1, TEX_RESTART = 2;

// Yield to the event loop at most this often while the engine runs.
const YIELD_MS = 4;
// A single cycle expanding for longer than this is likely an infinite loop.
const LOOP_MS = 500;

// Typing in a burst, each edit rolls the engine back before it finishes the
// page shown: the page would only come back once the typing pauses. With
// HOLD_IN_BURSTS, once edits have kept the page shown from being finished
// for BURST_MS, the next ones are held until it is (it shows the text of a
// moment ago, whole), or the document is, or for HOLD_MAX_MS at most; then
// they are given to the engine at once. false: every edit at once.
const HOLD_IN_BURSTS = true;
const BURST_MS = 300;
const HOLD_MAX_MS = 2000;

// While the user types, the engine stops after the last page in the
// viewport, until the edits stop for TYPING_IDLE_MS: the pages after it
// would be thrown away by the next edit. In low power mode, it stops there
// always, until a later page is shown (or the whole document is asked for:
// the PDF).
const TYPING_IDLE_MS = 300;

// Yields without the 4 ms clamping of nested timers.
const channel = new MessageChannel();
const yielded = [];
channel.port1.onmessage = () => yielded.shift()();
const yieldTask = () => new Promise(resolve => {
    yielded.push(resolve);
    channel.port2.postMessage(0);
});

function withString(M, str, f) {
    const bytes = encoder.encode(str);
    const ptr = M._alloc_buffer(bytes.length + 1);
    M.HEAPU8.set(bytes, ptr);
    M.HEAPU8[ptr + bytes.length] = 0;
    try { return f(ptr); } finally { M._free_buffer(ptr); }
}

// The engine side of a run: answers polls and forwards file changes.
class Session {
    constructor(M) {
        this.M = M;
        this.id = null;
        this.live = false;        // tex_start is running (possibly suspended)
        this.state = 'running';   // 'running' | 'done' | 'paused'
        this.wake = null;         // resolves a suspended poll
        this.stopRequested = false;
        this.lastYield = performance.now();
        this.loop = { cycle: -1, since: 0 };
        this.fatal = null;        // message of the last fatal error
        this.held = [];           // patches not given to the engine yet (bursts)
        this.heldBase = new Map(); // path → its text before them: the engine's
        this.heldSince = 0;
        this.heldCursor = null;   // the cursor in the text with them
        this.lastEdit = 0;        // when the last change came
        this.recheck = null;      // waiting after the pages shown: whether to go on
        this.recheckTimer = 0;
        this.whole = false;       // the whole document wanted, low power or not
        this.changedSince = null; // first change given since the page shown was finished
        this.outputs = null;      // path → contents of the files TeX wrote, as last posted
        // The version of the texts given to the engine (not those held):
        // the output posted after it is made of them (rmain.c: post_output)
        this.given = filesVersion;
    }

    // Files written by an earlier session (kept by the page): before tex_start
    seedOutputs(seeds) {
        const M = this.M;
        for (const [path, data] of Object.entries(seeds))
            withString(M, path, pathPtr => {
                const ptr = M._alloc_buffer(Math.max(1, data.length));
                M.HEAPU8.set(data, ptr);
                try { M._tex_seed_output(pathPtr, ptr, data.length); }
                finally { M._free_buffer(ptr); }
            });
    }

    // The files TeX wrote (.aux, .toc...), to the page each time the document
    // is finished: those that changed, all of them the first time
    postOutputs() {
        const first = !this.outputs, outputs = new Map(), put = {};
        this.readOutputs((path, data) => {
            const old = this.outputs?.get(path);
            if (old && old.length === data.length && old.every((v, i) => v === data[i])) outputs.set(path, old);
            else outputs.set(path, put[path] = data.slice());
        });
        const remove = [...(this.outputs?.keys() ?? [])].filter(path => !outputs.has(path));
        this.outputs = outputs;
        postMessage({ cmd: 'outputs', id: this.id, put, remove, all: first });
    }

    // The files TeX wrote, as they are now: f(path, data), data a view of
    // the memory of the engine
    readOutputs(f) {
        const M = this.M;
        let p = M._tex_outputs();
        const heap = M.HEAPU8, view = new DataView(heap.buffer);
        const u32 = () => { const n = view.getUint32(p, true); p += 4; return n; };
        for (let count = u32(); count > 0; count--) {
            const n = u32(), path = decoder.decode(heap.subarray(p, p + n));
            p += n;
            const len = u32(), data = heap.subarray(p, p + len);
            p += len;
            f(path, data);
        }
    }

    // Returns 1 if the change invalidates part of the run.
    setFile(path, data) {
        const M = this.M;
        return withString(M, path, pathPtr => {
            const ptr = M._alloc_buffer(Math.max(1, data.length));
            M.HEAPU8.set(data, ptr);
            try { return M._tex_set_file(pathPtr, ptr, data.length); }
            finally { M._free_buffer(ptr); }
        });
    }

    // Returns 1 if the edits invalidate part of the run. They are applied
    // from the last one, so that offsets stay valid; if the engine cannot
    // patch the file, it gets the whole new contents (then whole()).
    patchFile(path, edits, whole = () => {}) {
        const M = this.M;
        return withString(M, path, pathPtr => {
            let invalidated = 0;
            for (let i = edits.length - 1; i >= 0; i--) {
                const [from, to, text] = edits[i];
                const ptr = M._alloc_buffer(Math.max(1, text.length));
                M.HEAPU8.set(text, ptr);
                let r;
                try { r = M._tex_patch_file(pathPtr, from, to, ptr, text.length); }
                finally { M._free_buffer(ptr); }
                if (r < 0) {
                    whole();
                    return this.setFile(path, userFiles.get(path));
                }
                invalidated |= r;
            }
            return invalidated;
        });
    }

    // A question of the editor about the document, at a place of it (see
    // tex_query in engine/src/rmain.c): the fields of the answer
    query({ kind, path, line, column, arg = '', flag = 0 }) {
        const M = this.M;
        return withString(M, path, pathPtr => withString(M, arg, argPtr => {
            const p = M._tex_query(kind, pathPtr, line, column, argPtr, flag);
            const n = new DataView(M.HEAPU8.buffer).getUint32(p, true);
            const fields = decoder.decode(M.HEAPU8.subarray(p + 4, p + 4 + n)).split('\0');
            fields.pop(); // (after the last NUL)
            return fields;
        }));
    }

    // While edits are held, the cursor too: it is in the text with them, and
    // in the engine's text it would be further, past the line it is on (the
    // engine keeps a snapshot before that line, for the next edits)
    setCursor(path, offset) {
        if (this.held.length || this.holding()) {
            this.heldCursor = { path, offset };
            return;
        }
        withString(this.M, path, ptr => this.M._tex_set_cursor(ptr, offset));
    }

    // The text of a file of the project as the engine has it: before the
    // edits held (a file it opens while they are held is patched with them
    // when they are given; its places are read in the version given)
    textOf(path) {
        return this.heldBase.has(path) ? this.heldBase.get(path) : userFiles.get(path);
    }

    // The version of the texts the engine has now: that of the places of
    // the clock it reads in them (tex_set_version, ui/edits.js)
    give(version) {
        this.given = version;
        this.M._tex_set_version?.(version);
    }

    // Changes from the page. The engine rolls back when it next polls; a
    // waiting engine is woken up only if the change affects the run. In a
    // burst, edits are held (see HOLD_IN_BURSTS).
    // before: the text of the file patched before the patch
    update({ put = {} }, patch = null, before = undefined) {
        this.lastEdit = performance.now();
        const files = Object.keys(put);
        if (patch && !files.length && this.holding()) {
            if (!this.heldBase.has(patch.path)) this.heldBase.set(patch.path, before);
            this.held.push(patch);
            this.heldSince ||= performance.now();
            return;
        }
        // (held edits first: they come before)
        let invalidated = this.release();
        for (const path of files)
            if (this.setFile(path, userFiles.get(path))) invalidated = true;
        if (patch && this.patchFile(patch.path, patch.edits)) invalidated = true;
        this.give(filesVersion);
        if (invalidated) this.changedSince ??= performance.now();
        if (!this.wake) return;
        if (invalidated) this.resume(0);
        // Waiting after the pages shown, for the typing to stop: longer
        else if (this.state === 'typing') this.recheck();
        else postMessage({ cmd: 'unchanged', id: this.id });
    }

    // Whether a new edit waits: the engine is running, and edits have kept
    // the page shown from being finished for a while
    holding() {
        if (!HOLD_IN_BURSTS || this.wake || view < 0) return false;
        return this.held.length > 0 || (this.changedSince !== null && performance.now() - this.changedSince > BURST_MS);
    }

    // The held edits, to the engine: true if they invalidate part of the run.
    // A file patched whole has the later edits already.
    release() {
        const held = this.held, whole = new Set();
        this.held = [];
        this.heldBase.clear();
        this.heldSince = 0;
        let invalidated = false;
        for (const { path, edits, version } of held) {
            if (!whole.has(path) && this.patchFile(path, edits, () => whole.add(path))) invalidated = true;
            if (version !== undefined) this.give(version);
        }
        const cursor = this.heldCursor;
        this.heldCursor = null;
        if (cursor) this.setCursor(cursor.path, cursor.offset);
        if (invalidated) this.changedSince = performance.now();
        return invalidated;
    }

    // The page shown, or the document, is finished: the edits held go on
    finishedShown() {
        this.changedSince = null;
        return this.release();
    }

    stop() {
        this.stopRequested = true;
        this.resume(1);
    }

    resume(value) {
        const wake = this.wake;
        this.wake = null;
        this.recheck = null;
        clearTimeout(this.recheckTimer);
        this.state = 'running';
        wake?.(value);
    }

    wait(state, message) {
        this.state = state;
        postMessage({ ...message, id: this.id });
        return new Promise(resolve => this.wake = resolve);
    }

    // Called by the engine (host_poll): returns non-zero to stop it, or a
    // Promise of that with JSPI.
    poll(reason, cycle) {
        if (reason === POLL_DONE) this.postOutputs();
        if (backend !== 'jspi') {
            // No way to receive changes: stop at the end of the document.
            if (reason === POLL_DONE) postMessage({ cmd: 'done', id: this.id });
            return reason === POLL_DONE || reason === POLL_FAILED ? 1 : 0;
        }
        if (this.stopRequested) return 1;
        const now = performance.now();
        if (this.held.length && now - this.heldSince > HOLD_MAX_MS) this.release();
        // Held edits instead of waiting: the engine goes on with them
        if (reason === POLL_DONE) {
            this.whole = false;
            return this.finishedShown() ? 0 : this.wait('done', { cmd: 'done' });
        }
        if (reason === POLL_FAILED)
            return this.finishedShown() ? 0 : this.wait('failed', { cmd: 'failed', message: this.fatal });
        if (reason === POLL_EXPANSION) {
            if (this.loop.cycle !== cycle) this.loop = { cycle, since: now };
            else if (now - this.loop.since > LOOP_MS)
                return this.finishedShown() ? 0 : this.wait('paused', { cmd: 'paused', cycle });
        }
        // At the end of the page being looked at, wait for the page to show
        // it before computing the next ones (at most PAGE_WAIT_MS)
        if (reason === POLL_PAGE) {
            const page = cycle - 1;
            const drawn = page === view ? this.waitDrawn(page) : null;
            // After the last page in the viewport: maybe a wait
            if (page >= viewLast && view >= 0 && (lowPower || now - this.lastEdit < TYPING_IDLE_MS))
                return drawn ? drawn.then(stop => stop || this.waitShown(page)) : this.waitShown(page);
            if (drawn) return drawn;
        }
        // At the end of another page, its outputs are posted: yield anyway,
        // so that edits made meanwhile are seen before the next page
        if (reason !== POLL_PAGE && now - this.lastYield < YIELD_MS) return 0;
        return yieldTask().then(() => {
            this.lastYield = performance.now();
            return this.stopRequested ? 1 : 0;
        });
    }
}

// The page shown by the UI (index), whose display comes first, and the last
// page in the viewport (Infinity: the space after the pages too)
let view = -1, viewLast = Infinity;
let lowPower = false;
const PAGE_WAIT_MS = 150;

// After page, the last in the viewport: waits while the user types, and in
// low power mode until a later page is shown (said with 'shown'). 1: stop.
Session.prototype.waitShown = function (page) {
    if (this.stopRequested) return 1;
    const stays = () => lowPower && !this.whole && page >= viewLast;
    const typing = () => this.lastEdit + TYPING_IDLE_MS - performance.now();
    if (!stays() && typing() <= 0) return 0;
    let said = false, idleSince = null;
    return new Promise(resolve => {
        this.wake = resolve;
        this.recheck = () => {
            clearTimeout(this.recheckTimer);
            const left = typing();
            if (left > 0) {
                this.state = 'typing';
                if (idleSince === null) {
                    idleSince = performance.now();
                    postMessage({ cmd: 'typing', id: this.id, page });
                }
                this.recheckTimer = setTimeout(() => this.recheck?.(), left);
            } else if (stays()) {
                this.state = 'shown';
                if (!said) postMessage({ cmd: 'shown', id: this.id, page });
                said = true;
            } else {
                if (idleSince !== null)
                    postMessage({ cmd: 'idled', id: this.id, ms: performance.now() - idleSince });
                this.resume(0);
            }
        };
        this.recheck();
    });
};

Session.prototype.waitDrawn = function (page) {
    postMessage({ cmd: 'page', id: this.id, page });
    return new Promise(resolve => {
        const timer = setTimeout(() => this.drawn(), PAGE_WAIT_MS);
        this.drawn = () => {
            clearTimeout(timer);
            this.drawn = () => {};
            this.lastYield = performance.now();
            // Shown: the edits held go on (the engine rolls back for them)
            this.finishedShown();
            resolve(this.stopRequested ? 1 : 0);
        };
    });
};
Session.prototype.drawn = () => {};

// The current session, while tex_start runs.
let session = null;
let cursor = null; // last { path, offset }, applied to new sessions

// The engine aborted for lack of memory (retcon_trail's fail: the arena
// could not grow): a fresh instance starts with none of it
const OUT_OF_MEMORY = /^retcon_trail: (out of memory|the arena is full)/;

// Above this memory (MB of its arena), the engine releases the history kept
// for backtracking and goes on as a run without it: an edit before that
// point restarts the run from scratch. The wasm memory has 2 GB at most,
// the tables of the arena and its growth included.
const MEMORY_LIMIT_MB = 1400;
const MAX_RESTARTS = 3;

async function start(instantiate, fmt, name, id, seeds) {
    let restarted = false;
    // restarts in a row without an edit (passes of the document)
    let passes = 0, version = filesVersion;
    while (true) {
        const Module = await instantiate();
        session = Module.session;
        session.id = id;
        session.live = true;
        session.seedOutputs(seeds);
        if (cursor) session.setCursor(cursor.path, cursor.offset);
        Module._tex_set_memory_limit(MEMORY_LIMIT_MB);
        stderrTail.length = 0;
        let result;
        try {
            result = await run(Module, fmt, name);
        } catch (err) {
            session.live = false;
            if (!(err instanceof WebAssembly.RuntimeError)) throw err;
            const memory = stderrTail.some(l => OUT_OF_MEMORY.test(l));
            if (memory && !restarted) {
                console.log(`Worker: out of memory (${Module.HEAPU8.length >> 20} MB), restarting from scratch`);
                restarted = true;
                continue;
            }
            const failure = new Error(memory ? 'The engine ran out of memory' : err.message);
            failure.stack = `${err.stack ?? ''}\nmemory: ${Module.HEAPU8.length >> 20} MB\nstderr:\n${stderrTail.join('\n')}`;
            throw failure;
        }
        session.live = false;
        if (result.result !== TEX_RESTART) return result;
        // (the engine released its history, see MEMORY_LIMIT_MB: the files
        // written so far are those of the previous pass for the new run)
        seeds = { ...seeds };
        session.readOutputs((path, data) => seeds[path] = data.slice());
        // A document whose outputs do not settle: done as it is, the next
        // edit runs it again
        passes = filesVersion === version ? passes + 1 : 0;
        version = filesVersion;
        if (passes > MAX_RESTARTS) {
            console.log('Worker: the outputs do not settle, stopping');
            session.postOutputs();
            return { result: TEX_DONE, success: true, fatal: null };
        }
        console.log('Worker: restarting from scratch');
    }
}

async function run(Module, fmt, name) {
    const fmt_ptr = Module._alloc_buffer(fmt.length);
    if (fmt_ptr === 0) {
        throw new Error("Failed to allocate buffer for format.");
    }

    Module.HEAPU8.set(fmt, fmt_ptr);

    const time = Math.floor(Date.now() / 1000);

    // Returns a Promise with JSPI, a plain value otherwise. When the engine
    // unwinds (fatal error, or changes during a cycle), the stack pointer is
    // restored and the engine resumes on the same heap: it rolls back to a
    // snapshot, after waiting for a change in case of fatal error.
    Module.Unwind = Unwind;
    const session = Module.session;
    const sp = Module.stackSave();
    const name_bytes = encoder.encode(name);
    const name_ptr = Module._alloc_buffer(name_bytes.length + 1);
    Module.HEAPU8.set(name_bytes, name_ptr);
    Module.HEAPU8[name_ptr + name_bytes.length] = 0;
    // (the engine reads the texts as they are now)
    session.give(filesVersion);
    // (the engine keeps the format, fmt_ptr: not freed)
    let call = () => Module._tex_start(fmt_ptr, fmt.length, name_ptr, time);
    let result;
    while (true) {
        try {
            result = await call();
            break;
        } catch (err) {
            if (!(err instanceof Unwind)) throw err;
            Module.stackRestore(sp);
            session.fatal = err.reason === UNWIND_FATAL ? err.message : null;
            call = () => Module._tex_resume();
        }
    }
    // Without JSPI, a fatal error ends the run.
    const fatal = result === TEX_FAILED ? session.fatal : null;
    console.log(`Start function returned: ${result}${fatal ? ` (fatal: ${fatal})` : ''}`);
    return { result, success: result === TEX_DONE, fatal };
}

// -----------------------------------------------------------------
// Message handling from the UI thread
//
// - { cmd: 'files', put: { path: string | Uint8Array }, remove: [path], version }
// - { cmd: 'patch', path, edits, version }  (version: of the texts with it,
//   in the output made of them: the 'output' messages of the engine)
// - { cmd: 'cursor', path, offset }  (offset in bytes)
// - { cmd: 'start', id, name, seeds: { path: Uint8Array } }  (seeds: files
//   written by TeX in an earlier session, as if by a previous pass)
// - { cmd: 'stop' }
// - { cmd: 'view', page, last }  the page shown, the last in the viewport
// - { cmd: 'power', low }    low power mode (see TYPING_IDLE_MS)
// - { cmd: 'whole' }         the whole document, low power or not, once
//
// Replies, for the run started with id:
// - { cmd: 'done', id }       the document is finished (again)
// - { cmd: 'paused', id, cycle }  the engine seems to loop, waiting for a change
// - { cmd: 'failed', id, message }  fatal error, waiting for a change
// - { cmd: 'unchanged', id }  a change did not affect the finished run
// - { cmd: 'shown', id, page }  low power mode: stopped after page, the last
//   in the viewport, until a later one is shown
// - { cmd: 'typing', id, page }  stopped after page, the last in the viewport,
//   until the edits pause (TYPING_IDLE_MS)
// - { cmd: 'idled', id, ms }  then going on, after waiting ms
// - { cmd: 'outputs', id, put: { path: Uint8Array }, remove: [path], all }
//   when the document is finished: the files written by TeX that changed
//   (all: every one, the first time)
// - { cmd: 'result', id, success, fatal }  the run is over
// - { cmd: 'exported', id, pdf, log, message }  after { cmd: 'export', id, xdv }:
//   the PDF (null if it failed), the messages of xdvipdfmx, or an error

self.onmessage = e => {
    const data = e.data;
    if (!data) return;

    switch (data.cmd) {
        case 'files':
            updateFiles(data);
            if (data.version !== undefined) filesVersion = data.version;
            if (data.put) prefetchPreambles(data.put);
            if (session?.live) session.update(data);
            break;

        case 'patch': {
            const before = userFiles.get(data.path);
            patchFile(data.path, data.edits);
            if (data.version !== undefined) filesVersion = data.version;
            if (session?.live) session.update({}, data, before);
            break;
        }

        // The page shown, and the end of its display after a 'page' message
        case 'view':
            view = data.page;
            viewLast = data.last ?? data.page;
            session?.recheck?.();
            break;

        // Low power mode: the engine stops after the pages shown
        case 'power':
            lowPower = data.low;
            session?.recheck?.();
            break;

        // The whole document wanted (the PDF), until it is finished
        case 'whole':
            if (session) {
                session.whole = true;
                session.recheck?.();
            }
            break;

        case 'drawn':
            session?.drawn();
            break;

        case 'cursor':
            cursor = { path: data.path, offset: data.offset };
            if (session?.live) session.setCursor(data.path, data.offset);
            break;

        case 'start':
            if (session?.live) {
                postMessage({ cmd: 'error', id: data.id, message: 'Engine is already running' });
                return;
            }
            Promise.all([wasm, format, backend === 'sync' && startupSet()])
                .then(([instantiate, fmt]) => start(instantiate, fmt, data.name, data.id, data.seeds ?? {}))
                .then(({ success, fatal }) => postMessage({ cmd: 'result', id: data.id, success, fatal }))
                .catch(err => {
                    if (session) session.live = false;
                    postMessage({ cmd: 'error', id: data.id, message: err.message, stack: err.stack });
                });
            break;

        case 'stop':
            if (session?.live) session.stop();
            break;

        // Completions and definitions (null: no engine to ask)
        case 'query': {
            let fields = null;
            try {
                if (session?.live && session.M._tex_query) fields = session.query(data);
            } catch (err) {
                console.warn('query:', err);
            }
            postMessage({ cmd: 'answer', qid: data.qid, fields });
            break;
        }

        case 'export':
            exportPdf(data.xdv)
                .then(({ pdf, log }) => postMessage({ cmd: 'exported', id: data.id, pdf, log }, pdf ? [pdf.buffer] : []))
                .catch(err => postMessage({ cmd: 'exported', id: data.id, pdf: null, log: '', message: err.message }));
            break;

        default:
            console.warn('Worker: unknown command', data);
    }
};
