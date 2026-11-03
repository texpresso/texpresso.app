// Downloads of bundle files ahead of their use, shared by the engine worker
// and the page (the renderer). TeX asks for files one at a time, each a
// round trip: the lists made by make-prefetch.py say what else to download
// at the same time.
//
//   const files = new Prefetcher(download, jobs)
//   files.want(names)     // download in the background, in order
//   await files.get(name) // its contents (null: missing), now
//   files.ready(name)     // its contents if downloaded already
//   await files.idle()    // until no background download is left
//   files.onChange = ({ name, count }) => ...  // downloads in progress:
//                         // count of them, name: the latest one asked for now
//
// download(name, background) → Promise<Uint8Array | null>. Contents are kept
// for the lifetime of the Prefetcher: later runs use them again.
//
//   fetchRetrying(url, hashed) → { data, detail }: the contents (null when
//   missing), tried again after network failures; detail says why it failed.
//   hashed: the file starts with the sha256 of the rest, on a line, checked
//   and removed (see deploy.sh), so that a body cut short is not taken for
//   the file.
//   unhash(bytes, sha256) → the contents, or null when they do not match
//
//   await loadList(bundle) → Map(name → address of its folder): the files of
//   a bundle of config.js, from its list (see parseList); fileUrl(list,
//   name) is the address of one, list.hashed whether it has a hash line
//   parseDeps(text) → Map(name → files): the lists, '*' for the startup set
//   preambleFiles(tex) → files named by \documentclass and \usepackage

export class Prefetcher {
    constructor(download, jobs = 8) {
        this.download = download;
        this.jobs = jobs;
        this.active = 0;          // background downloads running
        this.queue = [];
        this.queued = new Set();
        this.files = new Map();   // name → Promise of the contents
        this.done = new Map();    // name → contents, once downloaded
        this.asked = [];          // names asked for and downloading, in order
        this.onChange = null;
        this.idlers = [];
    }

    idle() {
        if (!this.active && !this.queue.length) return Promise.resolve();
        return new Promise(resolve => this.idlers.push(resolve));
    }

    changed() {
        if (!this.active && !this.queue.length) this.idlers.splice(0).forEach(resolve => resolve());
        this.onChange?.({ name: this.asked.at(-1) ?? null,
                          count: this.active + this.queue.length + this.asked.length });
    }

    want(names) {
        for (const name of names)
            if (!this.files.has(name) && !this.queued.has(name)) {
                this.queue.push(name);
                this.queued.add(name);
            }
        this.pump();
    }

    async get(name) {
        const ready = this.done.get(name);
        if (ready) return ready;
        this.asked.push(name);
        this.changed();
        try {
            const pending = this.files.get(name);
            if (pending) {
                const data = await pending;
                if (data) return data;
                // A background download that failed: try in the foreground
                this.files.delete(name);
            }
            this.queued.delete(name);
            return await this.start(name, false);
        } finally {
            this.asked.splice(this.asked.indexOf(name), 1);
            this.changed();
        }
    }

    ready(name) {
        return this.done.get(name);
    }

    // Contents obtained elsewhere (synchronous downloads)
    put(name, data) {
        this.queued.delete(name);
        this.done.set(name, data);
        this.files.set(name, Promise.resolve(data));
    }

    start(name, background) {
        if (background) this.active++;
        const p = this.download(name, background)
            .catch(() => null)
            .then(data => {
                if (data) this.done.set(name, data);
                else if (this.files.get(name) === p) this.files.delete(name);
                return data;
            })
            .finally(() => {
                if (!background) return;
                this.active--;
                this.pump();
                this.changed();
            });
        this.files.set(name, p);
        return p;
    }

    pump() {
        while (this.active < this.jobs && this.queue.length) {
            const name = this.queue.shift();
            // Not when asked for meanwhile (get started it)
            if (this.queued.delete(name) && !this.files.has(name)) this.start(name, true);
        }
        this.changed();
    }
}

// Failures (an exception, HTTP 0, 429 or 5xx) are tried again after these
// delays (ms).
export const RETRY_DELAYS = [250, 1000, 3000];
// For what the engine cannot start without (its list, format and wasm):
// longer, over an unstable connection
export const STARTUP_DELAYS = [250, 1000, 3000, 5000, 10000, 20000];
export const retryable = status => status === 0 || status === 429 || status >= 500;

const HASH_LINE = 65; // 64 hex digits and \n
const hex = digest => [...new Uint8Array(digest)].map(b => b.toString(16).padStart(2, '0')).join('');
const latin1 = new TextDecoder('latin1');

export function unhash(bytes, sha256) {
    if (bytes.length < HASH_LINE || bytes[HASH_LINE - 1] !== 10) return null;
    const data = bytes.subarray(HASH_LINE);
    return sha256(data) === latin1.decode(bytes.subarray(0, HASH_LINE - 1)) ? data : null;
}

async function unhashAsync(bytes) {
    if (bytes.length < HASH_LINE || bytes[HASH_LINE - 1] !== 10) return null;
    const data = bytes.subarray(HASH_LINE);
    const digest = hex(await crypto.subtle.digest('SHA-256', data));
    return digest === latin1.decode(bytes.subarray(0, HASH_LINE - 1)) ? data : null;
}

// A copy that failed its check: out of the service worker's cache (see
// sw.js), and asked for again under another address, which no cache has
export function forget(url) {
    globalThis.caches?.open('texpresso').then(cache => cache.delete(url)).catch(() => {});
}
export const retryUrl = (url, attempt) => attempt ? `${url}?retry=${attempt}` : url;

export async function fetchRetrying(url, hashed = false, delays = RETRY_DELAYS) {
    let detail;
    for (let attempt = 0; ; attempt++) {
        try {
            const resp = await fetch(retryUrl(url, attempt));
            if (resp.ok) {
                const bytes = new Uint8Array(await resp.arrayBuffer());
                if (!hashed) return { data: bytes };
                const data = await unhashAsync(bytes);
                if (data) return { data };
                forget(retryUrl(url, attempt));
                detail = `contents (${bytes.length} bytes) do not match their sha256`;
            } else if (!retryable(resp.status)) {
                return { data: null };
            } else {
                detail = `HTTP ${resp.status}`;
            }
        } catch (err) {
            // Also a body cut short: arrayBuffer() rejects
            detail = `${err.name}: ${err.message}`;
        }
        if (attempt === delays.length) return { data: null, detail };
        console.warn(`${url}: ${detail}, trying again`);
        await new Promise(resolve => setTimeout(resolve, delays[attempt]));
    }
}

// The list of a bundle: names, one per line. Deployed, a bundle stores
// once the files it shares with the bundles before it (see deploy.sh): an
// '@folder' line says that the names after it are in that folder of the
// files' address. '#' lines are comments; the first, '# NAME SHA256SUM
// SUFFIX', says how the files are stored: under their name and SUFFIX,
// '~h' for files starting with their sha256 (none: as they are). '~'
// needs no encoding in addresses.
const SUFFIXES = { '': false, '~h': true }; // suffix → hashed
export function parseList(text, files) {
    const list = new Map();
    const header = text.startsWith('#') ? text.slice(0, text.indexOf('\n') >>> 0).split(' ') : [];
    const suffix = header[3] ?? '';
    if (!(suffix in SUFFIXES)) throw new Error(`files stored as NAME${suffix}, which this app does not read`);
    list.suffix = suffix;
    list.hashed = SUFFIXES[suffix];
    let base = files;
    for (const line of text.split('\n')) {
        if (!line || line[0] === '#') continue;
        if (line[0] === '@') base = files + line.slice(1) + '/';
        else list.set(line, base);
    }
    return list;
}
// The address of a file of the list: its folder, its name, the suffix
export const fileUrl = (list, name) => list.get(name) + name + list.suffix;

export async function loadList(bundle, delays = RETRY_DELAYS) {
    const { data, detail } = await fetchRetrying(bundle.list, false, delays);
    if (!data) throw new Error(`${bundle.list}: ${detail ?? 'not found'}`);
    try {
        return parseList(new TextDecoder().decode(data), bundle.files);
    } catch (err) {
        throw new Error(`${bundle.list}: ${err.message}`);
    }
}

export function parseDeps(text) {
    const deps = new Map();
    for (const line of text.split('\n')) {
        if (!line || line[0] === '#') continue;
        const [name, ...files] = line.split(' ');
        deps.set(name, files);
    }
    return deps;
}

export function preambleFiles(tex) {
    const end = tex.search(/\\begin\s*\{document\}/);
    const head = (end < 0 ? tex : tex.slice(0, end)).replace(/(^|[^\\])%.*/g, '$1');
    const files = [];
    for (const [, cmd, args] of head.matchAll(
        /\\(documentclass|usepackage|RequirePackage)\s*(?:\[[^\]]*\]\s*)?\{([^}]*)\}/g)) {
        const ext = cmd === 'documentclass' ? '.cls' : '.sty';
        for (const arg of args.split(','))
            if (arg.trim()) files.push(arg.trim() + ext);
    }
    return files;
}
