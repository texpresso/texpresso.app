// The files of the project, kept in IndexedDB so that they survive reloads.
//
//   const project = await Project.open();
//   project.files          // path → Uint8Array
//   project.main           // the file to compile
//   project.put(path, data) / remove(path) / rename(from, to) / setMain(path)
//
// Listeners registered with onChange(f) are called as f({ put, remove }) with
// the paths that changed; meta changes (main file...) call f({}).

// Kept from the former name of the app, so stored projects are not lost
const DB_NAME = 'texstation', DB_VERSION = 1;
const SAVE_DELAY = 300;

const TEXT_EXTENSIONS = new Set([
    'tex', 'sty', 'cls', 'bib', 'bst', 'bbx', 'cbx', 'lbx', 'dbx', 'txt', 'md', 'cfg', 'def', 'clo',
    'fd', 'ltx', 'dtx', 'ins', 'csv', 'dat', 'tsv', 'tikz', 'pgf', 'lua', 'bbl', 'aux', 'ist', 'idx',
    'mf', 'mp', 'json', 'xml', 'svg', 'yaml', 'yml', 'map', 'enc', 'latexmkrc',
]);

const decoder = new TextDecoder('utf-8', { fatal: true });
const encoder = new TextEncoder();

export const extension = path => /\.([^./]+)$/.exec(path)?.[1].toLowerCase() ?? '';

// Text files are edited, others are only previewed
export function isText(path, data) {
    if (TEXT_EXTENSIONS.has(extension(path))) return true;
    if (!data || data.length > 1 << 20 || data.includes(0)) return false;
    try {
        decoder.decode(data);
        return true;
    } catch {
        return false;
    }
}

export function decodeText(data) {
    try {
        return decoder.decode(data);
    } catch {
        return new TextDecoder('latin1').decode(data);
    }
}

// A relative path without "." or ".." components, or null
export function normalizePath(path) {
    const parts = [];
    for (const part of path.replace(/\\/g, '/').split('/')) {
        if (part === '' || part === '.') continue;
        if (part === '..') return null;
        parts.push(part);
    }
    return parts.length ? parts.join('/') : null;
}

function request(req) {
    return new Promise((resolve, reject) => {
        req.onsuccess = () => resolve(req.result);
        req.onerror = () => reject(req.error);
    });
}

async function openDb() {
    if (!globalThis.indexedDB) return null;
    try {
        const req = indexedDB.open(DB_NAME, DB_VERSION);
        req.onupgradeneeded = () => {
            req.result.createObjectStore('files');
            req.result.createObjectStore('meta');
        };
        return await request(req);
    } catch (err) {
        console.warn('project: cannot open IndexedDB, files will not be saved:', err);
        return null;
    }
}

export class Project {
    constructor(db) {
        this.db = db;
        this.files = new Map();
        this.meta = { main: null, open: null };
        this.listeners = [];
        this.unsaved = new Map(); // path → data | null (deleted)
        this.saveTimer = null;
    }

    static async open() {
        const project = new Project(await openDb());
        if (project.db) {
            const tx = project.db.transaction(['files', 'meta'], 'readonly');
            const files = tx.objectStore('files'), meta = tx.objectStore('meta');
            const [keys, values, saved] = await Promise.all([
                request(files.getAllKeys()), request(files.getAll()), request(meta.get('project')),
            ]);
            keys.forEach((key, i) => project.files.set(key, values[i]));
            if (saved) Object.assign(project.meta, saved);
        }
        // Save pending changes when the page is hidden (or closed)
        document.addEventListener('visibilitychange', () => {
            if (document.visibilityState === 'hidden') project.flush();
        });
        return project;
    }

    get main() { return this.meta.main; }

    onChange(f) { this.listeners.push(f); }

    notify(change) {
        for (const f of this.listeners) f(change);
    }

    // A sorted list of the paths
    paths() {
        return [...this.files.keys()].sort((a, b) => a.localeCompare(b));
    }

    texFiles() {
        return this.paths().filter(p => extension(p) === 'tex');
    }

    put(path, data, { silent = false } = {}) {
        if (typeof data === 'string') data = encoder.encode(data);
        this.files.set(path, data);
        this.save(path, data);
        if (!this.main && extension(path) === 'tex') this.setMain(path);
        if (!silent) this.notify({ put: [path] });
    }

    // Several files at once (uploads)
    putAll(entries) {
        for (const [path, data] of entries) this.put(path, data, { silent: true });
        this.notify({ put: entries.map(([path]) => path) });
    }

    remove(path) {
        if (!this.files.delete(path)) return;
        this.save(path, null);
        if (this.meta.main === path) this.setMain(this.guessMain(), { silent: true });
        if (this.meta.open === path) this.setMeta({ open: null });
        this.notify({ remove: [path] });
    }

    rename(from, to) {
        const data = this.files.get(from);
        if (!data || from === to) return;
        this.files.delete(from);
        this.files.set(to, data);
        this.save(from, null);
        this.save(to, data);
        if (this.meta.main === from) this.meta.main = to;
        if (this.meta.open === from) this.meta.open = to;
        this.saveMeta();
        this.notify({ put: [to], remove: [from] });
    }

    // The .tex file with \documentclass, preferring main.tex
    guessMain() {
        const candidates = this.texFiles().filter(p =>
            /\\documentclass|\\begin\s*\{document\}/.test(decodeText(this.files.get(p))));
        return candidates.find(p => /(^|\/)main\.tex$/.test(p)) ?? candidates[0] ?? this.texFiles()[0] ?? null;
    }

    setMain(path, { silent = false } = {}) {
        this.meta.main = path;
        this.saveMeta();
        if (!silent) this.notify({ main: path });
    }

    setMeta(values) {
        Object.assign(this.meta, values);
        this.saveMeta();
    }

    async clear() {
        const paths = [...this.files.keys()];
        this.files.clear();
        this.unsaved.clear();
        this.meta = { main: null, open: null };
        if (this.db) {
            const tx = this.db.transaction(['files', 'meta'], 'readwrite');
            tx.objectStore('files').clear();
            tx.objectStore('meta').clear();
            await new Promise(resolve => tx.oncomplete = tx.onerror = resolve);
        }
        this.notify({ remove: paths });
    }

    // Persistence: changes are written in batches
    save(path, data) {
        if (!this.db) return;
        this.unsaved.set(path, data);
        clearTimeout(this.saveTimer);
        this.saveTimer = setTimeout(() => this.flush(), SAVE_DELAY);
    }

    saveMeta() {
        if (!this.db) return;
        this.metaUnsaved = true;
        clearTimeout(this.saveTimer);
        this.saveTimer = setTimeout(() => this.flush(), SAVE_DELAY);
    }

    flush() {
        clearTimeout(this.saveTimer);
        this.saveTimer = null;
        if (!this.db || (!this.unsaved.size && !this.metaUnsaved)) return;
        const tx = this.db.transaction(['files', 'meta'], 'readwrite');
        const files = tx.objectStore('files');
        for (const [path, data] of this.unsaved) {
            if (data) files.put(data, path);
            else files.delete(path);
        }
        if (this.metaUnsaved) tx.objectStore('meta').put({ ...this.meta }, 'project');
        this.unsaved.clear();
        this.metaUnsaved = false;
        tx.onerror = () => console.warn('project: cannot save:', tx.error);
    }
}
