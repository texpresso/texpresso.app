// The projects, kept in IndexedDB so that they survive reloads.
//
//   const project = await Project.open(id);   // or the last one used
//   project.id, project.name
//   project.share          // { room, key } if shared (see collab.js), else null
//   project.bundle         // the name of its bundle (see config.js)
//   project.engine         // the engine it is compiled with (ENGINES of config.js)
//   project.files          // path → Uint8Array
//   project.main           // the file to compile
//   project.put(path, data) / remove(path) / rename(from, to) / setMain(path)
//   await project.flush()  // write pending changes
//
//   await Project.list()                 // [{ id, name, modified }]
//   await Project.create(name, entries, { share, bundle, engine })  // the id of
//                          // a new project, with the default bundle and engine
//                          // unless given
//   await Project.setName(id, name) / Project.delete(id)
//   await Project.folder(id) / Project.setFolder(id, link)  // see ui/folder.js
//
// Listeners registered with onChange(f) are called as f({ put, remove }) with
// the paths that changed; meta changes (main file...) call f({}).
//
// Stores: projects (id → { id, name, created, modified, share, bundle, engine }), files ([id, path]
// → bytes), meta (id → { main, open, ... }), state ('current' → id).

import { DEFAULT_BUNDLE, DEFAULT_ENGINE, ENGINES } from '../config.js';

// Kept from the former name of the app, so stored projects are not lost
const DB_NAME = 'texstation', DB_VERSION = 2;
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

const newId = () => crypto.randomUUID?.() ?? Math.random().toString(36).slice(2) + Date.now().toString(36);

// The keys of the files of a project: [id, path] for any path
const projectKeys = id => IDBKeyRange.bound([id], [id, []]);

function upgrade(db, tx, oldVersion) {
    if (oldVersion < 1) {
        db.createObjectStore('files');
        db.createObjectStore('meta');
    }
    if (oldVersion < 2) {
        // Version 1 had a single project: its files become those of the
        // first project
        const projects = db.createObjectStore('projects');
        db.createObjectStore('state');
        const files = tx.objectStore('files'), meta = tx.objectStore('meta');
        const id = newId(), now = Date.now();
        files.getAllKeys().onsuccess = keys => {
            keys = keys.target.result;
            files.getAll().onsuccess = values => {
                values = values.target.result;
                keys.forEach((key, i) => {
                    files.put(values[i], [id, key]);
                    files.delete(key);
                });
                meta.get('project').onsuccess = saved => {
                    saved = saved.target.result;
                    meta.delete('project');
                    if (!keys.length && !saved) return;
                    if (saved) meta.put(saved, id);
                    projects.put({ id, name: 'My project', created: now, modified: now }, id);
                };
            };
        };
    }
}

// The browser may close the connection on its own (Firefox when the page
// is frozen, Safari in the background, site data cleared...): a closed one
// is opened again (see transaction, flush)
//
// But not when a newer version of the app has the database: another tab
// upgrading it (or deleting it) asks this one to close its connection,
// else it waits; the database of an older version is not opened either.
// This tab is then replaced: onReplaced() lets the page save its edits
// (a transaction started at once still completes), then nothing is opened
// again (it could recreate a deleted database). onBlocked() tells the page
// when it waits for the tabs of a former version, that do not close.
let dbPromise = null, replaced = false;
const replacedListeners = [];
let blockedListener = null;
export function onReplaced(listener) {
    if (replaced) listener();
    else replacedListeners.push(listener);
}
export function onBlocked(listener) {
    blockedListener = listener;
}
function replace() {
    if (replaced) return;
    replaced = true;
    dbPromise = Promise.resolve(null);
    for (const listener of replacedListeners.splice(0)) {
        try { listener(); } catch (err) { console.error(err); }
    }
}

function openDb() {
    if (replaced) return Promise.resolve(null);
    if (dbPromise) return dbPromise;
    const promise = dbPromise = (async () => {
        if (!globalThis.indexedDB) return null;
        try {
            const req = indexedDB.open(DB_NAME, DB_VERSION);
            req.onupgradeneeded = e => upgrade(req.result, req.transaction, e.oldVersion);
            req.onblocked = () => blockedListener?.();
            const db = await request(req);
            db.onclose = () => { if (dbPromise === promise) dbPromise = null; };
            db.onversionchange = () => {
                replace();
                db.close();
            };
            return db;
        } catch (err) {
            if (err?.name === 'VersionError') {
                console.warn('project: the database is of a newer version of the app');
                replace();
            } else
                console.warn('project: cannot open IndexedDB, files will not be saved:', err);
            return null;
        }
    })();
    return promise;
}

const closing = err => err?.name === 'InvalidStateError';

// A transaction of the database, on a new connection if it was closed
async function transaction(stores, mode = 'readonly') {
    for (let retried = false; ; retried = true) {
        const db = await openDb();
        if (!db) return null;
        try {
            return db.transaction(stores, mode);
        } catch (err) {
            if (!closing(err) || retried) throw err;
            if (!replaced) dbPromise = null;
        }
    }
}

// The bundle of the projects made before bundles had names
export const FIRST_BUNDLE = 'tt2026';
// The name of a bundle recorded under a former name
const RENAMED = { tl2026: 'tt2026' };
export const bundleName = name => RENAMED[name] ?? name ?? FIRST_BUNDLE;
// The engine of a project: XeLaTeX for those made before there was a choice,
// and for an engine this version of the app does not know
export const engineName = name => ENGINES.has(name) ? name : DEFAULT_ENGINE;

const done = tx => new Promise((resolve, reject) => {
    tx.oncomplete = resolve;
    tx.onerror = tx.onabort = () => reject(tx.error);
});

export class Project {
    constructor(db, record) {
        this.db = db;
        this.id = record.id;
        this.name = record.name;
        this.share = record.share ?? null;
        this.bundle = bundleName(record.bundle);
        this.engine = engineName(record.engine);
        this.record = record;
        this.files = new Map();
        this.meta = { main: null, open: null };
        this.listeners = [];
        this.unsaved = new Map(); // path → data | null (deleted)
        this.saveTimer = null;
    }

    static async list() {
        const tx = await transaction('projects');
        return tx ? request(tx.objectStore('projects').getAll()) : [];
    }

    // A new project, with files given as [path, bytes]: its id
    static async create(name, entries = [], { share = null, bundle = DEFAULT_BUNDLE, engine = DEFAULT_ENGINE } = {}) {
        const id = newId(), now = Date.now();
        const tx = await transaction(['projects', 'files'], 'readwrite');
        if (!tx) return id;
        tx.objectStore('projects').put({ id, name, created: now, modified: now, bundle, engine,
                                         ...share && { share } }, id);
        for (const [path, data] of entries) tx.objectStore('files').put(data, [id, path]);
        await done(tx);
        return id;
    }

    // A copy of the project id named name (its files and settings, not its
    // sharing nor its syncs): the id of the copy
    static async copy(id, name) {
        const tx = await transaction(['projects', 'files', 'meta']);
        if (!tx) return null;
        const files = tx.objectStore('files');
        const [record, keys, values, meta] = await Promise.all([
            request(tx.objectStore('projects').get(id)),
            request(files.getAllKeys(projectKeys(id))), request(files.getAll(projectKeys(id))),
            request(tx.objectStore('meta').get(id)),
        ]);
        if (!record) return null;
        const copy = await Project.create(name, keys.map(([, path], i) => [path, values[i]]),
                                          { bundle: record.bundle, engine: record.engine });
        if (meta) {
            const out = await transaction('meta', 'readwrite');
            out.objectStore('meta').put(meta, copy);
            await done(out);
        }
        return copy;
    }

    static async setName(id, name) {
        await Project.update(id, { name });
    }

    static async update(id, values) {
        const tx = await transaction('projects', 'readwrite');
        if (!tx) return;
        const store = tx.objectStore('projects');
        const record = await request(store.get(id));
        if (record) store.put({ ...record, ...values }, id);
        await done(tx);
    }

    static async delete(id) {
        const tx = await transaction(['projects', 'files', 'meta'], 'readwrite');
        if (!tx) return;
        tx.objectStore('projects').delete(id);
        tx.objectStore('files').delete(projectKeys(id));
        tx.objectStore('meta').delete(id);
        await done(tx);
        await Project.setFolder(id, null);
        await Project.setOutputs(id, null);
        await Project.setState('github:' + id, null);
    }

    // What the project is synced with (ui/sync.js), in the state store: a
    // folder on disk { handle, base, prefer } (ui/folder.js), or a folder of
    // Dropbox { kind: 'dropbox', path, base, prefer } (ui/dropbox.js); or null
    static async folder(id) {
        const tx = await transaction('state').catch(() => null);
        return tx ? (await request(tx.objectStore('state').get('folder:' + id)) ?? null) : null;
    }
    static async setFolder(id, value) {
        const tx = await transaction('state', 'readwrite').catch(() => null);
        if (!tx) return;
        if (value) tx.objectStore('state').put(value, 'folder:' + id);
        else tx.objectStore('state').delete('folder:' + id);
        await done(tx);
    }

    // Other state of this browser, by key (ui/dropbox.js, ui/github.js:
    // their accounts; the GitHub repository of a project, 'github:' + id)
    static async state(key) {
        const tx = await transaction('state').catch(() => null);
        return tx ? (await request(tx.objectStore('state').get(key)) ?? null) : null;
    }
    static async setState(key, value) {
        const tx = await transaction('state', 'readwrite').catch(() => null);
        if (!tx) return;
        if (value) tx.objectStore('state').put(value, key);
        else tx.objectStore('state').delete(key);
        await done(tx);
    }

    // A project brought from the app at its former address (import.html):
    // its record, meta and files ([path, bytes]), and its entries of the
    // state store ([key, value], as 'folder:' + id). Not when a project of
    // this id is here already (brought before): false
    static async bring({ record, meta, files, state }) {
        const tx = await transaction(['projects', 'files', 'meta', 'state'], 'readwrite');
        if (!tx) throw new Error('this browser does not let the app keep files');
        const projects = tx.objectStore('projects');
        if (await request(projects.getKey(record.id)) !== undefined) return false;
        projects.put(record, record.id);
        if (meta) tx.objectStore('meta').put(meta, record.id);
        for (const [path, data] of files) tx.objectStore('files').put(data, [record.id, path]);
        for (const [key, value] of state) tx.objectStore('state').put(value, key);
        await done(tx);
        return true;
    }

    // Entries of the state store brought along (the accounts, the current
    // project): those not set here
    static async bringState(entries) {
        const tx = await transaction('state', 'readwrite');
        if (!tx) return;
        const store = tx.objectStore('state');
        for (const [key, value] of entries)
            if (await request(store.getKey(key)) === undefined) store.put(value, key);
        await done(tx);
    }

    // Files written by TeX kept across sessions (the page's outputs pane),
    // in the state store: { keep: { path: bool }, files: { path: bytes } }
    static async outputs(id) {
        const tx = await transaction('state').catch(() => null);
        return tx ? (await request(tx.objectStore('state').get('outputs:' + id)) ?? null) : null;
    }
    static async setOutputs(id, value) {
        const tx = await transaction('state', 'readwrite').catch(() => null);
        if (!tx) return;
        if (value) tx.objectStore('state').put(value, 'outputs:' + id);
        else tx.objectStore('state').delete('outputs:' + id);
        await done(tx);
    }

    // The project with this id, else the one used last, else a new one
    static async open(id = null) {
        const db = await openDb();
        if (!db) return Project.loaded(new Project(null, { id: 'local', name: 'Project', bundle: DEFAULT_BUNDLE }));
        const get = async (store, key) => request((await transaction(store)).objectStore(store).get(key));
        let record = id && await get('projects', id);
        if (!record) {
            const current = await get('state', 'current');
            record = current && await get('projects', current);
        }
        if (!record) record = (await Project.list()).sort((a, b) => b.modified - a.modified)[0];
        if (!record) record = await get('projects', await Project.create('My project'));
        const project = new Project(await openDb(), record);
        const tx = await transaction(['files', 'meta', 'state'], 'readwrite');
        const files = tx.objectStore('files'), meta = tx.objectStore('meta');
        const [keys, values, saved] = await Promise.all([
            request(files.getAllKeys(projectKeys(record.id))), request(files.getAll(projectKeys(record.id))),
            request(meta.get(record.id)),
        ]);
        tx.objectStore('state').put(record.id, 'current');
        keys.forEach(([, path], i) => project.files.set(path, values[i]));
        if (saved) Object.assign(project.meta, saved);
        // Created with files: the main file is guessed
        if (project.files.size && !project.files.has(project.meta.main))
            project.setMain(project.guessMain(), { silent: true });
        return Project.loaded(project);
    }

    static loaded(project) {
        // Save pending changes when the page is hidden (or closed)
        document.addEventListener('visibilitychange', () => {
            if (document.visibilityState === 'hidden') project.flush();
        });
        return project;
    }

    // Forget pending changes and save nothing more (the project is deleted)
    discard() {
        clearTimeout(this.saveTimer);
        this.unsaved.clear();
        this.metaUnsaved = false;
        this.db = null;
    }

    async setName(name) {
        this.name = name;
        this.record = { ...this.record, name };
        await Project.update(this.id, { name });
    }

    // Shared as { room, key }, or no more (null)
    async setShare(share) {
        this.share = share;
        this.record = { ...this.record, share: share ?? undefined };
        await Project.update(this.id, { share: share ?? undefined });
    }

    async setBundle(bundle) {
        this.bundle = bundle;
        this.record = { ...this.record, bundle };
        await Project.update(this.id, { bundle });
    }

    async setEngine(engine) {
        this.engine = engine;
        this.record = { ...this.record, engine };
        await Project.update(this.id, { engine });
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

    // Several renames at once (a folder moved): [from, to] pairs
    renameAll(pairs) {
        pairs = pairs.filter(([from, to]) => from !== to && this.files.has(from));
        if (!pairs.length) return;
        const moved = pairs.map(([from, to]) => [from, to, this.files.get(from)]);
        for (const [from] of moved) {
            this.files.delete(from);
            this.save(from, null);
        }
        for (const [from, to, data] of moved) {
            this.files.set(to, data);
            this.save(to, data);
            if (this.meta.main === from) this.meta.main = to;
            if (this.meta.open === from) this.meta.open = to;
        }
        this.saveMeta();
        const to = new Set(moved.map(([, to]) => to));
        this.notify({ put: [...to], remove: moved.map(([from]) => from).filter(p => !to.has(p)) });
    }

    // Several files deleted at once (a folder)
    removeAll(paths) {
        paths = paths.filter(p => this.files.delete(p));
        if (!paths.length) return;
        for (const path of paths) this.save(path, null);
        if (paths.includes(this.meta.main)) this.setMain(this.guessMain(), { silent: true });
        if (paths.includes(this.meta.open)) this.setMeta({ open: null });
        this.notify({ remove: paths });
    }

    // Empty folders, made in the files pane: kept with the project until a
    // file goes in (the files alone say which folders exist)
    folders() {
        return this.meta.folders ?? [];
    }

    setFolders(folders) {
        this.setMeta({ folders: [...new Set(folders)].sort() });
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
        const tx = this.db && await transaction(['files', 'meta'], 'readwrite').catch(() => null);
        if (tx) {
            tx.objectStore('files').delete(projectKeys(this.id));
            tx.objectStore('meta').delete(this.id);
            await done(tx).catch(() => {});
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

    // Resolves once written. The transaction starts at once when it can:
    // flush runs as the page is hidden, maybe closed
    flush(retry = true) {
        clearTimeout(this.saveTimer);
        this.saveTimer = null;
        if (!this.db || (!this.unsaved.size && !this.metaUnsaved)) return Promise.resolve();
        let tx;
        try {
            tx = this.db.transaction(['files', 'meta', 'projects'], 'readwrite');
        } catch (err) {
            // The browser closed the connection: on a new one, the changes
            // still pending
            if (!closing(err) || !retry) return Promise.resolve(console.warn('project: cannot save:', err));
            if (!replaced) dbPromise = null;
            return openDb().then(db => {
                if (!db || !this.db) return;
                this.db = db;
                return this.flush(false);
            });
        }
        const files = tx.objectStore('files');
        for (const [path, data] of this.unsaved) {
            if (data) files.put(data, [this.id, path]);
            else files.delete([this.id, path]);
        }
        if (this.metaUnsaved) tx.objectStore('meta').put({ ...this.meta }, this.id);
        this.record = { ...this.record, name: this.name, modified: Date.now() };
        tx.objectStore('projects').put(this.record, this.id);
        this.unsaved.clear();
        this.metaUnsaved = false;
        return done(tx).catch(err => console.warn('project: cannot save:', err));
    }
}
