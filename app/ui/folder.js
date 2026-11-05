// A project synced with a folder on disk, both ways (the File System Access
// API: Chrome, Edge and Opera on desktop).
//
//   if (folderSupported()) ...
//   const sync = new FolderSync(project, link, hooks);  // link: see Project.folder
//   sync.start() / sync.stop() / sync.request()         // request: a pass soon
//
// A pass compares each file with the version last synced (link.base: path →
// { hash, mtime, size }, kept with the project): a file changed on one side
// only goes to the other, deleted or not. Changed on both: the same contents
// are fine; otherwise, on the first pass, link.prefer ('folder' or
// 'project') decides, and after it the folder's version wins and the
// project's is written next to it as NAME.conflict.EXT. Passes run every
// POLL_MS while the page is visible (there is no reliable way yet to be told
// of changes on disk), when it gets the focus, and soon after a change in
// the project.
//
// A pass removing more than a few files, and most of those synced, asks
// first (a project reset, a folder emptied or moved away).
//
// Hooks, from the page:
//   before()                 the edits of the editor into the project
//   apply(entries)           [path, bytes] changed on disk, into the project
//                            (the open file through the editor)
//   remove(paths)            deleted on disk
//   confirm(text) → bool     before removing many files
//   status(state, text)      'synced', 'syncing', 'conflict', 'error',
//                            'permission' (to reconnect, from a click), 'stopped'

import { Project, extension } from './project.js';

export const folderSupported = () => typeof globalThis.showDirectoryPicker === 'function';

const POLL_MS = 2000;
const MAX_SIZE = 50 * 1024 * 1024;   // larger files are left out
const MANY = 5;                      // removing more files than this, and most, asks

// Not synced: hidden files and folders, outputs of a desktop LaTeX
const IGNORED_DIRS = new Set(['node_modules', '__pycache__']);
const OUTPUTS = new Set(['aux', 'log', 'out', 'toc', 'lof', 'lot', 'fls', 'fdb_latexmk', 'synctex', 'bcf',
    'blg', 'nav', 'snm', 'vrb', 'xdv', 'dvi', 'ilg', 'run.xml', 'synctex.gz']);

function ignored(path, texStems) {
    const parts = path.split('/');
    const name = parts.at(-1);
    if (parts.some(p => p.startsWith('.')) || parts.slice(0, -1).some(p => IGNORED_DIRS.has(p) || p.startsWith('_minted')))
        return true;
    const lower = name.toLowerCase();
    if (lower.endsWith('.synctex.gz') || lower.endsWith('.run.xml')) return true;
    const ext = extension(name);
    if (OUTPUTS.has(ext)) return true;
    // The PDF of a document, next to its source
    return ext === 'pdf' && texStems.has(path.slice(0, -4));
}

const hashes = new WeakMap();   // bytes → hex SHA-256
async function hashOf(bytes) {
    let hash = hashes.get(bytes);
    if (!hash) {
        const digest = new Uint8Array(await crypto.subtle.digest('SHA-256', bytes));
        hash = [...digest].map(b => b.toString(16).padStart(2, '0')).join('');
        hashes.set(bytes, hash);
    }
    return hash;
}

// path → FileSystemFileHandle of the files under dir
async function walk(dir, prefix = '', out = new Map()) {
    for await (const [name, handle] of dir.entries()) {
        if (name.startsWith('.') || IGNORED_DIRS.has(name)) continue;
        if (handle.kind === 'directory') await walk(handle, prefix + name + '/', out);
        else out.set(prefix + name, handle);
    }
    return out;
}

// The paths of a folder that are synced (for the first link)
export async function folderPaths(handle) {
    const paths = [...(await walk(handle)).keys()];
    const stems = new Set(paths.filter(p => extension(p) === 'tex').map(p => p.slice(0, -4)));
    return paths.filter(p => !ignored(p, stems));
}

async function parentOf(root, path, create) {
    let dir = root;
    const parts = path.split('/');
    for (const part of parts.slice(0, -1)) dir = await dir.getDirectoryHandle(part, { create });
    return [dir, parts.at(-1)];
}

function sameBytes(a, b) {
    if ((a ?? null) === (b ?? null)) return true;   // (both absent too)
    if (!a || !b || a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) if (a[i] !== b[i]) return false;
    return true;
}

const conflictName = path => {
    const dot = path.lastIndexOf('.');
    return dot > path.lastIndexOf('/') ? `${path.slice(0, dot)}.conflict${path.slice(dot)}` : `${path}.conflict`;
};

export class FolderSync {
    constructor(project, link, hooks) {
        this.project = project;
        this.link = link;
        this.hooks = hooks;
        this.timer = null;
        this.running = null;
        this.again = false;
        this.stopped = true;
        this.onFocus = () => this.request(0);
        this.unsubscribe = null;
    }

    get name() { return this.link.handle.name; }

    // Permission to read and write, asked if needed (prompt: only from a
    // click). Granted for the session, or for good in an installed app.
    async permitted(prompt = false) {
        const mode = { mode: 'readwrite' };
        if (await this.link.handle.queryPermission(mode) === 'granted') return true;
        return prompt && await this.link.handle.requestPermission(mode) === 'granted';
    }

    async start() {
        if (!await this.permitted()) {
            this.hooks.status('permission', `Reconnect ${this.name}`);
            return false;
        }
        this.stopped = false;
        window.addEventListener('focus', this.onFocus);
        if (!this.unsubscribe) this.project.onChange(() => this.stopped || this.request(300));
        this.unsubscribe = true;
        this.request(0);
        return true;
    }

    stop() {
        this.stopped = true;
        clearTimeout(this.timer);
        window.removeEventListener('focus', this.onFocus);
    }

    // A pass in ms (or the next one, if sooner)
    request(ms = POLL_MS) {
        if (this.stopped) return;
        if (this.running) { if (ms < POLL_MS) this.again = true; return; }
        if (this.timer && this.due <= performance.now() + ms) return;
        clearTimeout(this.timer);
        this.due = performance.now() + ms;
        this.timer = setTimeout(() => {
            this.timer = null;
            if (document.visibilityState === 'hidden' && ms >= POLL_MS) return this.request();
            this.running = this.pass().catch(err => this.failed(err)).finally(() => {
                this.running = null;
                const again = this.again;
                this.again = false;
                this.request(again ? 0 : POLL_MS);
            });
        }, ms);
    }

    async failed(err) {
        console.warn('folder:', err);
        if (err?.name === 'NotAllowedError' || !await this.permitted().catch(() => false)) {
            this.stop();
            this.hooks.status('permission', `Reconnect ${this.name}`);
        } else if (err?.name === 'NotFoundError') {
            this.stop();
            this.hooks.status('error', `${this.name} is gone`);
        } else
            this.hooks.status('error', `${this.name}: ${err?.message ?? err}`);
    }

    async pass() {
        this.hooks.before();
        const project = this.project, base = this.link.base;
        const disk = await walk(this.link.handle);
        const stems = new Set([...disk.keys(), ...project.files.keys()]
            .filter(p => extension(p) === 'tex').map(p => p.slice(0, -4)));
        const paths = new Set([...disk.keys(), ...project.files.keys(), ...Object.keys(base)]);
        const first = Object.keys(base).length === 0;

        const toProject = [], removeHere = [], toDisk = [], removeThere = [];
        let conflicts = 0, changed = false;
        for (const path of paths) {
            if (ignored(path, stems)) continue;
            const known = base[path], handle = disk.get(path), app = project.files.get(path);
            const file = handle ? await handle.getFile() : null;
            if (file && file.size > MAX_SIZE) continue;
            const diskChanged = file ? !known || file.lastModified !== known.mtime || file.size !== known.size : !!known;
            const appHash = app ? await hashOf(app) : null;
            const appChanged = app ? !known || appHash !== known.hash : !!known;
            if (!diskChanged && !appChanged) continue;

            const read = async () => {
                const data = new Uint8Array(await file.arrayBuffer());
                return { data, hash: await hashOf(data), mtime: file.lastModified, size: file.size };
            };
            if (!appChanged) {
                // Changed on disk only
                if (!file) removeHere.push(path);
                else {
                    const got = await read();
                    if (got.hash === appHash) { base[path] = { hash: got.hash, mtime: got.mtime, size: got.size }; changed = true; }
                    else toProject.push([path, got, app]);
                }
            } else if (!diskChanged) {
                // Changed here only
                if (!app) removeThere.push(path);
                else toDisk.push([path, app, appHash]);
            } else if (!file && !app) {
                delete base[path];
                changed = true;
            } else if (!file) {
                toDisk.push([path, app, appHash]);           // edited here, deleted there: kept
            } else {
                const got = await read();
                if (!app) toProject.push([path, got, null]); // deleted here, edited there: kept
                else if (got.hash === appHash) { base[path] = { hash: got.hash, mtime: got.mtime, size: got.size }; changed = true; }
                else if (first && this.link.prefer === 'project') toDisk.push([path, app, appHash]);
                else {
                    toProject.push([path, got, app]);
                    if (!first) { toDisk.push([conflictName(path), app, null]); conflicts++; }
                }
            }
        }

        // Many removals at once: asked, and refused, the sync stops (it
        // would bring the files back), nothing removed
        const synced = Object.keys(base).length;
        const many = n => n > MANY && n > synced / 2;
        if ((many(removeThere.length) && !this.hooks.confirm(
                `Delete ${removeThere.length} files of the folder ${this.name}, removed from the project?`)) ||
            (many(removeHere.length) && !this.hooks.confirm(
                `Remove ${removeHere.length} files from the project, deleted from the folder ${this.name}?`))) {
            this.stop();
            await Project.setFolder(project.id, null);
            this.hooks.status('stopped', `No longer synced with ${this.name}: nothing was deleted`);
            return;
        }

        if (toDisk.length || removeThere.length || toProject.length || removeHere.length)
            this.hooks.status('syncing', `Syncing with ${this.name}…`);

        for (const [path, data, hash] of toDisk) {
            const [dir, name] = await parentOf(this.link.handle, path, true);
            const handle = await dir.getFileHandle(name, { create: true });
            const writable = await handle.createWritable();
            await writable.write(data);
            await writable.close();
            // (a conflict copy is not in the project: the next pass brings it)
            if (hash) {
                const file = await handle.getFile();
                base[path] = { hash, mtime: file.lastModified, size: file.size };
            }
            changed = true;
        }
        for (const path of removeThere) {
            try {
                const [dir, name] = await parentOf(this.link.handle, path, false);
                await dir.removeEntry(name);
            } catch (err) {
                if (err?.name !== 'NotFoundError') throw err;
            }
            delete base[path];
            changed = true;
        }

        // Into the project, unless edited meanwhile (the next pass sees both
        // changed): checked and applied at once, nothing typed in between
        this.hooks.before();
        const entries = [];
        for (const [path, got, expected] of toProject) {
            if (!sameBytes(project.files.get(path), expected)) continue;
            entries.push([path, got.data]);
            base[path] = { hash: got.hash, mtime: got.mtime, size: got.size };
        }
        if (entries.length) { this.hooks.apply(entries); changed = true; }
        if (removeHere.length) {
            this.hooks.remove(removeHere);
            for (const path of removeHere) delete base[path];
            changed = true;
        }

        if (changed) await Project.setFolder(project.id, this.link);
        if (conflicts)
            this.hooks.status('conflict', `${conflicts} file(s) changed both here and in ${this.name}: `
                + `the folder's version is kept, the project's saved as NAME.conflict.EXT`);
        else this.hooks.status('synced', `Synced with ${this.name}`);
    }
}
