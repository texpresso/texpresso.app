// A project synced with a remote copy, both ways: a folder on disk
// (ui/folder.js) or a folder of Dropbox (ui/dropbox.js).
//
//   const sync = new Sync(project, link, remote, hooks);  // link: see Project.folder
//   sync.start() / sync.stop() / sync.request()           // request: a pass soon
//
// A pass compares each file with the version last synced (link.base: path →
// { hash, stamp }, kept with the project; stamp: what the remote says of its
// version, that changes with it): a file changed on one side only goes to
// the other, deleted or not. Changed on both: the same contents are fine;
// otherwise, on the first pass, link.prefer ('folder' or 'project') decides,
// and after it the remote's version wins and the project's is written next
// to it as NAME.conflict.EXT. Passes run every remote.pollMs while the page
// is visible, when the remote says it changed (remote.watch), when the page
// gets the focus, and soon after a change in the project.
//
// A pass removing more than a few files, and most of those synced, asks
// first (a project reset, a folder emptied or moved away).
//
// The remote:
//   name, where              its name ('proj'); 'the folder proj', in sentences
//   pollMs                   between passes
//   permitted(prompt) → bool access granted (prompt: may ask, from a click)
//   list() → Map             path → { stamp, size, read() → bytes } (all files)
//   write(path, bytes, listed) → stamp, or null if it changed there meanwhile
//                            (listed: { stamp } of the version it replaces, if any)
//   remove(path, known)      (known: its base entry; gone already: fine)
//   failure(err)             'permission', 'gone', or null (other errors)
//   watch(f) / unwatch()     optional: f() when the remote changes
//
// Hooks, from the page:
//   before()                 the edits of the editor into the project
//   apply(entries)           [path, bytes] changed there, into the project
//                            (the open file through the editor)
//   remove(paths)            deleted there
//   confirm(text) → bool     before removing many files
//   status(state, text)      'synced', 'syncing', 'conflict', 'error',
//                            'permission' (to reconnect, from a click), 'stopped'

import { Project, extension } from './project.js';

const MAX_SIZE = 50 * 1024 * 1024;   // larger files are left out
const MANY = 5;                      // removing more files than this, and most, asks

// Not synced: hidden files and folders, outputs of a desktop LaTeX
const IGNORED_DIRS = new Set(['node_modules', '__pycache__']);
const OUTPUTS = new Set(['aux', 'log', 'out', 'toc', 'lof', 'lot', 'fls', 'fdb_latexmk', 'synctex', 'bcf',
    'blg', 'nav', 'snm', 'vrb', 'xdv', 'dvi', 'ilg', 'run.xml', 'synctex.gz']);

export const ignoredDir = name => name.startsWith('.') || IGNORED_DIRS.has(name);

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

// The paths of a remote that are synced (for the first link)
export function syncedPaths(paths) {
    const stems = new Set(paths.filter(p => extension(p) === 'tex').map(p => p.slice(0, -4)));
    return paths.filter(p => !ignored(p, stems));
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

export class Sync {
    constructor(project, link, remote, hooks) {
        this.project = project;
        this.link = link;
        this.remote = remote;
        this.hooks = hooks;
        this.timer = null;
        this.running = null;
        this.again = false;
        this.stopped = true;
        this.onFocus = () => this.request(0);
        this.subscribed = false;
    }

    get name() { return this.remote.name; }

    permitted(prompt = false) { return this.remote.permitted(prompt); }

    async start() {
        if (!await this.permitted().catch(() => false)) {
            this.hooks.status('permission', `Reconnect ${this.name}`);
            return false;
        }
        this.stopped = false;
        window.addEventListener('focus', this.onFocus);
        if (!this.subscribed) this.project.onChange(() => this.stopped || this.request(300));
        this.subscribed = true;
        this.remote.watch?.(() => this.request(0));
        this.request(0);
        return true;
    }

    stop() {
        this.stopped = true;
        clearTimeout(this.timer);
        window.removeEventListener('focus', this.onFocus);
        this.remote.unwatch?.();
    }

    // A pass in ms (or the next one, if sooner)
    request(ms = this.remote.pollMs) {
        if (this.stopped) return;
        const poll = this.remote.pollMs;
        if (this.running) { if (ms < poll) this.again = true; return; }
        if (this.timer && this.due <= performance.now() + ms) return;
        clearTimeout(this.timer);
        this.due = performance.now() + ms;
        this.timer = setTimeout(() => {
            this.timer = null;
            if (document.visibilityState === 'hidden' && ms >= poll) return this.request();
            this.running = this.pass().catch(err => this.failed(err)).finally(() => {
                this.running = null;
                const again = this.again;
                this.again = false;
                this.request(again ? 0 : poll);
            });
        }, ms);
    }

    async failed(err) {
        console.warn('sync:', err);
        const failure = this.remote.failure(err) ??
            (await this.permitted().catch(() => false) ? null : 'permission');
        if (failure === 'permission') {
            this.stop();
            this.hooks.status('permission', `Reconnect ${this.name}`);
        } else if (failure === 'gone') {
            this.stop();
            this.hooks.status('error', `${this.name} is gone`);
        } else
            this.hooks.status('error', `${this.name}: ${err?.message ?? err}`);
    }

    async pass() {
        this.hooks.before();
        const project = this.project, base = this.link.base, remote = this.remote;
        const there = await remote.list();
        const stems = new Set([...there.keys(), ...project.files.keys()]
            .filter(p => extension(p) === 'tex').map(p => p.slice(0, -4)));
        const paths = new Set([...there.keys(), ...project.files.keys(), ...Object.keys(base)]);
        const first = Object.keys(base).length === 0;

        const toProject = [], removeHere = [], toRemote = [], removeThere = [];
        let conflicts = 0, changed = false;
        for (const path of paths) {
            if (ignored(path, stems)) continue;
            const known = base[path], file = there.get(path), app = project.files.get(path);
            if (file && file.size > MAX_SIZE) continue;
            const remoteChanged = file ? !known || file.stamp !== known.stamp : !!known;
            const appHash = app ? await hashOf(app) : null;
            const appChanged = app ? !known || appHash !== known.hash : !!known;
            if (!remoteChanged && !appChanged) continue;

            const read = async () => {
                const data = await file.read();
                return { data, hash: await hashOf(data), stamp: file.stamp };
            };
            if (!appChanged) {
                // Changed there only
                if (!file) removeHere.push(path);
                else {
                    const got = await read();
                    if (got.hash === appHash) { base[path] = { hash: got.hash, stamp: got.stamp }; changed = true; }
                    else toProject.push([path, got, app]);
                }
            } else if (!remoteChanged) {
                // Changed here only
                if (!app) removeThere.push(path);
                else toRemote.push([path, app, appHash]);
            } else if (!file && !app) {
                delete base[path];
                changed = true;
            } else if (!file) {
                toRemote.push([path, app, appHash]);         // edited here, deleted there: kept
            } else {
                const got = await read();
                if (!app) toProject.push([path, got, null]); // deleted here, edited there: kept
                else if (got.hash === appHash) { base[path] = { hash: got.hash, stamp: got.stamp }; changed = true; }
                else if (first && this.link.prefer === 'project') toRemote.push([path, app, appHash]);
                else {
                    toProject.push([path, got, app]);
                    if (!first) { toRemote.push([conflictName(path), app, null]); conflicts++; }
                }
            }
        }

        // Many removals at once: asked, and refused, the sync stops (it
        // would bring the files back), nothing removed
        const synced = Object.keys(base).length;
        const many = n => n > MANY && n > synced / 2;
        if ((many(removeThere.length) && !this.hooks.confirm(
                `Delete ${removeThere.length} files of ${remote.where}, removed from the project?`)) ||
            (many(removeHere.length) && !this.hooks.confirm(
                `Remove ${removeHere.length} files from the project, deleted from ${remote.where}?`))) {
            this.stop();
            await Project.setFolder(project.id, null);
            this.hooks.status('stopped', `No longer synced with ${this.name}: nothing was deleted`);
            return;
        }

        if (toRemote.length || removeThere.length || toProject.length || removeHere.length)
            this.hooks.status('syncing', `Syncing with ${this.name}…`);

        for (const [path, data, hash] of toRemote) {
            // Written over the version listed, if any: changed since, it is not
            const listed = there.get(path);
            const stamp = await remote.write(path, data, listed && { stamp: listed.stamp });
            if (stamp === null) { this.again = true; continue; }   // changed there meanwhile: next pass
            // (a conflict copy is not in the project: the next pass brings it)
            if (hash) base[path] = { hash, stamp };
            changed = true;
        }
        for (const path of removeThere) {
            await remote.remove(path, base[path]);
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
            base[path] = { hash: got.hash, stamp: got.stamp };
        }
        if (entries.length) { this.hooks.apply(entries); changed = true; }
        if (removeHere.length) {
            this.hooks.remove(removeHere);
            for (const path of removeHere) delete base[path];
            changed = true;
        }

        // The files written before the base that says so (a reload in
        // between: they would look changed here, and go back there)
        if (changed) {
            await project.flush();
            await Project.setFolder(project.id, this.link);
        }
        if (conflicts)
            this.hooks.status('conflict', `${conflicts} file(s) changed both here and in ${remote.where}: `
                + `the version there is kept, the project's saved as NAME.conflict.EXT`);
        else this.hooks.status('synced', `Synced with ${this.name}`);
    }
}
