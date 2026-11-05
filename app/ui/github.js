// A project committed to a GitHub repository and pulled from it, on demand
// (not as it changes, like ui/sync.js: a commit is a step of its own), and
// the GitHub account of this browser.
//
//   await GitHub.connect(token)          // a personal access token
//   const repo = new GitHubRepo(project, link, hooks)
//   await repo.changes()                 // [{ path, kind: 'added' | 'modified' | 'deleted' }]
//   await repo.behind()                  // the branch moved since the last pull or commit
//   await repo.pull()                    // { applied, removed, conflicts }
//   await repo.commit(message)           // { sha, files, pulled }
//
// link: { repo: 'owner/name', branch, dir, head, tree, base, prefer }, kept
// with the project (Project.setState('github:' + id)). dir: the folder of
// the repository the project is ('' for all of it). head: the commit last
// pulled or made (null before the first), tree its tree. base: path (in the
// project) → { sha, mode? } of the files of head, sha their git blob SHA-1:
// computed here for the project's files too, a file has changed when its
// sha has.
//
// A pull takes what changed in the repository since head; a file changed
// on both sides, the repository's (the project's saved next to it as
// NAME.conflict.EXT, in the project only); on the first pull, link.prefer
// ('folder' or 'project') decides, with no copy. A commit sends what
// changed in the project as one commit, after a pull if the branch moved
// (with a conflict: no commit, to resolve first).
//
// Access is a personal access token (fine-grained: Contents read and
// write, on the repositories of the projects), kept in this browser (the
// state store), for all its projects: GitHub's OAuth needs a secret, and
// its token exchange has no CORS: a server.
//
// Hooks, from the page:
//   before()                 the edits of the editor into the project
//   apply(entries)           [path, bytes] changed there, into the project
//   remove(paths)            deleted there

// (a namespace: a config.js without the entry, older or written by hand, is
// fine)
import * as config from '../config.js';
import { Project } from './project.js';
import { syncedPaths } from './sync.js';

const API = (config.GITHUB ?? 'https://api.github.com').replace(/\/+$/, '');
const MAX_SIZE = 50 * 1024 * 1024;   // larger files of the repository are left out

export const githubAvailable = () => config.GITHUB !== null;

export class GitHubError extends Error {
    constructor(status, message) {
        super(`GitHub: ${message || `HTTP ${status}`}`);
        this.status = status;
    }
}

const hex = buffer => [...new Uint8Array(buffer)].map(b => b.toString(16).padStart(2, '0')).join('');
function toBase64(bytes) {
    if (bytes.toBase64) return bytes.toBase64();
    let s = '';
    for (let i = 0; i < bytes.length; i += 0x8000) s += String.fromCharCode(...bytes.subarray(i, i + 0x8000));
    return btoa(s);
}
const encPath = path => path.split('/').map(encodeURIComponent).join('/');

// The git blob SHA-1 of bytes (what the repository names them by)
const shas = new WeakMap();
export async function blobSha(bytes) {
    let sha = shas.get(bytes);
    if (!sha) {
        const head = new TextEncoder().encode(`blob ${bytes.length}\0`);
        const all = new Uint8Array(head.length + bytes.length);
        all.set(head);
        all.set(bytes, head.length);
        sha = hex(await crypto.subtle.digest('SHA-1', all));
        shas.set(bytes, sha);
    }
    return sha;
}

const conflictName = path => {
    const dot = path.lastIndexOf('.');
    return dot > path.lastIndexOf('/') ? `${path.slice(0, dot)}.conflict${path.slice(dot)}` : `${path}.conflict`;
};

// The account of this browser: { token, login }
let account;
async function loadAccount() {
    if (account === undefined) account = await Project.state('github') ?? null;
    return account;
}
async function saveAccount(value) {
    account = value;
    await Project.setState('github', value);
}

// A call to the API: JSON in and out, or the bytes of a blob (raw). Not
// cached: the browser asks again with the ETag, an answer 304 is free.
async function call(path, { method = 'GET', body, raw = false, token } = {}) {
    token ??= (await loadAccount())?.token;
    if (!token) throw new GitHubError(401, 'not connected');
    const headers = { Authorization: `Bearer ${token}`, Accept: raw ? 'application/vnd.github.raw+json' : 'application/vnd.github+json' };
    if (body !== undefined) headers['Content-Type'] = 'application/json';
    const response = await fetch(API + path, {
        method, headers, cache: 'no-cache', body: body === undefined ? undefined : JSON.stringify(body),
    });
    if (response.ok) return raw ? new Uint8Array(await response.arrayBuffer()) : response.status === 204 ? null : response.json();
    const text = await response.text();
    let message = text;
    try { message = JSON.parse(text).message ?? text; } catch {}
    // A fine-grained token without the permission it needs
    if (response.status === 403 && /not accessible by (personal access|integration)/i.test(message))
        message = 'the token lacks the permission Contents: Read and write on this repository '
            + '(to add in the token\'s settings on GitHub: Permissions, Contents)';
    throw new GitHubError(response.status, message);
}

export const GitHub = {
    async connected() { return !!await loadAccount(); },
    async login() { return (await loadAccount())?.login ?? null; },

    // Checked (its user), then kept
    async connect(token) {
        const user = await call('/user', { token });
        await saveAccount({ token, login: user.login });
        return user.login;
    },
    async disconnect() { await saveAccount(null); },

    // The repositories the token reaches, last pushed first: [{ name, branch }]
    async repos() {
        const list = await call('/user/repos?per_page=100&sort=pushed');
        return list.map(r => ({ name: r.full_name, branch: r.default_branch }));
    },
    // { name, branch (the default), push (allowed) }
    async repo(name) {
        const r = await call(`/repos/${encPath(name)}`);
        return { name: r.full_name, branch: r.default_branch, push: r.permissions?.push !== false };
    },
    async branches(name) {
        return (await call(`/repos/${encPath(name)}/branches?per_page=100`)).map(b => b.name);
    },
    // A new branch, at the commit sha
    async createBranch(name, branch, sha) {
        await call(`/repos/${encPath(name)}/git/refs`, { method: 'POST', body: { ref: `refs/heads/${branch}`, sha } });
    },
    async head(name, branch) {
        try {
            return (await call(`/repos/${encPath(name)}/git/ref/heads/${encPath(branch)}`)).object.sha;
        } catch (err) {
            if (err.status === 404 || err.status === 409) return null;   // no such branch; an empty repository
            throw err;
        }
    },
};

export class GitHubRepo {
    constructor(project, link, hooks) {
        this.project = project;
        this.link = link;
        this.hooks = hooks;
        this.r = `/repos/${encPath(link.repo)}`;
    }

    get name() { return this.link.repo + (this.link.dir ? `/${this.link.dir}` : ''); }
    get where() { return `${this.name} (${this.link.branch})`; }

    save() { return Project.setState('github:' + this.project.id, this.link); }

    toRepo(path) { return this.link.dir ? `${this.link.dir}/${path}` : path; }

    // The files of a commit under dir, synced: { tree, files: path → { sha, mode } }
    async list(commit) {
        const { tree } = await call(`${this.r}/git/commits/${commit}`);
        const t = await call(`${this.r}/git/trees/${tree.sha}?recursive=1`);
        if (t.truncated) throw new GitHubError(0, 'the repository has too many files');
        const prefix = this.link.dir ? this.link.dir + '/' : '';
        const all = new Map();
        for (const e of t.tree)
            if (e.type === 'blob' && e.mode !== '120000' && e.path.startsWith(prefix) && !(e.size > MAX_SIZE))
                all.set(e.path.slice(prefix.length), { sha: e.sha, mode: e.mode });
        const files = new Map(syncedPaths([...all.keys()]).map(p => [p, all.get(p)]));
        return { tree: t.sha, files };
    }

    blob(sha) { return call(`${this.r}/git/blobs/${sha}`, { raw: true }); }

    head() { return GitHub.head(this.link.repo, this.link.branch); }

    async behind() {
        const head = await this.head();
        if (!head && this.link.head) throw new GitHubError(404, `the branch ${this.link.branch} is gone`);
        return head !== this.link.head;
    }

    // The project's files that are synced: path → bytes
    local() {
        this.hooks.before();
        const files = this.project.files;
        return new Map(syncedPaths([...files.keys()]).map(p => [p, files.get(p)]));
    }

    async changes() {
        const local = this.local(), base = this.link.base, out = [];
        for (const [path, data] of local) {
            const known = base[path];
            if (!known) out.push({ path, kind: 'added', data });
            else if (await blobSha(data) !== known.sha) out.push({ path, kind: 'modified', data });
        }
        for (const path of Object.keys(base)) if (!local.has(path)) out.push({ path, kind: 'deleted' });
        return out.sort((a, b) => a.path < b.path ? -1 : a.path > b.path ? 1 : 0);
    }

    async pull() {
        const head = await this.head();
        if (!head && this.link.head) throw new GitHubError(404, `the branch ${this.link.branch} is gone`);
        if (head === this.link.head) return { applied: 0, removed: 0, conflicts: 0 };
        const { tree, files: there } = await this.list(head);
        const base = this.link.base, first = !this.link.head, here = this.local();
        const entryOf = file => ({ sha: file.sha, ...(file.mode !== '100644' && { mode: file.mode }) });

        // What to do: [path, bytes or null (removed), the project's bytes
        // expected, the base entry after (null: none), a conflict copy?]
        const ops = [], next = { ...base };
        let conflicts = 0;
        for (const path of new Set([...there.keys(), ...Object.keys(base)])) {
            const known = base[path], file = there.get(path), app = here.get(path) ?? null;
            if (file ? known?.sha === file.sha : !known) continue;            // unchanged there
            const appSha = app && await blobSha(app);
            if ((appSha ?? null) === (file?.sha ?? null)) {                   // the same on both sides
                if (file) next[path] = entryOf(file); else delete next[path];
                continue;
            }
            const appChanged = known ? appSha !== known.sha : !!app;
            if (!appChanged) ops.push([path, file, app, false]);              // changed there only
            else if (!file) delete next[path];                                // deleted there, edited here: kept
            else if (!app) ops.push([path, file, null, false]);               // deleted here, edited there: kept
            else if (first && this.link.prefer === 'project') next[path] = entryOf(file);   // kept: a change to commit
            else { ops.push([path, file, app, !first]); if (!first) conflicts++; }
        }
        const fetched = await Promise.all(ops.map(([, file]) => file && this.blob(file.sha)));

        // Into the project, unless edited meanwhile (then: left for the next
        // pull, its base as it was): checked and applied at once
        const now = this.local(), entries = [], removed = [];
        ops.forEach(([path, file, app, copy], i) => {
            if (!sameBytes(now.get(path) ?? null, app)) {
                if (base[path]) next[path] = base[path]; else delete next[path];
                if (copy) conflicts--;
                return;
            }
            if (file) {
                entries.push([path, fetched[i]]);
                next[path] = entryOf(file);
                if (copy) entries.push([conflictName(path), app]);
            } else {
                if (app) removed.push(path);
                delete next[path];
            }
        });
        if (entries.length) this.hooks.apply(entries);
        if (removed.length) this.hooks.remove(removed);
        // The files written before the base that says so (a reload in
        // between: they would look changed here, and a commit undo the pull)
        await this.project.flush();
        Object.assign(this.link, { head, tree, base: next });
        await this.save();
        return { applied: entries.length, removed: removed.length, conflicts };
    }

    // The project's changes as one commit on the branch (pulled first if it
    // moved; a conflict then: no commit)
    async commit(message) {
        let pulled = null;
        for (let attempt = 0; ; attempt++) {
            let head = await this.head();
            if (!head && this.link.head) throw new GitHubError(404, `the branch ${this.link.branch} is gone`);
            if (head !== this.link.head) {
                pulled = await this.pull();
                if (pulled.conflicts) return { sha: null, files: 0, pulled };
                head = this.link.head;
            }
            const changes = await this.changes();
            if (!changes.length) return { sha: null, files: 0, pulled };
            const base = { ...this.link.base };
            let tree = this.link.tree, parents = [head], force = false, rest = changes;

            // An empty repository: the API makes no commit there but through
            // a file's contents; then all of them in one root commit instead
            if (!head) {
                const [one] = changes;
                const put = await call(`${this.r}/contents/${encPath(this.toRepo(one.path))}`, {
                    method: 'PUT', body: { message, content: toBase64(one.data), branch: this.link.branch },
                });
                base[one.path] = { sha: put.content.sha };
                head = put.commit.sha;
                tree = put.commit.tree.sha;
                rest = changes.slice(1);
                parents = [];
                force = true;
            }

            if (rest.length) {
                const entries = [];
                for (const c of rest) {
                    const mode = base[c.path]?.mode ?? '100644';
                    if (c.kind === 'deleted') {
                        entries.push({ path: this.toRepo(c.path), mode, type: 'blob', sha: null });
                        delete base[c.path];
                        continue;
                    }
                    const { sha } = await call(`${this.r}/git/blobs`, {
                        method: 'POST', body: { content: toBase64(c.data), encoding: 'base64' },
                    });
                    entries.push({ path: this.toRepo(c.path), mode, type: 'blob', sha });
                    base[c.path] = { sha, ...(mode !== '100644' && { mode }) };
                }
                tree = (await call(`${this.r}/git/trees`, { method: 'POST', body: { base_tree: tree, tree: entries } })).sha;
                const commit = await call(`${this.r}/git/commits`, { method: 'POST', body: { message, tree, parents } });
                try {
                    await call(`${this.r}/git/refs/heads/${encPath(this.link.branch)}`, {
                        method: 'PATCH', body: { sha: commit.sha, force },
                    });
                } catch (err) {
                    // Moved meanwhile: pulled, and again
                    if (err.status === 422 && !force && attempt < 2) continue;
                    throw err;
                }
                head = commit.sha;
            }
            Object.assign(this.link, { head, tree, base });
            await this.save();
            return { sha: head, files: changes.length, pulled };
        }
    }
}

function sameBytes(a, b) {
    if (a === b) return true;
    if (!a || !b || a.length !== b.length) return false;
    for (let i = 0; i < a.length; i++) if (a[i] !== b[i]) return false;
    return true;
}
