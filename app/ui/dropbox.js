// A folder of Dropbox a project is synced with, both ways: a remote of
// ui/sync.js, and the Dropbox account of this browser.
//
//   if (dropboxAvailable()) ...                 // an app key in config.js
//   await Dropbox.connect()                     // from a click: a window to log in
//   new Sync(project, link, new DropboxRemote(link), hooks)   // link: { kind: 'dropbox', path, base, prefer }
//
// Login is OAuth 2 with PKCE: no secret, nothing on our server. The window
// logs in on dropbox.com, which sends it back to dropbox.html with a code;
// it passes the code on through a BroadcastChannel (the page is
// cross-origin isolated: the window loses its opener on the way). The
// tokens (an access token for 4 hours, a refresh token for good) are kept
// in this browser (the state store), for all its projects.
//
// A file's stamp is its revision (rev). The folder is listed once, then
// only its changes (a cursor); a long poll on the cursor says when it
// changes. A write replaces the revision listed only (otherwise: null, the
// next pass sees both changed), a deletion the revision synced.

// (a namespace: a config.js without the entry, older or written by hand, is
// fine)
import * as config from '../config.js';
import { Project } from './project.js';
import { ignoredDir, syncedPaths } from './sync.js';

const DROPBOX = config.DROPBOX ?? null;
const API = DROPBOX?.api ?? 'https://api.dropboxapi.com';
const CONTENT = DROPBOX?.content ?? 'https://content.dropboxapi.com';
const NOTIFY = DROPBOX?.notify ?? 'https://notify.dropboxapi.com';
const AUTHORIZE = DROPBOX?.authorize ?? 'https://www.dropbox.com/oauth2/authorize';
const REDIRECT = new URL('../dropbox.html', import.meta.url).href;
const CHANNEL = 'texpresso-dropbox';

const POLL_MS = 60000;      // the long poll says sooner
const LONGPOLL_S = 120;

export const dropboxAvailable = () => !!DROPBOX?.appKey;

export class DropboxError extends Error {
    constructor(status, summary, retryAfter) {
        super(`Dropbox: ${summary || `HTTP ${status}`}`);
        this.status = status;
        this.summary = summary ?? '';
        this.retryAfter = retryAfter;
    }
}

const sleep = ms => new Promise(r => setTimeout(r, ms));
const base64url = bytes => btoa(String.fromCharCode(...bytes)).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
// JSON in an HTTP header: ASCII only
const headerJson = value => JSON.stringify(value).replace(/[\u007f-￿]/g,
    c => '\\u' + c.charCodeAt(0).toString(16).padStart(4, '0'));

// The account of this browser: { access, expires, refresh, name }
let account;
let refreshing = null;

async function loadAccount() {
    if (account === undefined) account = await Project.state('dropbox') ?? null;
    return account;
}

async function saveAccount(value) {
    account = value;
    await Project.setState('dropbox', value);
}

async function tokenRequest(params) {
    const response = await fetch(`${API}/oauth2/token`, {
        method: 'POST',
        headers: { 'Content-Type': 'application/x-www-form-urlencoded' },
        body: new URLSearchParams({ client_id: DROPBOX.appKey, ...params }),
    });
    const json = await response.json().catch(() => ({}));
    if (!response.ok) throw new DropboxError(response.status, json.error_description ?? json.error);
    return json;
}

// A valid access token, refreshed if needed (null: not connected)
async function accessToken(force = false) {
    const acc = await loadAccount();
    if (!acc) return null;
    if (!force && acc.expires > Date.now() + 60000) return acc.access;
    refreshing ??= tokenRequest({ grant_type: 'refresh_token', refresh_token: acc.refresh })
        .then(t => saveAccount({ ...acc, access: t.access_token, expires: Date.now() + t.expires_in * 1000 }))
        .catch(async err => {
            // The refresh token revoked (unlinked on dropbox.com): logged out
            if (err.status === 400 || err.status === 401) await saveAccount(null);
            throw err;
        })
        .finally(() => { refreshing = null; });
    await refreshing;
    return account?.access ?? null;
}

// A call to the API: rpc (JSON in and out), or content (arg in a header,
// bytes in or out). Token refused: refreshed once; too many requests:
// waited for.
async function call(host, endpoint, { arg, body, json = true } = {}) {
    for (let attempt = 0; ; attempt++) {
        const token = await accessToken(attempt === 1);
        if (!token) throw new DropboxError(401, 'not connected');
        const headers = { Authorization: `Bearer ${token}` };
        let payload;
        if (host === CONTENT) {
            headers['Dropbox-API-Arg'] = headerJson(arg ?? null);
            if (body) { headers['Content-Type'] = 'application/octet-stream'; payload = body; }
        } else if (arg !== undefined) {
            headers['Content-Type'] = 'application/json';
            payload = JSON.stringify(arg);
        }
        const response = await fetch(`${host}/2/${endpoint}`, { method: 'POST', headers, body: payload });
        if (response.ok) return json ? response.json() : new Uint8Array(await response.arrayBuffer());
        const text = await response.text();
        let summary = text;
        try { summary = JSON.parse(text).error_summary ?? text; } catch {}
        const retry = Number(response.headers.get('Retry-After')) || 0;
        // Expired (or revoked: then the refresh fails too, and logs out)
        if (response.status === 401 && attempt === 0) continue;
        if (response.status === 429 && attempt < 5) { await sleep((retry || 2 ** attempt) * 1000); continue; }
        throw new DropboxError(response.status, summary, retry);
    }
}
const rpc = (endpoint, arg) => call(API, endpoint, { arg });

export const Dropbox = {
    async connected() { return !!await loadAccount(); },
    async accountName() { return (await loadAccount())?.name ?? null; },

    // Log in, in a window (from a click: popups are allowed then)
    async connect() {
        const verifier = base64url(crypto.getRandomValues(new Uint8Array(48)));
        const challenge = base64url(new Uint8Array(await crypto.subtle.digest('SHA-256', new TextEncoder().encode(verifier))));
        const state = base64url(crypto.getRandomValues(new Uint8Array(16)));
        const url = new URL(AUTHORIZE);
        for (const [k, v] of Object.entries({
            client_id: DROPBOX.appKey, response_type: 'code', code_challenge: challenge,
            code_challenge_method: 'S256', token_access_type: 'offline', redirect_uri: REDIRECT, state,
        })) url.searchParams.set(k, v);
        const channel = new BroadcastChannel(CHANNEL);
        const got = new Promise((resolve, reject) => {
            channel.onmessage = e => {
                if (e.data?.state !== state) return;
                if (e.data.error) reject(new DropboxError(0, e.data.error === 'access_denied' ? 'access refused' : e.data.error));
                else resolve(e.data.code);
            };
        });
        const popup = window.open(url, 'texpresso-dropbox', 'popup,width=600,height=720');
        if (!popup) { channel.close(); throw new DropboxError(0, 'the login window was blocked: allow popups for this site'); }
        let code;
        try { code = await got; } finally { channel.close(); }
        const t = await tokenRequest({ grant_type: 'authorization_code', code, code_verifier: verifier, redirect_uri: REDIRECT });
        await saveAccount({ access: t.access_token, expires: Date.now() + t.expires_in * 1000, refresh: t.refresh_token, name: null });
        try {
            const me = await rpc('users/get_current_account');
            await saveAccount({ ...account, name: me.email ?? me.name?.display_name ?? null });
        } catch {}
        return account;
    },

    async disconnect() {
        try { if (await loadAccount()) await rpc('auth/token/revoke'); } catch {}
        await saveAccount(null);
    },

    // The folders in a folder ('' the top): [{ name, path }]
    async folders(path) {
        let r = await rpc('files/list_folder', { path, recursive: false });
        const out = [];
        for (;;) {
            for (const e of r.entries) if (e['.tag'] === 'folder') out.push({ name: e.name, path: e.path_display });
            if (!r.has_more) break;
            r = await rpc('files/list_folder/continue', { cursor: r.cursor });
        }
        return out.sort((a, b) => a.name.localeCompare(b.name));
    },

    async createFolder(path) {
        return (await rpc('files/create_folder_v2', { path, autorename: false })).metadata.path_display;
    },
};

// The paths of a Dropbox folder that are synced (for the first link)
export async function dropboxPaths(path) {
    const remote = new DropboxRemote({ path });
    return syncedPaths([...(await remote.list()).keys()]);
}

export class DropboxRemote {
    constructor(link) {
        this.root = link.path;             // '/Papers/draft' ('' the top of what the app sees)
        this.pollMs = POLL_MS;
        this.cursor = null;
        this.files = new Map();            // path_lower → { path, rev, size }
        this.watching = null;
    }

    get name() { return this.root.split('/').pop() || 'Dropbox'; }
    get where() { return `the Dropbox folder ${this.root || '/'}`; }

    async permitted(prompt = false) {
        if (await accessToken().catch(() => null)) return true;
        if (!prompt) return false;
        await Dropbox.connect();
        return true;
    }

    full(path) { return `${this.root}/${path}`; }
    relative(entry) { return entry.path_display.slice(this.root.length + 1); }

    apply(entries) {
        const rootLower = this.root.toLowerCase();
        for (const e of entries) {
            const lower = e.path_lower;
            if (lower === rootLower) continue;
            if (e['.tag'] === 'file') {
                this.files.set(lower, { path: this.relative(e), rev: e.rev, size: e.size });
            } else if (e['.tag'] === 'deleted') {
                // A file, or a folder and all under it
                this.files.delete(lower);
                for (const key of [...this.files.keys()]) if (key.startsWith(lower + '/')) this.files.delete(key);
            }
        }
    }

    async list() {
        let r;
        if (this.cursor) {
            try {
                r = await rpc('files/list_folder/continue', { cursor: this.cursor });
            } catch (err) {
                if (!/reset/.test(err.summary)) throw err;
                this.cursor = null;      // too old: listed again
            }
        }
        if (!this.cursor) {
            this.files.clear();
            r = await rpc('files/list_folder', { path: this.root, recursive: true, include_deleted: false });
        }
        for (;;) {
            this.apply(r.entries);
            this.cursor = r.cursor;
            if (!r.has_more) break;
            r = await rpc('files/list_folder/continue', { cursor: r.cursor });
        }
        const out = new Map();
        for (const { path, rev, size } of this.files.values()) {
            if (path.split('/').slice(0, -1).some(ignoredDir) || path.split('/').pop().startsWith('.')) continue;
            out.set(path, { stamp: rev, size, read: () => call(CONTENT, 'files/download', { arg: { path: `rev:${rev}` }, json: false }) });
        }
        return out;
    }

    async write(path, data, listed) {
        try {
            const meta = await call(CONTENT, 'files/upload', {
                arg: {
                    path: this.full(path), autorename: false, mute: true, strict_conflict: true,
                    mode: listed ? { '.tag': 'update', update: listed.stamp } : { '.tag': 'add' },
                },
                body: data,
            });
            return meta.rev;
        } catch (err) {
            if (err.status === 409 && /conflict/.test(err.summary)) return null;
            throw err;
        }
    }

    async remove(path, known) {
        try {
            await rpc('files/delete_v2', { path: this.full(path), ...(known?.stamp ? { parent_rev: known.stamp } : {}) });
        } catch (err) {
            // Gone already, or changed there (the next pass brings it back)
            if (err.status !== 409) throw err;
        }
    }

    failure(err) {
        if (err?.status === 401 || (err?.status === 400 && !account)) return 'permission';
        if (err?.status === 409 && /path\/not_found/.test(err.summary)) return 'gone';
        return null;
    }

    // Long polls on the cursor while watched: f() at each change
    watch(f) {
        const token = this.watching = {};
        (async () => {
            while (this.watching === token) {
                if (!this.cursor) { await sleep(1000); continue; }
                try {
                    const response = await fetch(`${NOTIFY}/2/files/list_folder/longpoll`, {
                        method: 'POST', headers: { 'Content-Type': 'application/json' },
                        body: JSON.stringify({ cursor: this.cursor, timeout: LONGPOLL_S }),
                    });
                    if (!response.ok) throw new DropboxError(response.status);
                    const r = await response.json();
                    if (this.watching !== token) break;
                    if (r.changes) f();
                    if (r.backoff) await sleep(r.backoff * 1000);
                    else if (r.changes) await sleep(500);   // the pass gets the new cursor
                } catch {
                    await sleep(30000);
                }
            }
        })();
    }

    unwatch() { this.watching = null; }
}
