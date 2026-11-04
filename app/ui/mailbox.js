// The mailbox of a shared project (deploy/MAILBOX.md): when its room is
// kept, the changes made here are also stored on the server, encrypted, and
// those made by others while this browser was away are read from there.
//
//   const mailbox = new Mailbox(url, share, doc, { user, isPeer, onState, onAway });
//   mailbox.start()            reads the room, then keeps up with it
//   mailbox.keep()             makes the room: the changes are kept from now
//   mailbox.stop()             deletes it, for everyone
//   mailbox.state              the room ({ expires, size, limits, … }), or null
//   mailbox.flush()            stores the pending changes now
//   mailbox.destroy()
//
// user() → { name, color }, sent with the changes; isPeer(origin): the
// update came from another browser (its author stores it); onState(state)
// when the room is made, read, full (state.full) or gone (null); onAway(users,
// clients) when changes of others were read: their users, and the user of
// each Yjs client (Map) for authorship.
//
// Kept in this browser (localStorage, by room): seen, the number of the
// last entry read; sv, the state vector of what the room has as far as this
// browser knows (client → clock); dirty, changes made here not stored yet.

import { Y } from '../vendor/codemirror/codemirror.js';

const FLUSH = 30000;        // changes grouped this long
const PULL = 5 * 60000;     // read the room this often
const RETRY = 60000;        // after a refusal (429, 503) or no network
const COMPACT = 40;         // entries since the snapshot that ask for a new one
const KEEPALIVE = 60000;    // bytes a request can send while the page closes

const unbase64url = s => Uint8Array.from(atob(s.replace(/-/g, '+').replace(/_/g, '/')), c => c.charCodeAt(0));
const base64url = bytes => btoa(String.fromCharCode(...bytes)).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
const text = new TextEncoder();

// Keys of the room, from the key of the link (HKDF-SHA256)
async function roomKeys(key) {
    const base = await crypto.subtle.importKey('raw', unbase64url(key), 'HKDF', false, ['deriveBits', 'deriveKey']);
    const params = info => ({ name: 'HKDF', hash: 'SHA-256', salt: new Uint8Array(), info: text.encode(info) });
    const token = base64url(new Uint8Array(await crypto.subtle.deriveBits(params('texpresso mailbox token'), base, 256)));
    const aes = await crypto.subtle.deriveKey(params('texpresso mailbox key'), base, { name: 'AES-GCM', length: 256 },
                                              false, ['encrypt', 'decrypt']);
    return { token, aes };
}

// Bytes through a (de)compression stream
async function squeeze(bytes, stream) {
    const out = new Response(new Blob([bytes]).stream().pipeThrough(stream));
    return new Uint8Array(await out.arrayBuffer());
}

// State vectors: { client: clock }, and their Yjs encoding (v1: count, then
// client and clock, as var uints)
function encodeSv(sv) {
    const out = [];
    const uint = n => { while (n > 127) { out.push((n & 127) | 128); n = Math.floor(n / 128); } out.push(n); };
    const entries = Object.entries(sv);
    uint(entries.length);
    for (const [client, clock] of entries) { uint(Number(client)); uint(clock); }
    return new Uint8Array(out);
}
const svOf = encoded => Object.fromEntries(Y.decodeStateVector(encoded));
function mergeSv(into, update) {
    for (const [client, clock] of Y.decodeStateVector(Y.encodeStateVectorFromUpdate(update)))
        if (!(into[client] >= clock)) into[client] = clock;
}

export class Mailbox {
    constructor(url, { room, key }, doc, { user, isPeer = () => false, onState = () => {}, onAway = () => {} }) {
        this.url = `${url}${room}`;
        this.storageKey = `texpresso.mailbox.${room}`;
        this.doc = doc;
        this.user = user;
        this.isPeer = isPeer;
        this.onState = onState;
        this.onAway = onAway;
        this.keys = roomKeys(key);
        this.state = null;
        this.pending = [];          // updates made here, not stored yet
        this.timer = null;          // flush
        this.ops = Promise.resolve();
        this.destroyed = false;
        this.local = { seen: 0, sv: {}, dirty: false };
        try { Object.assign(this.local, JSON.parse(localStorage.getItem(this.storageKey)) ?? {}); } catch {}

        this.onUpdate = (update, origin) => {
            if (origin === this || this.isPeer(origin)) return;
            this.pending.push(update);
            if (!this.local.dirty) { this.local.dirty = true; this.save(); }
            if (this.state && !this.state.full && !this.timer) this.timer = setTimeout(() => this.flush(), FLUSH);
        };
        this.onVisible = () => document.visibilityState === 'hidden' ? this.flush({ closing: true }) : this.refresh();
        this.onOnline = () => this.refresh();
        this.onHide = () => this.flush({ closing: true });
    }

    start() {
        this.doc.on('update', this.onUpdate);
        document.addEventListener('visibilitychange', this.onVisible);
        window.addEventListener('online', this.onOnline);
        window.addEventListener('pagehide', this.onHide);
        this.poll = setInterval(() => this.refresh(), PULL);
        return this.refresh();
    }

    destroy() {
        this.destroyed = true;
        clearTimeout(this.timer);
        clearInterval(this.poll);
        this.doc.off('update', this.onUpdate);
        document.removeEventListener('visibilitychange', this.onVisible);
        window.removeEventListener('online', this.onOnline);
        window.removeEventListener('pagehide', this.onHide);
    }

    // Forget what this browser knows of the room
    forget() {
        this.local = { seen: 0, sv: {}, dirty: this.local.dirty };
        try { localStorage.removeItem(this.storageKey); } catch {}
    }

    save() {
        try { localStorage.setItem(this.storageKey, JSON.stringify(this.local)); } catch {}
    }

    // One request at a time
    run(op) {
        const next = this.ops.then(() => this.destroyed ? null : op());
        this.ops = next.catch(err => console.warn('mailbox:', err));
        return next;
    }

    async request(method, path = '', { body, query = '', keepalive = false } = {}) {
        const { token } = await this.keys;
        try {
            const resp = await fetch(`${this.url}${path}${query}`, {
                method, body, keepalive: keepalive && (body?.length ?? 0) < KEEPALIVE, cache: 'no-store',
                headers: { Authorization: `Bearer ${token}`, ...(body ? { 'Content-Type': 'application/octet-stream' } : {}) },
            });
            const binary = resp.headers.get('Content-Type')?.startsWith('application/octet-stream');
            return { status: resp.status, headers: resp.headers,
                     data: binary ? new Uint8Array(await resp.arrayBuffer()) : await resp.json().catch(() => ({})) };
        } catch {
            return { status: 0, data: {} };    // no network
        }
    }

    setState(state) {
        const had = this.state;
        this.state = state;
        if (!state) {
            clearTimeout(this.timer);
            this.timer = null;
            if (this.local.seen) this.forget();
        }
        if (state || had) this.onState(state);
    }

    // An answer saying that the room is gone, or full: true when handled
    gone({ status, data }) {
        if (status === 404 || status === 403) { this.setState(null); return true; }
        if (status === 413) { this.setState({ ...this.state, full: true }); return true; }
        return false;
    }

    // -----------------------------------------------------------
    // Entries: IV, then the encryption of a version byte and the body: u32
    // n, n bytes of JSON header, the Yjs update. Version 2: the body
    // compressed (deflate-raw), when it gains; 1: as is (pictures, PDFs…).
    // Compressed before encrypted: encrypted bytes do not compress.
    // -----------------------------------------------------------
    async seal(update, clients) {
        const header = text.encode(JSON.stringify({ clients, user: this.user() }));
        let body = new Uint8Array(4 + header.length + update.length);
        new DataView(body.buffer).setUint32(0, header.length);
        body.set(header, 4);
        body.set(update, 4 + header.length);
        const packed = await squeeze(body, new CompressionStream('deflate-raw'));
        const version = packed.length < body.length ? 2 : 1;
        if (version === 2) body = packed;
        const plain = new Uint8Array(1 + body.length);
        plain[0] = version;
        plain.set(body, 1);
        const iv = crypto.getRandomValues(new Uint8Array(12));
        const cipher = new Uint8Array(await crypto.subtle.encrypt({ name: 'AES-GCM', iv }, (await this.keys).aes, plain));
        const entry = new Uint8Array(12 + cipher.length);
        entry.set(iv);
        entry.set(cipher, 12);
        return entry;
    }

    async open(entry) {
        const plain = new Uint8Array(await crypto.subtle.decrypt({ name: 'AES-GCM', iv: entry.subarray(0, 12) },
                                                                 (await this.keys).aes, entry.subarray(12)));
        if (plain[0] !== 1 && plain[0] !== 2) throw new Error(`entry version ${plain[0]}`);
        let body = plain.subarray(1);
        if (plain[0] === 2) body = await squeeze(body, new DecompressionStream('deflate-raw'));
        const n = new DataView(body.buffer, body.byteOffset).getUint32(0);
        return { header: JSON.parse(new TextDecoder().decode(body.subarray(4, 4 + n))), update: body.subarray(4 + n) };
    }

    // -----------------------------------------------------------
    // Requests
    // -----------------------------------------------------------

    // The room, then the entries not read, then what it lacks from here
    refresh() {
        return this.run(async () => {
            const reply = await this.request('GET');
            if (reply.status === 200) {
                this.setState(reply.data);
                await this.pull();
                await this.catchUp();
                await this.compact();
            } else if (reply.status === 404 || reply.status === 403)
                this.setState(null);
        });
    }

    keep() {
        return this.run(async () => {
            const reply = await this.request('PUT');
            if (reply.status !== 200 && reply.status !== 201)
                throw new Error(reply.data.error ?? (reply.status ? `HTTP ${reply.status}` : 'no network'));
            if (reply.status === 201) this.forget();   // a new room: it has nothing
            this.setState(reply.data);
            await this.pull();
            await this.catchUp();
        });
    }

    stop() {
        return this.run(async () => {
            const reply = await this.request('DELETE');
            if (reply.status !== 200 && reply.status !== 404)
                throw new Error(reply.data.error ?? (reply.status ? `HTTP ${reply.status}` : 'no network'));
            this.setState(null);
        });
    }

    async pull() {
        const reply = await this.request('GET', '/log', { query: `?after=${this.local.seen}` });
        if (reply.status !== 200) return this.gone(reply);
        const data = reply.data, view = new DataView(data.buffer, data.byteOffset, data.byteLength);
        const users = new Map(), authors = new Map();
        const me = this.user();
        for (let at = 0; at + 8 <= data.length;) {
            const seq = view.getUint32(at), length = view.getUint32(at + 4);
            const entry = data.subarray(at + 8, at + 8 + length);
            at += 8 + length;
            try {
                const { header, update } = await this.open(entry);
                Y.applyUpdate(this.doc, update, this);
                mergeSv(this.local.sv, update);
                const user = header.user;
                if (user?.name && (user.name !== me.name || user.color !== me.color)) {
                    users.set(`${user.name}\n${user.color}`, user);
                    for (const client of header.clients ?? []) authors.set(client, user);
                }
            } catch (err) {
                console.warn(`mailbox: entry ${seq} dropped:`, err);
            }
            this.local.seen = seq;
        }
        this.save();
        if (users.size) this.onAway([...users.values()], authors);
    }

    // What the room lacks from here: changes made offline, or not stored
    // before the tab closed
    async catchUp() {
        if (!this.state || this.state.full) return;
        const mine = svOf(Y.encodeStateVector(this.doc));
        const ahead = Object.entries(mine).some(([client, clock]) => !(this.local.sv[client] >= clock));
        if (!ahead && !this.local.dirty) return;
        this.pending = [];
        await this.post(Y.encodeStateAsUpdate(this.doc, encodeSv(this.local.sv)), []);
    }

    flush({ closing = false } = {}) {
        clearTimeout(this.timer);
        this.timer = null;
        if (!this.state || this.state.full || !this.pending.length) return this.ops;
        return this.run(async () => {
            if (!this.pending.length || !this.state) return;
            const update = Y.mergeUpdates(this.pending);
            this.pending = [];
            await this.post(update, [this.doc.clientID], closing);
        });
    }

    async post(update, clients, keepalive = false) {
        const reply = await this.request('POST', '/log', { body: await this.seal(update, clients), keepalive });
        if (reply.status === 200) {
            mergeSv(this.local.sv, update);
            if (reply.data.seq === this.local.seen + 1) this.local.seen = reply.data.seq;
            if (!this.pending.length) this.local.dirty = false;
            this.save();
            const { seq, ...state } = reply.data;
            this.setState(state);
        } else if (!this.gone(reply)) {
            // Later (429, 503, no network)
            this.pending.unshift(update);
            clearTimeout(this.timer);
            this.timer = setTimeout(() => this.flush(), RETRY);
        }
    }

    // Many entries since the last snapshot: one snapshot of the whole
    // project instead, once they are all read here
    async compact() {
        const state = this.state;
        if (!state || state.full || state.entries <= COMPACT || this.local.seen !== state.last) return;
        // The snapshot has the changes pending now
        const update = Y.encodeStateAsUpdate(this.doc), sv = svOf(Y.encodeStateVector(this.doc));
        const included = this.pending.length;
        const reply = await this.request('PUT', '/snapshot', { body: await this.seal(update, []),
                                                               query: `?upto=${this.local.seen}` });
        if (reply.status === 200) {
            this.pending.splice(0, included);
            this.local.sv = sv;
            this.local.dirty = this.pending.length > 0;
            this.save();
            this.setState(reply.data);
        } else this.gone(reply);
    }
}
