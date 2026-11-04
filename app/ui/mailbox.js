// The mailbox of a shared project (deploy/MAILBOX.md): when its room is
// kept, the changes are also stored on the server, encrypted, and those
// made by others while this browser was away are read from there.
//
// While others are online, they have the changes: nothing is stored. The
// browser left alone stores what the room lacks, its own changes and those
// of the others it got, as one entry: after a pause (IDLE), and when the
// tab is hidden or closes, then whoever is online (everyone may be leaving
// at once; storing twice is harmless).
//
//   const mailbox = new Mailbox(urls, share, doc, { user, authorOf, peers, onState, onAway });
//   mailbox.start()            reads the room, then keeps up with it
//   mailbox.keep()             makes the room: the changes are kept from now
//   mailbox.stop()             deletes it, for everyone
//   mailbox.state              the room ({ expires, size, limits, … }), or null
//   mailbox.alone()            the others left: store after a pause
//   mailbox.flush()            stores what the room lacks now
//   mailbox.destroy()
//
// urls: the mailboxes, the one of new rooms first, then those draining
// (moved from: their rooms are still used until they expire). The room is
// looked for in each, in order; only when none has it is it made in the
// first.
//
// user() → { name, color }, who stores; authorOf(client) → the user of a
// Yjs client, if known (sent for authorship); peers() → how many others
// are online; onState(state) when the room is made, read, full
// (state.full) or gone (null); onAway(users, authors) when changes of
// others were read: their users, and the user of Yjs clients (Map).
//
// Kept in this browser (localStorage, by room): seen, the number of the
// last entry read; created, when the room was made (a room of the same
// name made again, after being stopped, is another); sv, the state vector
// of what the room has as far as this browser knows (client → clock); ds,
// a hash of the deletions of the project when the room last had them all
// (deletions do not show in state vectors). The room lacks something from here when the project is ahead
// of sv, or its deletions changed.

import { Y } from '../vendor/codemirror/codemirror.js';

const IDLE = 60000;         // a pause in the changes this long, then store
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
// What the room has, with an update it got: only the changes that follow
// those it has (an entry made against another room of that name, made
// again, may start further: the room has not the changes in between).
// (parseUpdateMeta: encodeStateVectorFromUpdate leaves out the clients
// whose changes in the update do not start at clock 0)
function mergeSv(into, update) {
    const { from, to } = Y.parseUpdateMeta(update);
    for (const [client, clock] of to)
        if ((into[client] ?? 0) >= from.get(client) && !(into[client] >= clock)) into[client] = clock;
}

export class Mailbox {
    constructor(urls, { room, key }, doc, { user, authorOf = () => null, peers = () => 0, onState = () => {},
                                         onAway = () => {} }) {
        this.urls = [urls].flat().map(url => `${url}${room}`);
        this.url = this.urls[0];    // where the room is
        this.storageKey = `texpresso.mailbox.${room}`;
        this.doc = doc;
        this.user = user;
        this.authorOf = authorOf;
        this.peers = peers;
        this.onState = onState;
        this.onAway = onAway;
        this.keys = roomKeys(key);
        this.state = null;
        this.timer = null;          // flush
        this.ops = Promise.resolve();
        this.destroyed = false;
        this.local = { seen: 0, created: null, sv: {}, ds: '' };
        try { Object.assign(this.local, JSON.parse(localStorage.getItem(this.storageKey)) ?? {}); } catch {}

        this.changes = 0;           // updates not read from the room (see pull)
        this.onUpdate = (update, origin) => {
            if (origin === this) return;
            this.changes++;
            this.later(IDLE);
        };
        this.onVisible = () => document.visibilityState === 'hidden' ? this.flush({ closing: true }) : this.refresh();
        this.onOnline = () => this.refresh();
        this.onHide = () => this.flush({ closing: true });
    }

    start() {
        // The project lacks some of what was read (the page closed before
        // IndexedDB stored it): read it all again
        const mine = svOf(Y.encodeStateVector(this.doc));
        if (Object.entries(this.local.sv).some(([client, clock]) => (mine[client] ?? 0) < clock)) this.forget();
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

    // Store after a delay (again from now), if alone then
    later(delay) {
        clearTimeout(this.timer);
        this.timer = this.state && !this.state.full ? setTimeout(() => this.flush({ alone: true }), delay) : null;
    }
    alone() { this.later(IDLE); }

    // Forget what this browser knows of the room
    forget() {
        this.local = { seen: 0, created: null, sv: {}, ds: '' };
        try { localStorage.removeItem(this.storageKey); } catch {}
    }

    // (not once destroyed: a request still running would write over the
    // state of the Mailbox that replaced this one)
    save() {
        if (this.destroyed) return;
        try { localStorage.setItem(this.storageKey, JSON.stringify(this.local)); } catch {}
    }

    // One request at a time
    run(op) {
        const next = this.ops.then(() => this.destroyed ? null : op());
        this.ops = next.catch(err => console.warn('mailbox:', err));
        return next;
    }

    async request(method, path = '', { body, query = '', keepalive = false, url = this.url } = {}) {
        const { token } = await this.keys;
        try {
            const resp = await fetch(`${url}${path}${query}`, {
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
        // Another room than the one read so far: none of it is known here
        if (state?.created && state.created !== this.local.created) {
            this.forget();
            this.local.created = state.created;
            this.save();
        }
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
    // The header: who stores, and the users of the Yjs clients of the update
    // known here (for authorship)
    async seal(update) {
        const authors = {};
        for (const client of Y.parseUpdateMeta(update).to.keys()) {
            const user = client === this.doc.clientID ? this.user() : this.authorOf(client);
            if (user?.name) authors[client] = { name: user.name, color: user.color };
        }
        const header = text.encode(JSON.stringify({ user: this.user(), authors }));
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

    // The room, in the first mailbox that has it: its state (200), or none
    // has it (404), or one could not tell (another status)
    async find() {
        let unsure = null;
        for (const url of this.urls) {
            const reply = await this.request('GET', '', { url });
            if (reply.status === 200) {
                this.url = url;
                return reply;
            }
            if (reply.status !== 404 && reply.status !== 403) unsure ??= reply;
        }
        if (unsure) return unsure;     // where it was, as far as known
        this.url = this.urls[0];
        return { status: 404, data: {} };
    }

    // The room, then the entries not read, then what it lacks from here
    refresh() {
        return this.run(async () => {
            const reply = await this.find();
            if (reply.status === 200) {
                this.setState(reply.data);
                await this.pull();
                if (this.peers() === 0) await this.catchUp();  // else they have it
                await this.compact();
            } else if (reply.status === 404 || reply.status === 403)
                this.setState(null);
        });
    }

    keep() {
        return this.run(async () => {
            // Where it is, else in the first mailbox
            const found = await this.find();
            if (found.status !== 200 && found.status !== 404)
                throw new Error(found.data.error ?? (found.status ? `HTTP ${found.status}` : 'no network'));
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
        // The room had everything from here: it has the result too, unless
        // the project changed meanwhile (its deletions would be taken for
        // the room's)
        const changes = this.changes;
        const clean = !(await this.lacks());
        const data = reply.data, view = new DataView(data.buffer, data.byteOffset, data.byteLength);
        const users = new Map(), authors = new Map();
        const me = this.user();
        for (let at = 0; at + 8 <= data.length && !this.destroyed;) {
            const seq = view.getUint32(at), length = view.getUint32(at + 4);
            const entry = data.subarray(at + 8, at + 8 + length);
            at += 8 + length;
            try {
                const { header, update } = await this.open(entry);
                Y.applyUpdate(this.doc, update, this);
                mergeSv(this.local.sv, update);
                const others = user => user?.name && (user.name !== me.name || user.color !== me.color);
                for (const [client, user] of Object.entries(header.authors ?? {}))
                    if (others(user)) {
                        authors.set(Number(client), user);
                        users.set(`${user.name}\n${user.color}`, user);
                    }
                if (!header.authors && others(header.user)) users.set(`${header.user.name}\n${header.user.color}`, header.user);
            } catch (err) {
                console.warn(`mailbox: entry ${seq} dropped:`, err);
            }
            this.local.seen = seq;
        }
        if (clean) {
            const ds = await this.deletions();
            if (this.changes === changes) this.local.ds = ds;
        }
        this.save();
        if (users.size) this.onAway([...users.values()], authors);
    }

    // A hash of the deletions of the project ('' for none)
    async deletions() {
        const ds = Y.encodeStateAsUpdate(this.doc, Y.encodeStateVector(this.doc));
        if (ds.length === 2 && !ds[0] && !ds[1]) return '';   // no structs, no deletions
        return base64url(new Uint8Array(await crypto.subtle.digest('SHA-256', ds)).subarray(0, 12));
    }

    // Whether the room lacks something from here
    async lacks() {
        const mine = svOf(Y.encodeStateVector(this.doc));
        return Object.entries(mine).some(([client, clock]) => !(this.local.sv[client] >= clock))
            || await this.deletions() !== this.local.ds;
    }

    // What the room lacks from here: changes made offline, or not stored
    // before the tab closed, or received from others while together
    async catchUp({ keepalive = false } = {}) {
        if (!this.state || this.state.full || !await this.lacks()) return;
        const ds = await this.deletions();
        const update = Y.encodeStateAsUpdate(this.doc, encodeSv(this.local.sv));
        const body = await this.seal(update);
        if (this.destroyed) return;   // (what it knew may be outdated already)
        const reply = await this.request('POST', '/log', { body, keepalive });
        if (reply.status === 200) {
            mergeSv(this.local.sv, update);
            this.local.ds = ds;
            if (reply.data.seq === this.local.seen + 1) this.local.seen = reply.data.seq;
            this.save();
            const { seq, ...state } = reply.data;
            this.setState(state);
        } else if (!this.gone(reply))
            this.later(RETRY);  // 429, 503, no network
    }

    // Store now: alone, only if nobody else is online (they have the
    // changes); closing, whoever is
    flush({ alone = false, closing = false } = {}) {
        clearTimeout(this.timer);
        this.timer = null;
        if (!this.state || this.state.full || (alone && this.peers() > 0)) return this.ops;
        return this.run(() => this.catchUp({ keepalive: closing }));
    }

    // Many entries since the last snapshot: one snapshot of the whole
    // project instead, once they are all read here
    async compact() {
        const state = this.state;
        if (!state || state.full || state.entries <= COMPACT || this.local.seen !== state.last) return;
        // The project has all the entries; and nothing more, else those who
        // read them already would never read the rest, in the snapshot
        const changes = this.changes;
        if (await this.lacks()) return;
        const update = Y.encodeStateAsUpdate(this.doc);
        if (this.changes !== changes) return;
        const body = await this.seal(update);
        if (this.destroyed) return;
        const reply = await this.request('PUT', '/snapshot', { body, query: `?upto=${this.local.seen}` });
        if (reply.status === 200) this.setState(reply.data);
        else this.gone(reply);
    }
}
