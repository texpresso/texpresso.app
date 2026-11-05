// Shared projects: the files of a project, edited by several browsers at
// once. Peers connect directly to each other (WebRTC); the signalling
// server (cloudflare/worker.js) only relays the messages that set up these
// connections, encrypted with a key that only the peers have.
//
//   const share = newShare();                 // { room, key }
//   shareLink(share)                          // the address that joins it
//   const shared = new Shared(project, share, { isOpen });
//   await shared.start(seed)                  // seed: put the project's files in
//   shared.text(path)                         // Y.Text of a text file, or null
//   shared.connect() / shared.destroy()
//   shared.kept, shared.keep(), shared.stopKeeping()   the mailbox (below)
//
// The files are a Yjs document: files (path → Y.Text for text, Uint8Array
// otherwise) and meta (main, name, bundle). It is kept in IndexedDB, next to the
// project, which mirrors it: changes from other peers are put in the
// project, and changes of the project made outside of the editor are put in
// the document. The editor edits the Y.Text of the open file directly (see
// yCollab in index.html).
//
// With a mailbox (ui/mailbox.js), the changes can be kept on a server,
// encrypted, for those who come back after the others have left: kept is
// the state of the room there, or null. Peers tell the others when their
// room is kept (awareness: kept), who then read it.

import { Y, syncProtocol, awarenessProtocol, encoding, decoding, IndexeddbPersistence }
    from '../vendor/codemirror/codemirror.js';
import { isText, decodeText, bundleName, engineName } from './project.js';
import { Mailbox } from './mailbox.js';

const PING_INTERVAL = 30000;
const CONNECT_TIMEOUT = 20000;     // a peer that does not connect by then is dropped
const CHUNK = 16 * 1024;           // bytes per data channel message
const HIGH_WATER = 1 << 20;        // pause sending above this buffered amount
const MSG_SYNC = 0, MSG_AWARENESS = 1;
const NOBODY = 0; // the Yjs client of the files as they were when shared

// -----------------------------------------------------------
// Links
// -----------------------------------------------------------
const base64url = bytes => btoa(String.fromCharCode(...bytes)).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
const unbase64url = s => Uint8Array.from(atob(s.replace(/-/g, '+').replace(/_/g, '/')), c => c.charCodeAt(0));
const random = n => crypto.getRandomValues(new Uint8Array(n));

export const newShare = () => ({ room: base64url(random(16)), key: base64url(random(16)) });

// The page with #join=room.key: the key stays in the browser (the fragment
// is not sent to the server)
export function shareLink({ room, key }) {
    const url = new URL(location.href);
    url.hash = `join=${room}.${key}`;
    return url.href;
}

// Forget the document of a share kept in this browser
export const forgetShare = ({ room }) => new Promise(resolve => {
    const req = indexedDB.deleteDatabase(`texpresso-share-${room}`);
    req.onsuccess = req.onerror = req.onblocked = () => resolve();
});

export function parseJoin(value) {
    const m = /^([A-Za-z0-9_-]{8,64})\.([A-Za-z0-9_-]{22})$/.exec(value ?? '');
    return m && { room: m[1], key: m[2] };
}

// -----------------------------------------------------------
// The user, as other peers see them (name and cursor color)
// -----------------------------------------------------------
const USER_KEY = 'texpresso.user';
const COLORS = ['#30bced', '#6eeb83', '#ffbc42', '#ee6352', '#9ac2c9', '#8acb88', '#1be7ff', '#d17ee8', '#f7a072'];

export function getUser() {
    let user = null;
    try { user = JSON.parse(localStorage.getItem(USER_KEY)); } catch {}
    if (!user?.name || !user?.color) {
        user = { name: `Guest ${Math.floor(Math.random() * 900) + 100}`, color: COLORS[Math.floor(Math.random() * COLORS.length)] };
        setUser(user);
    }
    return user;
}

export function setUser(user) {
    try { localStorage.setItem(USER_KEY, JSON.stringify(user)); } catch {}
}

// -----------------------------------------------------------
// Signalling: a WebSocket per room, messages encrypted with AES-GCM
// -----------------------------------------------------------
class Signaling {
    constructor(url, key, onMessage, onOpen) {
        this.url = url;
        this.keyPromise = crypto.subtle.importKey('raw', unbase64url(key), 'AES-GCM', false, ['encrypt', 'decrypt']);
        this.onMessage = onMessage;
        this.onOpen = onOpen;
        this.ws = null;
        this.closed = false;
        this.delay = 1000;
        this.connect();
    }

    connect() {
        if (this.closed) return;
        const ws = this.ws = new WebSocket(this.url);
        ws.binaryType = 'arraybuffer';
        let ping = null;
        ws.onopen = () => {
            this.delay = 1000;
            ping = setInterval(() => ws.send('ping'), PING_INTERVAL);
            this.onOpen();
        };
        ws.onmessage = async e => {
            if (typeof e.data === 'string') return; // pong
            try {
                const data = new Uint8Array(e.data);
                const plain = await crypto.subtle.decrypt({ name: 'AES-GCM', iv: data.subarray(0, 12) },
                    await this.keyPromise, data.subarray(12));
                this.onMessage(JSON.parse(new TextDecoder().decode(plain)));
            } catch (err) {
                console.warn('collab: dropped a signalling message:', err);
            }
        };
        ws.onclose = () => {
            clearInterval(ping);
            if (this.ws !== ws || this.closed) return;
            // Again later, waiting longer each time
            setTimeout(() => this.connect(), this.delay);
            this.delay = Math.min(this.delay * 2, 30000);
        };
    }

    get open() { return this.ws?.readyState === WebSocket.OPEN; }

    async send(message) {
        const iv = random(12);
        const cipher = await crypto.subtle.encrypt({ name: 'AES-GCM', iv }, await this.keyPromise,
            new TextEncoder().encode(JSON.stringify(message)));
        const data = new Uint8Array(12 + cipher.byteLength);
        data.set(iv);
        data.set(new Uint8Array(cipher), 12);
        if (this.open) this.ws.send(data);
    }

    close() {
        this.closed = true;
        this.ws?.close();
    }
}

// -----------------------------------------------------------
// A connection to another peer: a data channel carrying Yjs messages,
// split in chunks. The first byte of a chunk is 1 for the last chunk of a
// message, else 0 (the channel is ordered, chunks of a message are sent
// together).
// -----------------------------------------------------------
class Peer {
    constructor(provider, id, initiator) {
        this.provider = provider;
        this.id = id;
        this.channel = null;
        this.queue = [];
        this.received = [];
        this.clients = new Set(); // awareness client ids of this peer
        this.closed = false;
        this.ops = Promise.resolve(); // signalling messages, handled in order
        const pc = this.pc = new RTCPeerConnection({ iceServers: provider.iceServers });
        this.timeout = setTimeout(() => this.open || this.close(), CONNECT_TIMEOUT);
        pc.onicecandidate = e => e.candidate && provider.signal(id, { candidate: e.candidate.toJSON() });
        pc.onconnectionstatechange = () => {
            if (pc.connectionState === 'failed' || pc.connectionState === 'closed') this.close();
        };
        if (initiator) {
            this.setChannel(pc.createDataChannel('yjs', { ordered: true }));
            this.run(async () => {
                await pc.setLocalDescription(await pc.createOffer());
                provider.signal(id, { sdp: pc.localDescription.toJSON() });
            });
        } else
            pc.ondatachannel = e => this.setChannel(e.channel);
    }

    run(op) {
        this.ops = this.ops.then(op).catch(err => {
            console.warn(`collab: connection to ${this.id}:`, err);
            this.close();
        });
    }

    onSignal({ sdp, candidate }) {
        const pc = this.pc;
        this.run(async () => {
            if (sdp) {
                await pc.setRemoteDescription(sdp);
                if (sdp.type === 'offer') {
                    await pc.setLocalDescription(await pc.createAnswer());
                    this.provider.signal(this.id, { sdp: pc.localDescription.toJSON() });
                }
            } else if (candidate)
                await pc.addIceCandidate(candidate);
        });
    }

    setChannel(channel) {
        this.channel = channel;
        channel.binaryType = 'arraybuffer';
        channel.bufferedAmountLowThreshold = HIGH_WATER / 2;
        channel.onopen = () => this.provider.onPeerOpen(this);
        channel.onclose = () => this.close();
        channel.onbufferedamountlow = () => this.pump();
        channel.onmessage = e => {
            const chunk = new Uint8Array(e.data);
            this.received.push(chunk.subarray(1));
            if (chunk[0] !== 1) return;
            const message = concat(this.received);
            this.received = [];
            this.provider.onPeerMessage(this, message);
        };
    }

    get open() { return this.channel?.readyState === 'open'; }

    send(message) {
        if (this.closed) return;
        for (let at = 0; at < message.length || at === 0; at += CHUNK) {
            const end = Math.min(at + CHUNK, message.length);
            const chunk = new Uint8Array(1 + end - at);
            chunk[0] = end === message.length ? 1 : 0;
            chunk.set(message.subarray(at, end), 1);
            this.queue.push(chunk);
        }
        this.pump();
    }

    pump() {
        if (!this.open) return;
        try {
            while (this.queue.length && this.channel.bufferedAmount < HIGH_WATER)
                this.channel.send(this.queue.shift());
        } catch (err) {
            console.warn(`collab: cannot send to ${this.id}:`, err);
            this.close();
        }
    }

    close() {
        if (this.closed) return;
        this.closed = true;
        clearTimeout(this.timeout);
        try { this.channel?.close(); } catch {}
        try { this.pc.close(); } catch {}
        this.provider.onPeerClose(this);
    }
}

function concat(chunks) {
    if (chunks.length === 1) return chunks[0];
    const result = new Uint8Array(chunks.reduce((n, c) => n + c.length, 0));
    let at = 0;
    for (const c of chunks) { result.set(c, at); at += c.length; }
    return result;
}

// -----------------------------------------------------------
// The mesh of peers of a room. Each peer announces itself (hello); of two
// peers, the one with the smaller id makes the offer.
// -----------------------------------------------------------
export class Provider {
    constructor(doc, awareness, { room, key, signaling, iceServers, onPeers = () => {} }) {
        this.doc = doc;
        this.awareness = awareness;
        this.iceServers = iceServers;
        this.onPeers = onPeers;
        this.id = base64url(random(9));
        this.peers = new Map(); // id → Peer
        this.retry = null;
        this.signaling = new Signaling(signaling + room, key, m => this.onSignal(m), () => this.hello());
        this.onUpdate = (update, origin) => {
            if (origin instanceof Peer) return; // from a peer: it has it
            const enc = encoding.createEncoder();
            encoding.writeVarUint(enc, MSG_SYNC);
            syncProtocol.writeUpdate(enc, update);
            this.broadcast(encoding.toUint8Array(enc));
        };
        this.onAwareness = ({ added, updated, removed }, origin) => {
            if (origin instanceof Peer) return;
            this.broadcast(this.awarenessMessage([...added, ...updated, ...removed]));
        };
        doc.on('update', this.onUpdate);
        awareness.on('update', this.onAwareness);
        this.onUnload = () => awarenessProtocol.removeAwarenessStates(awareness, [doc.clientID], 'unload');
        window.addEventListener('pagehide', this.onUnload);
    }

    hello() { this.signaling.send({ type: 'hello', from: this.id }); }
    signal(to, data) { this.signaling.send({ type: 'signal', from: this.id, to, data }); }

    onSignal({ type, from, to, data }) {
        if (!from || from === this.id || (to && to !== this.id)) return;
        let peer = this.peers.get(from);
        if (type === 'hello' || type === 'here') {
            if (peer && !peer.closed) {
                // It started again: forget the former connection
                if (type === 'hello') peer.close(); else return;
            }
            if (this.id < from) this.connectTo(from, true);
            else this.signaling.send({ type: 'here', from: this.id, to: from });
        } else if (type === 'signal') {
            if (!peer && data.sdp?.type === 'offer') peer = this.connectTo(from, false);
            peer?.onSignal(data);
        } else if (type === 'bye')
            peer?.close();
    }

    connectTo(id, initiator) {
        const peer = new Peer(this, id, initiator);
        this.peers.set(id, peer);
        return peer;
    }

    onPeerOpen(peer) {
        const enc = encoding.createEncoder();
        encoding.writeVarUint(enc, MSG_SYNC);
        syncProtocol.writeSyncStep1(enc, this.doc);
        peer.send(encoding.toUint8Array(enc));
        peer.send(this.awarenessMessage([...this.awareness.getStates().keys()]));
        this.onPeers(this.count);
    }

    onPeerMessage(peer, message) {
        const dec = decoding.createDecoder(message);
        const kind = decoding.readVarUint(dec);
        if (kind === MSG_SYNC) {
            const enc = encoding.createEncoder();
            encoding.writeVarUint(enc, MSG_SYNC);
            syncProtocol.readSyncMessage(dec, enc, this.doc, peer);
            if (encoding.length(enc) > 1) peer.send(encoding.toUint8Array(enc));
        } else if (kind === MSG_AWARENESS) {
            const update = decoding.readVarUint8Array(dec);
            // The clients of this peer, to remove when it leaves
            const d = decoding.createDecoder(update);
            for (let n = decoding.readVarUint(d); n > 0; n--) {
                peer.clients.add(decoding.readVarUint(d));
                decoding.readVarUint(d);
                decoding.readVarString(d);
            }
            awarenessProtocol.applyAwarenessUpdate(this.awareness, update, peer);
        }
    }

    onPeerClose(peer) {
        if (this.peers.get(peer.id) === peer) this.peers.delete(peer.id);
        const gone = [...peer.clients].filter(c => c !== this.doc.clientID);
        if (gone.length) awarenessProtocol.removeAwarenessStates(this.awareness, gone, peer);
        this.onPeers(this.count);
        // The connection failed, or the peer left: tell the others we are
        // here, in case it is still there (a hello would close their
        // connections)
        if (!this.destroyed) {
            clearTimeout(this.retry);
            this.retry = setTimeout(() => this.signaling.send({ type: 'here', from: this.id }), 3000);
        }
    }

    awarenessMessage(clients) {
        const enc = encoding.createEncoder();
        encoding.writeVarUint(enc, MSG_AWARENESS);
        encoding.writeVarUint8Array(enc, awarenessProtocol.encodeAwarenessUpdate(this.awareness, clients));
        return encoding.toUint8Array(enc);
    }

    broadcast(message) {
        for (const peer of this.peers.values()) if (peer.open) peer.send(message);
    }

    // Peers connected now
    get count() {
        let n = 0;
        for (const peer of this.peers.values()) if (peer.open) n++;
        return n;
    }

    async destroy() {
        this.destroyed = true;
        clearTimeout(this.retry);
        this.onUnload(); // the others remove our cursor
        this.doc.off('update', this.onUpdate);
        this.awareness.off('update', this.onAwareness);
        window.removeEventListener('pagehide', this.onUnload);
        await this.signaling.send({ type: 'bye', from: this.id }).catch(() => {});
        this.signaling.close();
        for (const peer of [...this.peers.values()]) peer.close();
    }
}

// -----------------------------------------------------------
// A shared project: the project and its Yjs document, kept the same
// -----------------------------------------------------------
const textEncoder = new TextEncoder();
const sameBytes = (a, b) => a.length === b.length && a.every((x, i) => x === b[i]);

// Change a Y.Text into a text, by replacing only what differs
function setText(ytext, text) {
    const old = ytext.toString();
    if (old === text) return;
    let start = 0;
    while (start < old.length && start < text.length && old[start] === text[start]) start++;
    let end = 0;
    while (end < old.length - start && end < text.length - start
           && old[old.length - 1 - end] === text[text.length - 1 - end]) end++;
    ytext.doc.transact(() => {
        ytext.delete(start, old.length - start - end);
        ytext.insert(start, text.slice(start, text.length - end));
    });
}

export class Shared {
    // isOpen(path): the file is in the editor, bound to its Y.Text (whose
    // changes the editor receives itself)
    // onName(name), onBundle(bundle), onEngine(engine): another peer renamed
    // the project, or changed its bundle or its engine
    // mailbox: the addresses of the mailboxes, that of new rooms first (see
    // ui/mailbox.js), or none; onKept(state) when the room is kept or
    // not, onAway(users) when changes of others were read there
    constructor(project, share, { isOpen, signaling, iceServers, onPeers = () => {}, onName = () => {},
                                  onBundle = () => {}, onEngine = () => {}, mailbox = [], onKept = () => {},
                                  onAway = () => {} }) {
        this.project = project;
        this.share = share;
        this.isOpen = isOpen;
        // The others left: the mailbox stores after a pause
        this.options = { signaling, iceServers, onPeers: count => {
            if (!count) this.mailbox?.alone();
            onPeers(count);
        } };
        this.onName = onName;
        this.onBundle = onBundle;
        this.onEngine = onEngine;
        this.doc = new Y.Doc();
        this.files = this.doc.getMap('files');
        this.meta = this.doc.getMap('meta');
        this.awareness = new awarenessProtocol.Awareness(this.doc);
        this.undoManagers = new Map(); // path → Y.UndoManager
        // The users of the clients seen since the page was opened, kept when
        // they leave: client → { name, color } (see authors.js)
        this.authors = new Map();
        this.awareness.on('change', () => {
            for (const [client, state] of this.awareness.getStates()) if (state.user) this.authors.set(client, state.user);
        });
        this.provider = null;
        this.applying = false; // changes from the document are put in the project
        this.persistence = new IndexeddbPersistence(`texpresso-share-${share.room}`, this.doc);
        const user = getUser();
        this.awareness.setLocalStateField('user', { name: user.name, color: user.color, colorLight: user.color + '33' });
        this.mailbox = mailbox.length === 0 ? null : new Mailbox(mailbox, share, this.doc, {
            user: () => { const { name, color } = getUser(); return { name, color }; },
            authorOf: client => this.authors.get(client),
            peers: () => this.provider?.count ?? 0,
            onState: state => {
                this.awareness.setLocalStateField('kept', !!state);
                onKept(state);
            },
            onAway: (users, authors) => {
                for (const [client, user] of authors) this.authors.set(client, user);
                onAway(users);
            },
        });
        // Another peer keeps the room, or stopped: read it
        let othersKept = false;
        this.awareness.on('change', () => {
            const kept = [...this.awareness.getStates()].some(([client, state]) => state.kept && client !== this.doc.clientID);
            if (this.mailbox && kept !== othersKept && kept !== !!this.mailbox.state) this.mailbox.refresh();
            othersKept = kept;
        });
    }

    get canKeep() { return !!this.mailbox; }
    get kept() { return this.mailbox?.state ?? null; }
    keep() { return this.mailbox.keep(); }
    stopKeeping() { return this.mailbox.stop(); }

    // Load the document, then put in it the project's files if seed (the
    // first time it is shared), else make the project like it
    async start(seed = false) {
        await this.persistence.whenSynced;
        if (seed) {
            // The files as they are when shared were written by nobody:
            // their text is not marked as the sharer's (see authors.js)
            const own = this.doc.clientID;
            this.doc.clientID = NOBODY;
            this.doc.transact(() => {
                for (const path of this.project.files.keys()) this.putFile(path);
                this.meta.set('main', this.project.main);
                this.meta.set('name', this.project.name);
                this.meta.set('bundle', this.project.bundle);
                this.meta.set('engine', this.project.engine);
            });
            this.doc.clientID = own;
        } else this.pull();
        this.files.observeDeep((events, txn) => !txn.local && this.onRemote(events));
        this.meta.observe((event, txn) => !txn.local && this.onRemoteMeta(event));
        this.project.onChange(change => this.applying || this.destroyed || this.onLocal(change));
    }

    connect() {
        if (!this.provider) this.mailbox?.start();
        this.provider ??= new Provider(this.doc, this.awareness, { ...this.share, ...this.options });
    }

    get peers() { return this.provider?.count ?? 0; }

    // The users here, this one first: [{ name, color, self }]
    users() {
        const users = [];
        for (const [client, state] of this.awareness.getStates())
            if (state.user) users.push({ ...state.user, self: client === this.doc.clientID });
        return users.sort((a, b) => b.self - a.self);
    }

    setUserName(name) {
        const user = { ...getUser(), name };
        setUser(user);
        this.awareness.setLocalStateField('user', { name, color: user.color, colorLight: user.color + '33' });
    }

    text(path) {
        const value = this.files.get(path);
        return value instanceof Y.Text ? value : null;
    }

    undoManager(path) {
        const ytext = this.text(path);
        let manager = this.undoManagers.get(path);
        if (manager?.scope[0] !== ytext) {
            manager?.destroy();
            manager = new Y.UndoManager(ytext);
            this.undoManagers.set(path, manager);
        }
        return manager;
    }

    // A file of the project into the document
    putFile(path) {
        const data = this.project.files.get(path);
        if (!data) return this.files.delete(path);
        const value = this.files.get(path);
        if (isText(path, data)) {
            const text = decodeText(data);
            if (value instanceof Y.Text) return setText(value, text);
            this.files.set(path, new Y.Text(text));
        } else if (!(value instanceof Uint8Array && sameBytes(value, data)))
            this.files.set(path, data);
    }

    onLocal({ put = [], remove = [], main }) {
        this.doc.transact(() => {
            for (const path of remove) this.files.delete(path);
            for (const path of put) this.putFile(path);
            if (main !== undefined) this.meta.set('main', main);
        });
    }

    setName(name) {
        this.meta.set('name', name);
    }

    setBundle(bundle) {
        this.meta.set('bundle', bundle);
    }

    setEngine(engine) {
        this.meta.set('engine', engine);
    }

    // The project like the document. Files only in the project (added while
    // the document could not be saved) go in the document.
    pull() {
        const changed = [];
        for (const [path, value] of this.files) if (!this.same(path, value)) changed.push(path);
        this.apply(changed);
        const extra = [...this.project.files.keys()].filter(p => !this.files.has(p));
        if (extra.length) this.doc.transact(() => extra.forEach(p => this.putFile(p)));
        this.onRemoteMeta();
    }

    same(path, value) {
        const data = this.project.files.get(path);
        if (!data) return false;
        return value instanceof Y.Text ? sameBytes(textEncoder.encode(value.toString()), data) : sameBytes(value, data);
    }

    onRemote(events) {
        const paths = new Set(), replaced = new Set();
        for (const event of events) {
            if (event.target === this.files)
                for (const key of event.changes.keys.keys()) { paths.add(key); replaced.add(key); }
            else if (typeof event.path[0] === 'string')
                paths.add(event.path[0]);
        }
        // The open file gets the edits of its text in the editor
        this.apply([...paths].filter(p => replaced.has(p) || !this.isOpen(p)));
    }

    apply(paths) {
        if (!paths.length) return;
        const put = [], remove = [];
        this.applying = true;
        try {
            for (const path of paths) {
                const value = this.files.get(path);
                if (value === undefined) {
                    if (this.project.files.has(path)) { this.project.remove(path); remove.push(path); }
                } else {
                    this.project.put(path, value instanceof Y.Text ? value.toString() : value, { silent: true });
                    put.push(path);
                }
            }
            if (put.length) this.project.notify({ put });
        } finally {
            this.applying = false;
        }
        // The main file may have come before its file
        this.onRemoteMeta();
    }

    onRemoteMeta() {
        this.applying = true;
        try {
            const main = this.meta.get('main');
            if (main !== undefined && main !== this.project.main && (main === null || this.project.files.has(main)))
                this.project.setMain(main);
            const name = this.meta.get('name');
            if (name && name !== this.project.name) this.onName(name);
            // Once the document has come (with a name): shared before
            // bundles had names, it has none
            const bundle = bundleName(this.meta.get('bundle'));
            if (name && bundle !== this.project.bundle) this.onBundle(bundle);
            // (none: shared before there was a choice, XeLaTeX)
            const engine = engineName(this.meta.get('engine'));
            if (name && bundle === this.project.bundle && engine !== this.project.engine) this.onEngine(engine);
        } finally {
            this.applying = false;
        }
    }

    async destroy() {
        this.destroyed = true;
        await this.mailbox?.flush();
        this.mailbox?.destroy();
        await this.provider?.destroy();
        this.provider = null;
        for (const manager of this.undoManagers.values()) manager.destroy();
        await this.persistence.destroy();
        this.doc.destroy();
    }

    // Stop sharing: forget the document (the project keeps its files)
    async clear() {
        this.destroyed = true;
        await this.mailbox?.flush();
        this.mailbox?.destroy();
        this.mailbox?.forget();
        await this.provider?.destroy();
        this.provider = null;
        await this.persistence.clearData();
        this.doc.destroy();
    }
}
