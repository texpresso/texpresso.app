// <app path>/mailbox/...: the mailbox of shared projects (deploy/MAILBOX.md).
// A Durable Object per room (MailboxRoom, bound as MAILBOX), in its own
// SQLite storage: the room (one row) and its entries. deploy/mailboxd.py is
// the same for a server of its own.
//
// An object handles its requests one at a time, except while one awaits
// something else than its storage: the token is hashed and the body read
// first, then the room is read and written, so that two appends never take
// the same number. An alarm deletes the room when it expires.
//
// MAILBOX_DRAIN (a variable, see deploy.sh): new rooms go to another
// server. No room is made here, and writes no longer put back the expiry:
// a week later, all rooms here are gone.

import { DurableObject } from 'cloudflare:workers';
import { json, fail } from './feedback.js';

const ROOM = /^([A-Za-z0-9_-]{8,64})(\/log|\/snapshot)?$/;
const SIZE = 20 * 1024 * 1024;   // bytes of a room
const TTL = 7 * 24 * 3600;       // seconds kept after the last write
const WRITES = 2000;             // writes of a room a day
const PART = 1024 * 1024;        // bytes of a row of log (rows: at most 2 MB)

const now = () => Math.floor(Date.now() / 1000);
const iso = t => new Date(t * 1000).toISOString().replace(/\.\d+Z$/, 'Z');

async function sha256(text) {
    const hash = await crypto.subtle.digest('SHA-256', new TextEncoder().encode(text));
    return [...new Uint8Array(hash)].map(b => b.toString(16).padStart(2, '0')).join('');
}

function state(r, extra = {}, status = 200) {
    return json({ ok: true, ...extra, created: new Date(r.created_at).toISOString(), last: r.last, snapshot: r.snapshot, entries: r.entries, size: r.size,
                  expires: iso(r.expires_at), limits: { size: SIZE, ttl: TTL } }, status);
}

export function mailbox(request, env, path) {
    const m = ROOM.exec(path);
    if (!m) return fail(404, 'No such address.');
    if (!env.MAILBOX) return fail(503, 'The mailbox is not set up on this server.');
    return env.MAILBOX.get(env.MAILBOX.idFromName(m[1])).fetch(request);
}

// Tables (the room's own): times in seconds since 1970, created_at in
// milliseconds (it tells a room from one made again); token: SHA-256
// (hex) of the room's token; day, writes: the writes on that day (days
// since 1970)
const SCHEMA = `
CREATE TABLE IF NOT EXISTS room (
  id         INTEGER PRIMARY KEY CHECK (id = 1),
  token      TEXT    NOT NULL,
  created_at INTEGER NOT NULL,
  expires_at INTEGER NOT NULL,
  last       INTEGER NOT NULL DEFAULT 0,
  snapshot   INTEGER NOT NULL DEFAULT 0,
  entries    INTEGER NOT NULL DEFAULT 0,
  size       INTEGER NOT NULL DEFAULT 0,
  day        INTEGER NOT NULL DEFAULT 0,
  writes     INTEGER NOT NULL DEFAULT 0
);
CREATE TABLE IF NOT EXISTS log (
  seq  INTEGER NOT NULL,
  part INTEGER NOT NULL,
  data BLOB    NOT NULL,
  PRIMARY KEY (seq, part)
);`;

export class MailboxRoom extends DurableObject {
    constructor(ctx, env) {
        super(ctx, env);
        this.sql = ctx.storage.sql;
    }

    // (no table: no room, and nothing stored for asking)
    room() {
        if (!this.sql.exec("SELECT 1 FROM sqlite_master WHERE name = 'room'").toArray().length) return null;
        return this.sql.exec('SELECT * FROM room').toArray()[0] ?? null;
    }

    async remove() {
        await this.ctx.storage.deleteAlarm();
        await this.ctx.storage.deleteAll();
    }

    async alarm() {
        const r = this.room();
        if (!r || r.expires_at <= now()) await this.remove();
        else await this.ctx.storage.setAlarm(r.expires_at * 1000);
    }

    // The parts of an entry into rows
    insert(seq, data) {
        for (let at = 0, part = 0; at < data.length || part === 0; at += PART, part++)
            this.sql.exec('INSERT INTO log (seq, part, data) VALUES (?, ?, ?)', seq, part, data.slice(at, at + PART).buffer);
    }

    async fetch(request) {
        const sub = /(\/log|\/snapshot)$/.exec(new URL(request.url).pathname)?.[1] ?? '';
        const method = request.method;
        const write = method !== 'GET';
        const drain = Boolean(this.env.MAILBOX_DRAIN);
        const token = /^Bearer ([A-Za-z0-9_-]{16,128})$/.exec(request.headers.get('Authorization') ?? '')?.[1];
        if (!token) return fail(400, 'No token.');
        const hash = await sha256(token);
        const data = write && sub ? new Uint8Array(await request.arrayBuffer()) : null;

        // From here, no await but of the storage
        const t = now();
        const today = Math.floor(t / 86400);
        let r = this.room();
        if (r && r.expires_at < t) {
            await this.remove();
            r = null;
        }
        if (r && r.token !== hash) return fail(403, 'This room has another key.');
        // Draining, a write leaves the expiry as it is
        const expires = drain && r ? r.expires_at : t + TTL;

        if (sub === '' && method === 'PUT') {
            if (r) return state(r);
            if (drain) return fail(503, 'No new rooms on this mailbox: reload the page.');
            const made = { created_at: Date.now(), last: 0, snapshot: 0, entries: 0, size: 0, expires_at: expires };
            this.sql.exec(SCHEMA);
            this.sql.exec('INSERT INTO room (id, token, created_at, expires_at, day, writes) VALUES (1, ?, ?, ?, ?, 1)',
                          hash, made.created_at, expires, today);
            await this.ctx.storage.setAlarm(expires * 1000);
            return state(made, {}, 201);
        }
        if (!r) return fail(404, 'No such room.');

        if (sub === '' && method === 'GET') return state(r);
        if (sub === '' && method === 'DELETE') {
            await this.remove();
            return json({ ok: true });
        }

        if (sub === '/log' && method === 'GET') {
            const after = Number(new URL(request.url).searchParams.get('after') ?? 0);
            if (!Number.isSafeInteger(after) || after < 0) return fail(400, 'after: not a number.');
            const rows = this.sql.exec('SELECT seq, data FROM log WHERE seq > ? ORDER BY seq, part', after).toArray();
            // Entries: their parts together
            const entries = [];
            for (const row of rows) {
                const part = new Uint8Array(row.data);
                const last = entries.at(-1);
                if (last?.seq === row.seq) last.parts.push(part);
                else entries.push({ seq: row.seq, parts: [part] });
            }
            const length = entries.reduce((n, e) => n + 8 + e.parts.reduce((k, p) => k + p.length, 0), 0);
            const body = new Uint8Array(length), view = new DataView(body.buffer);
            let at = 0;
            for (const { seq, parts } of entries) {
                view.setUint32(at, seq);
                view.setUint32(at + 4, parts.reduce((k, p) => k + p.length, 0));
                at += 8;
                for (const p of parts) { body.set(p, at); at += p.length; }
            }
            return new Response(body, { headers: {
                'Content-Type': 'application/octet-stream', 'Cache-Control': 'no-store',
                'Mailbox-Last': String(r.last), 'Mailbox-Expires': iso(r.expires_at),
            } });
        }

        // Writes of entries
        if (!write || !['/log', '/snapshot'].includes(sub) || method !== (sub === '/log' ? 'POST' : 'PUT'))
            return fail(405, 'Not a request of the mailbox.');
        const writes = r.day === today ? r.writes + 1 : 1;
        if (writes > WRITES) return fail(429, 'Too many changes kept today in this room.');
        if (data.length < 13) return fail(400, 'Not an entry.');

        if (sub === '/log') {
            if (r.size + data.length > SIZE) return fail(413, 'This room is full.');
            const seq = r.last + 1;
            this.ctx.storage.transactionSync(() => {
                this.sql.exec(`UPDATE room SET last = ?, entries = entries + 1, size = size + ?,
                               expires_at = ?, day = ?, writes = ?`, seq, data.length, expires, today, writes);
                this.insert(seq, data);
            });
            if (expires !== r.expires_at) await this.ctx.storage.setAlarm(expires * 1000);
            return state({ ...r, last: seq, entries: r.entries + 1, size: r.size + data.length, expires_at: expires },
                         { seq });
        }

        // A snapshot
        const upto = Number(new URL(request.url).searchParams.get('upto'));
        if (!Number.isSafeInteger(upto) || upto < 1 || upto > r.last) return fail(400, 'upto: not an entry of this room.');
        if (upto <= r.snapshot) return fail(409, 'A newer snapshot is there.');
        if (data.length > SIZE) return fail(413, 'This room is full.');
        this.ctx.storage.transactionSync(() => {
            this.sql.exec('DELETE FROM log WHERE seq <= ?', upto);
            this.insert(upto, data);
            this.sql.exec(`UPDATE room SET snapshot = ?, expires_at = ?, day = ?, writes = ?,
                             entries = (SELECT COUNT(DISTINCT seq) FROM log),
                             size = (SELECT COALESCE(SUM(LENGTH(data)), 0) FROM log)`, upto, expires, today, writes);
        });
        if (expires !== r.expires_at) await this.ctx.storage.setAlarm(expires * 1000);
        return state(this.room());
    }
}
