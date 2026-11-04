// <app path>/mailbox/...: the mailbox of shared projects (deploy/MAILBOX.md),
// in the tables mailbox_rooms and mailbox_log of the D1 database DB
// (schema.sql). deploy/mailboxd.py is the same for a server of its own.
//
// D1 runs a batch in one transaction, but without passing results from a
// statement to the next: a write reads the room, then writes guarded by
// what it read. Two appends at once take the same number: the second
// fails on the key of mailbox_log, and starts again.
//
// MAILBOX_READONLY (a variable, see deploy.sh): writes are refused with
// 503, while the rooms move to another server.

import { json, fail } from './feedback.js';

const ROOM = /^([A-Za-z0-9_-]{8,64})(\/log|\/snapshot)?$/;
const SIZE = 20 * 1024 * 1024;   // bytes of a room
const TTL = 7 * 24 * 3600;       // seconds kept after the last write
const WRITES = 2000;             // writes of a room a day
const PART = 1024 * 1024;        // bytes of a row of mailbox_log
const GC = 5;                    // expired rooms deleted at each write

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

// The parts of an entry into rows
function parts(db, room, seq, data) {
    const rows = [];
    for (let at = 0, part = 0; at < data.length || part === 0; at += PART, part++)
        rows.push(db.prepare('INSERT INTO mailbox_log (room, seq, part, data) VALUES (?, ?, ?, ?)')
            .bind(room, seq, part, data.subarray(at, at + PART)));
    return rows;
}

// Expired rooms, a few at each write
const collect = (db, t) => [
    db.prepare(`DELETE FROM mailbox_log WHERE room IN
        (SELECT room FROM mailbox_rooms WHERE expires_at < ? ORDER BY expires_at LIMIT ${GC})`).bind(t),
    db.prepare(`DELETE FROM mailbox_rooms WHERE room IN
        (SELECT room FROM mailbox_rooms WHERE expires_at < ? ORDER BY expires_at LIMIT ${GC})`).bind(t),
];

const bytes = value => value instanceof ArrayBuffer ? new Uint8Array(value) : Uint8Array.from(value);

export async function mailbox(request, env, path) {
    const m = ROOM.exec(path);
    if (!m) return fail(404, 'No such address.');
    const db = env.DB;
    if (!db) return fail(503, 'The mailbox is not set up on this server.');
    const [, room, sub = ''] = m;
    const method = request.method;
    const write = method !== 'GET';
    if (write && env.MAILBOX_READONLY) return fail(503, 'The mailbox is moving: try again later.');

    const token = /^Bearer ([A-Za-z0-9_-]{16,128})$/.exec(request.headers.get('Authorization') ?? '')?.[1];
    if (!token) return fail(400, 'No token.');
    const hash = await sha256(token);
    const t = now();
    const today = Math.floor(t / 86400);
    // Read once: an append may be tried again
    const data = write && sub ? new Uint8Array(await request.arrayBuffer()) : null;

    for (let attempt = 0; attempt < 5; attempt++) {
        if (attempt) await new Promise(resolve => setTimeout(resolve, 20 + Math.random() * 100));
        const r = await db.prepare('SELECT * FROM mailbox_rooms WHERE room = ?').bind(room).first();
        const live = r && r.expires_at >= t;
        if (live && r.token !== hash) return fail(403, 'This room has another key.');

        if (sub === '' && method === 'PUT') {
            if (live) return state(r);
            const made = { created_at: Date.now(), last: 0, snapshot: 0, entries: 0, size: 0, expires_at: t + TTL };
            await db.batch([
                ...collect(db, t),
                db.prepare('DELETE FROM mailbox_log WHERE room = ?').bind(room),
                db.prepare('DELETE FROM mailbox_rooms WHERE room = ?').bind(room),
                db.prepare(`INSERT INTO mailbox_rooms (room, token, created_at, expires_at, day, writes)
                            VALUES (?, ?, ?, ?, ?, 1)`).bind(room, hash, made.created_at, t + TTL, today),
            ]);
            return state(made, {}, 201);
        }
        if (!live) return fail(404, 'No such room.');

        if (sub === '' && method === 'GET') return state(r);
        if (sub === '' && method === 'DELETE') {
            await db.batch([
                db.prepare('DELETE FROM mailbox_log WHERE room = ?').bind(room),
                db.prepare('DELETE FROM mailbox_rooms WHERE room = ?').bind(room),
            ]);
            return json({ ok: true });
        }

        if (sub === '/log' && method === 'GET') {
            const after = Number(new URL(request.url).searchParams.get('after') ?? 0);
            if (!Number.isSafeInteger(after) || after < 0) return fail(400, 'after: not a number.');
            const { results } = await db.prepare(
                'SELECT seq, data FROM mailbox_log WHERE room = ? AND seq > ? ORDER BY seq, part').bind(room, after).all();
            // Entries: their parts together
            const entries = [];
            for (const row of results) {
                const data = bytes(row.data);
                const last = entries.at(-1);
                if (last?.seq === row.seq) last.parts.push(data);
                else entries.push({ seq: row.seq, parts: [data] });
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
            try {
                await db.batch([
                    ...collect(db, t),
                    db.prepare(`UPDATE mailbox_rooms SET last = ?, entries = entries + 1, size = size + ?,
                                expires_at = ?, day = ?, writes = ? WHERE room = ? AND last = ?`)
                        .bind(seq, data.length, t + TTL, today, writes, room, r.last),
                    ...parts(db, room, seq, data),
                ]);
            } catch (err) {
                if (/constraint/i.test(String(err?.message))) continue; // another append took seq
                throw err;
            }
            return state({ ...r, last: seq, entries: r.entries + 1, size: r.size + data.length, expires_at: t + TTL },
                         { seq });
        }

        // A snapshot
        const upto = Number(new URL(request.url).searchParams.get('upto'));
        if (!Number.isSafeInteger(upto) || upto < 1 || upto > r.last) return fail(400, 'upto: not an entry of this room.');
        if (upto <= r.snapshot) return fail(409, 'A newer snapshot is there.');
        if (data.length > SIZE) return fail(413, 'This room is full.');
        await db.batch([
            ...collect(db, t),
            db.prepare('DELETE FROM mailbox_log WHERE room = ? AND seq <= ?').bind(room, upto),
            ...parts(db, room, upto, data),
            db.prepare(`UPDATE mailbox_rooms SET snapshot = MAX(snapshot, ?1), expires_at = ?2, day = ?3, writes = ?4,
                          entries = (SELECT COUNT(DISTINCT seq) FROM mailbox_log WHERE room = ?5),
                          size = (SELECT COALESCE(SUM(LENGTH(data)), 0) FROM mailbox_log WHERE room = ?5)
                        WHERE room = ?5`).bind(upto, t + TTL, today, writes, room),
        ]);
        const after = await db.prepare('SELECT * FROM mailbox_rooms WHERE room = ?').bind(room).first();
        return after ? state(after) : fail(404, 'No such room.');
    }
    return fail(503, 'The mailbox is busy: try again later.');
}
