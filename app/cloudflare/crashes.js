// POST <app path>/crash: a crash report of the app (ocaml/src/crashes.ml), saved
// in the table crashes of the D1 database DB (schema.sql).
//
// The body is JSON: { kind, message, stack?, repeats?, uid, version?,
// bundle?, backend?, agent? }. The same crash (kind, message and first
// frame of the stack) from the same browser within a week adds to the
// count of its row, rather than a new row: repeated crashes cost one
// update. A browser makes at most PER_DAY new rows a day.

import { json, fail } from './feedback.js';

const KINDS = new Set(['engine', 'load', 'worker', 'page']);
const LIMITS = { message: 1000, stack: 4000, version: 100, bundle: 50, backend: 20, agent: 300 };
const UID = /^[A-Za-z0-9_-]{8,64}$/;
const PER_DAY = 20;
const MERGE = 7 * 24 * 3600e3;

export async function crashes(request, env) {
    if (request.method !== 'POST') return fail(405, 'Use POST to report a crash.');
    const origin = request.headers.get('Origin');
    if (origin && new URL(origin).host !== new URL(request.url).host)
        return fail(403, 'Crash reports are only accepted from the app.');
    if (!env.DB) return fail(503, 'Crash reports are not set up on this server.');

    let body;
    try {
        body = await request.json();
    } catch {
        return fail(400, 'Not a crash report.');
    }
    if (typeof body !== 'object' || body === null) return fail(400, 'Not a crash report.');
    const field = name => String(body[name] ?? '').slice(0, LIMITS[name] ?? 100);
    const kind = field('kind'), message = field('message'), stack = field('stack'), uid = field('uid');
    if (!KINDS.has(kind) || !message || !UID.test(uid)) return fail(400, 'Not a crash report.');
    const repeats = Math.min(Math.max(0, Math.floor(Number(body.repeats) || 0)), 1e6);

    // The crash: its kind, message, and the first frame of its stack
    // without line and column
    const frame = stack.split('\n').map(l => l.trim()).find(l => /^at |@/.test(l)) ?? '';
    const signature = [kind, message.slice(0, 200), frame.replace(/:\d+(:\d+)?\)?$/, '')].join('|').replace(/\d{3,}/g, '#');

    try {
        const now = new Date();
        const merged = await env.DB.prepare(`UPDATE crashes SET count = count + 1 + ?1, last_at = ?2, version = ?3
                                             WHERE uid = ?4 AND signature = ?5 AND last_at > ?6`)
            .bind(repeats, now.toISOString(), field('version') || null, uid, signature, new Date(now - MERGE).toISOString())
            .run();
        if (merged.meta.changes) return json({ ok: true });
        const { recent } = await env.DB.prepare('SELECT COUNT(*) AS recent FROM crashes WHERE uid = ?1 AND first_at > ?2')
            .bind(uid, new Date(now - 24 * 3600e3).toISOString()).first();
        if (recent >= PER_DAY) return fail(429, 'Many crash reports already today.');
        await env.DB.prepare(`INSERT INTO crashes (uid, signature, first_at, last_at, count, kind, message, stack,
                                                   version, bundle, backend, agent, country)
                              VALUES (?1, ?2, ?3, ?3, ?4, ?5, ?6, ?7, ?8, ?9, ?10, ?11, ?12)`)
            .bind(uid, signature, now.toISOString(), 1 + repeats, kind, message, stack || null, field('version') || null,
                  field('bundle') || null, field('backend') || null, field('agent') || null, request.cf?.country ?? null)
            .run();
    } catch (err) {
        console.error('crashes: D1 failed', err);
        return fail(500, 'The report could not be saved.');
    }
    return json({ ok: true });
}
