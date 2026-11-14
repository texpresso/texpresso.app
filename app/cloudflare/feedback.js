// POST <app path>/feedback: a message of the feedback form (ocaml/src/feedback.ml),
// saved in the table feedback of the D1 database DB (schema.sql).
// GET <app path>/feedback?uid=UID: our answers to the messages of that
// browser (table replies, written by deploy/db.sh reply), oldest first:
// { ok, replies: [{ id, at, message }] }. The uid, random and kept by the
// browser, is what lets it read them.
//
// The body is JSON: { message, name?, email?, uid, version?, bundle?,
// website? }. A name or an e-mail without a message is the contact of the
// messages of that uid (asked after the first one). uid is a random id the browser keeps: the messages of one
// browser can be found, or deleted, together. website is a field people
// do not see: a bot filling it is answered as if its message was saved.

const LIMITS = { message: 10000, name: 200, email: 254, version: 100, bundle: 50 };
const UID = /^[A-Za-z0-9_-]{8,64}$/;
const EMAIL = /^[^\s@]+@[^\s@]+\.[^\s@]{2,}$/;
const PER_HOUR = 20; // messages of one uid

export const json = (body, status = 200) => new Response(JSON.stringify(body), {
    status, headers: { 'Content-Type': 'application/json; charset=utf-8', 'Cache-Control': 'no-store' },
});
export const fail = (status, error) => json({ ok: false, error }, status);

export async function feedback(request, env) {
    if (request.method === 'GET') return replies(request, env);
    if (request.method !== 'POST') return fail(405, 'Use POST to send feedback.');
    // From the app only
    const origin = request.headers.get('Origin');
    if (origin && new URL(origin).host !== new URL(request.url).host)
        return fail(403, 'Feedback is only accepted from the app.');
    if (!env.DB) return fail(503, 'Feedback is not set up on this server.');

    let body;
    try {
        body = await request.json();
    } catch {
        return fail(400, 'The message could not be read.');
    }
    if (typeof body !== 'object' || body === null) return fail(400, 'The message could not be read.');
    if (body.website) return json({ ok: true });

    const field = name => String(body[name] ?? '').trim();
    const message = field('message'), name = field('name'), email = field('email');
    const uid = field('uid'), version = field('version'), bundle = field('bundle');
    if (!message && !name && !email) return fail(400, 'Write a message first.');
    for (const [key, value] of Object.entries({ message, name, email, version, bundle }))
        if (value.length > LIMITS[key]) return fail(400, `The ${key} is too long (at most ${LIMITS[key]} characters).`);
    if (email && !EMAIL.test(email)) return fail(400, 'Enter an e-mail address like name@example.com, or none.');
    if (!UID.test(uid)) return fail(400, 'The message could not be read.');

    try {
        const now = new Date();
        const hourAgo = new Date(now - 3600e3).toISOString();
        const { recent } = await env.DB.prepare('SELECT COUNT(*) AS recent FROM feedback WHERE uid = ?1 AND created_at > ?2')
            .bind(uid, hourAgo).first();
        if (recent >= PER_HOUR) return fail(429, 'Many messages already in the last hour: try again later.');
        await env.DB.prepare(`INSERT INTO feedback (uid, created_at, name, email, message, version, bundle, country)
                              VALUES (?1, ?2, ?3, ?4, ?5, ?6, ?7, ?8)`)
            .bind(uid, now.toISOString(), name || null, email || null, message, version || null, bundle || null,
                  request.cf?.country ?? null)
            .run();
    } catch (err) {
        console.error('feedback: D1 failed', err);
        return fail(500, 'The message could not be saved right now. Try again in a minute.');
    }
    return json({ ok: true });
}

async function replies(request, env) {
    if (!env.DB) return fail(503, 'Feedback is not set up on this server.');
    const uid = new URL(request.url).searchParams.get('uid') ?? '';
    if (!UID.test(uid)) return fail(400, 'No such browser.');
    try {
        const { results } = await env.DB.prepare('SELECT id, created_at AS at, message FROM replies WHERE uid = ?1 ORDER BY created_at LIMIT 100')
            .bind(uid).all();
        return json({ ok: true, replies: results });
    } catch (err) {
        console.error('feedback: D1 failed', err);
        return fail(500, 'The answers could not be read right now.');
    }
}
