// Crash reports: the engine failing (a wasm trap, an exception of the
// worker), failing to load, and the uncaught errors of the app's own
// scripts, sent to CRASH_URL (config.js; saved by cloudflare/crashes.js).
// TeX's errors are the document's, not crashes. A report has the error and
// its stack, the version of the app, the bundle, the engine's backend, the
// browser (user agent) and the id of this browser (as feedback), never the
// document.
//
// Throttled: a crash (same kind, message and first frame) is sent once a
// day from a browser, with how many times it happened since; at most
// PER_PAGE reports from a page. The server merges repeats too.
//
//   setupCrashes({ url, version, bundle, backend, enabled })
//     bundle(), backend(), enabled() → the current values
//   → report(kind, message, stack)

import { browserUid } from './feedback.js';

const SENT_KEY = 'texpresso.crash.sent'; // signature → { at, repeats }
const SENT_MAX = 100;
const DAY = 24 * 3600e3;
const PER_PAGE = 5;

// The app's addresses out of the stacks: shorter, and the same on any host
const base = new URL('..', import.meta.url).href;
const clean = text => String(text ?? '').replaceAll(base, '').slice(0, 4000);

function signature(kind, message, stack) {
    // A frame: "at f (url:1:2)" (Chrome) or "f@url:1:2" (Firefox, Safari)
    const frame = stack.split('\n').map(l => l.trim()).find(l => /^at |@/.test(l)) ?? '';
    return [kind, message.slice(0, 200), frame.replace(/:\d+(:\d+)?\)?$/, '')].join('|').replace(/\d{3,}/g, '#');
}

export function setupCrashes({ url, version, bundle, backend, enabled }) {
    let sent = 0;

    function report(kind, message, stack = '') {
        if (!enabled()) return;
        message = clean(message).slice(0, 1000) || 'unknown error';
        stack = clean(stack);
        const sig = signature(kind, message, stack);
        let log = {};
        try { log = JSON.parse(localStorage.getItem(SENT_KEY)) ?? {}; } catch {}
        const last = log[sig];
        const now = Date.now();
        if (last && now - last.at < DAY || sent >= PER_PAGE) {
            if (last) last.repeats = (last.repeats ?? 0) + 1;
            save(log);
            return;
        }
        sent++;
        log[sig] = { at: now, repeats: 0 };
        save(log);
        console.warn(`Crash report (${kind}): ${message}`);
        fetch(url, {
            method: 'POST',
            headers: { 'Content-Type': 'application/json' },
            body: JSON.stringify({ kind, message, stack, repeats: last?.repeats ?? 0, uid: browserUid(), version,
                                   bundle: bundle(), backend: backend(), agent: navigator.userAgent }),
            keepalive: true,
        }).catch(() => {});
    }

    function save(log) {
        const entries = Object.entries(log).sort((a, b) => b[1].at - a[1].at).slice(0, SENT_MAX);
        try { localStorage.setItem(SENT_KEY, JSON.stringify(Object.fromEntries(entries))); } catch {}
    }

    // Uncaught errors of the page, from the app's scripts only (not those
    // of extensions)
    // (but the browser's notice of a ResizeObserver loop: not an error)
    addEventListener('error', e => {
        if (/^ResizeObserver loop/.test(e.message)) return;
        if (e.filename?.startsWith(base))
            report('page', e.error?.message ?? e.message, e.error?.stack ?? `${e.filename}:${e.lineno}:${e.colno}`);
    });
    addEventListener('unhandledrejection', e => {
        const stack = e.reason?.stack ?? '';
        if (stack.includes(base)) report('page', e.reason?.message ?? String(e.reason), stack);
    });

    return { report };
}
