// The service worker: the app opens and compiles offline, and can be
// installed (see manifest.webmanifest).
//
// - Installed (the first visit), it keeps what the app fetches only when
//   needed: the manual, the Vim mode, the PDF.js worker, xdvipdfmx for
//   the PDF export, the Zstandard decoder of zips, the usage counts that
//   rank the completions and the hints of LaTeX's commands (ON_DEMAND).
//
// - Files of the app: from the network first, so that a new deployment (or
//   a local build) is used at once; from the cache when offline.
// - Immutable files (Cache-Control: immutable, as the bundle and the format
//   of a deployment, see deploy.sh): from the cache once fetched. Offline,
//   documents compile with the packages they used before.
//
// Responses are cached with their headers.
//
// - In a browser without WebAssembly JSPI, the app's responses get the
//   headers of a cross-origin isolated page (COOP/COEP): SharedArrayBuffer,
//   for the engine in a thread of its own (app/engine-thread.js). The
//   page reloads once for them (Pwa.isolate_once). Other browsers get the
//   responses as they are.

const CACHE = 'texpresso';

const ISOLATE = typeof WebAssembly === 'object' && !('Suspending' in WebAssembly);

function isolated(response) {
    if (!ISOLATE || response.type === 'opaque' || response.type === 'opaqueredirect' || response.status === 0) return response;
    const headers = new Headers(response.headers);
    headers.set('Cross-Origin-Opener-Policy', 'same-origin');
    headers.set('Cross-Origin-Embedder-Policy', 'require-corp');
    if (!headers.has('Cross-Origin-Resource-Policy')) headers.set('Cross-Origin-Resource-Policy', 'same-origin');
    return new Response(response.body, { status: response.status, statusText: response.statusText, headers });
}

// Fetched when they are first needed, so fetched now: offline, they would
// be missing until then. With the images of the manual (its <img>).
const ON_DEMAND = ['manual.html', 'manual.tex', 'vendor/codemirror/vim.js', 'vendor/pdfjs/pdf.worker.min.mjs',
    'xdvipdfmx.js', 'xdvipdfmx.wasm', 'vendor/fzstd.mjs', 'vendor/usage/usage.json',
    ...['hints.lst', 'packages.json', 'local.json', 'packages.desc.json', 'providers.json', 'symbols.json', 'latex.ltx.json', 'primitives.json'].map(f => `vendor/hints/${f}`)];

self.addEventListener('install', e => {
    self.skipWaiting();
    e.waitUntil(precache().catch(err => console.warn('service worker: not all kept for offline,', err)));
});

async function precache() {
    const cache = await caches.open(CACHE);
    const manual = await fetch('manual.html');
    if (!manual.ok) return;
    const images = [...(await manual.clone().text()).matchAll(/<img[^>]* src="([^"]+)"/g)].map(m => m[1]);
    await cache.put('manual.html', manual);
    await Promise.all([...ON_DEMAND.slice(1), ...images].map(url => cache.add(url).catch(() => {})));
}
self.addEventListener('activate', e => e.waitUntil(self.clients.claim()));

self.addEventListener('fetch', e => {
    const request = e.request;
    if (request.method !== 'GET' || !/^https?:/.test(request.url) || request.headers.has('range')) return;
    e.respondWith(respond(request, e).then(r => new URL(request.url).origin === self.location.origin ? isolated(r) : r));
});

// The cache is a help, never an obstacle: when the browser's storage fails
// (a broken profile, a full disk, a private window), requests go to the
// network as if there were no service worker. The copy put in the cache
// keeps the service worker alive until it is written (waitUntil): a long
// download otherwise outlasts its idle timeout.
async function respond(request, event) {
    let cache = null, cached = null;
    try {
        cache = await caches.open(CACHE);
        // The page, whatever its query
        cached = await cache.match(request, { ignoreSearch: request.mode === 'navigate' });
    } catch (err) {
        console.warn('service worker: no cache,', err);
    }
    if (cached && /\bimmutable\b/.test(cached.headers.get('Cache-Control') ?? '')) return cached;
    try {
        const response = await fetch(request);
        if (cache && response.ok && response.status === 200 && response.type !== 'opaque')
            event.waitUntil(cache.put(request, response.clone()).catch(() => {}));
        return response;
    } catch (err) {
        if (cached) return cached;
        throw err;
    }
}
