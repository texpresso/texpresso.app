// The service worker: the app opens and compiles offline, and can be
// installed (see manifest.webmanifest).
//
// - Files of the app: from the network first, so that a new deployment (or
//   a local build) is used at once; from the cache when offline.
// - Immutable files (Cache-Control: immutable, as the bundle and the format
//   of a deployment, see deploy.sh): from the cache once fetched. Offline,
//   documents compile with the packages they used before.
//
// Responses are cached with their headers: the page keeps the COOP/COEP
// headers it needs when it comes from the cache.

const CACHE = 'texpresso';

self.addEventListener('install', () => self.skipWaiting());
self.addEventListener('activate', e => e.waitUntil(self.clients.claim()));

self.addEventListener('fetch', e => {
    const request = e.request;
    if (request.method !== 'GET' || !/^https?:/.test(request.url) || request.headers.has('range')) return;
    e.respondWith(respond(request, e));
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
        // The page, whatever its query (?backend=...)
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
