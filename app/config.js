// Where the app finds its data. Relative addresses are resolved against this
// file: locally, server.py serves the app, then the top of the repository
// (bundles/, build/). A deployment replaces it to serve the data from
// elsewhere (see deploy/deploy.sh). Data on another origin needs CORS
// headers allowing the app.
const config = {
    // The bundles of TeX Live files this app can use, by name (see
    // bundles/bundles.toml). A project uses one; new projects the default.
    //   files   address of the files
    //   list    their names, one per line; deployed, '@folder' lines say
    //           in which folder of files/ the names after them are
    //   deps    what to download together (make-prefetch.py)
    //   format  the format, made from the bundle for this build of the engine
    //   hashed  files start with their sha256 (deploy.sh)
    bundles: {
        tl2026: {
            title: 'TeX Live 2026',
            files: 'bundles/tl2026/',
            list: 'bundles/tl2026.lst',
            deps: 'bundles/tl2026.deps',
            format: 'build/txetex.fmt',
            hashed: false,
        },
    },
    defaultBundle: 'tl2026',
    // Shared projects: where peers find each other (a WebSocket service, see
    // cloudflare/worker.js), and how they connect through NATs
    signaling: 'signal/',
    iceServers: [{ urls: 'stun:stun.cloudflare.com:3478' }],
};

const resolve = url => new URL(url, import.meta.url).href;
// name → { name, title, files, list, deps, format, hashed }, addresses resolved
export const BUNDLES = new Map(Object.entries(config.bundles).map(([name, b]) => [name, {
    name, title: b.title || name, hashed: !!b.hashed,
    files: resolve(b.files.replace(/\/*$/, '/')), list: resolve(b.list),
    deps: b.deps ? resolve(b.deps) : null, format: resolve(b.format),
}]));
export const DEFAULT_BUNDLE = config.defaultBundle;
export const SIGNALING_URL = resolve(config.signaling.replace(/\/*$/, '/')).replace(/^http/, 'ws');
export const ICE_SERVERS = config.iceServers;
