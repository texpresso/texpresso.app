// Where the app finds its data. Relative addresses are resolved against this
// file; a deployment can replace it to serve the data from elsewhere (see
// deploy.sh). Data on another origin needs CORS headers allowing the app.
const config = {
    bundle: 'bundle-2026/',     // directory of the bundle files
    bundleList: 'bundle.lst',   // names of the bundle files, one per line
    bundleDeps: 'bundle.deps',  // what to download together (make-prefetch.py)
    bundleHashed: false,        // files start with their sha256 (deploy.sh)
    format: 'txetex.fmt',       // the format, made for this build of the engine
    // Shared projects: where peers find each other (a WebSocket service, see
    // cloudflare/worker.js), and how they connect through NATs
    signaling: 'signal/',
    iceServers: [{ urls: 'stun:stun.cloudflare.com:3478' }],
};

const resolve = url => new URL(url, import.meta.url).href;
export const BUNDLE_URL = resolve(config.bundle.replace(/\/*$/, '/'));
export const BUNDLE_LIST_URL = resolve(config.bundleList);
export const BUNDLE_DEPS_URL = resolve(config.bundleDeps);
export const BUNDLE_HASHED = config.bundleHashed;
export const FORMAT_URL = resolve(config.format);
export const SIGNALING_URL = resolve(config.signaling.replace(/\/*$/, '/')).replace(/^http/, 'ws');
export const ICE_SERVERS = config.iceServers;
