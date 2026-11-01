// Where the app finds its data. Relative addresses are resolved against this
// file; a deployment can replace it to serve the data from elsewhere (see
// deploy.sh). Data on another origin needs CORS headers allowing the app.
const config = {
    bundle: 'bundle/',          // directory of the bundle files
    bundleList: 'bundle.lst',   // names of the bundle files, one per line
    format: 'txetex.fmt',       // the format, made for this build of the engine
};

const resolve = url => new URL(url, import.meta.url).href;
export const BUNDLE_URL = resolve(config.bundle.replace(/\/*$/, '/'));
export const BUNDLE_LIST_URL = resolve(config.bundleList);
export const FORMAT_URL = resolve(config.format);
