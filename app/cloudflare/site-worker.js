// The Worker of the site (site/), when the app is on a host of its own (see
// deploy.sh: SITE_URL): its files are served as assets, without running
// this script, which serves the Pages Functions of site/ (see site.js). The
// site's redirects (SITE_DIR/public/_redirects, deploy.sh) are answered before it.

import { SITE_ROUTES } from './site.js';
import { pagesFunction } from './pages.js';

export default {
    async fetch(request, env, ctx) {
        const site = SITE_ROUTES[new URL(request.url).pathname.replace(/\/$/, '')];
        if (site) return pagesFunction(site, request, env, ctx);
        return new Response('Not found', { status: 404 });
    },
};
