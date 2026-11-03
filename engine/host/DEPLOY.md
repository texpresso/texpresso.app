# Deploying texpresso on Cloudflare

The app is a set of static files, served by a Cloudflare Worker. The TeX
bundle (about 157,000 files, 3.7 GB) and the format are too many and too
big for a Worker. They go in an R2 bucket, served on its own domain:

    https://example.com/tex/          the app (a Worker with static assets)
      signal/ROOM                       signalling for shared projects
    https://data.example.com/         the bucket
      v1/article.cls ...                the bundle, brotli-compressed
      v1.lst                            the names of its files
      format/txetex-HASH.fmt            the format

The app finds its data through `config.js`. Locally, the defaults are
`bundle-2026/` (at the top of the repository), `bundle.lst` and
`txetex.fmt` next to the page. `deploy.sh`
writes a `config.js` with the addresses of the bucket.

## Once: accounts and tools

1. **Cloudflare account, with your domain on it.** In the dashboard, add
   the domain (Websites > Add a domain) and set the name servers it gives
   you at your registrar. This step is already done if you bought the
   domain from Cloudflare. Both the app's host and the bucket's host must be
   in this zone.

2. **R2.** In the dashboard, open R2 Object Storage and enable it. It asks
   for a payment method even on the free tier.

3. **Tools:** `rclone`, `brotli`, `rsync`, `curl` and Node.js. Wrangler,
   Cloudflare's command line tool, runs through `npx`. Log in once:

       npx wrangler@4 login

4. **An R2 key for rclone.** In the dashboard, go to R2 > Manage API tokens
   > Create API token. Give it Object Read & Write, either on all buckets or
   on the bucket after step 2 below. Then add to `~/.config/rclone/rclone.conf`:

       [r2]
       type = s3
       provider = Cloudflare
       access_key_id = <Access Key ID>
       secret_access_key = <Secret Access Key>
       endpoint = https://<account id>.r2.cloudflarestorage.com

   The account ID is shown on the R2 overview page. Or keep the keys in
   a password manager only, and let the configuration file read them when
   deploying (see `deploy.conf.example`).

## Once: configuration

Copy `deploy.conf.example` somewhere outside the repository and fill it in:

    APP_URL=https://example.com/tex/
    DATA_URL=https://data.example.com
    BUCKET=texpresso-data
    ZONE_ID=<zone id>      # optional, from the domain's overview page

All other settings have defaults; see the top of `deploy.sh`.

Where to keep it: the file says where to deploy, not how to get in, so it
can go in a private git repository of deployment settings (with an
`rclone.conf`, if any). Keys should not be in any repository, private or
not, in clear: every clone and backup would have them. Keep them in a
password manager that the configuration reads (`pass`, `op read`...), or
encrypt them in that repository (sops with age, git-crypt). `release` warns
when the configuration or `RCLONE_CONFIG` is tracked by git.

In this repository, `.gitignore` ignores `*.conf` (but the example) and
`rclone.conf`.

## Once: the bucket

1. Create the bucket and let the app read it:

       engine/host/deploy.sh my.conf setup

   This creates the bucket and sets its CORS policy: GET and HEAD from
   the app's origin. The app is cross-origin isolated (COEP:
   require-corp), so it can only read the bucket with CORS. With `ZONE_ID`
   set, it also connects `DATA_URL`'s host to the bucket. Without
   `ZONE_ID`, do that in the dashboard: R2 > bucket > Settings > Custom
   Domains > Add.

   Wait until the domain shows as Active.

2. **Add a cache rule** (dashboard only). By default, Cloudflare caches only
   well-known extensions, and `.sty`, `.tfm` or `.fmt` are not among them.
   Without the rule, every file is fetched from R2, which is slower.

   Go to the domain > Caching > Cache Rules > Create rule:
   - If: Hostname equals `data.example.com`
   - Cache eligibility: Eligible for cache
   - Edge TTL: Use cache-control header if present

   Every object is uploaded with
   `Cache-Control: public, max-age=31536000, immutable`, so files are kept
   for a year at the edge and in browsers.

## Each bundle version

    engine/host/deploy.sh my.conf bundle

This does three things:
- Compresses `bundle-2026/` (or `BUNDLE_DIR`) into
  `engine/build/deploy/bundle-2026-br`. Files that
  brotli does not make smaller are kept as is. The first time takes about
  15–20 minutes.
- Uploads the files under `BUNDLE_VERSION/` with rclone, with
  `Content-Encoding: br` on the compressed ones: one listing of the bucket
  says which files are missing or of another size, only those are
  uploaded, and a second listing checks them. It then fetches a few files
  from `DATA_URL` as a browser would; a failure there is reported, and the
  upload is still recorded as done. An interrupted upload resumes when run
  again.
- Uploads the list of files as `BUNDLE_VERSION.lst`.

Each file is stored with its sha256 on a first line (`BUNDLE_HASHED=1`,
the default), which the app checks and removes: a body cut short on the way
(by a proxy speaking HTTP/1.1, for instance, which browsers may accept) is
downloaded again instead of being read, and cached, as the file. A version
holds one kind of files: `bundle` refuses to add hashed files to a version
uploaded without (before this), and says to set a new `BUNDLE_VERSION`, or
`BUNDLE_HASHED=0` to keep it. The compressed copy is then
`engine/build/deploy/bundle-2026-hashed-br`.

Later runs skip what is done: the compressed copy when it was completed
from this bundle (its `SHA256SUM`), the upload when the same files were
uploaded to this bucket and version (stamps in `engine/build/deploy`).
`RECHECK=1` checks every file again, in the copy and in the bucket.

Objects are cached as immutable. To change the bundle, set a new
`BUNDLE_VERSION` (v2, ...), then run `bundle` and `app` again. The old
version keeps working for pages that are still open, and can be deleted
later. A new bucket on its own domain needs no new version: its addresses
are new already.

The bundle is made from a TeX Live texmf tree by `make-bundle.py`,
following a tectonic bundle spec (which files, in which order, and the
patches):

    bundles/build.py bundle-2026

which runs `make-bundle.py`, the format and `make-prefetch.py`, from the
TeX Live archive pinned in `bundles/bundles.toml` (see bundles/README.md).

`bundle` also uploads the prefetch lists (`DEPS`, default
`bundle-2026.deps`), named by their contents (`v1-HASH.deps`): they can be
made again without a new bundle version. `app` points `config.js` to them.

## Each change of the app

Build the engine and the format first:

    make -C engine PROFILE=release
    make -C engine format      # after changes to the engine's memory layout

Then:

    engine/host/deploy.sh my.conf format app check

- `format` uploads the format under a name made from its contents, unless
  that format is already in the bucket.
- `app` builds the site in
  `engine/build/deploy/app`, writes its `config.js`, `_headers`
  (COOP/COEP) and `wrangler.jsonc`, and runs `wrangler deploy`. The
  Worker's script is `cloudflare/worker.js` (see Shared projects below).
  - When `APP_URL` has a path, the Worker gets two routes in the zone:
    `host/path` and `host/path/*`. Anything else on the host is untouched.
  - When `APP_URL` is a whole host, the Worker is attached to it as a
    custom domain.
- `check` fetches what a browser would and reports `ok` or `FAIL` for each
  item:
  - the page and its COOP/COEP headers;
  - the redirect from `/path` to `/path/`;
  - the Content-Type of the wasm files;
  - `config.js`;
  - the signalling endpoint (a WebSocket handshake);
  - the format, the list and one bundle file: brotli encoding, CORS, and
    cached on a second request.

A route only works if the host has a proxied DNS record (orange cloud in
DNS > Records). If nothing is served on the app's host yet, add a
placeholder record: type `AAAA`, name `@` (or the subdomain), content
`100::`, proxied.

## Everything at once

After `setup`, once:

    engine/host/deploy.sh my.conf release

`release` does the whole deployment, checked first:

1. It prints the configuration (every setting, defaults included), the
   commit deployed, and what is left to do: whether the bundle has to be
   compressed (15–20 minutes) or uploaded, whether the format has to be
   made again.
2. It checks, before changing anything: the tools (`emcc`, `rclone`,
   `brotli`, wrangler...), that wrangler is logged in, that rclone reads
   the bucket, that the bundle is one made by `make-bundle.py`. A failure
   stops here. Uncommitted changes in the repository and an
   `engine/host/bundle.lst` that does not list the bundle are warnings.
3. It asks before going on (`-y` does not ask, `-n` stops after the
   checks: `deploy.sh -n my.conf release`).
4. It builds the engine of `ENGINE_BUILD` (`make profile-release` with the
   native and wasm targets, without changing the profile `make`
   remembers), and the native engine that makes the format.
5. It makes the format again when the engine or the bundle changed since
   it was last made by `release` (a stamp in `engine/build/deploy`). The
   format depends on the engine's memory layout: an unchanged layout gives
   the same file, which is then not uploaded again.
6. It runs `bundle`, `format`, `app` and `check`, and ends with what was
   uploaded, what was there already, and whether the checks passed.

Each step skips what is done, so a `release` interrupted (or failed) can
be run again.

The commands one by one, as `release` runs them:

    engine/host/deploy.sh my.conf setup bundle format app check

## Installing and offline

The app can be installed (`manifest.webmanifest`): Chrome and Edge offer
it in the address bar, Android in the menu (Add to home screen), Safari in
Share > Add to Dock / Home Screen. Its service worker (`sw.js`) keeps a copy
of what the app fetched:
- the app's files are fetched from the network first, so a deployment is
  used at the next load, and from the copy when offline;
- the bundle and the format, uploaded as immutable, come from the copy
  once fetched. Offline, a document compiles with the packages it used
  before.

## Shared projects

A shared project is edited by several browsers at once. They exchange
the files directly (WebRTC); the Worker only helps them find each other.
Its script, `cloudflare/worker.js`, answers WebSockets at
`APP_URL/signal/ROOM`, with a Durable Object per room that relays the
messages of a peer to the others. The messages are encrypted with a key
that is in the shared link but never sent to the server.

`app` sets this up: the Durable Object is declared in `wrangler.jsonc`
and created by the first `wrangler deploy`. There is nothing to do in the
dashboard. It runs on the free plan: Durable Objects backed by SQLite are
included, and the rooms hibernate while nobody is signalling (connected
peers send nothing through the server once they have found each other).
The free plan's daily limits on requests and duration apply; they are
counted in Workers & Pages > texpresso > Metrics.

The peers find their own address through a STUN server, set in
`config.js` (`iceServers`; Cloudflare's by default). Two peers that are
both behind strict NATs, as on some corporate or mobile networks, cannot
connect without a TURN server: they would wait, each seeing only itself.

`signaling` in `config.js` is relative to the app (`signal/`). The local
server (`server.py`) has no signalling: sharing works on a deployment, or
with the deployed site served by `npx wrangler@4 dev` from
`engine/build/deploy/app`.

## Trying it locally

`EXTRA_ORIGINS="http://localhost:8000"` in the configuration (then
`setup` again) lets a local copy read the bucket. To use it, edit
`engine/host/config.js` to point to `DATA_URL`.

## When something fails

- **"FAIL ... Content-Encoding"** on data: the object was uploaded without
  `Content-Encoding: br`. Run `bundle` again, or check that nothing (e.g.
  a Transform Rule) changes the headers.
- **"FAIL ... Access-Control-Allow-Origin"**: the CORS policy does not
  include the app's origin. Run `setup` again after fixing `APP_URL` or
  `EXTRA_ORIGINS`.
- **"cf-cache-status ... on a second request"**: the cache rule is
  missing, or does not match `DATA_URL`'s host.
- **COOP/COEP missing**: the page is not served by the Worker's assets.
  Check the routes in Workers & Pages > texpresso > Settings > Domains &
  Routes.
- **"FAIL signal/"**: the Worker does not run for `APP_URL/signal/...`.
  Check the routes, and that `wrangler deploy` reported the `ROOMS`
  Durable Object binding.
- **In the browser**, "SharedArrayBuffer is not defined" or a blocked
  request in the console means the cross-origin isolation is broken. Look
  for the request that has no CORS header.

## The app alone, before the bucket

`app` does not need the bucket: it deploys a page that points to where
the data will be. The page loads, but compiling fails until `setup`,
`bundle` and `format` are done.
