# Deploying texpresso

`deploy.sh` deploys on Cloudflare (`HOST=cloudflare`, the default, what
this page describes), on any S3-compatible storage behind a CDN
(`HOST=s3`) or in directories served by a web server of your own
(`HOST=files`): see "Other hosts". What the data host holds, and how
the app reads it, is in `BUNDLES.md`.

On Cloudflare, the site (`SITE_DIR`, by default `deploy/site/`, a page leading to the
app) and the app (`app/`, in a folder of the site) are
static files, served by a Cloudflare Worker. The TeX bundles (about
157,000 files, 3.7 GB each) and their formats are too many and too big for
a Worker. They go in an R2 bucket, served on its own domain:

    https://example.com/              the site (SITE_DIR/public/)
      test/... -> beta/...              its redirects (SITE_DIR/public/_redirects)
    https://example.com/beta/         the app (APP_URL)
      signal/ROOM                       signalling for shared projects
      feedback                          the feedback form (D1 database)
    https://data.example.com/         the bucket
      files/tt2026/v1/article.cls~h ... the files of the bundles, brotli-compressed
      files/packs/tt2026/v4/0~h ...     packs of them (from revision 4)
      tt2026/v1.lst                     the names of the files of tt2026, revision 1
      tt2026/v1.sums                    their sha256
      tt2026/v1-HASH.deps               what to download together
      tt2026/v1-HASH.fmt                its format
      tt2026/v1-HASH.luatex.fmt         its LuaTeX format, if it has LuaLaTeX
      tt2026/v1-HASH.luatex-cache       and the caches of luaotfload made with it (a tar)

A bundle (`tt2026`: TeX Live 2026, as tectonic's spec makes it) is
deployed at a revision (`v1`), the one `bundles/bundles.toml` gives; files
are stored as `FILE~h`, with their sha256 on a first line. The app finds
its data through `config.js`: the bundles it offers, each at its
revision, and the one of new projects. Locally (`app/config.js`), it
offers `tt2026`: `bundles/tt2026/`, `bundles/tt2026.lst`,
`bundles/tt2026.deps` (files as they are) and the format
`build/txetex.fmt`. `deploy.sh` writes a `config.js` with the
addresses of the bucket. `BUNDLES.md` describes what the bucket holds,
file by file, and how the app reads it.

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

       deploy/deploy.sh my.conf setup

   This creates the bucket and sets its CORS policy: GET and HEAD from
   any origin (`Access-Control-Allow-Origin: *`). The app reads the
   bucket with fetch, from another origin: it needs CORS. Any origin,
   because its files are public and immutable, and are read from several:
   each deployment of the app, a local copy, and the VS Code extension,
   whose webview's origin is `vscode-webview://ID`, an ID per
   installation, or `https://HASH.vscode-cdn.net` on vscode.dev (no list
   can name them). One answer for all is also one copy of each file in
   the data host's cache, which keeps answers by `Origin`. With `ZONE_ID`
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

## Bundles

    deploy/deploy.sh my.conf bundle

`BUNDLES` (default `tt2022 tt2026`) names the bundles the app offers, oldest
first, each made by `bundles/build.py NAME` in `bundles/` (or in
`BUNDLES_DIR`). Below, ID is a bundle at its revision, `NAME/vREV`
(`tt2026/v1`). For each one not in the bucket yet, `bundle`:
- Hashes its files (`bundle-lists.py`), checked against its `SHA256SUM`.
- Makes its list: the files of a bundle before it, or of an earlier
  revision, with the same name and contents stay where they are, in that
  folder; the others go in its own, `files/ID/`. TeX Live 2022 and 2026
  share 72% of their files (61% of the bytes), so a new release costs
  about 0.7 GB, not 1.7; a revision costs only the files it changes.
- Compresses its own files into `build/deploy/NAME-vREV-br`. Files that
  brotli does not make smaller are kept as is. A whole bundle takes about
  15–20 minutes. With `COMPRESS=none`, for a host that cannot serve
  stored brotli files, nothing is compressed (`NAME-vREV-none`), and the
  files are served as they are.
- Uploads them under `files/ID/` with rclone, with `Content-Encoding: br`
  on the compressed ones: one listing of the bucket says which files are
  missing or of another size, only those are uploaded, and a second
  listing checks them. It then fetches a few files from `DATA_URL` as a
  browser would; a failure there is reported, and the upload goes on. An
  interrupted upload resumes when run again.
- Makes its packs (`bundles/make-packs.py`, when `NAME.dirs`, `NAME.deps`
  and `NAME.usage` are in `bundles/`): the files most documents read
  together, and the small ones by package, a download for several (the
  tour: 12 requests instead of 170). They are compressed and uploaded to
  `files/packs/ID/` like the files, and the list says which file is in
  which pack (about 50 KB more, compressed). Without them, no packs: the
  app downloads each file alone.
- Uploads `ID.sums`, then `ID.lst`: once the list is there, the
  revision is complete, and later runs skip it (`RECHECK=1` compares every
  file again with the compressed copy and the bucket).

It also uploads the prefetch lists (`NAME.deps`), named by their contents
(`ID-HASH.deps`): they can be made again without a new revision. `app`
points `config.js` to them.

Each file is stored as `FILE~h`, with its sha256 on a first line, which
the app checks and removes: a body cut short on the way (by a proxy
speaking HTTP/1.1, for instance, which browsers may accept) is downloaded
again instead of being read, and cached, as the file. The name says it:
such a file cannot be taken for the file itself. The first line of the
list, `# ID SHA256SUM ~h`, tells the app.

Everything is uploaded as immutable, and a deployed revision does not
change. `bundle` refuses a bundle whose `SHA256SUM` is not that of the
list in the bucket for its revision. Projects record the name of their
bundle, not the revision:
- A fix (a changed spec, a missing file) is the next `revision` in
  `bundles/bundles.toml`; deployed, every project of the bundle uses it.
- A new TeX Live release is a new bundle (`tt2027`), which projects switch
  to in their settings.

### Adding a bundle

1. Add it to `bundles/bundles.toml`, with a title, and make it:
   `bundles/build.py tt2027`.
2. Add it at the end of `BUNDLES` (`BUNDLES="tt2026 tt2027"`): new projects
   use the last one, unless `DEFAULT_BUNDLE` says otherwise. Keep the
   order: each bundle's list was made from those before it.
3. `deploy.sh my.conf release`.

Projects keep their bundle. Their owners switch in the settings (⚙ > This
project), which asks first, and can switch back; for a shared project,
the change applies to everyone editing it.

### Removing a bundle

Removed from `BUNDLES`, a bundle is no longer offered; its projects are
compiled with the default bundle, with a notice. Its files, and those of
earlier revisions, may still be used by later ones: before deleting
`files/ID/`, check that no remaining list names `@ID`:

    rclone cat r2:BUCKET/tt2027/v1.lst | brotli -dc | grep -x @tt2026/v1

### From the first layout

Before bundles had names, the bucket held `v1/`, `v1.lst`,
`v1-HASH.deps` and `format/`, set by `BUNDLE_VERSION`, `BUNDLE_DIR`,
`FORMAT`, `DEPS` and `BUNDLE_HASHED`, which `deploy.sh` now refuses: remove
them from the configuration. `release` uploads the new layout next to the
old one (a full upload: the files are stored as `FILE~h` now), and notes
what is left of the old one. Once the app is deployed, the old files are
no longer read (pages still open from before read them until reloaded).
See what is at the top of the bucket, then delete them:

    rclone lsf r2:BUCKET --max-depth 1
    rclone purge r2:BUCKET/v1
    rclone purge r2:BUCKET/format
    rclone delete r2:BUCKET --include 'v1*' --max-depth 1

The bundle is made from a TeX Live texmf tree by `make-bundle.py`,
following a tectonic bundle spec (which files, in which order, and the
patches): `bundles/build.py NAME` runs it, the format and
`make-prefetch.py`, from the TeX Live archive pinned in
`bundles/bundles.toml` (see bundles/README.md).

## Each change of the app

    deploy/deploy.sh my.conf format app check

`format` and `app` build the engine first (once per run), as `release`
does: the wasm deployed and the native engine making the formats, from the
sources as they are. When nothing changed, make does nothing (a fraction
of a second), so a forgotten rebuild cannot ship a stale engine.

- `format` makes the format of each bundle with the native engine
  (`build/driver/retcon/dxetex-bin.exe`, see `driver/doc/RETCON.md`), in
  `build/deploy/formats`,
  when the engine or the bundle changed since it last made it, and uploads
  it under a name made from its contents, unless it is in the bucket
  already. The format depends on the engine's memory layout: an unchanged
  layout gives the same file.
  - LuaLaTeX: for a bundle that has it (`lualatex.ini`, `luaotfload.sty`
    and `luaotfload-main.lua`: built with the Lua files), and an engine
    build with the LuaTeX engine (`LUATEX_native` and `LUATEX_wasm`, see
    `driver/doc/RETCON.md`), `format` also makes its LuaTeX format and the
    caches of luaotfload, with `deploy/luatex-format.sh` (needs node; a
    minute or two), in `build/deploy/formats/NAME-vREV-luatex`, and uploads
    them. The format holds Lua bytecode, which depends on the size of
    `size_t`: it is made by the wasm engine, run by node. The database of
    the fonts is made natively (a scan of every font needs more memory than
    wasm32 has), the caches of the fonts `app/manual.tex` uses by the wasm
    engine; the app caches the others as it runs. Other bundles are
    offered with XeLaTeX only.
- `app` builds the site in
  `build/deploy/app`, writes its `config.js`, `_headers` and `wrangler.jsonc`, makes the app's tables in the
  database (`app/cloudflare/schema.sql`, if `DATABASE_NAME` is set), and
  runs `wrangler deploy`. The Worker's script is `app/cloudflare/worker.js`
  (see Shared projects and The site and the feedback below).
  - The Worker is attached to the host as a custom domain: it serves all
    of it, the site and the app.
  - `BUILD_ONLY=1` stops before changing anything: to look at
    `build/deploy/app`, or to try it with `wrangler dev` there.
- `site` builds the site alone in `build/deploy/site` and deploys its
  Worker, the app left as it is: for a change of the site only. With
  `SITE_URL` only (a site on a host of its own, see The app on a host of
  its own); otherwise the site goes with the app's Worker, by `app`.
  `BUILD_ONLY=1` works as for `app`.
- `check` fetches what a browser would and reports `ok` or `FAIL` for each
  item:
  - the page;
  - the redirect from `/path` to `/path/`;
  - the Content-Type of the wasm files;
  - `config.js`, and its default bundle;
  - the signalling endpoint (a WebSocket handshake);
  - no Content-Security-Policy on the app (the site's would stop it);
  - the feedback endpoint (an empty message, refused once the database is
    read: nothing is saved), and `config.js` showing the form;
  - the site's page, each of its functions, and the redirects of
    `SITE_DIR/public/_redirects` (those without `*` or `:placeholder`);
  - for each bundle: offered by `config.js`, its format (the one made
    here), its LuaTeX format and caches if it has LuaLaTeX, its list, its
    prefetch lists and one of its files (with its sha256): brotli
    encoding, CORS, and cached on a second request.

A route only works if the host has a proxied DNS record (orange cloud in
DNS > Records). If nothing is served on the app's host yet, add a
placeholder record: type `AAAA`, name `@` (or the subdomain), content
`100::`, proxied.

## Everything at once

After `setup`, once:

    deploy/deploy.sh my.conf release

`release` does the whole deployment, checked first:

1. It prints the configuration (every setting, defaults included), the
   commit deployed, and what is left to do for each bundle: whether it has
   to be uploaded (compressing a whole bundle takes 15–20 minutes), whether
   its format has to be made again.
2. It checks, before changing anything: the tools (`emcc`, `dune`,
   `rclone`, `brotli`, `python3`, wrangler...), that wrangler is logged in, that
   rclone reads the bucket, that each bundle is in `bundles.toml` and made
   by `make-bundle.py`, and is not another bundle of the same name than
   the one in the bucket. A failure stops here. Uncommitted changes, and a
   `SHA256SUM` other than that of `bundles.toml`, are warnings.
3. It asks before going on (`-y` does not ask, `-n` stops after the
   checks: `deploy.sh -n my.conf release`).
4. It builds the engines of `ENGINE_BUILD` (`make profile-retcon` with
   the native and wasm targets, without changing what `make` remembers):
   the wasm ones deployed, and the native one that makes the formats. The
   libraries of the engines are made by the submodule `engines`, with
   commode installed (`opam pin add .` in a checkout of it), `bear` and
   Emscripten; the first time, LuaTeX is fetched and built.
5. It runs `bundle`, `format`, `app` and `check`, and ends with what was
   uploaded, what was there already, and whether the checks passed.

Each step skips what is done, so a `release` interrupted (or failed) can
be run again.

The commands one by one, as `release` runs them:

    deploy/deploy.sh my.conf setup bundle format app check

## A test deployment

A second configuration makes a second deployment: try a release there,
then make the same one in production. Everything `deploy.sh` and `db.sh`
change comes from the configuration, so it only needs its own:

- host (`APP_URL`, e.g. `https://test.example.com/`): its Worker's
  custom domain, made by the first `release`. With `SITE_URL=none`, no
  landing page: the app alone, at the root of its host (`MOVED_FROM=/beta/`
  redirects its former folder there; the projects of each browser stay,
  the host being the same);
- Worker (`WORKER_NAME`), and with it its own Durable Objects: shared
  projects of the test site are not those of production;
- D1 database (`DATABASE_NAME`, `DATABASE_ID`): its feedback and crash
  reports, apart (`db.sh test.conf feedback`).

It shares the bucket: its files never change (named by revision and by
contents), so a test release only adds to it, and production goes on
with the files of its own `config.js`. Bundles are not uploaded twice,
and a format made for the test is there for production. `OUT` can be
shared too (`app` builds `OUT/app` again from the configuration given;
`db.sh -l` uses the last built).

`test.conf.example` is such a configuration: it reads production's and
changes the rest. Next to `my.conf`, once:

    cp deploy/test.conf.example DIR/test.conf   # DIR: where my.conf is; then edit
    npx wrangler@4 d1 create texpresso-test     # its id in test.conf
    deploy/deploy.sh test.conf setup            # the bucket: its origin added

Run `setup` before anything fetches the bucket from the test host (its
first `release` or `check`): an answer without its origin would stay in
the cache (see "When something fails", Access-Control-Allow-Origin).

Then, for each release:

    deploy/deploy.sh test.conf release          # try it on the test host
    deploy/deploy.sh my.conf release

More stages are more configurations of the same kind, e.g. a preprod
for the last try of a release as it will be in production, the test one
staying for experiments. `CHANNEL` and `CHANNEL_TITLE` label each in the
app (e.g. test), and `DEBUG=1` shows details for debugging there.

The bucket lets any origin read it, so a test deployment needs nothing
more for it.

## Other hosts

The app and the site are static files, and the data host serves
immutable files (`BUNDLES.md`): any host serving files will do, with a
few headers. What only the Worker provides is what runs on the server:
signalling and the mailbox of shared projects, the feedback form, the
crash reports, the site's functions. Elsewhere, each comes from a server
of its own, given by its address, or the app goes without:

- `SIGNALING_URL`: the signalling of shared projects (the protocol of
  `app/cloudflare/worker.js`). Without, the app has no shared projects:
  no Share button, and a link to a shared project opens it alone.
- `MAILBOX_URL`: their mailbox, e.g. `deploy/mailboxd.py` (`MAILBOX.md`).
- `FEEDBACK_URL`, `CRASHES_URL`: the feedback form and the crash
  reports (the API of `app/cloudflare/feedback.js` and `crashes.js`, as
  `app/server.py` has locally). Without, no form, no reports.
- The site's `functions/`: Cloudflare only; `deploy.sh` refuses a site
  with functions elsewhere.

`setup`, `bundle`, `format` and `app` work as above, the data going
through rclone; `check` checks what is served the same way (but not the
cache).

### On S3-compatible storage (`HOST=s3`)

    HOST=s3
    RCLONE_REMOTE=s3                 # an rclone remote of the storage
    BUCKET=texpresso-data
    DATA_URL=https://data.example.com
    APP_URL=https://example.com/tex/
    APP_DEST=s3:texpresso-www        # the root of the app's host

Each data file is stored with the headers it is to be served with
(`Content-Encoding`, `Content-Type`, `Cache-Control`), which S3 and the
CDNs in front of it serve. `setup` creates the bucket and writes its CORS
rule (any origin, GET and HEAD) for you to set (it prints the `aws`
command). The app and the site are copied to `APP_DEST` (`SITE_DEST` for
the site on a host of its own): their `_headers` and `_redirects` (in
`OUT/app/assets`) are for the CDN to apply. What matters there: no
`Content-Security-Policy` of the site on the app's folder, and
`application/wasm` for `.wasm` files (rclone sets it).

### In directories of your own (`HOST=files`)

    HOST=files
    DATA_URL=https://data.example.com
    APP_URL=https://example.com/tex/
    DATA_DEST=/srv/texpresso/data    # or sftp:server:/srv/texpresso/data
    APP_DEST=/srv/texpresso/www      # the root of the app's host

The data host is a host of its own. Every data file there is stored
compressed (`COMPRESS=br`, the default), even those brotli does not make
smaller, so that one rule serves them: `Content-Encoding: br` on every
file. With `COMPRESS=none`, they are stored as they are, for a server
that cannot add that header.

`app` writes `OUT/Caddyfile`, which serves the hosts as the app expects
(`deploy/caddyfile.py`): the app's (and the site's) headers and redirects
from their `_headers` and `_redirects`, and the data host. With
directories of another path on the server than `DATA_DEST` says (an
rclone destination), `DATA_ROOT` and `APP_ROOT` give theirs. Caddy gets
the certificates itself:

    caddy run --config build/deploy/Caddyfile

Another server needs the same. The data host, with nginx:

    server {
        server_name data.example.com;
        root /srv/texpresso/data;
        gzip off;                                  # served as stored
        add_header Access-Control-Allow-Origin * always;
        add_header Cache-Control "public, max-age=31536000, immutable";
        add_header Content-Encoding br;            # not with COMPRESS=none
    }

and for the app, at least `application/wasm` for `.wasm` files (in
nginx's `mime.types`) and no `Content-Security-Policy` of the site on its
folder.

## Installing and offline

The app can be installed (`manifest.webmanifest`): Chrome and Edge offer
it in the address bar, Android in the menu (Add to home screen), Safari in
Share > Add to Dock / Home Screen. Its service worker (`sw.js`) keeps a copy
of what the app fetched:
- the app's files are fetched from the network first, so a deployment is
  used at the next load, and from the copy when offline;
- the bundles and the formats, uploaded as immutable, come from the copy
  once fetched; a file shared by two bundles is fetched once. Offline, a document compiles with the packages it used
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
`build/deploy/app` (made by `BUILD_ONLY=1 deploy.sh CONF app`; its
database is local, `wrangler d1 execute NAME --local --file ...`).

**Changes kept for those who come back.** When the others have left, a
shared project can keep its changes on the server for 7 days, encrypted
with the key of the link: the mailbox, specified in
[MAILBOX.md](MAILBOX.md). The Worker is the mailbox (`APP_URL/mailbox/`,
a Durable Object per room); `MAILBOX_URL` puts new rooms on a server of
its own (`deploy/mailboxd.py`), while those of the Worker are used until
they expire, a week later (steps in MAILBOX.md).
Locally, `server.py` is a mailbox too (`build/mailbox.db`): two browsers
can exchange their changes through it, without signalling.

## Dropbox

Projects can sync with a folder of the user's Dropbox (`ocaml/src/dropbox.ml`):
the browser talks to Dropbox's API itself, logged in with OAuth and PKCE,
so there is no secret and nothing on our side but an app key in
`config.js`. Without `DROPBOX_APP_KEY`, there is no ☁ button.

Once, in the [Dropbox App Console](https://www.dropbox.com/developers/apps):

1. Create app: *Scoped access*; *Full Dropbox* (any folder of the
   user's: what users expect, their papers are already somewhere) or
   *App folder* (`Apps/NAME/` only). The code is the same: paths are
   relative to what the app sees.
2. Permissions: `files.metadata.read`, `files.metadata.write`,
   `files.content.read`, `files.content.write` (and `account_info.read`,
   on by default, for the name shown). Submit.
3. Settings: *OAuth 2 Redirect URIs*: `APP_URL/dropbox.html` (with
   `APP_URL` written out), and `http://localhost:8000/beta/dropbox.html`
   to try it locally; *Allow public clients (Implicit Grant & PKCE)*:
   Allow. The *App key* goes in `DROPBOX_APP_KEY`; the app secret is
   not used.
4. `deploy.sh CONF app`; `check` then says "Dropbox sync on".

A new app is in development: up to 50 users can link it; beyond, apply
for production in the App Console (Dropbox reviews the app, which can
take a few weeks: apply early). Locally, set `dropbox: { appKey: '…' }`
in `app/config.js` (not committed).

## GitHub

Projects can be committed to a repository of GitHub and pulled from it
(`ocaml/src/github.ml`), with a personal access token each user makes and
keeps in their browser: GitHub's OAuth needs a secret, and its token
exchange has no CORS, so a login would need a server; a token needs
nothing. There is nothing to set up: `github` in `config.js` is the
address of the API; `null` there removes the button.

## The site and the feedback

**The site** is the directory `SITE_DIR` (relative to the
configuration; default `deploy/site/`, a page leading to the app), served
at the root of the app's host by the same Worker (or at the root of a
host of its own, by a Worker of its own: see "The app on a host of its
own"):
- `public/`: static files, with `_headers` and `_redirects` (the
  syntax of Cloudflare Pages);
- `functions/`: Pages Functions, `functions/A/B.js` answering `/A/B`
  with its `onRequestPost`, `onRequest`... exports (plain paths only, no
  `[param]` nor middleware);
- `schema.sql`: their tables, made by `app` in the database.

Its links to the app are written for `SITE_APP_LINK` (default
`https://app.example.com`, as in `deploy/site/`): `app` makes them
`APP_URL`'s.

The app's files go in their own folder (`APP_URL`'s path, which
the site's `public/` must not have), with headers of their own: the site's
Content-Security-Policy and X-Frame-Options are removed there (`! Header`
in `_headers`), as the app runs wasm and workers, and reads the bucket.

**Redirects** are lines of `SITE_DIR/public/_redirects`: `FROM TO STATUS`,
`*` and `:splat` for the rest of the address, the query kept. The
former address of the app:

    /test     /beta/         301
    /test/*   /beta/:splat   301

The browser keeps the `#...` of shared links. Projects are kept by the
browser per host (origin): moving the app on the same host keeps them. To
open the app at the root of the site: `/  /beta/  302`.

**The database.** `DATABASE_NAME` and `DATABASE_ID` name a D1 database
(`wrangler d1 create NAME` prints the id; the id is not a secret). The
Worker reads it as `DB`, as the site's functions do. `app` makes the
tables of `SITE_DIR/schema.sql` and `app/cloudflare/schema.sql` there (each
`CREATE ... IF NOT EXISTS`). Without it, the app shows no feedback form,
and the site's functions fail.

**Queries.** `deploy/db.sh CONF QUERY` asks the database of a
configuration the usual questions (`-l`: the local one of `wrangler dev`):

    deploy/db.sh my.conf count            # subscribers, messages, crashes
    deploy/db.sh my.conf subscribers      # the waitlist
    deploy/db.sh my.conf feedback 20      # the last messages still open
    deploy/db.sh my.conf feedback -a -1   # all, one line each
    deploy/db.sh my.conf conversations    # the messages by browser, with its e-mail and our answers
    deploy/db.sh my.conf reply 12 'Fixed, thanks!'  # an answer in that browser's panel (#12 done)
    deploy/db.sh my.conf treat 12 14-16   # treated (status done)
    deploy/db.sh my.conf treat -s later -n 'after the beta' 17
    deploy/db.sh my.conf feedback -s later  # those of a status
    deploy/db.sh my.conf reopen 14
    deploy/db.sh my.conf crashes          # the crashes seen by the most browsers
    deploy/db.sh my.conf crash unreachable  # their reports: stack, browser...
    deploy/db.sh my.conf forget UID       # delete a browser's messages and reports
    deploy/db.sh my.conf sql 'SELECT ...'

Messages are listed with their numbers (`#12`), to treat them: their
status is in the table (`status`, `status_at`, `note`), NULL while open.
Columns added to a table after a database was made are added to it by
`db.sh CONF migrate`, which `deploy.sh CONF app` runs.

**Feedback.** While the app is in beta, a chat panel is open at first
(then as people leave it), and a button below the file list (in the
header on small screens) opens it again: people write
as in a messenger, each message sent at once. After the first one, a
name and an e-mail are asked, optional; given, they are saved alone (an
empty `message`), then sent with each later message: the messages of one
`uid` are one conversation. Each goes to `APP_URL/feedback`
(`app/cloudflare/feedback.js`) and is saved in the table `feedback`, with
the version of the app, the bundle of the project, the country (from
Cloudflare) and a random id of the browser (`uid`), never the document.
A browser may send 20 messages an hour; a hidden field catches simple
bots (the form has no Turnstile check yet: to add if spam comes anyway).
Reading them:

    npx wrangler@4 d1 execute DATABASE_NAME --remote \
      --command "SELECT created_at, name, email, message, version, bundle FROM feedback ORDER BY created_at DESC LIMIT 50"
    # by conversation: each browser's messages, with the e-mail it gave
    npx wrangler@4 d1 execute DATABASE_NAME --remote --command "SELECT uid, created_at, message,
      (SELECT email FROM feedback c WHERE c.uid = f.uid AND email IS NOT NULL ORDER BY created_at DESC LIMIT 1) AS contact
      FROM feedback f WHERE message <> '' ORDER BY uid, created_at"
    # all the messages of one browser, e.g. to delete spam
    npx wrangler@4 d1 execute DATABASE_NAME --remote \
      --command "DELETE FROM feedback WHERE uid = '...'"

**Answers and news.** The panel also shows what we send, among the
messages at their times, counted on its button until read:

- our answers: `db.sh CONF reply ID TEXT` answers the message `#ID`
  (table `replies`, by its `uid`; the message is then treated, unless
  `-o`). A browser that wrote to us asks `GET APP_URL/feedback?uid=` when
  the app opens, then twice a day: an answer shows within half a day
  (and is not sent by e-mail);
- the news: the file `NEWS` of the configuration (default `app/news.json`,
  none), `[{ "date": "2026-11-14", "text": "..." }]`,
  deployed with the app (edited by hand with a version; an item is new to
  each browser until read, by its date and text: editing an item shows it
  again). At a browser's first visit, the news there are then are not
  counted as new.

Locally (`app/server.py`), the answers are the lines of
`build/feedback-replies.jsonl`: `{"uid": ..., "created_at": ..., "message": ...}`.

**Crash reports.** When the engine fails (a wasm trap, an exception of
its worker), fails to load, or a script of the app throws, the app sends
a report to `APP_URL/crash` (`ocaml/src/crashes.ml`,
`app/cloudflare/crashes.js`): the error and its stack, the version, the
bundle, the engine's backend, the browser's user agent, the country and
the browser's `uid`, never the document. TeX's errors are the document's,
not crashes. They are throttled: a browser sends a crash once a day, with
how many times it happened since, at most 5 reports per page; the server
adds the repeats of a crash (same kind, message and first frame) from the
same browser within a week to the `count` of its row, and makes at most
20 rows a day per browser. People can turn them off in the settings; the
feedback panel says so. Reading them:

    # the crashes, the most frequent first
    npx wrangler@4 d1 execute DATABASE_NAME --remote --command "SELECT kind, message, SUM(count) AS times,
      COUNT(DISTINCT uid) AS browsers, MAX(last_at) AS last, MAX(version) AS version
      FROM crashes GROUP BY signature ORDER BY browsers DESC, times DESC LIMIT 30"
    # one of them, with its stack and browsers
    npx wrangler@4 d1 execute DATABASE_NAME --remote \
      --command "SELECT last_at, count, version, bundle, backend, agent, stack FROM crashes WHERE message LIKE '%...%'"

Locally, `server.py` appends them to `build/crashes.jsonl`.

The JavaScript is deployed minified (`deploy/minify.mjs`, names kept), so
the stacks point into one-line files: `ocaml.js:1:2345`. `app` keeps
the source maps of each version in `OUT/maps/VERSION` (`VERSION` is that
of the report); a stack, pasted on stdin, with the places in the sources:

    node deploy/minify.mjs -stack build/deploy/maps/VERSION < stack.txt

(`NO_MINIFY=1` deploys the scripts as they are.)

The addresses of the former waitlist are in the table `subscribers`:

    npx wrangler@4 d1 execute DATABASE_NAME --remote \
      --command "SELECT email, created_at FROM subscribers ORDER BY created_at"

Or in the dashboard: Storage & Databases > D1 > the database > Console.
Locally, `server.py` appends the feedback to `build/feedback.jsonl` (it
has no site functions).

**Secrets.** Site functions, if any, read theirs as secrets of the
Worker serving the site:

    npx wrangler@4 secret put NAME --name WORKER_NAME

### From a Pages project

When the site was a Pages project of its own on the same host (with
`wrangler.toml`, `pages_build_output_dir` and a D1 database), the Worker
takes over the host:

1. In the configuration: `APP_URL=https://example.com/beta/`, and
   `DATABASE_NAME`, `DATABASE_ID` from the Pages project's
   `wrangler.toml`: the Worker uses the same database. Then
   `deploy/deploy.sh -n my.conf release` to look at what it would do.
2. If the Pages project has secrets, set them on the
   Worker (above): they are not copied.
3. In the dashboard, Workers & Pages > the Pages project > Custom
   domains: remove the host. The site is not served until the next step.
4. At once: `deploy/deploy.sh my.conf app check` (or `release`).
   `wrangler deploy` refuses a host still attached to the Pages project.
5. Workers & Pages > the Worker > Settings > Domains & Routes: remove the
   routes left from before (`host/test*`) if they are still there. Once
   everything works, the Pages project can be deleted; its
   `*.pages.dev` address goes with it.

A `www.` host of the Pages project is not part of the Worker: redirect
it (Rules > Redirect Rules), or keep it on the Pages project.

### The app on a host of its own

The app can have a host of its own, `APP_URL=https://edit.example.com/`,
the site staying on its host: `SITE_URL=https://example.com/`. Two Workers
then: `WORKER_NAME` serves the app (with signalling, the mailbox, feedback
and crashes, as before), `SITE_WORKER_NAME` (default `WORKER_NAME-site`)
the site and its functions. Both read the database. The site's links to
the app are written for `SITE_APP_LINK` in the site's `public/` (and its
`frame-src` in `_headers`): `app` makes them `APP_URL`'s.

Browsers keep projects per origin: at the new address, the app has none
of those made at the former one. With `MOVED_FROM=/beta/` (the app's
former folder on the site's host), `app` puts there the page
`deploy/moved.html`: on its first visit in a browser, it reads the projects
kept there (with their syncs with Dropbox, their GitHub repositories, the
accounts, the shared projects and the settings) and hands them to
`APP_URL/import.html` in a hidden frame, which adds them to the app's
storage, then goes on to the app, with the `#join=...` of a shared link.
Both hosts are of one site, so the frame has the app's own storage.
Nothing is replaced: a project of the same id at the new address
(brought before) stays as it is, beside the projects made there; the
copy at the former address stays too. Later visits go on to the app at
once (`?again` brings the projects again). Not brought: the syncs with
folders of the disk (the browser keeps their permission per origin), to
link again; the page says so. On the app's host, `MOVED_FROM` and the
site's addresses sent there (`/test`) redirect to the app.

The move, once:

1. In the configuration: `APP_URL`, `SITE_URL`, `MOVED_FROM`; keep
   `WORKER_NAME`, so that the app's Worker keeps its Durable Objects (the
   rooms and the changes kept for the absent). Then
   `deploy/deploy.sh -n my.conf release`.
2. `setup` again: the bucket must let the new origin read it (CORS).
3. Dropbox: add `APP_URL/dropbox.html` to the redirect URIs of the
   Dropbox app (see Dropbox).
4. `deploy/deploy.sh my.conf release` (or `app check`): the app's Worker
   first, on its new host, then the site's, which takes the site's host
   from the app's Worker: if wrangler asks to move that custom domain,
   yes. If it refuses, remove the site's host from the app's Worker
   (Workers & Pages > the Worker > Settings > Domains & Routes) and run
   `app` again.

Tabs of the app still open at the former address lose their signalling
and mailbox (now at the new host): reloading them brings the projects
over. An app installed from the former address opens the page of the
former address, then the app in the browser: install the new one.

## Costs

R2 charges for storage and for requests, not for the bytes downloaded.
Its free tier, each month (as of 2026; see Cloudflare's R2 pricing page):
10 GB of storage, 1 million Class A operations (writes, listings) and 10
million Class B operations (reads). Beyond: $0.015 per GB-month, $4.50 per
million Class A, $0.36 per million Class B. Small files cost nothing
more: there is no minimum size per object.

- **Storage.** A bundle is 1.7 GB compressed; a later one adds only the
  files it does not share with those before it (about 0.7 GB for TeX
  Live 2022 to 2026). Several releases fit in 10 GB. Deleting is free.
- **Uploads.** One write per file: about 157,000 for a first bundle, 16% of
  a month's free writes (some $0.70 otherwise), once. `upload-bundle.sh`
  lists the bucket (one request per 1,000 names) instead of checking each
  file, and a bundle whose list is in the bucket is not uploaded again;
  `RECHECK=1` costs listings only.
- **Downloads.** Browsers read the bucket through its custom domain and
  Cloudflare's cache: a cache hit does not reach R2, and costs nothing.
  Only misses are reads (a file not yet cached at a location, or dropped
  from it). A first compilation reads a few hundred files, kept afterwards
  by the browser and the service worker: even without any cache hit, the
  free reads cover some 30,000 first loads a month. Without the cache rule,
  every request reaches R2: still cheap, but slower, which is why `check`
  fails when files are not cached.
- **The Worker.** Requests for the app's and the site's files (static
  assets) are free; only `signal/`, `feedback`, the site's functions and
  the redirects run the Worker, within the daily limits of the free plan
  (100,000 requests; see Shared projects). D1's free plan (5 million rows
  read and 100,000 written a day) is far above what feedback needs.

To see where you are: R2 Object Storage > Overview in the dashboard shows
the storage and the Class A and Class B operations of the current month,
next to the free amounts, and each bucket's Metrics tab its own share.
Usage beyond the free tier appears in Manage Account > Billing as billable
usage, charged at the end of the month. Notifications (Manage Account >
Notifications) can send an email when billable usage of a product passes
an amount: one for R2 at a few dollars says when the free tier is left
behind.

## Trying it locally

A local copy can read the bucket (it allows any origin). To use it, copy the
`bundles` of the deployed `config.js` (`build/deploy/app/assets/`)
into `app/config.js`.

## When something fails

- **"FAIL ... Content-Encoding"** on data: the object was uploaded without
  `Content-Encoding: br`. Run `bundle` again, or check that nothing (e.g.
  a Transform Rule) changes the headers.
- **"FAIL ... Access-Control-Allow-Origin"**: the CORS policy is not `*`
  (a bucket set up before it was): run `setup` again.
  If `check` adds that the bucket allows any origin but the cache kept an
  answer from before setup: the data host's files are cached by `Origin`,
  for a year, with the header of the policy of then (an origin named, or
  none). Purge that host's cache: the
  domain > Caching > Configuration > Custom Purge > Hostname, e.g.
  `data.example.com`. Production's cached files are fetched again from
  the bucket once (no egress fees).
- **"cf-cache-status ... on a second request"**: the cache rule is
  missing, or does not match `DATA_URL`'s host.
- **"FAIL index.html"**: the page is not served by the Worker's assets.
  Check the routes in Workers & Pages > texpresso > Settings > Domains &
  Routes.
- **"FAIL signal/"**: the Worker does not run for `APP_URL/signal/...`.
  Check the routes, and that `wrangler deploy` reported the `ROOMS`
  Durable Object binding.
- **In the browser**, a blocked request in the console: look for the
  request that has no CORS header.

## The app alone, before the bucket

`app` does not need the bucket, only the formats made by `format`: it
deploys a page that points to where the data will be. The page loads, but
compiling fails until `setup`, `bundle` and `format` are done.
