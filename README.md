# TeXpresso

A web TeX editor around a backtrackable XeTeX compiled to WebAssembly: the
document is typeset as you type, and an edit only reruns TeX from the last
point it affects.

Structure of the repository:
- [engine/](engine/)
  The C codebase of the engine (tXeTeX, from Tectonic's XeTeX), with native
  and wasm targets. See [engine/README.md](engine/README.md).
- [app/](app/)
  The web app: `index.html`, `ui/`, `renderer/`, `worker.js`, `config.js`
  (where its data is), `server.py` (a local server), `cloudflare/` (the
  Worker of a deployment).
- [bundles/](bundles/)
  The TeX data files: which TeX Live archives they are made from
  (`bundles.toml`, pinned by hash), the tectonic spec, and the scripts
  making them. The bundles themselves (`bundles/tt2026/`, flat: one
  directory, files looked up by name) are made here, not in git.
- [site/](site/)
  The site of the app's host: `public/` (the landing page, `_headers`,
  `_redirects`), `moved/` (the hand-off of the projects when the app
  moves), `schema.sql`. The app is served in its folder `beta/`, or on
  its own host, edit.texpresso.app.
- [deploy/](deploy/)
  Deployment on Cloudflare: `deploy.sh` and its helpers, see
  [deploy/README.md](deploy/README.md).
- [tests/](tests/)
  `tests/engine`, a test suite made of arXiv papers; `tests/packages`,
  a document per package; `tests/regressions`, documents that crashed
  the engine (`tests/regressions/run.sh`).
- `build/` (not in git)
  Everything made: the engine builds (`build/engine/PROFILE`), the format
  of the local app (`build/txetex.fmt`), the working directories of the
  scripts (`build/deploy`, `build/prefetch`...). Removing it loses no
  source, only time.
- [CHANGELOG.md](CHANGELOG.md), [TODO.md](TODO.md)
  Notable changes, mostly of the engine; deferred work and known
  problems.

The top-level `Makefile` runs the usual tasks (`make help`): `make engine`,
`make format`, `make serve`, `make bundle`, `make deploy CONF=...`.

## Initial setup

1. Clone the repository.
2. Make the bundle (below), or put an existing flat bundle at
   `bundles/tt2026/`.
3. [Emscripten](https://emscripten.org/docs/getting_started/downloads.html):
   the wasm targets need `emcc`/`em++` in the `PATH`. The native engine
   needs `freetype2`, `harfbuzz`, `graphite2`, `fontconfig`, `icu-uc` and
   `libpng`.
4. Build the engine:
   ``` sh
   make -C engine                   # show the build options
   make -C engine -j8 PROFILE=debug # build (the profile is remembered)
   ```
   The output is in `build/engine/PROFILE`; `build/engine/default` links
   to the last profile built, and the app links to its wasm files there.
   Then `make engine` builds the remembered profile again.
5. Make the format (LaTeX preloaded), `build/txetex.fmt`:
   ``` sh
   make format
   ```
   It is made by the native release engine from the bundle (`BUNDLE`,
   default `bundles/tt2026`). Make it again after a change of the bundle or
   of the engine's memory layout.

## Running the app locally

``` sh
make serve      # or: cd app && python3 server.py beta=. beta=.. ../site/public
```

`server.py` serves the app on http://localhost:8000/beta/ (`app/`, then
the top of the repository for the other files: `bundles/`, `build/`) and
the site (`site/public/`) on http://localhost:8000/, with the headers
that make the page cross-origin isolated (needed by SharedArrayBuffer and
JSPI). `app/config.js` says which bundles the app offers, and where it
finds each one's files, its file list (`bundles/tt2026.lst`), its
prefetch lists (`bundles/tt2026.deps`) and its format. Each project
records the name of its bundle; new ones get the default
(`defaultBundle`), and the settings (⚙) switch a project to another.

## The bundle

``` sh
bundles/build.py tt2026             # (make bundle) says where to download the archive
bundles/build.py --download tt2026  # or downloads it (5 GB)
```

`bundles/bundles.toml` pins the TeX Live texmf archive (by its sha256) and
the [tectonic bundle spec](https://github.com/tectonic-typesetting/tectonic-texlive-bundles)
(`bundles/specs/`: `bundle.toml`, `include/`, `patches/`). The script
checks and extracts the archive, then runs the steps below, skipping those
already done; nothing it makes is in git.

`bundles/make-bundle.py` makes the flat bundle from the texmf tree:

- The spec's `ignore` patterns drop files.
- Of the files with the same name, the bundle keeps the one tectonic's
  search order finds first (the spec's `include/` files, then the TeX Live
  directories in `search_order`). Files outside the search order are left
  out.
- The spec's patches are applied (tectonic's: no terminal input, a few
  fonts by file name).
- `SHA256SUM` holds a digest of the bundle, and `OUT.lst` the names of its
  files.

It takes about a minute. A bundle is known by its name, which projects
record (`tt`, for tectonic: TeX Live as tectonic's spec makes it). A new
TeX Live is a new bundle in `bundles.toml` (`tt2027`), which projects
switch to in their settings; a fix of a bundle is a new `revision` of it,
which projects use as soon as it is deployed. Each needs its own format.

`bundles/make-prefetch.py` then makes `tt2026.deps`, what the app
downloads together (TeX asks for files one at a time, each a round trip):

- for each package and class, the files a document loading only it reads,
  compiled with the native engine;
- a startup set: the files read by at least 20% of the documents of
  `tests/engine` (mostly fonts);
- with each TFM font, the Type 1 font and encoding the renderer draws it
  with (from `pdftex.map`).

At startup, the worker downloads the startup set and the packages of the
document's preamble, and with each file it reads, that file's list
(`app/ui/prefetch.js`); the page downloads the renderer's share.
It takes a few minutes, and needs the format made from the bundle.

## Deployment

The app is deployed on Cloudflare: a Worker serving the static files and
the signalling of shared projects, and an R2 bucket on its own domain for
the bundles and their formats. [deploy/README.md](deploy/README.md) has
the whole procedure; in short:

``` sh
cp deploy/deploy.conf.example my.conf   # APP_URL, DATA_URL, BUCKET...
deploy/deploy.sh my.conf setup          # once: the bucket and its CORS
deploy/deploy.sh my.conf release        # each deployment
```

`release` (or `make deploy CONF=my.conf`) prints the configuration and
what it will do, checks the tools, the logins and the bundles, asks, then
builds the engine and runs the steps below. It warns about uncommitted
changes. `-n` stops after the checks, `-y` does
not ask. The steps can also be run one by one:

``` sh
deploy/deploy.sh my.conf bundle         # per new bundle
deploy/deploy.sh my.conf format         # per change of the engine
deploy/deploy.sh my.conf app            # per change of the app
deploy/deploy.sh my.conf check          # what a browser would fetch
```

The scripts, in `deploy/`:
- `deploy.sh`: the commands above. `release` runs them all (see
  [deploy/README.md](deploy/README.md#everything-at-once)). `bundle` uploads
  the revision of each bundle of `BUNDLES` (default `tt2022 tt2026`) not in the
  bucket yet: the files no bundle before it has, compressed, under
  `files/NAME/vREVISION/` as `FILE~h` (with their sha256 on a first line),
  then its list `NAME/vREVISION.lst`, which says the folder of each file. `format` makes the
  format of each bundle when the engine changed, and uploads it under a
  name made from its hash. `app` copies the app and the wasm engine of
  `ENGINE_BUILD` (default `build/engine/retcon`, the engine with the tags), writes a `config.js`
  with the bundles and the bucket's addresses, and deploys the Worker with
  wrangler. `check` fetches the app, the signalling WebSocket, and for
  each bundle its list, format and a file, and checks their headers.
  The Worker serves the site (`site/`) at the root of the host too, with
  its Pages Functions and redirects. The feedback form saves its messages in a
  D1 database (`DATABASE_NAME`); see
  [deploy/README.md](deploy/README.md#the-site-and-the-feedback).
- `bundle-lists.py`: the sha256 of a bundle's files, and its list in the
  bucket, made from the lists of the bundles before it.
- `compress-bundle.sh SRC DST`: brotli copy of a bundle (or of the files
  `FILES` names), with the lists of the files to serve compressed or as
  is. It skips the files up to date, so an interrupted run resumes.
- `upload-bundle.sh DEST [URL [ORIGIN]]`: uploads such a copy with rclone,
  with `Content-Encoding: br` where needed and an immutable cache
  lifetime, then checks a few files through `URL`.
- `app/cloudflare/worker.js`: the Worker. It serves the static files and, at
  `signal/ROOM`, relays the encrypted messages peers exchange to connect
  to each other (a Durable Object per room). With the app on a host of
  its own, `app/cloudflare/site-worker.js` serves the site on its host,
  and `site/moved/` is the page left at the app's former address, which
  brings each browser's projects to `app/import.html` at the new one.

The bundles and the formats are cached as immutable: a changed bundle is
a new bundle, with a new name (see
[deploy/README.md](deploy/README.md#adding-a-bundle)).

## Maintenance

- **CodeMirror and Yjs**: `app/vendor/codemirror/build.sh` (needs
  npm) rebuilds `codemirror.js`, one ES module with the packages
  `entry.js` imports, and writes their versions to `versions.txt`.
- **pdf.js**: vendored in `app/vendor/pdfjs`, see its README.
- **The service worker** (`app/sw.js`) keeps the app usable
  offline: app files are fetched from the network first, and immutable
  files (bundle, format) come from its cache.
- **Engine test suite**: `tests/engine` (see its README) builds arXiv
  papers and compares the xdv files, e.g. `make -C tests/engine xdv`
  with tectonic, or `xdv-xelatex`; `xdv-to-NAME`/`xdv-from-NAME` keep a
  set of results under a name. The native engine also has a test driver:
  `dxetex FORMAT input.tex VERSION...` replays the edits of the versions
  incrementally, and `RANDOM_WALK=n` checks that rolling back gives the
  same output (run `dxetex` for the details).
- **Engine development tools**: see [engine/README.md](engine/README.md).
