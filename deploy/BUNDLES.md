# Deployed bundles

How a deployment serves the TeX files the engine reads (the bundles), and
how the app finds them: for whoever deploys the app, or changes
`deploy.sh` or the app's reader (`ocaml/src/shared/prefetch.ml`). The
scripts that write it are named where they come in.

## Bundles

A bundle is a flat set of files, each known by its name alone: the files
of a TeX Live release, one per name, as the engine looks them up
(`bundles/make-bundle.py`; `bundles/README.md` says how one is made).
Names are UTF-8, without `/`; some start with a dot (`.tex`).

A bundle has a name (`tt2026`) and revisions (`bundles/bundles.toml`):
`ID` below is a revision, `NAME/vREV` (`tt2026/v4`). Projects record the
name of their bundle, not its revision: the app uses the revision its
`config.js` names. A deployed revision never changes; a fix is the next
revision, a new TeX Live a new name.

Each bundle has a `SHA256SUM`: the sha256 of, for each file in the byte
order of the names, `NAME`, a NUL byte, the sha256 of its contents in
lowercase hexadecimal, and a newline. It names the contents of the whole
bundle.

## The data host

Everything is under one address, `DATA_URL` (`https://data.example.com`):

| Path | What |
|---|---|
| `ID.lst` | the list of the bundle: its names, the folders holding them, its packs |
| `ID.sums` | the sha256 of each of its files |
| `files/FOLDER/NAME~h` | a file, with its sha256 first |
| `files/packs/ID/N~h` | pack `N` of the bundle: several files in one download |
| `ID-HASH.deps` | what to download together |
| `ID-HASH.fmt` | the XeTeX format, for one engine build |
| `ID-HASH.luatex.fmt` | the LuaTeX format, if the bundle has LuaLaTeX |
| `ID-HASH.luatex-cache` | the caches of luaotfload made with it (ustar) |

`HASH` is the first 16 hexadecimal digits of the sha256 of the file: those
files are named by their contents, and made again without a new revision.

Nothing there changes once written, and everything is served as
immutable (`Cache-Control: public, max-age=31536000, immutable`). The list
of a revision is written last, once its files and packs are all there:
a list there means a complete revision.

### Files shared between bundles

A file is stored once, in the folder of the first revision that had it
(same name, same contents), among the bundles of the deployment in their
order (`BUNDLES`, oldest first) and the earlier revisions of its own.
`files/tt2026/v1/` holds what `tt2026/v1` was the first to have; the list
of `tt2026/v4` names the files it shares under `@tt2022/v1`, `@tt2026/v1`...
A revision stores only what it changes, and a bundle what is new since
the one before: of the 162,000 files of `tt2026/v4`, 107,000 are in
`files/tt2022/v1/`, and none in `files/tt2026/v4/`.

So a folder stays as long as a list served names it: before deleting
`files/ID/`, check that no remaining list has a line `@ID`.

## Files: `NAME~h`

    <64 lowercase hex digits: the sha256 of FILE>\n
    <the bytes of FILE>

The reader checks the sha256 and removes the line. A body cut short or
altered on the way (a proxy may end an HTTP/1.1 body early, which browsers
can accept) then fails the check: it is downloaded again rather than read,
and never cached as the file. The suffix says it, so that such a file is
never taken for the file itself.

## The list: `ID.lst`

UTF-8 text, a line per item, `\n` after each:

    # tt2026/v4 dd60fde4...c2a5 ~h        header
    @tt2022/v1                            the folder of the names after it
    .tex
    09fbbfac.enc
    ...
    @tt2026/v1
    ...
    @tt2026/v2
    ...
    @tt2026/v3
    ...
    @packs/tt2026/v4                      the folder of the packs after it
    =46737 26 5436 3 174 ...              pack 0: files 46737, 46763, 52199...
    ...

(`tt2026/v4` is `tt2026/v3` with packs: it stores no file of its own.)

- The first line is `# ID SHA256SUM SUFFIX`: the revision, the
  `SHA256SUM` of the bundle, and how its files are stored: `~h` (as
  above), or empty for files stored as they are (the lists of the local
  app, in `bundles/`, have no header at all: the same). A reader refuses
  a suffix it does not know. Other lines starting with `#` are comments.
- `@FOLDER`: the names after it are in `files/FOLDER/`. The folder of the
  revision itself, if it stores files, comes first, then the others in
  byte order; the names of a folder are in byte order. Readers rely on
  none of these orders. `FOLDER` is a path under `files/`, and may have
  several components (`tt2026/v1`, `packs/tt2026/v4`; `../tt2026.packs`
  for the packs of the local app).
- A name: a file of the bundle, at `files/FOLDER/NAME~h`. Each name is
  listed once. A name not in the list is not in the bundle: the reader
  makes no request for it.
- The packs come last, after their own `@FOLDER` line: a line per pack,
  `=` and the numbers of its files, in increasing order, the first then
  the difference with the one before, separated by spaces. A number is
  the rank of a name in the list, from 0, among the lines before the
  first `=` line. The `N`-th `=` line of the list (from 0) is the pack
  `N`, at `files/FOLDER/N~h`. A file in a pack stays listed in its
  folder too, where it can be read alone.

## Packs: `files/packs/ID/N~h`

    <64 hex digits: the sha256 of what follows>\n
    <the lengths of its files in bytes, decimal, separated by spaces>\n
    <its files, one after the other>

The files are in the byte order of their names, whatever their order in
the `=` line. A pack always starts with its sha256, whatever the suffix of
the list. It does not depend on the list: made again with the same files,
it is the same.

Which files are packed is up to `bundles/make-packs.py`, from
`NAME.usage` and `NAME.deps` (`bundles/make-prefetch.py`) and `NAME.dirs`
(`make-bundle.py`): the files most documents of a corpus read, by band of
use, the small files of the startup set, and the other small files, by
package. A document makes a request per pack it needs and per file outside
the packs (on 218 arXiv papers, 28 requests instead of 118).

## The sums: `ID.sums`

`SHA256  NAME` lines (two spaces), in the byte order of the names: what
`deploy.sh` compares when it lists a later bundle (`deploy/bundle-lists.py`).
The app does not read them.

## What to download together: `ID-HASH.deps`

`NAME FILE...` lines (`bundles/make-prefetch.py`): when TeX reads `NAME`,
the app downloads the `FILE`s too, which TeX reads next. `NAME` `*` is the
startup set, downloaded at once. Lines starting with `#` are comments.
Optional: without, the app downloads each file when TeX asks for it.

## The formats

`ID-HASH.fmt` is the XeTeX format made from the bundle by the engine build
deployed: a format works with the engine that made it only, and each
deployment of a new engine uploads its own. `ID-HASH.luatex.fmt` and
`ID-HASH.luatex-cache` (an ustar archive of `luatex-cache/`, without
`.tar`, which download managers take from the browser) are LuaTeX's, for
the bundles with LuaLaTeX (`deploy/luatex-format.sh`).

## What the app is given: `config.js`

    bundles: {
        'tt2026': {
            title: 'TeX Live 2026',
            files: 'https://data.example.com/files/',
            list: 'https://data.example.com/tt2026/v4.lst',
            deps: 'https://data.example.com/tt2026/v4-3f2a...deps',
            format: 'https://data.example.com/tt2026/v4-91c0...fmt',
            luatexFormat: '...',                 (with LuaLaTeX)
            luatexCache: '...',
        },
    },
    defaultBundle: 'tt2026',

`files` is the address the folders of the list are under. The local app
has the same, with paths in the checkout (`app/config.js`).

## Looking a file up

1. The app fetches the list of the project's bundle (`list`) before the
   engine starts, and the `deps` next to it. Their startup set (`*`) is
   downloaded in the background, with the packages named in the
   preamble of the main file and what they lead to.
2. TeX asks for a name, with the extensions it tries (`article` →
   `article`, `article.tex`...). Each candidate is looked for in the
   project first, then in the bundle: only a name of the list is
   requested. None: the file is missing for TeX.
3. A name in a pack: the pack is downloaded (once, for all its files),
   its sha256 checked, and the file cut from it at the offset its lengths
   give. A pack that cannot be read: the file is downloaded alone; after
   two such packs, the app stops using packs.
4. Otherwise, `files/FOLDER/NAME~h`, its sha256 checked and removed.
5. When TeX reads `NAME`, the files `deps` gives for it are downloaded
   too.

A failure (network error, HTTP 429 or 5xx, a sha256 that does not match)
is tried again after 250 ms, 1 s and 3 s (longer for the list, the format
and the engine: up to 20 s), each time at `ADDRESS?retry=K`, an address no
cache has (the host must serve the file whatever the query). Then the app
reports a network problem, and TeX sees the file as missing. Any other
answer (404) is the file missing, at once.

## Serving it

The files are fetched from the app's page and from its worker, and from
the VS Code extension's webview, whose origin no list can name. The data
host answers every origin: `Access-Control-Allow-Origin: *` on `GET` and
`HEAD`.

Compression is a matter of transport: everything above is the bytes a
client gets after decoding. By default (`COMPRESS=br`), `deploy.sh`
stores the files compressed with brotli (quality 11), to be served with
`Content-Encoding: br`; a file brotli does not make smaller (images,
archives, most fonts) is stored as it is, served without (with
`HOST=files`, every file is stored compressed, so that one rule of the
server serves them all). The list, the
sums, the `deps` and the formats are always compressed then. With
`COMPRESS=none`, everything is stored and served as it is: more bytes
downloaded, but any host serving files will do.

A host serving the compressed files must send them as they are, with
their `Content-Encoding`: one that decompresses them, or compresses them
again, serves bytes their sha256 does not match. `deploy.sh check`
fetches a few of them as a browser would.

The app does not need the files to be cached by the host, but a cache near
the users makes a difference: a document reads a few hundred files.
