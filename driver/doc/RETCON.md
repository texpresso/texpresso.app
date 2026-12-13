# The engines of the app

The engines are those of
[texpresso-engines](https://github.com/texpresso/texpresso-engines) (the
submodule `engines`): TeXpresso's XeTeX and LuaTeX rewritten by
[commode](https://github.com/texpresso/commode)'s retcon tool (each engine
is its *compartment*: see commode's `doc/annotations.md`). Here is their
driver in the app, `src/rmain.c`: the protocol with the host
(`app/worker.js`), the virtual file system, invalidation, marks and
convergence. (It replaced `dmain.c`, the driver of the engine instrumented
by hand the app had first.)

What it does:

- **Backtracking.** The compartment logs its mutations on a trail: the snapshots
  are its checkpoints (`retcon_trail_checkpoint`, `retcon_trail_backtrack`),
  and the state of the driver that depends on the run (handles, positions
  of the outputs, log of the file entries) is saved with them
  (`retcon_trail_attach`). The first checkpoint is the state before the
  run: a backtrack to it restarts the run, without a new instance.
- **Steps.** The compartment yields at the `big_switch` of `main_control` every
  few thousand passes (adapted to about 10 ms), or at the next pass when
  asked (a page shipped out, the `.aux` file opened, a mark reached). The
  trackers record the step of each read. Nothing unwinds: `tex_resume` is never needed.
- **Snapshots.** One at each page, at the marks (the cursor,
  `\begin{document}`), and when a file of the project is read after 150 ms of
  work since the last one (`SNAPSHOT_WORK_MS`): in a preamble, between the
  packages, an edit of the text restarts just before it (luatexja's beamer
  document, an edit of its preamble: page 17 in 1.95 s instead of 3.4 s;
  XeTeX with xeCJK, 0.73 s instead of 1.4 s). They cost: between two of
  them, Lua and TeX rewrite the data of the format and of the packages, and
  the trail logs it again (60 to 110 MB for LuaTeX's documents of
  luatexja and ctex). Over 32, or over the memory limit, snapshots are
  merged: the one leaving the smallest gap for the history it frees
  (`retcon_trail_history`), the expensive ones of a preamble before those of
  the pages (the same beamer document, with its caches: 733 MB, 693 MB so,
  648 MB without the snapshots of the preamble).
- **Tags.** Each character read gets a position of the input clock; the
  XDV carries the tags of the glyphs (operation 250, see
  `app/renderer/xdv.js`), and the driver posts the log of the clock on three
  more channels (`CHAN_CLOCK`, `CHAN_FILES`, `CHAN_CALLS`). Each entry of
  the log has the version of the texts it was read in, as the app numbers
  them (`tex_set_version`); the app moves its offsets with the edits made
  since (`app/ui/edits.js`). The app places
  the caret and the selection of the editor in the preview, and a click on
  a glyph at its character (`app/ui/tags.js`); the pages of a line come
  from the tags of each page (the XDV scanner, `app/renderer/xdv.js`). The
  errors are placed by the tags too. There is no SyncTeX: the compartment does
  not write it (`compartment_set_synctex_enabled(false)`), and the app does not
  read it.
- **Shadows.** A file the run writes keeps, beside its bytes, where they
  were copied from: the printer of `\write` names the tag of each
  character (`input_clock_print_tag`), and each byte written alone
  (`ttstub_output_write`) records the runs of bytes copied from a file of
  the project (not of the bundle). When the file is read back (a beamer
  `.vrb`, the `.aux`), `ttstub_input_shadow` (`luatex_input_shadow` in
  `lio.c` for LuaTeX) gives the runs of each line still equal to their
  source, and the clock logs them there: the glyphs of a fragile frame are
  tagged in `main.tex`. The base version a pass leaves for the next keeps
  its shadow (`converge`). The edits of a text are logged
  (`input_translate`): a run is read at its offset now, or not if the edit
  changed its text. The places the clock got from shadows move with the
  edits in the app, as all of its entries: the table of contents read
  before an edit keeps up with the sections it names, without being read
  again.
- **minted.** `latexminted` is answered by the app (`app/minted.js`), for
  LuaTeX through `lio_system` (restricted shell escape) and for XeTeX
  through `\write18` (`ttstub_shell_escape`, shell escape enabled by
  `compartment_set_shell_escape_enabled`): `latexminted()` reads the request
  minted wrote (`_MD5.data.minted`) and writes the files the app returns.
  A highlight comes with its places: its characters at those of the code,
  the code at the bytes of the request, whose shadow places them in the
  files of the project (`shadow_compose`). The escapes of the request
  (`\"`) are placed between their neighbours, and those of the highlight
  (`\PYGZob{}`, a `\chardef` in the style the app writes, typeset at its
  token) by a loose run, not compared with the source. The code of
  `\mintinline` and `\mint`, read again by `\scantokens`, is placed by
  the clock (the lines of a pseudo file are logged where their text was
  read). A lone character between spaces (the `x` of `int x = 42;`) is
  accepted only when its neighbours confirm it, so some stay unplaced.
- **BibTeX.** The driver runs Tectonic's BibTeX before
  each pass of the convergence, on the `.aux` files the pass wrote, and
  invalidates the run from the first read of a `.bbl` that changed. The
  bridge names of Tectonic (`ttstub_*`) are the compartment's own, so
  `src/bibtex` is built with them renamed to `bibtex_*` (`RETCON_BIB_FLAGS`
  in `retcon.mk`), implemented in `rmain.c` on the virtual file system.
- **Outputs.** The files the run writes are seeds of the next session
  (`tex_seed_output`, `tex_outputs`).
- **PDF export.** xdvipdfmx (`src/xdvipdfmx`), a program of its own built
  next to the engines. It reads operation 250 as `BEGIN_REFLECT`, so the app strips the
  tags first (`stripTags` in `app/renderer/xdv.js`, recomputing the page
  pointers).

## Building

The engines come as libraries made by the submodule `engines`
(texpresso-engines) with an installed commode, `make lib` there:
`build/lib/xetex-native` (the format, the tests) and `build/lib/xetex-wasm`
(the app), from its `xetex/build-retcon` (`TRAIL=1 TAGS=1 LIB=DIR`, with
`WASM=DIR` for wasm); the build makes them when they are missing or
changed (`RETCON_native=DIR`, `RETCON_wasm=DIR`: others, used as they are).
Then, here:

    make
    make format            # build/txetex.fmt, made by the native XeTeX engine

The wasm builds use wasm exceptions for setjmp/longjmp
(`-sSUPPORT_LONGJMP=wasm`): JSPI cannot suspend the lookups of files through
the JS calls of the default.

## Testing

The native binary runs a document with a format (`READ_TRACE=1`: it prints
each file it reads, as `bundles/make-prefetch.py` needs):

    cd build/format/work
    RANDOM_WALK=6 ../../driver/retcon/dxetex-bin.exe txetex.fmt doc.tex [doc2.tex...]

It also saves the clock channels (`doc.tex.N.clock`, `.files`, `.calls`).

## The LuaTeX engine

The same driver runs the engines' LuaTeX (`-DRETCON_LUATEX`, the binaries
`dluatex-bin.*`), from the libraries of their `luatex/build-retcon` with
`TAGS=1 LIB=DIR` (`build/lib/luatex-native`, `build/lib/luatex-wasm`; or
`LUATEX_native=DIR`, `LUATEX_wasm=DIR`).

Where the XeTeX compartment calls the bridge, LuaTeX calls stdio and
kpathsea, which stay outside the compartment:

- **stdio** (`src/lio.c`, included in `rmain.c`): commode redirects the
  stdio calls of the compartment to `retcon_io_*`, implemented on the
  handles and the VFS of the bridge. A `FILE *` of the compartment is a
  handle: its reads are tracked, a file written is a new version of its
  entry, the DVI and the log go to their channels, the terminal to
  `CHAN_OUT`. A handle read out of order (a seek) counts as binary. The
  pages come at each `eop`, which the clock patch flushes. The format of
  the host is `texpresso.fmt`, read by zlib from a temporary copy.
- **kpathsea** (`src/lkpse.c`): the functions of kpathsea the compartment
  calls, on the lookups of the bridge (the files of the user, then the
  bundle, flat); the variables of texmf.cnf are a table (the sizes of TeX
  Live's). libkpathsea is not linked.
- **The files of the system**: the compartment's primitives (`prims.c` of
  the library) are compiled with `stat`, `opendir`... renamed to those of
  `lio.c` (`LUATEX_SYS` in `retcon.mk`), on the VFS. The directories are the
  root, the cache of luaotfload (`luatex-cache`) and `/fonts`, the fonts of
  the bundle and the project, which luaotfload scans for its database: the
  DVI names a font `[/fonts/NAME.otf]`. No processes, no environment.
- **Errors**: from the clock, after each step (LuaTeX has no diagnostics).
  LuaTeX ends by `exit`: only a fatal error of the driver fails the run.

The headers of the bridge for this build are in `src/bridge` (TeXpresso's,
and commode's `tectonic_bridge_core.h`). For the app, the library is made
with `WASM=DIR WASM_EH=1` (setjmp/longjmp by wasm exceptions, which JSPI
needs), and the engine has an 8 MB stack.

The options of LuaTeX are parsed by getopt of libc, outside the
compartment: `run_engine` starts it again (`optind = 0`) before each run, or
a run restarted from the beginning would parse none (and PDF output, the
mode of the format, would be kept).

The format, and the caches of luaotfload, hold Lua bytecode, which depends
on the size of `size_t`: those of the app are made by the driver in wasm,
`dluatex-node.js` (`-DRETCON_NODE`: the native driver, run by node on the
files), the bundle being `../bundle` of the working directory:

    node --stack-size=8000 dluatex-node.js texpresso.fmt     # lualatex.ini
    TEXPRESSO_OUTPUTS=out node --stack-size=8000 dluatex-node.js texpresso.fmt doc.tex

(`dluatex-bin.exe` the same, natively.) The second writes the database of
luaotfload (`luatex-cache/luatex-cache/generic/names/luaotfload-names.lua.gz`
and `.luc.gz`, if the bundle has none) and the caches of the fonts used (`fonts/otl/NAME.lua` and
`.luc`) among the outputs (`/` written `%2F`): they go to the bundle, at
these paths. The `.lua` files are portable: the scan of all the fonts of
TeX Live, which needs more than the 2 GB arena of wasm32, can be done
natively, and the `.luc` files made by `dluatex-node.js` from them. The deployment
does all this with `deploy/luatex-format.sh`, and sends the caches apart
from the bundle (`luatexCache` in `app/config.js`). Each `.lua`
of the bundle needs its `.luc`: otherwise luaotfload compiles it at every
run, and the run writes it.

luatexja keeps caches too (`luatex-cache/luatexja/*.luc`: the CID tables of
Adobe-Japan1, JIS X 0208, kinsoku, its fonts). Without them, each run makes
them again, and its Lua tables, freed in classes of the arena no other
request takes, keep hundreds of MB of the compartment for as long as the
run lives (a beamer document with luatexja: 1.4 GB, 830 MB with them): if
the bundle has luatexja, `deploy/luatex-format.sh` makes them with
`deploy/luatex-ja.tex`, and those of ctex's Fandol fonts with
`deploy/luatex-zh.tex` (a ctex document: 500 MB, 345 MB with them). The
worker gives the caches a run writes to the next runs, and keeps them
across sessions in a database of its own, by deployment (`engineFiles`,
`Made_caches`). luaotfload uses a cache if the font's size and modification
time are those in it: the files of the bundle have a fixed time
(`BUNDLE_TIME`, `lio_mtime`), the one the deployed caches are made with.

Garbage and snapshots. Lua's garbage alive when a snapshot is taken is part
of it: the snapshot keeps it, and the collector's stores to free it later
are logged like any other. With the incremental collector of Lua 5.3, which
finishes two to four cycles per document against tens of snapshots, most
garbage lived through several. The engines' Lua has the collector of Lua 5.4,
generational (`lua53-gengc.patch`), and `snapshot_push` does a minor
collection (`lua_gcyoung`) just before each snapshot: the trick of Tardis
(Barr and Marron, *Tardis: Affordable Time-Travel Debugging in Managed
Runtimes*, OOPSLA 2014), snapshots taken when the young generation is empty.
The garbage made since the last snapshot dies before the next one, and the
collection's stores are few, as it visits only the young objects and the
old ones they were stored in. Finalizers are not called there (they may
raise a Lua error, out of a protected call): they wait for the next step of
the collector. The memory freed so goes to blocks of any size when it is a
large block (commode's arena: its slabs, kept for the backtracks while a
snapshot needs them), as most of Lua's are. The same beamer document
without the caches of luatexja: 1.4 GB before, 1.2 GB with the minor
collections, 740 MB with both, no slower (650 MB with the caches).

The documents are in XDV (`--output-format=xdv`, commode's
`luatex-xdv.patch`): LuaTeX in its PDF mode, `\ifpdf` true, LaTeX's drivers
those of LuaTeX (`luatex.def`, `l3backend-luatex`, hyperref's `hluatex`,
pgf's `pgfsys-luatex`), `\pdfextension`, `pdf.print` and the box and image
resources at work, but written as DVI: the literals, color stacks, objects,
forms, images, annotations, links and destinations become the specials of
dvipdfmx, which the renderer reads and xdvipdfmx (the PDF export of the
app) as well. The fonts of luaotfload are named as its DVI mode names them
(`[file]:index=..;extend=..;slant=..;embolden=..`, glyph ids). The objects
and forms made since the last page are written at the start of the next
one, and the end of a page (`eop`) is written with the next one, or at the
end: pgf fills its resources (transparency, patterns) after the last page.
The format is `lualatex.ini`, as is.

## Limits

- The compartment yields only between commands: a loop of expansion inside one
  command (`\def\a{\a}\a`) is not interrupted (no `POLL_EXPANSION`).
- No `\write18`, as before.
- LuaLaTeX: the text of a PDF exported is not extracted well (copy, search):
  LuaTeX's DVI has glyph ids, which xdvipdfmx maps back to text only in
  part. The same with TeX Live's `lualatex --output-format=dvi` and
  `dvipdfmx`.
- XDV: the transforms of an image (`\useimageresource` with a transform)
  are ignored, with a warning; no outlines (bookmarks) or document info.
