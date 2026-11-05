# The retcon profile

`PROFILE=retcon` builds the engine from the XeTeX of
[TeXpresso](https://github.com/let-def/texpresso) rewritten by commode's
retcon tool (the engine is its *compartment*: see commode's
`doc/annotations.md`),
instead of the hand-instrumented engine of `src/xetex` and `src/instrument`
(INSTRUMENT.md). The driver is `src/rmain.c`, adapted from `src/dmain.c`:
the same protocol with the host (`app/worker.js`), the same virtual file
system, invalidation, marks and convergence.

What changes:

- **Backtracking.** The compartment logs its mutations on a trail: the snapshots
  are its checkpoints (`retcon_trail_checkpoint`, `retcon_trail_backtrack`),
  and the state of the driver that depends on the run (handles, positions
  of the outputs, log of the file entries) is saved with them
  (`retcon_trail_attach`). The first checkpoint is the state before the
  run: a backtrack to it restarts the run, without a new instance.
- **Steps.** The compartment yields at the `big_switch` of `main_control` every
  few thousand passes (adapted to about 10 ms), or at the next pass when
  asked (a page shipped out, the `.aux` file opened, a mark reached). The
  cycles of `dmain.c` are these steps: the trackers record the step of each
  read. Nothing unwinds: `tex_resume` is never needed.
- **Tags.** Each character read gets a position of the input clock; the
  XDV carries the tags of the glyphs (operation 250, see
  `app/renderer/xdv.js`), and the driver posts the log of the clock on three
  more channels (`CHAN_CLOCK`, `CHAN_FILES`, `CHAN_CALLS`). The app places
  the caret and the selection of the editor in the preview, and a click on
  a glyph at its character (`app/ui/tags.js`); the pages of a line come
  from the tags of each page (the XDV scanner, `app/renderer/xdv.js`). The
  errors are placed by the tags too. There is no SyncTeX: the compartment does
  not write it (`compartment_set_synctex_enabled(false)`), and the app does not
  read it; the other profiles, which have no tags, have no navigation
  between the source and the preview.
- **BibTeX.** As in `dmain.c`, the driver runs Tectonic's BibTeX before
  each pass of the convergence, on the `.aux` files the pass wrote, and
  invalidates the run from the first read of a `.bbl` that changed. The
  bridge names of Tectonic (`ttstub_*`) are the compartment's own, so
  `src/bibtex` is built with them renamed to `bibtex_*` (`RETCON_BIB_FLAGS`
  in `retcon.mk`), implemented in `rmain.c` on the virtual file system.
- **Outputs.** The files the run writes are seeds of the next session
  (`tex_seed_output`, `tex_outputs`), as with `dmain.c`.
- **PDF export.** The xdvipdfmx of the release profile, copied next to the
  engine. It reads operation 250 as `BEGIN_REFLECT`, so the app strips the
  tags first (`stripTags` in `app/renderer/xdv.js`, recomputing the page
  pointers).

## Building

The retcon comes as two libraries made by commode's
`tools/check-texpresso-retcon`, from a built TeXpresso (`TEXPRESSO`) and,
for wasm, its objects built by `tools/wasm/build-texpresso` (`W`, after
`tools/wasm/build-libs`):

    # native: the format, the test driver
    TRAIL=1 TAGS=1 LIB=$RETCON_native tools/check-texpresso-retcon $TEXPRESSO $WORK x
    # wasm: the app
    WASM=$W TRAIL=1 TAGS=1 LIB=$RETCON_wasm tools/check-texpresso-retcon $TEXPRESSO $WORK x

Then, here:

    make PROFILE=retcon RETCON_native=DIR RETCON_wasm=DIR
    make format            # build/txetex.fmt, made by the native retcon engine

The format is the retcon engine's own: the other profiles cannot read it, nor
the retcon engine theirs. The wasm builds use wasm exceptions for setjmp/longjmp
(`-sSUPPORT_LONGJMP=wasm`): JSPI cannot suspend the lookups of files through
the JS calls of the default.

## Testing

The native binary runs as the one of `dmain.c`:

    cd build/format/work
    RANDOM_WALK=6 ../../engine/retcon/dxetex-bin.exe txetex.fmt doc.tex [doc2.tex...]

It also saves the clock channels (`doc.tex.N.clock`, `.files`, `.calls`).

## Limits

- The compartment yields only between commands: a loop of expansion inside one
  command (`\def\a{\a}\a`) is not interrupted (no `POLL_EXPANSION`).
- No `\write18`, as before.
