# The app in OCaml

The JavaScript of the app (`app/`) is being ported to OCaml with
js_of_ocaml and Brr, module by module; in the end, all of it is OCaml.

    make -C ocaml        # → app/ocaml.js (also made by `make serve`)

Requires js_of_ocaml and brr (`opam install js_of_ocaml brr`).

## How a module is ported

Each JavaScript module `app/X.js` becomes `ocaml/src/x.ml`:

- **A typed API first.** The module is written for OCaml callers: records
  and variants, `Jstr.t` for text, `Brr.Tarray.uint8` for bytes, options
  instead of null, optional arguments instead of defaults. The first port
  stays close to the JavaScript (same functions, same order, same comments)
  so that the two can be compared line by line; idioms come later.
- **Brr, or small helpers of `js.ml`, for the builtins** (regular
  expressions, TextDecoder, Infinity...), with the behaviour of JavaScript
  where it differs from Brr's (a non-fatal decoder, truthiness, `s[i]`).
  What OCaml cannot express (syntax: `import()`) is in `runtime.js`.
- **Asynchronous functions** return futures of results (`Fut.or_error`);
  their bridges give promises, rejected with the error of JavaScript.
- **A temporary bridge**: `exports`, at the end of the module, gives the
  JavaScript API of the original module, converting values both ways.
  `texpresso.ml` registers it in `globalThis.texpresso_ocaml`, and `app/X.js`
  becomes a shim:

      import '../ocaml.js';
      export const { a, b } = globalThis.texpresso_ocaml.x;

  A class is a constructor returning an object (it works with `new`); its
  OCaml value is in the `_ml` field, for the other OCaml modules given the
  JavaScript object (`Edits.of_js`).
- **When the callers of a module are OCaml, its bridge goes**, and so does
  its shim. Modules sharing values that JavaScript identifies or mutates
  (the renderer's PDF objects) are ported together and switched at their
  outer interface (render.ml's XdvViewer), without intermediate bridges.
- **Malformed input.** A port gives the same results on well-formed input;
  where JavaScript would carry a value of the wrong type along (a PDF name
  where a number is expected), the port takes NaN or the default, and says
  so in a comment.

Values of the app given to modules at load (config.js, the CodeMirror
bundle) are set by their shims: `texpresso_ocaml.config(config)` (read
with `Config.get`), `texpresso_ocaml.codemirror(cm)` (`Cm.get`).

The names of properties in `Jv.get o "k"` and `Jv.obj` are OCaml strings
passed to JavaScript as bytes: fine for ASCII literals, wrong for text
(a path, a message: `é` becomes `Ã©`). A name that is text is a `Jstr.t`,
with `Jv.get'` and `Jv.set'`. A callback of no argument is
`Jv.callback ~arity:1 (fun _ -> ...)`: with `~arity:0`, the OCaml function
called without its unit is never run.

Integers are 32 bits: Infinity of JavaScript is `max_int` (`Edits.inf`),
converted by the bridges (`Js.of_int_inf`, `Js.to_int_inf`).

A literal `/re/` of JavaScript is compiled once; `Js.re` compiles at each
call. A regular expression used in a loop or per input (a special, a line)
is a top-level value (`let pdf_keyword_re = Js.re ...`, before its
function), except with the flags g or y, whose state (lastIndex) a fresh
one starts with. (Compiling per call made xdv.ml 3 times slower.)

Brr calls the methods of JavaScript by name (`Jv.call s "slice"`: the
name converted at each call), and `Jstr.equal` is OCaml's structural
equality. Code making many operations on strings (hunspell.ml) uses
`Js.Str`, direct calls of `runtime.js`, and hashes strings of JavaScript
with `Js.Str.hash`.

## Testing

Each port is compared with the original JavaScript (`git show
main:app/X.js`): in node, on recorded or random inputs, and in the app,
with a temporary shim calling both and reporting any difference, while the
browser tests run (`tests/cursor/run.sh`...). Modules not visible to
JavaScript have a `testing` export (globalThis.texpresso_ocaml.testing)
that dumps their results as plain values, for these comparisons.
`tests/manual/shots.sh` run with the JavaScript and with the port gives the
same screenshots (compare the two runs, not the committed images).

## Order

1. The logic without the DOM: diagnostics, edits, tags, beamer, outline,
   sha256, zip, prefetch (done).
2. The renderer: tfm, color, type1, pdfobj, shading, fonts, pdfcode, xdv,
   images, render, minted, the worker (done).
3. The modules of the interface: ai, review, menubar, hunspell,
   assist-tools, feedback, crashes, preview, authors, project, sync,
   folder, dropbox, github, hints, complete, spell, overlay, mailbox,
   agent, assist, collab (done).
4. The script of `index.html`, a section at a time (app_*.ml; app.ml has
   the state they share, read through accessors of the script until the
   sections that own it move): the engine, problems, projects, the lock of
   the tab, TeX's outputs, the outputs of runs, the outline, the layout, the
   slides, the preview, the menus, the folder sync, GitHub, the settings,
   sharing, the files pane, the tags (the selection from the preview, the
   place of the cursor), spelling, the questions to the engine (completion,
   hints, definitions), the views of files, the compilation loop and the
   worker (app_compile), the edits sent as patches (app_editor), the panel
   of feedback and AI assistance (app_assistance), the start and the end
   of the script (app_start), the editor's view and states
   (app_editor_view), and the main that sets them up in order and holds
   the state they share (app_main): the script of index.html only imports
   the libraries and calls it (done).
