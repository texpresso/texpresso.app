# The app in OCaml

The logic of the app is OCaml, compiled to JavaScript by js_of_ocaml, with
Brr for the browser's APIs. What is still JavaScript is the glue that loads
it: `index.html` imports the libraries (CodeMirror, `config.js`) and calls
`texpresso_ocaml.app.main`; `worker.js` and `spell-worker.js` import their
script; `import.html` uses `texpresso_ocaml.project`.

    make -C ocaml        # also made by `make serve` and deploy/deploy.sh

Requires js_of_ocaml and brr (`opam install js_of_ocaml brr`). Three
scripts, each with only the modules it uses:

| script | entry point | what |
|---|---|---|
| `app/ocaml.js` | `texpresso.ml` | the page |
| `app/ocaml-worker.js` | `engine_worker.ml` | the engine's worker (worker.ml) |
| `app/ocaml-spell.js` | `spell_checker.ml` | the spell checker's worker (spell_worker.ml) |

`bench.ml` is a fourth, for benchmarks only (`texpresso_bench`: the hot
paths callable from a page). Each module has an `.mli`: what it is for,
and only what other modules use, documented.

## The modules

- **Libraries without the DOM**: `js` (what Brr lacks: regular expressions,
  `Js.Str` and `Js.Tbl` over JavaScript strings and Maps), `edits`, `tags`,
  `outline`, `beamer`, `diagnostics`, `sha256`, `zip`, `hunspell`.
- **The renderer**: `xdv` (scanning and interpreting XDV), `pdfobj`,
  `pdfcode`, `shading`, `color`, `fonts`, `tfm`, `type1`, `images`,
  `canvas`, `render` (the viewer: layout and drawing of pages), `minted`.
- **The engine's worker**: `worker`, `prefetch` (the bundle's files).
- **The interface**: `preview`, `overlay`, `spell`, `menubar`, `project`,
  `sync`, `folder`, `dropbox`, `github`, `collab`, `authors`, `complete`,
  `hints`, `review`, `feedback`, `crashes`, `ai`, `agent`, `assist`,
  `assist_tools`, `mailbox`; `dom` and `cm` (the CodeMirror bundle, typed).
- **The page** (once the script of `index.html`): one `app_<section>.ml`
  per section, set up in order by `app_main.ml`. `app.ml` holds what they
  share: the editor's state, the compilation's, the project, the settings,
  and `App.hooks`, a record of functions that the sections owning them set
  at load, for the calls that go up the order of the modules (a section
  calling one set up later). Other calls are direct.
  `window.texpresso`, the API of the console and of the tests, is made by
  `App_main.console_api`.

## Writing OCaml for js_of_ocaml

Text is `Jstr.t` (JavaScript strings), bytes are `Brr.Tarray.uint8`.
JSON-like values that only pass through (settings, metadata, the bundle's
list) stay `Jv.t`.

- **Names of properties** in `Jv.get o "k"` and `Jv.obj` are OCaml strings
  passed to JavaScript as bytes: fine for ASCII literals, wrong for text (a
  path, a message: `é` becomes `Ã©`). A name that is text is a `Jstr.t`,
  with `Jv.get'` and `Jv.set'`.
- **Callbacks**: one of no argument is `Jv.callback ~arity:1 (fun _ -> ...)`;
  with `~arity:0`, the OCaml function called without its unit never runs.
- **Integers** are 32 bits: Infinity is `max_int` (`Edits.inf`). Integers
  beyond 2^30 in OCaml arrays are boxed by V8: hashes and CRCs use
  `Int32Array`s (`sha256.ml`, `zip.ml`).

### Performance

The hot paths (rendering, layout, the caret, scanning XDV, spelling, the
log) are as fast as the JavaScript they replaced, or close, given these:

- **No polymorphic comparison or hashing** (`caml_compare_val`,
  `caml_hash`: slow, and they allocate): `=`, `<`, `compare` only at the
  types the compiler specializes (ints, floats, strings, constant
  constructors); otherwise `Js.Str.equal` (`Jstr.equal` is polymorphic),
  `Option.is_none`, a `match`, an equality of the type; `Int.min`, not
  `min`; tables are `Js.Ints`, `Js.Strings`, `Js.Tbl` (a Map) or a
  `Hashtbl.Make`. `make polycheck` lists what is left; one meant is
  marked `[@poly]`, with why.
- **Brr calls methods by name**, converting the name at each call
  (`Jv.call r "exec"`): calls made per item go through externals of
  `runtime.js` (`Js.exec`, `Canvas.transform`, the DataView reads of
  `xdv.ml`).
- **A regular expression is compiled at each `Js.re`**: one used per input
  is a top-level value; one with the flags g or y too, its `lastIndex`
  reset before use.
- **Mutable float fields** of a record that also has other fields allocate
  at each write: registers changed per operation are in a record of floats
  only (`Pdfcode.registers`), which is unboxed.
- **A function called from one place is inlined**, closures and all: in
  JavaScript, the closures of a function are made when it is called, even
  if it returns before using them. A cache's slow path with closures is
  called from two places, or has none (`Hunspell.find`, `find_mode`).
- **Little else is inlined** by js_of_ocaml: per-glyph loops avoid small
  closures, options (return -1) and bounds checks (`Array.unsafe_get`
  where the index is known good); `Printf` is slow.
- **Calls from JavaScript** to OCaml (`Jv.callback`) cost a conversion of
  the arguments: an API called per item takes the items in one call.

## Testing

`test/` has the unit tests (`dune test`). The tests running the app in
a headless browser (the caret and selection between the source and the
preview, scenarios compared between two versions, screenshots) are not
published yet. The port was checked against the JavaScript of the
branch `main`, scenario by scenario (the same actions, the same states and
outputs), and benchmarked against it with `bench.ml`.
