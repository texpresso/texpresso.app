# JavaScript in the OCaml code

The modules of `src/` handle OCaml values: records, variants, abstract
types, `Jstr.t`, and the typed modules of Brr (`El`, `Ev`, `At`, `Fut`,
`Tarray`, `Blob`, `Brr_io.Fetch`, `Brr_io.Storage`, `Brr_io.Websocket`,
`Brr_webcrypto`, `Brr_webworkers`, `Brr_canvas`...). What they need of
JavaScript beyond that is in the bindings of `src/ffi/` (the library
`texpresso_ffi`): only these modules use `Jv` and the conversions to and
from it (`of_jv`, `to_jv`). `check-ffi.sh` lists the modules that do
otherwise.

## The bindings

- One module per API or library: `cm.ml` (CodeMirror), `yjs.ml`, `idb.ml`
  (IndexedDB), `webrtc.ml`, `pdfjs.ml`, `opentype.ml`, `engine_module.ml`
  (the engine's WebAssembly module)... and `js.ml` (what OCaml cannot say
  of JavaScript: `import()`, the strings of runtime.js, promises).
- Each has its `.mli`: abstract types for the objects of JavaScript, typed
  functions, documented. Nothing of the app in them: they say what the
  API does, not what the app does with it.
- Data that comes as JavaScript (JSON, messages, the meta of a project) is
  decoded into OCaml values at the boundary, by a function of the binding
  (or of a module of messages: `vscode_protocol.ml`), and encoded back
  there. A value the app only passes along (a payload, a handle) stays
  abstract.
- Callbacks are OCaml functions; the binding makes the JavaScript
  function.
- Runtime files (`runtime.js`, `vscode_host.js`): in `src/ffi/`, declared
  by its dune file.

## Rules of the refactor

- It changes no behaviour: the A/B scenarios (`tests/ab/all.sh REV`) are
  SAME against the commit before, the tests pass (`tests/cursor/run.sh`,
  `vscode/test.sh`, `tests/mailbox/run.sh`).
- Hot paths stay as fast (see the pitfalls of the port: `Js.Str` for
  strings, regular expressions made once, no exceptions in loops).
- Shared state of the app (`app.ml`) is typed first: the editor, the
  settings, the project; the sections (`app_*.ml`) follow.
