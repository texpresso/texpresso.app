# JavaScript in the OCaml code

The modules of `src/` handle OCaml values: records, variants, abstract
types, `Jstr.t`, and the typed modules of Brr (`El`, `Ev`, `At`, `Fut`,
`Tarray`, `Blob`, `Brr_io.Fetch`, `Brr_io.Storage`, `Brr_io.Websocket`,
`Brr_webcrypto`, `Brr_webworkers`, `Brr_canvas`...). What they need of
JavaScript beyond that is in the bindings of `src/ffi/`: only these
modules use `Jv` and the conversions to and from it (`of_jv`, `to_jv`).
`check-ffi.sh` lists the modules that do otherwise.

The code, by what uses it (each directory a dune library or stanza, which
says what it may link):

| | Bindings | Code |
|---|---|---|
| shared | `src/ffi/shared` (`js`, `dom`, `page_dom`, `canvas`, `runtime.js`) | `src/shared`: the pages (drawing, fonts, pictures, the preview and its bar), the tags and the selection made from the pages, the outputs of the engine, the problems, the outline |
| website | `src/ffi/web` (`cm`, `local_storage`) | `src/`: the app's sections (`app_*.ml`), its libraries, the workers |
| VS Code | `src/ffi/vscode` (`vscode_api`, `vscode_webview`, `vscode_protocol`, `vscode_host.js`) | `src/vscode`: the view of the pages, the extension |

The view and the extension link nothing of the website: a binding goes in
`shared` only when both use it.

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
- Runtime files (`runtime.js`, `vscode_host.js`): with their bindings,
  declared by the dune file there.

## Rules of the refactor

- It changes no behaviour: the A/B scenarios (`tests/ab/all.sh REV`) are
  SAME against the commit before, the tests pass (`tests/cursor/run.sh`,
  `vscode/test.sh`, `tests/mailbox/run.sh`).
- Hot paths stay as fast (see the pitfalls of the port: `Js.Str` for
  strings, regular expressions made once, no exceptions in loops).
- Shared state of the app (`app.ml`) is typed first: the editor, the
  settings, the project; the sections (`app_*.ml`) follow.
