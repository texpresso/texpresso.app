# TeXpresso for VS Code (an experiment)

The pages of the open LaTeX file beside the editor, compiled as you type,
in VS Code and vscode.dev. A web extension (no Node), all in OCaml: the
extension (`../ocaml/src/vscode_extension.ml`, `media/extension.js`) runs
in VS Code's web-worker extension host, and its webview runs the app's
engine (WebAssembly with JSPI) and preview (`../ocaml/src/vscode_view.ml`,
`media/view.js`); `make -C ../ocaml vscode` builds both.

The engine and the TeX Live files come from an app server,
`texpresso.server` (the address of the app: its `config.js`, `worker.js`
and bundles). A webview's own resources cannot be read by its workers, so
the extension ships no engine. The webview keeps what it fetches in a
Cache API cache, as the app's service worker does (immutable files used
as they are, the others offline): VS Code keeps a webview's origin across
sessions.

- The extension sends the files of the workspace folder, then the texts
  as they are edited; the webview shows the pages (`TeXpresso: Show the
  pages`).
- The cursor of the editor is marked on the pages; a click on the pages
  puts the cursor at its source.
- The errors and warnings of a run are VS Code's problems; its sections
  and frames the outline (the document's symbols).
- Locally: `app/server.py` (it allows any origin), on an address other
  than localhost or 127.0.0.1, which VS Code's webview delays by 30 s for
  the requests of workers (its port mapping): `-b 127.0.0.2`.
- `test.sh`: VS Code and xvfb-run from nixpkgs, the extension in web mode,
  a document shown, the cursor marked, an edit with an error, the outline,
  the cache, a click on the pages (`click.mjs`, through DevTools).

Not there yet: the deployed server allowing the webview's origin (a
desktop webview is `vscode-webview://ID`, vscode.dev's
`https://HASH.vscode-cdn.net`: `Access-Control-Allow-Origin: *` for the
app's scripts and the bundles); the scripts (`config.js`, `worker.js`),
imported rather than fetched, are cached by the browser's HTTP cache only,
so a first start needs the server.
