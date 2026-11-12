# TeXpresso for VS Code (an experiment)

The pages of the open LaTeX file beside the editor, compiled as you type,
in VS Code and vscode.dev. A web extension (no Node): `extension.js` runs
in VS Code's web-worker extension host, and its webview runs the app's
engine (WebAssembly with JSPI) and preview, from OCaml
(`../ocaml/src/vscode_view.ml`, built into `media/view.js` by
`make -C ../ocaml vscode`).

The engine and the TeX Live files come from an app server,
`texpresso.server` (the address of the app: its `config.js`, `worker.js`
and bundles), cached by the browser. A webview's own resources cannot be
read by its workers, so the extension ships no engine.

- The extension sends the files of the workspace folder, then the texts
  as they are edited; the webview shows the pages (`TeXpresso: Show the
  pages`).
- Locally: `app/server.py` (it allows any origin), on an address other
  than localhost or 127.0.0.1, which VS Code's webview delays by 30 s for
  the requests of workers (its port mapping): `-b 127.0.0.2`.
- `test.sh`: VS Code and xvfb-run from nixpkgs, the extension in web mode,
  a document shown then edited (`texpresso.openOnStart`,
  `texpresso.testEdit`).

Not there yet: the cursor and clicks between the editor and the pages,
the errors as VS Code problems, the outline, a cache of our own (Cache
API), the deployed server allowing the webview's origin, and the
extension's own code in OCaml.
