# TeXpresso for VS Code (an experiment)

The pages of the open LaTeX file beside the editor, compiled as you type,
in VS Code and vscode.dev. A web extension (no Node), all in OCaml: the
extension (`../ocaml/src/vscode_extension.ml`, `media/extension.js`) runs
in VS Code's web-worker extension host, and its webview runs the app's
engine (WebAssembly with JSPI) and preview (`../ocaml/src/vscode_view.ml`,
`media/view.js`); `make -C ../ocaml vscode` builds both.

The extension ships its engine (`media/app/`, written by `pack.sh`): the
engine of an app (`../app`, or a deployment's assets) and that app's
default bundle (`media/app/bundle.json`), whose format is made for that
engine, so they go together; the engine's worker (`ocaml-worker.js`) and
the page's scripts (opentype.js, pdf.js) from this tree. Only the TeX Live
files of the bundle come from its server (the app's bucket allows any
origin: `deploy/deploy.sh setup`). The page hands the worker its files as
blobs (a webview's workers cannot read its resources; `texpresso_urls` in
`../ocaml/src/runtime.js`). The webview keeps what it fetches in a Cache
API cache, as the app's service worker does (immutable files used as they
are, the others offline): VS Code keeps a webview's origin across
sessions.

    make -C ../ocaml vscode
    ./pack.sh ../build/deploy/app/assets    # the engine of a deployment

- The extension sends the files of the workspace folder, then the texts
  as they are edited; the webview shows the pages (`TeXpresso: Show the
  pages`).
- The cursor of the editor is marked on the pages; a click on the pages
  puts the cursor at its source.
- The errors and warnings of a run are VS Code's problems; its sections
  and frames the outline (the document's symbols).
- LuaLaTeX when the main file asks for it (`% !TEX program = lualatex` in
  its first lines, as in the app) and the bundle has a LuaTeX format: the
  page is loaded again with that engine (`pack.sh` packs it then; the page
  reads only the files of the engine used).
- minted: its sources (`minted/`, highlight.js and its languages) are
  packed; the worker asks the page for those a run needs (the engine
  waits: `host_minted` is a suspending import of JSPI, see `worker.ml`),
  and runs highlight.js from blobs (the webview's CSP forbids eval).
- Locally: `./pack.sh ../app http://127.0.0.2:PORT/beta/`, the bundle of
  `app/config.js` served by `app/server.py` (it allows any origin), on an
  address other than localhost or 127.0.0.1, which VS Code's webview
  delays by 30 s for the requests of workers (its port mapping).
- `test.sh`: VS Code and xvfb-run from nixpkgs, the extension in web mode
  (packed with the local app), a document shown, the cursor marked, an
  edit with an error, the outline, the cache, a click on the pages
  (`click.mjs`, through DevTools), a listing of minted, then LuaLaTeX
  asked for (with the
  LuaTeX format of a deployment's build, `build/deploy/formats/`, if
  there is one); no script from the server.

Not there yet: the bucket allowing any origin deployed
(`setup`, then a purge of its host's cache).
