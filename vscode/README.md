# TeXpresso for VS Code (an experiment)

The pages of the open LaTeX file beside the editor, compiled as you type,
in VS Code and vscode.dev. A web extension (no Node), all in OCaml: the
extension (`../ocaml/src/vscode/vscode_extension.ml`, `media/extension.js`) runs
in VS Code's web-worker extension host, and its webview runs the app's
engine (WebAssembly with JSPI) and preview (`../ocaml/src/vscode/vscode_view.ml`,
`media/view.js`); `make -C ../ocaml vscode` builds both.

The extension ships its engine (`media/app/`, written by `pack.sh`): the
engine of an app (`../app`, or a deployment's assets) and that app's
default bundle (`media/app/bundle.json`), whose format is made for that
engine, so they go together; the engine's worker (`ocaml-worker.js`) and
the page's scripts (opentype.js, pdf.js) from this tree. Only the TeX Live
files of the bundle come from its server (the app's bucket allows any
origin: `deploy/deploy.sh setup`). The page hands the worker its files as
blobs (a webview's workers cannot read its resources; `texpresso_urls` in
`../ocaml/src/ffi/shared/runtime.js`). The webview keeps what it fetches in a Cache
API cache, as the app's service worker does (immutable files used as they
are, the others offline): VS Code keeps a webview's origin across
sessions.

    make -C ../ocaml vscode
    ./pack.sh ../build/deploy/app/assets    # the engine of a deployment

- The extension sends the files of the workspace folder, then the texts
  as they are edited; the webview shows the pages (`TeXpresso: Show the
  pages`).
- The pages are shown as in the app, with the same code (`page_bar.ml`,
  `page_select.ml`): the bar (page, zoom), links, Ctrl + wheel and pinch;
  the cursor and the selection of the editor marked on the pages; the
  selection made from them (a click puts the caret at the character
  clicked, a double-click selects the word, a triple-click the line, a
  drag extends it, Shift extends the editor's), Ctrl+C there, their menu
  (cut, copy, paste, undo, redo, select all, done by VS Code's editor).
- The errors and warnings of a run are VS Code's problems; its sections
  and frames the outline (the document's symbols).
- Completion, Go to Definition and hover (`vscode_complete.ml`, the
  extension's providers): the extension asks the view (`Ask`, answered by
  `Reply`), which asks the engine (`tex_query`, the worker's `query`); the
  reading of the text before the cursor and the ranking are the app's
  (`shared/latex_complete.ml`, the usage table packed in
  `media/app/vendor/usage/`), as are the hints of the hover and of the
  completion's details (`shared/hint_tables.ml`, its tables in
  `media/app/vendor/hints/`, read through `workspace.fs`). A question about a place the run has passed
  makes it go back there (log-free completion): its answer may come
  seconds later; VS Code cancels the question if the text moved on.
- The stack of a glyph (`Tags.stack`): Ctrl-click on the pages
  (`Stack_clicked`) or `texpresso.showStack` (the caret's glyph,
  `Caret_stack`), in a QuickPick; files of the distribution are
  `texpresso-dist:/NAME` documents (read only, a content provider asking
  the view for the file of the bundle).
- The passes at the end of the document: `texpresso.passes` (once,
  bibliography, idle: as the app's ▾ menu), `texpresso.runPasses`.
- TEXINPUTS (`vscode_texinputs.ml`): `texpresso.texinputs`, else the
  `env.TEXINPUTS` of `latex-workshop.latex.tools`; kpathsea's entries (an
  empty one: the distribution, `//`: below), placeholders of LaTeX
  Workshop (`%DIR%`, `%WORKSPACE_FOLDER%`), `${workspaceFolder}`, `~`
  (from the folder's path: a web extension has no environment). The
  directories are read through `workspace.fs` (desktop VS Code reaches
  `file:` outside the workspace) and watched; the worker asks for a file
  (`Need`, with whether the distribution has it: the directories after
  the empty entry come after the distribution), the extension answers with
  the path asked for and keeps where it found it (`located`: places,
  problems, edits of that file).
- LuaLaTeX when the main file asks for it (`% !TEX program = lualatex` in
  its first lines, as in the app) and the bundle has a LuaTeX format: the
  page is loaded again with that engine (`pack.sh` packs it then; the page
  reads only the files of the engine used). "TeXpresso: Start (XeLaTeX)"
  and "Start (LuaLaTeX)" (texpresso.startXelatex, startLualatex) force
  an engine over the magic comment until the pages are closed (forced);
  run while the pages are shown, they reload them with it.
- minted: its sources (`minted/`, highlight.js and its languages) are
  packed; the worker asks the page for those a run needs (the engine
  waits: `host_minted` is a suspending import of JSPI, see `worker.ml`),
  and runs highlight.js from blobs (the webview's CSP forbids eval).
- Locally: `./pack.sh ../app http://127.0.0.2:PORT/beta/`, the bundle of
  `app/config.js` served by `app/server.py` (it allows any origin), on an
  address other than localhost or 127.0.0.1, which VS Code's webview
  delays by 30 s for the requests of workers (its port mapping).
- The code: the view (`vscode_view.ml`) and the extension
  (`vscode_extension.ml`) handle typed values only; their messages are
  `ffi/vscode/vscode_protocol.ml`, the webview's JavaScript
  `vscode_webview.ml`, VS Code's API `vscode_api.ml`.
- `test.sh`: VS Code and xvfb-run from nixpkgs, the extension in web mode
  (packed with the local app), a document shown, the cursor marked, an
  edit with an error, the outline, the cache, completion (commands,
  environments, packages, labels), definitions (of LaTeX, of a package
  found through LaTeX Workshop's TEXINPUTS), hover, the stack of the caret,
  the passes, a click, a double-click and a Ctrl-click on the pages
  (`click.mjs`, mouse events through DevTools: the caret, the word, the
  selection marked, the stack), a listing of minted, then LuaLaTeX asked
  for (with the
  LuaTeX format of a deployment's build, `build/deploy/formats/`, if
  there is one), files created at the end in the folder and in the
  TEXINPUTS directory; no script from the server.

The bucket of the bundles allows any origin (`deploy/deploy.sh setup`,
checked 2026-11-20: `access-control-allow-origin: *`).

## Releases

    vscode/release.sh                       # the engine of build/deploy (a deployment)
    VSIX=build/vsix/CHECKOUT/texpresso-VERSION.vsix vscode/test.sh

`release.sh` makes `build/vsix/CHECKOUT/texpresso-VERSION.vsix` (vsce from
nixpkgs) from a copy with only what the extension needs: `media/`, the
icon, `LICENSE`, `MARKETPLACE.md` as its README, `CHANGELOG.md` (what
users see changed: an entry under Unreleased with each change, the version
of `package.json` raised for a release), and `package.json` without the
settings of the tests. `test.sh` with `VSIX` installs it in
VS Code and runs it as users have it (desktop, no development path):
the TeX Live files then come from the bundle's server, which must allow
the webview's origin (`vscode-webview://...`: the bucket's CORS `*`,
`deploy/deploy.sh setup`).

