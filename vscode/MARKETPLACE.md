# TeXpresso

LaTeX compiled as you type, the pages beside the editor: in VS Code and
vscode.dev, with nothing to install (TeX runs in the editor, as
WebAssembly; the TeX Live files a document needs are downloaded as it
needs them, then kept).

- **TeXpresso: Show the pages** (on a LaTeX file): the pages of the
  document, updated at each change.
- The cursor of the editor marked on the pages; a click on them puts the
  caret there, a double-click selects the word, a drag the text.
- Zoom (Ctrl + wheel, pinch), links, page by page or all of them.
- The errors and warnings in VS Code's problems, the sections and frames
  in the outline.
- XeLaTeX by default; LuaLaTeX when the main file asks for it
  (`% !TEX program = lualatex` in its first lines). minted works.

A browser engine with JSPI (WebAssembly's promise integration) is needed:
recent VS Code, Chrome or Edge.

The same engine, in a web app with projects, sharing and more:
[texpresso.app](https://texpresso.app/).
