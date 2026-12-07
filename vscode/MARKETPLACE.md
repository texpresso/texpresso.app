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
  (`% !TEX program = lualatex` in its first lines), or with
  **TeXpresso: Start (LuaLaTeX)** (and **Start (XeLaTeX)**: that engine
  until the pages are closed, whatever the file asks for). minted works.
- Completion from the engine, as it has the document where the cursor is:
  the commands defined there, the environments of `\begin{}`, the labels of
  `\ref{}`, the citations of `\cite{}`, the packages of `\usepackage{}`.
- Go to Definition (F12) of a command, in the document or in the
  distribution (read only); hover: what a command or environment does,
  where it is defined, the documentation of its package.
- Ctrl-click on the pages, or **TeXpresso: Show the stack of this place**
  in the editor (Ctrl+Alt+K): the text, the macro calls and the `\input`
  lines a place of the pages comes from, to go to.
- The passes at the end of the document (references, citations): when
  they run by themselves (`texpresso.passes`), or **TeXpresso: Run the
  passes now**.
- More directories for the files of the document, as `TEXINPUTS`
  (`texpresso.texinputs`, or LaTeX Workshop's `TEXINPUTS` in
  `latex-workshop.latex.tools`): `DIR//` searches below `DIR`, an empty
  entry is the distribution.
- Files outside the folder by their absolute paths:
  `\input{/home/me/shared/macros}`, or `\input{P:/shared/macros}` on
  Windows (with `/`, as in any TeX: `\` starts a command). In desktop
  VS Code (vscode.dev has no access to the disk).

A browser engine with JSPI (WebAssembly's promise integration) is needed:
recent VS Code, Chrome or Edge.

The same engine, in a web app with projects, sharing and more:
[texpresso.app](https://texpresso.app/).
