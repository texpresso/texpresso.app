# Changelog

The changes of the VS Code extension that its users see, newest first.
From 0.9.0 on, its version is that of texpresso.app: X.Y.0 has the engine
of release-X.Y.

## 2026-12-20: 0.9.0 (the engine of texpresso.app release-0.9)

- **TeX Live 2022**: the setting `texpresso.bundle` chooses the TeX Live
  of the pages, 2026 (the default) or 2022, as in the app. LuaLaTeX:
  2026 only.
- **TeXpresso: Stop** closes the pages, and stops their engine.
- **No error message with PDF figures**: "Failed to fetch dynamically
  imported module ... pdf.worker.min.mjs" appeared in the corner,
  although the figures were drawn.

- **The pages follow typing in long documents**: each edit was sent as
  the whole text of the file, and the engine was not told which page was
  shown. Now only the change is sent, and the engine computes the pages
  in view first. On a 7,700-page book, a key on page 3000 shows in about
  0.1 s instead of 1.5 s; on a 22-page paper, in 55-65 ms instead of
  100 ms.
- **No freeze once the passes settle**: on a long document the preview
  could stop answering for half a minute while the outline was made
  again; the outline now goes on from the last change, in small steps.

## 2026-12-10: 0.1.9 (the engine of texpresso.app release-0.8)

- **Zooming the preview is smooth**: during a zoom (Ctrl + wheel, the
  buttons), the pages already drawn are scaled at once, and drawn again
  sharp once the zoom pauses, instead of being drawn again at each step.

## 2026-12-10: 0.1.8 (the engine of texpresso.app release-0.7)

- **Typing no longer slows down over time**: after a few minutes of
  typing, each key cost more work than the last (twice as much after
  7 minutes on a 22-page paper); now the work per key stays the same,
  and the pages follow each key with less work.

## 2026-12-07: 0.1.7

- **Files named by absolute paths**: `\input{/home/me/shared/macros}`,
  or `\input{P:/shared/macros}` on Windows (any drive letter), read from
  the disk outside the folder, as LaTeX does; changed or created there,
  the pages follow. Write the path with `/`: in any TeX, `\` starts a
  command (`P:\shared\macros` fails in TeX Live and MiKTeX too).
  Desktop VS Code only: vscode.dev has no access to the disk.

## 2026-12-04: 0.1.6 (the engine of texpresso.app release-0.6)

- **The pages after an edit early in a long document**: while the
  engine has not reached them again, the cursor shows on them, a click
  goes to their text, and typing shows on them right away, also after
  several edits in a row (before, only after the first one).
- **Less memory and fewer pauses on long documents**: the pages after
  an edit are no longer copied, and only the pages that changed are
  updated.

## 2026-12-03: 0.1.5 (the engine of texpresso.app release-0.5)

- **Typing in a long document stays smooth**: the pages follow each key
  without work over the whole file (a book of thousands of pages: no more
  pauses of a few hundred milliseconds while typing).
- **The engine from the command palette**: "TeXpresso: Start (XeLaTeX)"
  and "TeXpresso: Start (LuaLaTeX)" show the pages with that engine,
  whatever the file asks for (`% !TEX program`), until the pages are
  closed; run while the pages are shown, they restart them with it.
  "TeXpresso: Show the pages" still follows the file.
- **No more flicker of the pages while typing** (the fix of the app, see
  its CHANGELOG): typing near the top or the bottom of a page, the page
  before or after it no longer showed an older version of itself.

## 2026-11-29: 0.1.4 (the engine of texpresso.app release-0.4)

- **A document in a folder below the workspace's** (latex/main.tex): the
  engine runs in the directory of the document, as LaTeX does, so the
  files next to it are found (a package of the document: style.sty was not
  found), and the .aux and .bbl are written there. Files of the workspace
  outside that directory are found by ../ paths, as with LaTeX.
- **The engine of texpresso.app release-0.4**: long documents compile
  about 40% faster (fewer snapshots), a document holding more than the
  memory limit no longer gets stuck, at most 300 warnings are reported,
  and a very long document no longer freezes the view while it compiles.
- **The engine of texpresso.app of 2026-11-20**: completion answered as
  the run reads the place asked about (it goes back there if it has passed
  it: an answer may come later, VS Code shows "Loading..." meanwhile), and
  the pages made by macros placed at their calls in the document (call
  contexts). Its formats are those of the bundle tt2026 (revision 4).
- **Completion**: after a backslash, the control sequences defined where
  the cursor is (with where they are defined); in `\begin{}` and `\end{}`
  the environments (the one open first for `\end`); in `\ref{}`,
  `\cref{}`... the labels (from the `.aux` read, then those of the
  sources); in `\cite{}`... the citations of the bibliography; in
  `\usepackage{}` and `\documentclass{}` the packages and classes of the
  distribution, of the folder and of the directories of `TEXINPUTS`.
  Ranked by how often documents use them where the cursor is (in math, in
  the preamble, in that environment, after that command); the details of
  an item (Ctrl+Space) say what it does and link to its documentation.
- **Go to Definition** (F12, Ctrl+click) of a control sequence: where the
  engine has it defined, in a file of the document or of the distribution
  (shown read only).
- **Hover** on a control sequence or the name of an environment, as the
  app's hints: what it does and its arguments, its package with links to
  its documentation (texdoc.org, CTAN), the package to load for a command
  undefined there; where the engine has it defined (a link there) or why
  not (a primitive, undefined).
- **The stack of a place**: Ctrl-click on the pages, or **TeXpresso: Show
  the stack of this place** in the editor (its context menu, Ctrl+Alt+K):
  the text, the macro calls it was made in (innermost first), the
  `\input` lines of its file, to go to; → marks the place a click goes to.
  Files of the distribution open read only.
- **The passes** at the end of the document (references, citations): the
  setting `texpresso.passes` says when they run by themselves (when the
  pages open; then when the bibliography changes, the default; also
  whenever typing pauses), **TeXpresso: Run the passes now** runs them; a
  status bar item shows them running.
- **TEXINPUTS**: files of the document (`\input`, `\usepackage`...) are
  looked up in more directories, after its folder: the setting
  `texpresso.texinputs` (a list of directories, or a string as the
  environment variable), or else the `TEXINPUTS` that LaTeX Workshop gives
  its tools (`latex-workshop.latex.tools`, `env`). As kpathsea: an empty
  entry is the distribution (the directories after it only for files it
  does not have), `DIR//` searches below `DIR`, entries relative to the
  directory of the main file, `%DIR%`, `%WORKSPACE_FOLDER%`,
  `${workspaceFolder}` and `~` replaced. Files created there later are
  seen; such a file opened in the editor is compiled as edited.
