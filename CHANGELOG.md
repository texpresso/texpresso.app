# Changelog

Notable changes, newest first, mostly of the engine and of how it gets its
files. Add an entry with each change worth knowing about later: what was
wrong or new, and its consequences.

## 2026-12-20: release-0.9: the caret in \verb and math, faster VS Code, other hosts

- **The caret in \verb, \url and OpenType math.** A command whose
  characters are typeset (`\verb|\emph|`) is text, not a call: the
  caret goes through it (call_caret). The glyphs of math in an OpenType
  font (unicode-math, \url) have the places of their characters under
  XeTeX (engines 7fc646d): clicks and the caret land there.

- **The outline goes on from the last change across runs.** Outline's
  scan resumed only for the same view of the tags, and Page_index makes
  another after each run: every run scanned all the calls again (35 s
  on the Stacks project, after its passes). Now it resumes for a view of
  the same log (a reset records a change from the start); Tags.entry_of
  takes a hint, and Outline.entries_within scans in slices.

- **VS Code: edits as patches, the page shown to the engine** (0.9.0).
  Each edit sent the whole text (1.5 s a key on page 3000 of the Stacks
  project; now about 0.1 s), and the engine never knew the page shown;
  the preview was updated again on every chunk of the DVI. Measures:
  `tests/vscode/latency.sh` (ops), `DOC=stacks`.

- **VS Code: one version with the app, TeX Live 2022, Stop.** The
  extension's version is now the app's (0.9.0 for release-0.9, was
  0.1.10; release.sh checks it). pack.sh packs all the bundles of
  config.js, the setting `texpresso.bundle` chooses one; the command
  TeXpresso: Stop closes the pages. pdf.js runs in the page in the
  webview (`Pdfjs.in_page`): its worker could not load the extension's
  files, an uncaught error before it fell back on the page.

- **deploy.sh is not bound to Cloudflare.** `HOST=cloudflare` (as
  before), `s3` (any S3-compatible bucket, the app copied where a CDN
  serves it) or `files` (directories, with a Caddyfile); the services of
  the server are then set by address (`SIGNALING_URL`, `MAILBOX_URL`,
  `FEEDBACK_URL`, `CRASHES_URL`), and without signaling the app hides
  Share. `COMPRESS=none` stores the files as they are. The format of the
  deployed bundles, their packs and how the app looks a file up:
  `deploy/BUNDLES.md`.

- **Nothing of a particular deployment in the repository.** What was
  texpresso.app's own is now set by the configuration of `deploy.sh`:
  the site around the app (`SITE_DIR`, default `deploy/site/`, a page
  leading to the app; its links to the app written for `SITE_APP_LINK`),
  the news of the feedback panel (`NEWS`; `app/news.json` has none), and
  the label of the deployment next to the app's name with the details for
  debugging (`CHANNEL`, `CHANNEL_TITLE`, `DEBUG`: in `config.js` as
  `channel` and `debug`; they came from the host's first name, edit, test
  or preprod). The page handing the projects over when the app moves is
  `deploy/moved.html`. The prefetch lists and packs of a bundle take
  their corpus from `CORPUS` (default `tests/engine` if there); without
  one, the per-package lists only, no startup set nor core packs.

- **`engine/` is now `driver/`**: the driver of the engines (rmain.c,
  BibTeX, xdvipdfmx), not to be confused with `engines/`, the submodule
  of the engines themselves. `make engine` is now `make driver`, and
  its builds go in `build/driver/` (was `build/engine/`). Older entries
  below keep the old paths.

- **acmart compiles without errors** (reported by a user). hyperxmp,
  which acmart loads, takes the date of the day, under XeTeX (no
  \pdfcreationdate), from \filemoddate{\jobname.log}: in TeX Live the log
  is a file of the disk, being written; here it cannot be read, so the
  date was empty, and some 50 errors followed in hyperxmp.sty. Now
  \filemoddate of the log being written gives the date of the run (that
  of \creationdate); of any other missing file, still nothing (engines
  4712b7d). And the dates of the files under XeTeX are fixed, as LuaTeX's
  were (lio_mtime): \filemoddate of a file of the bundle gives the time of
  the bundle (2024-01-01), of one of the project that of the run; it gave
  1970-01-01 (ttstub_input_get_mtime was 0). Test: `tests/ab/acmart.mjs`
  (\filemoddate of each kind of file, checked in the document).

## 2026-12-10: release-0.8: Zotero in the settings, smooth zoom

- **Zotero is a setting of the account, its items cited in any project.**
  The link of a project to a library or a collection (the prototype:
  File ▸ Bibliography from Zotero…, the Z above the files, a .bib made
  again from it, never deployed) is replaced. Settings ▸ Zotero: the API
  key, the libraries used (yours, your groups'), a copy of their items
  kept in this browser (each with its BibTeX entry), brought up to date
  when the page opens and gets the focus back, once the typing pauses:
  the items changed since its version (since=, a 304 when none), less
  those deleted or moved to the trash. Then the entry of an item is added
  to the .bib of the document (its first \bibliography or
  \addbibresource, else references.bib) as it is cited: the completion
  of \cite{ offers the items not in it yet (Cm options get an action
  once picked); Edit ▸ Insert citation… finds one by authors, title,
  year or key; an undefined citation in the problems has Add from
  Zotero, and Edit ▸ Add the missing citations from Zotero adds all
  those Zotero has. The entries added are recorded with the project:
  Edit ▸ Update the entries from Zotero replaces those whose item
  changed, those edited in the .bib since once confirmed. BibTeX's
  format only (the app runs BibTeX, not Biber; the prototype's default,
  BibLaTeX's format, lost fields with a BibTeX style). Test:
  `tests/ab/zotero.mjs` (the API played by CDP Fetch). A key the .bib
  has already: the same work (its title, without case, braces and
  punctuation) is cited as it is, not added; another work, the item is
  added under the key with a suffix (a, b...), and cited so; the button
  of an undefined citation adds under the key of the text only.

- **Zooming the preview is smooth.** Each step of a zoom (Ctrl + wheel,
  a pinch, the buttons) drew all the pages on screen again at the new
  size, one after the other, and each wheel event laid out the pages
  again: with a slow CPU (6× throttled), 2.4 s of long tasks over 30
  wheel steps, frames up to 233 ms apart. Now the pages drawn are
  stretched while the zoom goes on (their canvases follow the size of
  the page), drawn sharp at the new size once it pauses 200 ms; the
  wheel events of a frame make one zoom. Same test: no long task, a
  frame every 17 ms, then one sharp drawing.

- **Ctrl+Alt+I (⌃⌘I on macOS) moves the focus between the editor and
  the message box of the panel** (Chat, Feedback, AI: the tab shown),
  opening the panel if need be (VS Code's key for its chat). Also
  View ▸ Editor ⇄ message.
- **The panel's colors in dark mode**: its whole edge and the line under
  its header are of the color of the Feedback button's edge (the dark
  amber of the header looked out of place alone); the marks at its
  corners show only under the mouse, not over the whole panel.

- **The dialog of the projects, lighter.** Synchronize ▾ next to Share…
  (On disk…, as "A folder…" before, Dropbox…, GitHub…, a ✓ for each one
  linked) replaces the row "Synced with" (Zotero leaves it: it is to
  become a setting of the account, with entries added to a project's
  .bib on demand); New project ▾ (Empty project…, From
  arXiv…, Join a shared project…) the three buttons above the list; a ⋯
  shown on hover (always without a mouse) the Rename, Duplicate and
  Delete of each project. File ▸ Sync with is File ▸ Synchronize. Menus
  open in a modal dialog (Menubar: their panels go in the dialog, the
  rest of the page being inert; their buttons are type=button, not
  submits of its form), and Menubar.popup opens one from any button.
  Escape on the button of a closed menu no longer stops another menu
  open from closing (two menus side by side). Tests: projects, arxiv,
  menu (a button of the base, or the item of the menu).

## 2026-12-10: release-0.7: steady typing, Zotero, arXiv

- **Typing no longer slows down over time.** After a few minutes of
  typing, each page update cost more main-thread time than the last
  (reported: page updates much slower after 5 minutes). The places of the
  clock read in an old version are moved through every edit sent since
  (Edits.forward); the preamble's entries keep the first version, so
  Edits.prune never dropped an edit. Edits.pieces cached each
  composition it made, but the cache was emptied on every output (prune)
  and as soon as it held 256 of them, so every lookup composed all the
  edits since the first version again. Measured on arXiv 09614 (22
  pages), 4 keys a second: 71 ms of main-thread work per key after 30 s,
  131 ms after 7.5 min (Edits.pieces 3.8 s of each 30 s, the GC 2 s).
  Now the last composition from each version is kept and extended by
  the new edits only, and prune keeps the compositions still valid: the
  work per key stays the same (tests/ab/longtyping.mjs).
- **Less work per key in the overlay**: the offsets of a page's glyphs
  were sorted again for each edit shown (about 25 ms per key on that
  paper); now once per page drawn (48 ms per key in all instead of 60).

- **A bibliography from Zotero** (a prototype, from branch zotero).
  File ▸ Bibliography from Zotero… (or Z above the files) asks once for
  an API key of zotero.org (kept in this browser, as GitHub's token: the
  Web API answers any origin, its OAuth 1.0a needs a server), then the
  library, the collection, the file (references.bib) and the format
  (BibLaTeX, BibTeX). The items make the file, keyed by their Citation
  Key (Zotero 8, Better BibTeX; else a `Citation Key:` line of Extra,
  else the export's). The link is kept with the project and the file
  made again when the project opens and when the page gets the focus
  back (30 s apart at least), asked with If-Modified-Since-Version: an
  unchanged library is a 304, an unchanged text no change; a new text
  runs the passes, as an edit of a .bib. Not done: OAuth, the items of
  sub-collections, writing to Zotero, a test with a real key. Test:
  `tests/ab/zotero.mjs` (the API played by CDP Fetch, in the workers
  too: `NOCACHE=1`).

- **Papers of arXiv opened as new projects.** File ▸ Open from arXiv…
  (and Open from arXiv… in the dialog of the projects) asks for an
  identifier (2401.12345, 2401.12345v2, hep-th/9901001, arXiv:...) or a
  link of arXiv (abs/, pdf/, src/, html/...), downloads the sources from
  arxiv.org/src/ID (it answers any origin: no proxy) and makes a project
  "arXiv ID" of them, as an archive dropped and opened as a new project
  (App_files.archive_project: its folder at the root, 00README's main
  file, the engine of `% !TEX program`). A link to the app with
  `#arxiv=ID` does the same when opened (no welcome then), for tests and
  for links to a paper in TeXpresso. A paper with only a PDF, or none (a
  404 without the CORS header: a failed fetch, said as "not found, or no
  connection"), is said in a notice. Test: `tests/ab/arxiv.mjs` (fetch
  replaced in the page: a tar.gz, a single gzipped .tex, a PDF, a 404, a
  text that is no identifier).

## 2026-12-04: release-0.6: the pages after a rollback

- **The cursor and clicks on the pages after a rollback.** While the run
  had not reached them again, the pages drawn from the output before a
  rollback (Preview.update) had the tags of one output only (the first
  rollback's, `Page_index.keep_earlier`): after several rollbacks (typing
  early in a long document), the page of the cursor was not found, the
  mark stayed where it was, a click did nothing. Now the clock log is a
  persistent vector (`Pvec`, `Clock_log`): a view of it (`Tags.of_log`)
  is a snapshot, O(1), that the log going on never changes; each page
  keeps the view that has its entries (taken when first asked, or at
  the rollback that would drop them: `Page_index.before_rollback`). Its
  entries and what it shows of the files (a summary: ranges of bytes by
  file and version) are made when asked. The index of the log by file
  (`Tags.by_file`), `Tags.pages_of`, `Tags.page_near`, the copies of the
  channels at the rollbacks are gone: the pages of a line are found
  from the page shown outwards (`Page_index.showing`, lazy); the mark
  lays out at most 8 pages a cursor move to find an exact caret (cached
  pages free); the slides of a frame are the pages next to the nearest
  (`Page_index.around`). Glyphs are kept by page (the same page in any
  output), not dropped at each output. Design: `ocaml/VERSIONS.md`.
  Test: `tests/ab/latermap.mjs` (the page of the cursor found after a
  rollback, a click on a page before it goes to its paragraph).
- **No copy of the output per rollback.** Each page of the DVI keeps a
  copy of its bytes (and each form of its own), the pages are a
  persistent vector (`Xdv.Pages`): a document is a snapshot, the outputs
  before a rollback keep their documents (`Render.earlier`), not buffers
  as long as the output. The output is a buffer written in place
  (`Output`: no snapshots, no older buffers kept from a rescan point): a
  rollback no longer allocates a buffer the size of the DVI. Test:
  `tests/ab/formpages.mjs`.
- **The PDF objects over a rollback.** The objects of the specials
  (`pdf:obj`, `pdf:put`, forms, images) are persistent values; the
  objects of a run, its page resources, its open forms and the font table
  are kept at the end of each page, and a rollback restores those of the
  page the scan resumes after (O(1): the logs of the font definitions and
  of the store specials, replayed at each rollback, are gone). The pages
  are drawn with the latest value of each object, made by any run, kept
  over a rollback (`Pdfobj.store`): pgf's resources, filled at the end of
  a document, stay for the pages before while the run gets there again;
  the numbers of the names stay the same. Test: `tests/ab/pdfstore.mjs`.
- **The preview per update: the pages that changed.** `Preview.update`
  goes over the pages from the first one scanned again
  (`Xdv.kept_pages`), not all; new pages are placed without laying out
  the others (the geometry is made again from the first page changed, the
  largest page kept by prefix, `resolve_scale` reads it): all are laid out
  again only when the scale or the size of a page changes. The canvases
  to release after a draw are those of the pages that have one.
- **The overlay (Show typing immediately) in more places.** In a file
  opened after the engine read it (its text for the version of the pages:
  `Overlay.opened`, from the version last sent whole); after switching
  files (the record of a page is made for the file open when the overlay
  needs it, not when the page is drawn); on the pages drawn from an
  output before a rollback (`Preview.on_draw_earlier`: their glyphs,
  their record with the view of their log). The overlay places the caret
  only in its own file (a cursor in another file kept the mark on the
  overlay's page), and scrolls to it as the mark does (the preview no
  longer jumps back to the caret later). The mark waits for the engine to
  take the edits of the file of the cursor only (an edit past the run,
  taken without a rollback, froze the mark in all the files until the run
  ended). The texts of the versions are kept back to the oldest version
  of an output shown (32 by file before: typing after a rollback, the
  pages after it, older than all the keys typed, lost their text). An
  edit is on a page if glyphs are of its words or near it on both sides,
  not anywhere in the span of the places of its glyphs (a page of the
  Stacks book has glyphs of places far before it, running heads,
  references: an edit hundreds of pages before was taken as on it, and
  the overlay refused it). The overlay's reason in the caret state names
  why each page near the caret failed. Tests: `tests/ab/overlayfiles.mjs`;
  `latermap.mjs`: the mark, a click and the overlay right after one and
  several rollbacks (40 keys typed); `laterfar.mjs`: a key on a page far
  after a rollback whose run has passed the edit.

## 2026-12-03: release-0.5

- **Spelling on the pages, a setting.** Settings > Spelling, under "By
  TeXpresso": "In the preview too" (`spellPages`, on by default). Off, the
  misspelled words are underlined in the editor only, the pages no longer
  checked. Disabled when TeXpresso does not check the spelling. Test:
  `tests/ab/spellingpages.mjs`.

- **Scrolling the preview selected text in the editor.** After a press on
  the pages whose release was missed (released outside the window, the
  focus lost), the drag went on: any move of the mouse over the pages,
  as when scrolling with the wheel, selected up to it. A move with no
  button pressed ends the drag; a press on the scroll bars of the pages
  starts none, overlay ones too (Firefox on GNOME: they take no room, the
  press selected while the bar stayed). Tests: `tests/ab/scrollbarselect.mjs`,
  `tests/manual/firefox-scrollbars.sh` (Firefox, OVERLAY=1).

- **Typing in a long document.** Each key did work proportional to the
  whole file (30 MB for the Stacks project): the byte offsets of the
  patch and of the overlay counted from the start of the text, the
  overlay encoded each version whole, the bytes of the tags encoded the
  text again, the starts of its lines counted again, the log and the
  terminal decoded at each update, the uses of the commands counted for
  completion. Offsets by the tree of CodeMirror's text (the bytes of its
  nodes kept), the bytes patched (spliced) with the line starts before the
  edit kept, the outputs and the counting once the typing stops. At page
  3000 of the book: long tasks while typing 0.4 s for 10 keys (3.4 s), the
  main thread idle 63% of the time (none).
  Then the places of the tags (the caret on the pages, clicks, the
  outline) read the text of a file edited from the editor's tree
  (Source_text), not from its bytes made again at each key (a 30 MB copy,
  and its garbage); and the terminal kept over a rollback is copied from
  the place rolled back to, not whole. In the release build, an update
  while typing takes 6 to 12 ms of the main thread.

- **A misspelled word corrected stayed underlined on the pages.** In a
  file with any non-ASCII character, "barx" typed then made "bar" kept
  its squiggle: the page, drawn again at each key, is checked at once
  with the bytes of the file read before (not encoded again at each key:
  30 MB for a book), where the word was still "barx", and counted as
  checked, so the check with the text now never came. A page checked
  with bytes older than the text is checked again once the typing stops.
  Test: `tests/ab/spellingbackspace.mjs`.
- **The main thread busy in a long document while it compiled.** Deep in
  the Stacks project (line 305000 of one 30 MB file), after an edit the
  main thread was blocked nearly all the time (24 s of long tasks in 30
  s): marking the cursor on the pages counted the lines of the file from
  its start, and went through all the entries of the clock of the file
  (217000: its macros read again from their definitions), several times
  at each update. Everything waited behind it: the spelling marks, the
  clicks, the scrolling. The starts of the lines of a text counted once
  (Tags.line_start), the entries of a file indexed by the bytes they read
  (Tags.stretches: buckets of 2 KB, the few that read more apart): idle
  66% of the time now, 0.5 s of long tasks in 30 s. Test:
  `tests/ab/bookspelling.mjs` (the book; PROFILE=1, PROFILE=typing).

- **Old versions of the pages flickered while typing.** Typing near the
  top or the bottom of a page, the page before or after it (or the page
  itself) showed an older version for a moment, sometimes one from many
  edits before. Since the big-documents changes, the pages past the
  output of a run that rolled back are drawn from an output before
  (Preview.update), and that was the longest one: while typing, the run
  never gets back to the end, so it stayed the output from before the
  typing began, and the pages of the edit came back from it at each
  keystroke. Now each page past the output is drawn from the last output
  that had it (Render.viewer.earlier: the outputs before, newest first);
  the tags of the pages (clicks, caret, spelling marks) are those of the
  output kept by Page_index only for the pages drawn from it, none for
  the others until the run reaches them. Test: `tests/ab/pageflicker.mjs`
  (typing at a page break, an engine slower than the keys: pages back to
  an older picture, 4 in 8 rounds before, none now).

- **Suggestions for words more than one letter off.** TeXpresso's spell
  checker (hunspell.ml) suggested only words one edit away (a letter
  changed, added, removed, two swapped): "mispeled" had none. Now, when
  those give nothing, Hunspell's n-gram suggestions (ngsuggest of
  suggestmgr.cxx, ported): every root scored by the n-grams it shares
  with the word, the best hundred expanded with the affixes the word may
  have, the forms above a threshold ranked by their similarity (longest
  common subsequence, weighted 2- and 4-grams); at most MAXNGRAMSUGS (4).
  "mispeled": misspelled, dispelled, misspell, misled; French
  "developement": développement; Czech "nejspýš": nejspíš. One pass over
  the roots (an array, lowered once): its cost grows with the dictionary,
  not with the distance; warm, 13-20 ms in English (47k roots), 40 ms in
  French (73k), 84 ms in Czech (167k), 140-150 ms in Norwegian (334k), in
  the spell checker's worker, on a right click only. Not ported: PHONE.
- **Words typed without their accents.** The MAP tables of the
  dictionaries (related characters, mostly accents: es, fr, it, nl, pl,
  pt-BR, pt-PT, sv, uk) now give suggestions, as Hunspell's mapchars: every
  combination of the related characters, first in the list. French
  "evenement": événement (was envenimement…), "deja": déjà (was jade);
  Polish "zolw": żółw (was none of it), "zrodlo": źródło. Bounded at 2000
  words checked (worst case 30-65 ms warm). And in every language, MAP
  or not: the words of the dictionary written so without their accents
  (Unicode's decomposition: ě, ů, ä, å are e, u, a, a), found through an
  index of the roots and affixes without accents (made at the first
  suggestion: up to 180 ms, Norwegian; then 1-3 ms). Czech
  "nejdulezitejsi": nejdůležitější, "zluty": žlutý; German "Madchen":
  Mädchen, "fur": für; Norwegian "forstaelse": forståelse.

- **Misspelled words underlined on the pages.** With TeXpresso's spell
  checker (Settings, Spelling), the words the editor would underline are
  underlined in the preview too, in every file of the project the pages
  show, open or not. The words are those of the sources, found and checked
  as in the editor (the prose: not commands, math, labels...), mapped to
  the glyphs by their tags: a glyph is underlined when the byte of the
  source it was read from is in a misspelled word (a ligature, a word cut
  at the end of a line: both parts). No new output of the engine. The text
  is that the engine read (App_index.text_of), the offsets of the tags
  moved to it, so both match whatever was typed since. Only the pages
  drawn; for each, the offsets of its glyphs by runs (a running head reads
  far from the text), each read with its lines. A page drawn again (an
  edit) keeps its marks, placed again at once with the words checked
  before: no flicker while typing. The words not checked yet are checked
  by the speller's worker once the typing stops, one page at a time,
  nearest the page shown first. While typing, a long file with characters
  of several bytes is not encoded again at each keystroke: the bytes of an
  earlier version are read, the offsets of the tags moved back to it
  (Edits.backward; the text typed since has no place there, and many
  glyphs without one keep the marks before). A right click on a word
  underlined: its suggestions (as in the editor); one taken replaces the
  word in its file, opened in the editor, where it is now (the changes
  since the text sent; else the same word nearest). The Stacks project
  (one 30 MB file): at most 4 ms a page, 2-3 thousand glyphs; typing at
  page 60 as without. Tests: tests/ab/previewspelling.mjs,
  tests/ab/bookspelling.mjs (measures, not in all.sh).

- **The page count of the bar ("x / y") lagged behind the pages.** It was
  set when the page at the middle of the viewport was tracked: on a
  scroll, a resize, the end of a run, or a jump to the caret. Pages that
  came without one of those (opening a project, an edit whose pages come
  after the caret's reveal) left the old count until the window was
  scrolled or touched. Now an output with more pages tracks the page too
  (Preview.update). Test: tests/ab/pagecount.mjs.

## 2026-11-29: release-0.4

- **The pages of the run before a rollback are mapped to the source.**
  While the run had not reached them again (the preview draws them from
  the output before, e.g. during the second round of the passes in a long
  document), a click on one did nothing and the cursor's mark was not
  on it: their glyphs were looked for in the output now, their tags in
  its clock. Now, at a rollback, the tags and the document of the output
  then are kept for its pages after the cut (Page_index.keep_earlier,
  until the run reaches their end), and a click, the mark, the stack
  (Ctrl-click) and the text cursor use them for those pages. The channels
  of the clock are copied once, up to the cut (Output.snapshot), at the
  first rollback only while they are kept. Not for a selection dragged
  across pages. Test: tests/ab/earliertags.mjs.
- **A rollback no longer copies the output before it.** After the engine
  rolled back, its next write went to a new buffer with every byte before
  it copied (the preview keeps the old one, for the pages it draws): late
  in the Stacks project, most of the DVI per keystroke. Now the new buffer has
  only the bytes the scanner reads again (from the end of the last page
  kept), the others are zeros, and each page keeps the buffer it was read
  from (Xdv.page data). A buffer with more bytes no longer used than used
  has its used ones copied forward, and the pages moved to the new one, so
  that it can go; the export and the tests get the bytes in one buffer
  (copied once). The overlay's edited page no longer copies those before
  it either. The book, typing at page 6000: 57 ms from the patch to the
  output in view (63 before), 48 ms at page 50.
- **The preview keeps only the pages near the viewport in the document.**
  Each frame laid out the whole column (7,710 pages in the Stacks
  project: 12–15 ms), because the boxes of the cursor's mark, made again
  at each output, changed the column's overflow. Now the pages within a
  screen of the viewport only are in the document, placed from their
  sizes (a spacer gives the column its extent; no intersection observer
  per page), and the mark's boxes are kept and moved. Slides are laid out
  as before. The book, typing in a file input at page 6000: layout
  2.3 s → 0.07 s of 8 s, 63 ms from the patch to the output in view
  (136 before), 48 ms at page 50.
- **Typing late in a long document was slower than early.** In a small
  file input at page 6000 of the Stacks project, 1 s from the engine
  receiving a keystroke to the output of the pages in view, against
  0.19 s at page 50: the engine's work was the same, but the page's main
  thread was busy with work proportional to the document, and the engine
  waited for it (the draw of the page viewed) and its messages queued:
  - the cursor's mark looked for the pages showing its line in every
    page, walking the calls of each (17 s of 25 over 8 keys): now a page
    whose last tag is before the line is skipped (each tag was read
    before its page was shipped out; cached by page), and the page
    nearest the one viewed is searched outwards from it;
  - the stretches of a line went through the whole clock log (840,000
    entries), comparing file names: now an index of the entries by file;
  - each render copied the whole DVI (90 MB at page 6000): now the
    output gives views that later writes leave alone, a write over them
    (a rollback) moving to a new buffer, once;
  - the line of the status' progress was counted again from the start
    of the file after each rollback: now back from the last one.

  Now 136 ms late, 115 ms early. Test: `tests/ab/inputtyping.mjs`.
- **Less work on the page at each output.** The suggestion of the other
  engine decoded the whole main file (30 MB in the Stacks project) for a
  `% !TEX program` in its first 20 lines, and searched the whole log, at
  each update of the problems: now the first lines only, and the log once
  per version. The problem list was put back whole at each update (its 300
  rows laid out again, their icons replaced): now left as it is when its
  rows are the same.
- **The contexts of the macro calls left the engine's memory.** Each
  macro call made a context (where its name was read, in the context of
  its caller), interned in a table of the compartment with a hash, both
  doubling: in the Stacks project 41.6 million contexts, the table and
  its hash grew to blocks of 512 MB, then 1 GB, copied whole and logged
  in the history, and the wasm heap (4 GB at most) ran out near page
  6500 ("retcon_trail: out of memory"). Now (engines'
  `input-clock.patch`, `luatex-input-clock.patch`):
  - a context is numbered only when something keeps it (a glyph, a
    leaf, an error, a call made in it): the call's level of the input
    stack holds it pending until then;
  - the numbers go out as they are given (`ttstub_input_clock_call`):
    the driver keeps them, in chunks outside the compartment, posts them
    and walks them for the traces of errors; a backtrack restores their
    count;
  - a fixed cache of 256K slots replaces the hash: a call made again (a
    loop) gets its number back, a miss numbers it again, as good;
  - the leaves (characters made in a call, for `\aftergroup` and the
    TFM characters' tags) are a table of their own, in chunks.

  The book: 22.5 million contexts instead of 41.6 (180 MB posted instead
  of 333), 2.7 million leaves; big100 (LuaTeX) 117,000 instead of
  137,000. The stacks are those of before (the stack scenarios, the
  traces of the corpus: the same depths).
- **Over the memory limit, the history thinned, not released.** At the
  limit (2400 MB with 8 GB), the engine merged snapshots down to the
  minimum, then released the history: an edit before the end restarted
  the run from scratch (the book, page 6000: 113 s to the pages in
  view). Now snapshots are merged only while some are closer than 5 s of
  work (farther apart, a merge frees little: the trail holds what
  changed since the oldest); then the limit is raised (×1.61, up to
  3584 MB, while the heap has room); then the oldest snapshots are
  dropped; the history goes only as a last resort. In wasm the heap
  itself (4 GB at most, never shrinking) is watched too: past 3584 MB,
  the oldest half of the snapshots goes. The book: edits at page 6000,
  and in a file it inputs there, restart just before them (0.4–1.3 s to
  the pages in view).
- **The clock's outputs in messages of 64 KB.** The engine posted the
  calls by 1 KB (128) and the log by 1,280 bytes (64 entries), a message
  to the page each: hundreds of thousands for the book. Now up to 64 KB
  each, about one per step.
- **Long documents compile 40% faster: fewer snapshots.** The engine took
  a snapshot at the end of every page; it keeps 32, so in a long document
  nearly each one was merged away soon after, every merge rewriting the
  trail after it (the Stacks project, 7600 pages: 40% of the time in the
  snapshots). Now a snapshot of a page, or of a file of the project read,
  waits for the work since the last one to reach max(SNAPSHOT_WORK_MS,
  the work of the run / 32): as close as before in a short document,
  spread in a long one as merging would leave them. Where the user works
  they stay close: each page in view and the two around it
  (`tex_set_view`, from the worker), and the line before the cursor (as
  before). The work of the run is restored with a snapshot. The book:
  first pass 151 s → 94 s natively, 205 s → 115 s in the browser; an
  edit at the cursor as fast as before (≈ 0.6 s); the first edit at a
  page the run passed long ago, slow before as after (no snapshot kept
  near it: 68 s, now 45 s). Test: `tests/ab/editlatency.mjs`.
- **The pages past a rerun were blank.** When a pass ran again from the
  start (the Stacks project: page 5000 viewed, the first pass done), the
  output was cut back to where the run was, and a page further on, not
  drawn yet, stayed blank until the run reached it. The preview keeps the
  output before the cut (the longest), and draws the pages past the end
  of the new one from it, again from the new one once it has them. Test:
  `tests/ab/passview.mjs` (the book, measures only).
- **Where the engine is, in the status.** Its details (the tooltip, a
  click on the mark) say while a run goes on: the pages, the file and
  line the engine has reached, and how far the cursor is from it ("the
  cursor 2880 lines further"), what the preview waits for.
- **A very long document froze the page while it compiled.** With the
  Stacks project (one book of 30 MB of TeX, 7600 pages), the page was
  blocked all the time, tasks of 2.7 s at 3400 pages and growing, 1.5 GB
  of the heap live then (6.8 GB for the tab), the first pass not
  finished after minutes. Three things grew with the output at each of
  its updates: the caret looked for in every page when not on those near
  it (the cursor in the preamble: all the pages laid out again, their
  glyphs kept), now only in the pages that show its line by their tags;
  the log of the clock and the calls read again whole and copied in
  records (millions of them), now read from their bytes when used, the
  updates telling from where they changed; the outline comparing them
  whole with those of its last scan, now told from which entry and which
  call they changed. Now: tasks of 100 ms at most, 32 MB live, the first
  pass done in 210 s. Test: `tests/ab/stacks.mjs` (measures only; the
  book, not in the repository, unzipped into `build/stacks/`).
- **A document holding more than the memory limit got stuck.** Past the
  limit (1400 MB, 2400 with 8 GB of memory), the engine releases the
  history of the run (its snapshots); a run that holds that much itself
  (a report: a document of more than 1.4 GB) was under it no more after,
  and released it again at each step, slower and slower, then not going
  on. Now when the history released leaves more than three quarters of
  the limit in use, the limit grows by 1.61 (1400, 2254, 3584 MB at
  most), and the worker gives the runs after it that limit. Test:
  `tests/ab/memgrow.mjs` (a limit of 128 MB: 6 releases, not 2029).
- **A very big document could bring the page down.** Thousands of
  warnings (an undefined citation each on the first pass: 7000 in a test
  document of 7000 pages) were all shown, each update of the problems
  matching every row with every other one: tasks of a second, the page
  blocked. The engine now reports at most MAX_PROBLEMS warnings (300, in
  rmain.c; the errors all) and says so first in its diagnostics; the page
  reads the log up to as many, shows "300+ ⚠" and a last row saying the
  log has them all. Rows are matched by their key (a table). The pages
  were not the problem: an element each, drawn only when visible.
- **Documents that need reruns were exported wrong.** The PDF was that of
  a single run: ?? for references and page numbers, a table of contents
  out of date (or that of the document before, in a project changed),
  while the preview could show it right after its passes. The export now
  runs the passes until they settle (as LaTeX run again), then makes the
  PDF; with XeTeX and LuaTeX. A restart of the engine meanwhile cancels the
  export, and says so.
- **A main file in a folder of the project** (latex/main.tex, as in a
  folder uploaded) did not find the files next to it: a package of the
  document, "File `style.sty' not found". TeX now runs in the folder of the
  main file, as LaTeX does: the files next to it are found, ../ reaches the
  others, and the .aux, .toc and .bbl are written there; with XeTeX and
  LuaTeX.
- **After a ligature, the caret was one character off (XeTeX).** In
  "office" (o, ffi, c, e), a click on c put the caret at the i, and the
  caret at e showed on the c: the glyphs of a word were matched to its
  characters in proportion when they were fewer. The engine now gives the
  character of each glyph (HarfBuzz's cluster).
- **The engine's worker not loaded left the app waiting forever.** A
  report from Edge on Windows: "worker|unknown error|undefined:undefined:
  undefined". The worker's error was a plain Event, not an ErrorEvent:
  its script (or a module it imports) did not load, over the network. It
  was reported, nothing more, the status "⋯" for good. Such an error is
  now a failure of the engine to load: the status says "The engine did
  not load. Trying again…", the report has the service worker and the
  network, and the worker is made again in 15 s or as soon as the browser
  is online (retry_load). Test: `tests/ab/workerload.mjs` (the first
  worker made with a missing script; main stays "⋯").

- **Leaving the tab during an edit: "Reading the editor layout isn't
  allowed during an update".** A report from Firefox: pagehide saves the
  view of the editor (its first line on screen, lineBlockAtHeight), and
  the tab was left while CodeMirror was in an update (it runs some
  handlers synchronously). `Cm.View.read_layout` gives None then: the
  cursor is saved, with the line saved before.

- **Completion without a history: the run stops at the place asked
  about.** The engines no longer keep the changes of meanings and
  catcodes (input_clock_changes, tag `log-based-completion`). A question
  about a place (completion of a command, of the names, of the
  environments) is answered by the state of the engine as it reads the
  place: when the run reads the line, the driver gives the engine a
  breakpoint (`input_clock_set_break`: the clocks from the place to the
  end of the stretch of the file read), the engine yields as it reads a
  character there, and the place it reads in its innermost file
  (`input_clock_position`) is checked at each yield. A place the run has
  passed: it goes back to the snapshot before the line and runs to it
  again, as for an edit there; the answer comes later (tex_query says so,
  `tex_query_answer` gives it; the worker posts it at a poll, waking an
  engine that waits). The cursor's snapshot is just before its line:
  completion as one types costs nothing more (on the pgf manual, 20-225 ms
  with the cursor there, 0.6-32 s elsewhere: the work since the snapshot
  before). Answered by the state as it is (flag `QUERY_NOW`): the hints
  shown on hover and whether a package is loaded at a line (a run back on
  each hover would redraw the preview), and every question while the
  engine is paused. Places the run does not read (it ended, the history
  before them released) as before, by the state at the end. The same
  answers as the log on the A/B scenarios with completion
  (`BASE_ENGINE=` in tests/ab/run.sh: the base's own engine;
  completionplace.mjs: definitions before and after the place).
  `retcon_clock.h` no longer declares the engine's variables `const`:
  clang (the wasm build) kept their value across the calls of the
  driver's loop, which read 0 for `input_clock` there. Native tests:
  `QUERIES=FILE` in the driver (rmain.c usage).

## 2026-11-20: release-0.3

- **Long TikZ/pgf documents ran out of memory ("the arena is full").**
  The history of the meanings of control sequences and of the catcodes,
  kept for completion at the cursor (the state at an earlier line), got
  an entry per assignment: the input clock moves only as lines are read,
  so a loop of macros on one line made thousands, ~32M in the report, an
  array of 512 MB that doubled to 1 GB in one block, while 1.7 GB of the
  arena was free in pieces. A change at the same clock as the last one
  kept for that entry is no longer kept (only the first after a clock
  counts), and the history is in 1 MB segments. The pgf manual (17
  chapters): 49.9M entries (761 MB) -> 1.2M (18 MB), the footprint 5852
  -> 2618 MB, the same output. `deploy.sh app` now stops when a format was
  not made by the engine it deploys.

- **Safari and GNOME Web: the preview in its own window crashed.**
  `Observers.observe_device_pixels` asks for `device-pixel-content-box`,
  which WebKit does not have: a TypeError, caught. With the preview
  detached, the observer is of the popup's window, and so is its
  TypeError: not an instance of the page's Error, js_of_ocaml makes it a
  `Failure` ("0,248,Failure,-3,TypeError: Type error" in a crash
  report), which the `with Jv.Error _` let through. Both caught.

- **Browsers without JSPI compile again, with every feature.** The engine
  runs in a thread of its own (`app/engine-thread.js`, a worker of the
  engine's worker), the same wasm as with JSPI (Suspending and promising
  are the identity there): its imports wait with `Atomics.wait` on a
  SharedArrayBuffer while the worker answers, and the worker's calls and
  reads and writes of its memory are done there meanwhile
  (`Engine_thread`; `Engine_module` dispatches, worker.ml is unchanged):
  incremental runs, polls, minted, LuaTeX, the PDF export, definitions.
  SharedArrayBuffer needs a cross-origin isolated page: `sw.js` adds
  COOP/COEP (require-corp) in a browser without JSPI only, and the page
  reloads once for them before starting anything (`Pwa.isolate_once`).
  `?backend=sab` forces the thread, `?backend=jspi` never. On the A/B
  suite with the thread (`SAB=1 tests/ab/all.sh`, `server.py
  --isolated`), every scenario as with JSPI but the snapshot numbers of
  bigfont (steps cut by time); the time of an edit the same. Tested on
  the test deployment in Firefox with JSPI turned off and in GNOME Web
  (WebKitGTK). The update dialog now only shows without either.

- **VS Code: the engine's messages in View > Output, not as errors.** What
  the engine writes as it runs (its rollbacks, "Finished in N steps") went
  to the console as errors, and the extension showed each as a status,
  "worker error: ...", in the status bar: neither an error nor meaningful
  to users. The engine's stderr is logged (console.log); in VS Code, the
  console of the worker goes to an output channel, TeXpresso, the status
  bar keeping the pages and the errors.

- **VS Code: virtual fonts drawn there too.** The pages of the extension
  fetched a file of the bundle at its address, that of its pack for a file
  in one (Prefetch.file_url): the whole pack, so the virtual fonts (in
  packs, and never read by the engine) did not parse. Prefetch.fetch_file,
  as the app.

- **Virtual fonts are drawn.** The characters of a TFM font that is a
  virtual font (a .vf: its characters made of those of other fonts) drew
  nothing in the pages: the font is in no map file. newpxmath's math fonts
  are (zplmr7m, zplmr7y...), and some characters of newpxtext (the decimal
  point of "0.3613"), so the math of arXiv 2611.09501 was blank. The
  renderer reads the .vf of each TFM font with its metrics, quietly (most
  have none), with the fonts it uses (Vf.parse_vf, Fonts.prepare_metrics),
  and a character of a virtual font runs its packet (Xdv.virtual_char: its
  fonts at the size of the font, its dimensions scaled, the registers
  kept; virtual fonts of virtual fonts, 8 deep). The PDF export was right
  (xdvipdfmx expands them). Test: `tests/ab/virtualfonts.mjs` (main: 22 dark
  pixels, the formula missing; 75).

- **arXiv's 00README chooses the main file.** A project with a
  `00README.json` (arXiv: the first source of usage `toplevel`) or an older
  `00README.XXX` (a line `FILE toplevelfile`) has that file as its main
  file, rather than main.tex or the first .tex file: when its main file is
  guessed (an archive imported, the main file removed), and when files
  uploaded bring a 00README (Project.readme_main). A file it names that the
  project does not have is ignored. Test: `tests/ab/readme.mjs`.

- **IDM took the caches of luaotfload.** A user's download manager,
  Internet Download Manager, intercepted a request of the app since the v4
  deployment: that of `tt2026/v4-HASH.luatex-cache.tar`, served as
  `application/x-tar` (IDM takes the requests of files with an extension
  of its list, as .tar, from the browser, whose request then fails). The
  caches are deployed as `ID-HASH.luatex-cache`, `application/octet-stream`
  (a new name: deploy again). And a pack of the bundle that cannot be
  fetched no longer fails its files: they are fetched alone (prefetch.ml;
  after two packs failed, packs are not tried again). Test:
  `CONFIG=build/deploy/app/assets/config.js tests/ab/blockedpacks.mjs`
  (every pack request fails: the files come alone, the document compiles;
  "File `article.cls' not found" before).

- **A file created after a rollback was not seen.** The engine kept, for
  each name it looked up, the step of its first lookup, never moved: after
  a rollback, the run looked the name up at an earlier step, and a file of
  that name added later invalidated from the step of the abandoned run (in
  the VS Code test: from step 49 of a run now 37 steps long), so the
  lookup was not redone and the file not read. `mark_use` (rmain.c) keeps
  the earliest step of the run as it is, and the names of a missing file
  found in the cache are marked too.

- **VS Code: the files are read as the engine looks them up.** The
  extension listed and read the whole folder before the first run; it now
  sends the texts of the documents open, and the worker asks for the other
  files of the project when the engine looks them up
  (`texpresso_project_file`, Scripts.project_file: the page asks the
  extension, which reads the listing of that directory once and the file;
  the app, which sends all its files, has no such hook). The paths asked
  for and missing are remembered by the worker until a file of theirs is
  sent; a file watcher sends those created or changed outside the editors.
  A file opened alone, in no workspace folder (File > Open File), has its
  directory as its folder ("TeXpresso: open a .tex file of a workspace
  folder" before), and the command takes the last .tex editor shown when
  none is active. Tests: `vscode/test.sh` (a file in a directory, one
  created at the end), `LOOSE=1 vscode/test.sh`.

- **The engines can use up to 4 GB of memory in the browser, not 2.** An
  XeLaTeX run of a long paper grew past the 2 GB that WebAssembly gets by
  default and aborted ("The engine ran out of memory", 1.8 GB in use, the
  last 600 MB taken within two seconds). The engines are linked with
  `-sMAXIMUM_MEMORY=4GB`; commode's arena may grow to 3.75 GB with 32-bit
  pointers (`RETCON_TRAIL_ARENA_LIMIT`, commode e100855: the addresses
  below it still wrap around past the limit; 02945b0: the slab of an
  address 2 GB past the arena's start was a negative offset, so realloc
  took a block of the compartment for one of the outside, "free of a block
  not allocated"); the worker no longer takes
  the engine's addresses as OCaml ints (31-bit signed past 2 GB):
  `Engine_module.ptr`, with `write`, `view`, `copy` and `read_u32`, and the
  imports of rmain.c make theirs unsigned. The history is kept up to
  2400 MB on devices with 8 GB or more (`navigator.deviceMemory`), 1400 MB
  elsewhere. The memory-pressure hook counts the block asked for, so a
  large one releases the history before the memory grows. Crash reports
  now give what holds the memory (`tex_memory_part`: the arena, what is
  used, the freed blocks kept by size, the history, the outputs, the
  inputs) and the engine's "Memory:" lines. `tex_set_memory_limit` is
  clamped to 3.5 GB (the pressure threshold to 3.75 GB), so the limit
  never wraps around in a 32-bit size_t. Test: `tests/ab/highmem.mjs`
  (worker.js?ballast=MB: the run's memory past 2 GB; MEMLIMIT=MB:
  ?memlimit, the history released there).

- **The passes run by themselves when the bibliography changes.** Once
  the passes had settled, citing a new reference or editing a `.bib` did
  nothing until ↻ was pushed: BibTeX only runs within the passes. The
  engine now checks, at the end of each run, the key BibTeX ran with (the
  `\citation`, `\bibstyle`, `\bibdata` lines of the .aux) and the
  databases it read, and turns the passes on when they changed, once per
  change (a database missing does not loop; a `.bib` added later, which may
  be it, counts as a change): `tex_set_converge_bibliography`,
  `tex_converge_on` (rmain.c; off unless the page asks, so an older page
  is unchanged), the worker says `passes`. A menu ▾ next to ↻ (also
  Document ▸ Passes and pages) chooses when they run by themselves: when
  the project opens, then when the bibliography changes (the default), or
  whenever typing pauses (1.5 s after a run is done, in the page); and the
  pages compiled (low power or not, the setting of the same name). Setting
  `passes`.
  Test: `tests/ab/bibliography.mjs`.
- **Problems of a run before no longer stay after the run that dropped
  them.** At the end of a run, the problems of before not emitted again
  were cleared, then the last log was read: the warnings it no longer had
  were put aside after the clearing, and stayed until the end of the next
  run (an undefined reference resolved by ↻, a fixed warning far in the
  document). `finish_outputs` reads the last outputs first. Tests:
  `tests/ab/stalewarnings.mjs`; `tests/ab/problemsback.mjs` (its last step
  now 1, as its comment says).

- **The engine's memory checked as it allocates, not only at its
  snapshots.** A LuaLaTeX run went from under its limit (1400 MB) to over
  the 2 GB of the browser's engines between two snapshots, and aborted
  ("The engine ran out of memory"), twice. Past the limit by an eighth,
  the history is now released during the step (commode 5b80a95,
  `retcon_trail_set_pressure`), as it was at a snapshot over the limit:
  what was freed since is usable again; an edit before that point restarts
  the run from scratch. Normal runs do not reach it: the check is a
  comparison per allocation while under the limit. The reports of such
  crashes now give the memory over the last seconds and the last files
  opened (those of the project by extension and size only).

- **Packs of bundle files: fewer downloads.** tt2026 revision 4 has the
  same files as revision 3, and packs (`bundles/make-packs.py`, made by
  `deploy.sh`): the files at least a quarter of the documents of
  `tests/engine` read, by band of use, and the small ones (under 16 KB)
  by package, in packs of 64 KB to 8 MB. The worker and the page
  download a pack once for its files. Starting on the tour: 12 requests
  instead of 170; a tikz document after it, 32 instead of 62. The list
  says which file is in which pack by its number in the list
  (delta-coded): 54 KB more compressed, read before TeX starts.

- **VS Code: a section added by an edit showed in the outline** only
  after a reload: the view sent the files without a version, and the
  call of a section read again is found changed by it alone (the call
  table is hash-consed).
- **The File menu in groups**: New ▸ (File…, Folder…) and Upload ▸
  (Files…, Folder…); Export PDF and Download as .zip; Sync with ▸;
  Projects… and Settings….

## 2026-11-14: release-0.1

- **LuaLaTeX stopped after a few edits of heavy Lua code** ("inconsistent
  volatile blocks", luadraw): a Lua stack beyond 16 KB, grown again
  after a checkpoint, gave its slabs back; cut again by smaller blocks,
  a backtrack took one of them for the old stack (stopping, or copying
  the stack only in part with the checkpoints). commode 627bfdf: the
  trail keeps the length of a volatile block freed.
- **After an engine crash, the page failed** ("attempting to access
  detached ArrayBuffer"): the bytes of the patches it keeps were
  transferred to the engine. They are copied.
- **A page too large for a canvas** (a broken luadraw script) blanked the
  preview for good (Firefox: "Canvas exceeds max size"): it is drawn at
  a lower resolution, at its size, and a page that fails no longer stops
  the drawing of the others.
- **We answer in the feedback panel, and post the news there.** An
  answer to a message (`deploy/db.sh CONF reply ID TEXT`, table
  `replies`) shows in the panel of the browser that wrote it, among its
  messages: a browser that wrote asks `GET feedback?uid=` when the app
  opens, then every 12 hours. The news of a version are `app/news.json`
  (`[{ date, text }]`, edited by hand, deployed with the app). Both count
  on the panel's button until read; at a first visit, the news then are
  not new. `tests/ab/feedbacknews.mjs`.
- **Keys typed in the preview's window go to the editor.** The browser
  keeps the window clicked focused: what was typed there was lost. The
  command the editor binds to the key runs, else the character is typed;
  arrows, pages, Home and End stay with the preview. Dead keys and input
  methods still need the editor.
- **The production database is `texpresso`** (it was
  `texpresso-waitlist`: D1 has no rename, its rows were copied over).
- **Cleanups with tests of their own** (`make test` in `ocaml/`, native):
  one three-way merge table for the folder sync and GitHub pulls
  (`Merge3`), one scanner of groups and optional arguments for the spell
  checker, the outline, beamer and the completion (`Latex_scan`; the
  completion now skips `\{` and `\}` in a label's text).
- **A click on text made by a macro goes to its use.** An `\item` label,
  babel's `---`, the text of a command of a style file: the click went
  into the definition, or to `\begin{document}`. The engines
  (texpresso-engines, branch `contexts`) now give each token the macro
  call it came from (a table of calls, hash-consed, sent to the app);
  arguments keep the call of their macro, tokens put back by
  `\futurelet`, `\expandafter`, `\afterassignment` and `\aftergroup`
  keep theirs, and TFM characters carry it in their tag. The app places
  the click at the outermost call in the text read (`Tags.read_before`).
  XeTeX and LuaTeX. Limits: one context per native word; Lua's
  `token.put_next`.
- **Ctrl-click (⌘-click) shows the stack**, in the preview and in the
  editor: the text, the macro calls (innermost first), then the
  `\input` places outwards; → marks where a click goes. Places in the
  files of the distribution too: they are fetched before the menu opens,
  and a click shows them read only (as F12). In a release, no tags nor
  offsets (`App_layout.is_release`).
- **A click on text of hidden files** goes to the first place out in a
  file shown (the `\input`, the macro's use); a problem in a hidden file
  likewise.
- **Passes on demand: ↻ next to the engine.** The engine compares the
  auxiliary files and runs again at the end of the document only while
  the passes are on (at most 4); on when the project opens, released
  once they settle. Off, edits are compiled once. Rebuild forgets the
  auxiliary files and turns them on. `tests/ab/passes.mjs`.
- **⏸ pauses the engine** (▶ resumes): edits show at once, not
  compiled.
- **`% !TEX program` chooses the engine** of the project when it opens or
  when the main file changes, with a notice (it only suggested it).
- **Problems no longer flicker when the engine backtracks.** The engine
  posts how far it read (channel 8); the problems of before not emitted
  again stay while it has not passed their place, by order of emission,
  whatever their severity (`problem_track.ml`).
- **What is typed keeps the line's width** (Settings: Keep the width of
  the line, on): its spaces stretch or shrink as if TeX broke the lines
  at the same places; the letters typed are kerned (native and TFM
  fonts). Inline verbatim (`\mintinline`, `\newmintinline`) is typed in
  the pages too.
- **A File menu**: new, upload, Export PDF, Download as .zip, Sync with ▸
  (a folder, Dropbox, GitHub), Projects…, Settings…; the project's
  actions in the dialog of the projects. View in three groups (Panes ▸,
  the preview, the theme).
- **Users' colors in the light theme**: darker shades of the same hue.
- **The app is OCaml** (js_of_ocaml and Brr, `ocaml/`), on `main` since
  2026-11-12; the former JavaScript is the tag `js`. Only `ocaml/src/ffi/`
  touches JavaScript values (`ocaml/check-ffi.sh`). `tests/ab/` compares
  a version with another, scenario by scenario.
- **One button for the panel**: instead of Send feedback, AI assistance
  and Chat stacked below the files, one button names what the panel has
  (Chat · Feedback · AI) and counts the new messages of the chat; the
  same at the top on smaller screens, which only had Feedback (on phones
  under ⋯, unless there are new messages). It opens the chat when there
  are. New messages make it blink and stay marked until read; read, they
  light up for a moment. Messages show their author's current name and
  color, so a rename applies to the past ones too. Authors are told by an
  id of their own in each shared project (`Collab.member_id`, random, kept
  per room as `texpresso.chat.id.ROOM`, also in the awareness): nothing
  links it to their other projects, nor to the id of feedback and crash
  reports, which stays between the browser and our server.
- **Joining a shared project without an address bar**: the installed app
  (display standalone) has none to paste a link in. Project ▸ Join a
  shared project… takes the link (or its code); the manifest asks for
  links to open in the app (`handle_links`, Chrome and Edge), in its
  window (`launch_handler` focus-existing, the link read from
  `launchQueue`); and the share dialog has Send… (the system's share
  sheet) where there is one.
- **A chat for shared projects**: a Chat tab in the panel (with Feedback
  and AI), and a button below the files, while the project is shared.
  Messages are in the project's Yjs document (an array `chat`, the last
  500), so they travel as the files do: at once to those online, later
  to the others, from whoever has the project open or from the mailbox
  when the room is kept. A message can point to a place: the cursor or
  the selection, from the menu of the editor or of the preview, or 📍;
  kept as Yjs relative positions, it follows the edits, and a click
  selects it in the editor. New messages of the others are counted on
  the tab and told; what was read is kept per room in this browser
  (`texpresso.chat.read.ROOM`), so reloading does not make them new
  again. (`app_chat.ml`)
- **The preview detaches into a window of its own**, continuous or
  slides (Window in Edit · Both · Window · PDF, or View ▸ Preview in a
  window): for a second
  screen or a projector (⛶ there for full screen), the editor taking the
  whole width here. The pane moves as it is, with its listeners: clicks,
  links, zoom, keys and the menu work there; the preview's observers and
  its devicePixelRatio are those of the window it is in
  (`Preview.moved`), and `App.el` finds its elements there. ⧉ in its bar
  there, closing the window, or another choice of panes puts it back
  (Window is not remembered: opening a window needs a click). On narrower
  screens, Window is among the buttons at the bottom (not on phones), for
  a laptop with a second screen. It replaces the slide window (one
  slide drawn again in a popup), which kept the document's colors in a
  dark theme: the detached preview follows the setting.
- **The engine needs JSPI.** Without it, the worker ran the engine
  without suspending: each change compiled the whole document again, files
  were downloaded with synchronous requests, and the page had to be
  cross-origin isolated (COOP/COEP) for its waits (SharedArrayBuffer,
  `Atomics.wait`). Every recent browser has JSPI (Chrome 137, Firefox 153,
  Safari 27), and the others are asked to update (a dialog, the projects
  still editable). Gone: the sync backend and its builds
  (`dxetex-bin.*`, `dluatex-bin.*`: only `-jspi`), `?backend=`, the JSPI
  warning and its link, the backend in crash reports, the COOP/COEP
  headers (deploy.sh, server.py) and their check. xdvipdfmx, the PDF
  export, is linked with JSPI too: it no longer blocks the worker while
  fonts download.
- **XeLaTeX's engine is XeTeX of TeX Live 2026** (0.999998; it was
  tectonic's 0.999994, of TeX Live 2022): what TeX Live changed since
  (texpresso-engines 128e9b4). A JFLA paper failed in every footnote with
  an undefined control sequence, `\partokencontext`, which microtype uses
  with a recent LaTeX: it compiles now, as with TeX Live's XeLaTeX. Also
  `\partokenname`, `\showstream`, `\ignoreprimitiveerror`,
  `\special shipout`, the top skip of `\XeTeXupwards`, characters above
  U+FFFF in file names and control symbols (eqtb a million entries
  smaller), Knuth's fixes of 2021 for unbalanced `\output` and `\write`,
  and web2c's fixes (fonts scaled to 2048pt or more refused, `\mkern` with
  a dimension). The format changes (FORMAT_SERIAL 34): the deployment
  makes new ones.
- **An edit of a preamble restarts close to it.** The engine takes a
  snapshot when it reads the project after 150 ms of work since the last
  one: between the packages of a preamble, not only at the pages. A
  beamer talk with luatexja, an edit of its preamble: page 17 again in
  1.95 s instead of 3.4 s (XeTeX with xeCJK: 0.73 s instead of 1.4 s).
  These snapshots cost memory (60 to 110 MB for luatexja and ctex
  documents), so the snapshots merged are now those freeing the most
  memory for the gap they leave (commode's `retcon_trail_history`): the
  talk with its caches takes 693 MB (733 MB with the merges by gaps
  alone, 648 MB without these snapshots).
- **LuaLaTeX's font caches are used in the app.** The engine gave every
  file the time of the compile as its modification time, so luaotfload
  found each font newer than its cache and made it again at every compile:
  the caches of luatex-cache.tar (Harano Aji, Fandol, Latin Modern) were
  never used in the browser, only by the native and node drivers, whose
  time is fixed. The files of the bundle have a fixed time now, the one
  the caches are made with (`BUNDLE_TIME`); those of the project keep the
  compile's.
- **LuaLaTeX keeps the caches it makes across sessions**: those of the
  fonts not in luatex-cache.tar, in a database of the worker, by
  deployment (`Made_caches` in `ocaml/src/worker.ml`). A document in Harano Aji
  Mincho with the test bundle, whose archive does not have it: 3.6 s
  in a new session, 1.2 s with its cache kept.

## 2026-11-12: public-beta7

- **LuaLaTeX needs half the memory.** A beamer talk with luatexja took
  1.4 GB, at the limit of 1400 MB, so that its snapshots were merged
  after each compile and its edits restarted far back; it takes 650 MB.
  A ctex document: 1 GB, now 345 MB. Three changes:
  - **More caches in luatex-cache.tar**: those of luatexja (its CID
    tables, kinsoku) and of its fonts, Harano Aji, and those of ctex's
    Fandol fonts (`deploy/luatex-ja.tex`, `deploy/luatex-zh.tex`), which
    each compile made again: the archive is 2.1 MB with brotli, not 1.3.
    The caches a compile writes (fonts not in the archive) are kept for
    the next compiles of the session.
  - **Lua's garbage collector is that of Lua 5.4, generational**
    (texpresso-engines `lua53-gengc.patch`), and the engine does a minor
    collection before each snapshot: the garbage made since the last
    snapshot dies before the next one keeps it, as Tardis (OOPSLA 2014)
    takes its snapshots when the young generation is empty
    (`engine/doc/RETCON.md`).
  - **A large block freed is reused by blocks of any size** (commode's
    arena), instead of only by blocks of its size class: those took
    490 MB of the 1.2 GB of a document. Its contents are logged when its
    memory is reused while a snapshot needs them; the blocks cut are the
    same wherever the snapshots are, so that a replay is the same as the
    first run.
- **Memory limit: snapshots merged, never fewer slots.** Over the limit,
  the engine halved its number of snapshots for good: a document whose
  memory hovered at the limit lost its snapshots edit after edit (32,
  16, 8, 4) and its edits restarted further and further back, down to
  the start. The snapshots are now merged until the memory is under the
  limit, and new ones taken as before.
- **One engine**: `engine/` is now the driver of the engines of the
  submodule `engines` and xdvipdfmx; the engine instrumented by hand
  (`src/xetex`, `dmain.c`, the debug, release and sanitize profiles) is
  gone. The bundles' prefetch lists, the format and the tests
  (`tests/regressions`, `tests/packages`) use the native retcon engine
  (`READ_TRACE=1`: it prints the files it reads). Its XeTeX no longer
  doubles the message of an error after one left open ("message!
  message", texpresso-engines f883754).
- **Free software**: the app is under the GNU AGPLv3 (LICENSE), its
  engines in the submodule `engines` (texpresso-engines, made with
  commode); the landing page and the welcome document link to
  github.com/texpresso.
- **Sync with a folder, in a browser without it** (Firefox, Safari, on
  phones) explains why in a dialog, instead of a notice at the top that
  went away before it was read.
- **The welcome document is up to date** (`app/manual.tex`, the example
  of a new project): the help while writing (completion, hints, go to
  the definition, spelling, AI assistance), the traces and package
  suggestions of the problems, the outline, the files written by TeX,
  BibTeX, Export PDF, the syncs (folder, Dropbox, GitHub), arXiv sources,
  minted, the slide window and the settings. Four pages, the same
  packages. The LuaTeX format is made with it: `deploy.sh format` makes
  it again.
- **The cursor in a listing (minted) stays in it.** The code typeset is
  that of minted's file, whose spaces and line ends may have no place in
  the sources. Before a space or at the end of a line, and on
  `\end{minted}`, the cursor was placed by the text read with them: with
  XeLaTeX the end of the paragraph before the listing (or the page before
  a float), the preview jumping there and back as the cursor moved; with
  LuaLaTeX, nowhere. Such a place now takes the cursor after the character
  before it (else before the next one), at a line start the end of the
  line before; and a place found only far away in the file gives way to
  the glyph nearest in the file. Other documents are unchanged (the same
  marks at 280 places of manual.tex).
- **Narrow screens: the header stays one line while files download.** The
  download indicator took room in the header, which wraps on a phone
  (47 → 87 px, the page moving down and back); it hangs below it now.
- **SSReflect in minted (ssrmint).** `\begin{minted}{ssr}` and
  `\usemintedstyle{ssr}`, as with ssrmint's Pygments lexer and style
  (https://github.com/affeldt-aist/ssrmint, BSD): a highlight.js grammar
  of ours with its words in its groups (deploy/highlight-ssr.js), and its
  style (deploy/pygments-style-ssr.py), which minted-data.py adds to
  Pygments' (our grammars are lexer names too). minted.js maps the
  keyword groups to Pygments' types, and names a type Pygments has no
  short name for as Pygments does (`Name.Literal`: `nLiteral`). Same
  colors as ssrmint's lexer on a sample, but for `0x1F`, a hexadecimal
  number here (ssrmint: `0`, then a name).

## Unreleased (branch ai): AI assistance

- **AI assistance, with the user's own provider.** Off until enabled in
  Settings, AI assistance. A provider is an endpoint (a preset:
  Anthropic, OpenAI, Gemini, Mistral, OpenRouter, Groq, DeepSeek, xAI,
  Ollama, llama.cpp, LM Studio; or Custom: a URL and a format,
  Anthropic Messages or OpenAI chat completions), a model and a key.
  Requests go from the browser to the endpoint, never through our
  servers. The key is per provider, for the tab unless remembered on the
  device, never in the settings nor in crash reports; a custom endpoint
  may need none. "List the models" asks the endpoint for its models,
  which checks the URL and the key.
- **The AI tab of the panel.** The feedback panel has tabs, Feedback and
  AI, and moves by its header and is resized from any corner (a size per tab,
  kept on screen; a double-click puts it back). The answers stream,
  each tool call shown in a line; Stop keeps the conversation usable. The
  conversation of each project is kept in this browser (without its
  images, its oldest turns left out past 1 MB) and deleted with the
  project.
- **Its tools.** Read: the files as edited, the problems, the TeX log,
  the files of TeX Live (`bundle_file`), and `where`, the user's place:
  the file, the cursor, the selection, the pages of the cursor's line,
  the pages on screen, the frame and slide, the slide window's slide; it
  also goes with each message, so that "this slide" is understood. See:
  `render_page`, an image of a page (or of a part, larger), and
  `source_at`/`place_of`, between the sources and the pages by the
  engine's tags. Change: `edit_file` (texts found once, replaced) and
  `create_file` (a text file that does not exist; ✕ deletes it), made
  in the editor once the user stops typing, then `wait_compiled`. No
  network or shell: the text of a document may carry instructions.
- **Changes reviewed in the editor.** A change compiles at once and
  stays marked (inserted text green, removed text struck out) with ✓ and
  ✕; the panel counts them, with Keep all and Undo all. Changes undone
  are told to the model with the next message. (ui/review.js: the
  CodeMirror bundle has no merge view.)
- **Quick actions.** "fix with AI" on the problems, "Check the layout of
  this page" and "Explain the selection" in the preview's menu,
  "Explain the selection" and "Ask AI…" in the Edit menu.
- **Tried on llama.cpp's router (OpenAI format, no key).** Gemma 4 E4B
  (with mmproj) sees the pages: it describes page 1 from its image
  alone, in seconds. Gemma 4 26B has no vision: the endpoint refuses
  images (HTTP 500 "image input is not supported"), so the request is
  sent again without them, and the conversation goes on without images.
  Local models copy texts loosely for edit_file: the line numbers of
  read_file are taken out, a text not found as is is looked for with its
  spaces and line breaks aside, and else the error says where it stops
  matching the file (before that, Gemma 26B failed 6 edits out of 9 on
  "fix the overfull box"; after, none failed in 11).
- **Content-Security-Policy.** The app's pages get a policy that runs
  only the app's scripts (inline ones by their hash, no eval), which is
  what keeps an injected script from the keys (deploy/csp.py; CSP=enforce
  in deploy.conf, report-only by default; app/server.py --csp). Workers
  are left out: the engine's evaluates minted's highlight.js.

## 2026-11-09: public-beta6

- **Lean in minted.** highlight.js has no Lean: a grammar of our own
  (deploy/highlight-lean.js) highlights Pygments' `lean`, `lean3` and
  `lean4`. Rocq is Pygments' `coq` in the bundle (2.19), highlighted
  by highlight.js's Coq.
- **Memory limit, graded.** Over the limit, the engine first keeps fewer
  snapshots (32, 16, 8, 4: merging two costs what the second alone
  would), and releases the history only if 4 are still too many.
- **Memory limit: the history released.** Above 1400 MB (of the 2 GB
  of wasm), the engine drops the history it keeps for backtracking and
  goes on as a plain run; an edit before that point restarts the
  document from scratch (seeded with the .aux and friends written so
  far). Released at every page, a 38-slide deck takes 582 MB with
  XeTeX (720 with its history) and 356 MB with LuaTeX (499). Also: the
  format is no longer copied (52 MB for XeTeX), the arena grows by an
  eighth instead of a quarter, and LuaTeX's font caches no longer count
  as outputs that need another pass.
- **Less memory, and a memory corruption fixed (engine).** XeTeX's
  layout engines (one per font loaded, ~1.5 MB with the font) were made
  again by each rerun after a backtrack, and the old ones leaked: memory
  grew with editing until "unreachable executed". They are freed when a
  backtrack undoes them (commode's `undone` annotation): a 38-slide
  beamer deck stays at 894 MB (1116 MB and growing before). Also in
  the runtime: a trail entry that grew the arena moved its tables while
  the logging still wrote stamps into the old place, corrupting TeX's
  blocks ("free of a block of the arena not allocated"; seen when the
  arena grows in small steps); and near the end of the memory the arena
  now grows by what it needs instead of failing on a step of a quarter.
- **Out of memory: a restart, then a message.** The "unreachable
  executed" crashes reported since Nov 5 (XeTeX and LuaTeX, Chrome,
  Edge, Firefox) are aborts of retcon_trail when its arena cannot grow:
  the wasm memory has a 2 GB maximum, which the arena (up to 2 GB) and
  its tables share, so about 1.5 GB of arena in practice. A beamer deck
  of 38 slides already takes 1.1 GB with XeTeX (350 MB of TeX's arrays
  in the compartment). The worker now restarts the run on a fresh
  instance once, then fails with "The engine ran out of memory"; crash
  reports carry the memory size and the last lines of stderr.
- **Lua errors are shown.** LuaTeX reports an error of Lua code
  (`\directlua`, a `luadraw` environment) by a warning that calls
  error(), whose message the engine did not capture: the error was there
  without a message, and the Problems pane showed nothing. The first line
  of the message is captured now (`[\directlua]:1: attempt to index a
  nil value (global 'graph')`: luadraw 3.7, of tt2026 revision 3, has
  its API in the table luadraw, `luadraw.graph:new`, `luadraw.cpx.Z`).
- **Trimmed and clipped pictures (graphicx).** A PNG or JPEG included
  with `trim`, `viewport` or `clip` has a bbox and `clip 1` in its
  special, which the renderer ignored for raster images: the whole
  picture was drawn over its box. It is placed by its bbox and clipped
  now, as a PDF is.
- **XeTeX: the places of characters of several bytes (xeCJK).** XeTeX's
  buffer holds code points, and a character's tag was its line's base
  plus its index in characters, while the offsets of the clock are bytes
  (LuaTeX's buffer holds the bytes): in a line of Japanese, each kana
  was placed at the byte of its index, so the cursor could not go
  between them and drifted further along the line. The tags of XeTeX are
  now bytes too: the line's base plus the UTF-8 bytes of the characters
  before it (input_clock_char, counted from the last call; ASCII lines
  as before), `^^` reductions and the runs of `\scantokens` lines counted
  in bytes.
- **minted works with tt2026 revision 3.** Its minted 3.8.0 requires
  latexminted 0.7.0; the app's (`minted.js`) said 0.6.0, so every code
  listing failed. It now speaks 0.7.0: the `range...stringline` options
  and the check of minted.sty's version.
- **Bundle tt2026 revision 3.** TeX Live's updates to 2026-11-08 (tlnet,
  pinned by the sha256 of its package database) over the release's
  archive: luadraw 3.7, minted 3.8.0, among others. Its formats are made
  anew (the LaTeX kernel changed).
- **Problems/Output pane: collapsing folds it after a resize too.** The
  splitter's inline height kept a collapsed pane at its size.
- **Slides: a click on a slide leaves the focus in the editor.** It
  placed the cursor but took the keys to the preview (a drag or a double
  click did not), so typing at the place clicked needed a click in the
  editor. PageUp/PageDown in the editor now move between slides.
- **Slides: a frame made by a macro shows its own slide.** Frames are
  found in the text (`\begin{frame}`...`\end{frame}`); the caret on a
  line between them, as a theme's `\calloutframe{...}`, showed the last
  slide of the frame before, and a click on such a slide sent the preview
  back there. The line's own slide is shown when it lies between those of
  the frames around it.
- **Slides: no blank page between slides.** The slide hidden lost its
  canvas and was drawn again only once shown: a white frame or more. The
  slide shown stays until the next one is drawn.

## 2026-11-09: public-beta5

- **The text of a file written by TeX is placed at its source: shadows.**
  The bytes a `\write` puts in a file keep the place they were printed
  from (`input_clock_print_tag`), as runs of the bytes copied from a file
  of the project; when the file is read back, `ttstub_input_shadow` gives
  the runs of a line still equal to their source and the clock logs them
  there. The glyphs of a beamer fragile frame are tagged in main.tex, and
  the table of contents read from the .toc is placed at the sections: the
  base version an output leaves for the next pass keeps its shadow. A
  rollback of the output truncates its shadow. LuaTeX too: a byte written
  alone (XeTeX's putc, LuaTeX's fprintf of a character) takes the place
  of the token printed, and LuaTeX asks for the runs of the lines it reads
  through `luatex_input_shadow` (lio.c).

- **The places of the clock follow the edits in the app.** Each entry of
  the clock is posted with the version of the texts it was read in
  (`tex_set_version`, given by the worker with the texts). The app keeps
  the edits it sends by version (`ui/edits.js`) and moves the offsets of
  an entry with the edits since its version, byte by byte: an edit inside
  text copied by a `\write` (a title of the table of contents) leaves the
  rest of it placed, and an edit between the table and the sections moves
  its entries without reading it again. The driver no longer reposts the
  places of the shadows, and a rollback no longer reposts the entries
  kept (the log length is saved with the snapshot), so that they keep
  their version.

- **minted's highlights are placed in the source, and minted runs in
  XeLaTeX.** `minted.js` keeps the offsets of the code in the request
  (`parsePython`) and where each character of the code is written in the
  highlight; the engine composes them with the shadow of the request,
  which minted wrote by `\write`, into the shadow of the highlight
  (`shadow_compose`): its glyphs are tagged in the source and follow the
  edits, also when minted reuses a highlight of its cache. The escapes of
  a highlight (`\PYGZob{}`) are `\chardef` in the style written (was
  `\def...\char`), so the character is typeset at its token.
  `latexminted()` moves from lio.c to rmain.c and serves XeTeX's
  `\write18` too (`ttstub_shell_escape`; needs the compartment's setter,
  written by commode's driver). `\inputminted` is not placed.

- **`\scantokens` text is placed in the source.** The lines of pseudo
  files are logged where their text was read (the tags of their characters
  are kept when the line is made), so `\scantokens{...}`, and the code of
  `\mintinline` and `\mint`, which fvextra reads again with
  `\scantokens`, are placed. A lone character between spaces (the `x`
  of `int x = 42;`) is placed only when its neighbours confirm it, so
  some stay unplaced. Needs the libraries built from commode 07bac07.

- **A file opened while edits are held has the text before them.** The
  engine looks up a file it has not opened in the files of the page,
  which already have the edits held in a burst: given then, they were
  applied twice (and its places read in the wrong version). The lookup,
  and latexminted, get the text before the held edits (`Session.textOf`).

- **Export PDF works again.** The previous fix made the lookups of
  `makeHost` read `Session.textOf`, but the export (xdvipdfmx) has no
  session: every export failed with "Cannot read properties of null".
  Without a session, the lookups read the files of the project.

- **Outline: no second entry after a newline inserted before a
  section.** After a backtrack, the scan kept the calls whose parent and
  tag were those of the calls scanned before, but a position of the clock
  read again names other text: a newline inserted before `\section` gave
  its `\par` the tag of the `\section` before, which stayed in the outline
  as a second entry on the empty line. The calls with a tag from the first
  entry of the log that changed are scanned again (`ui/outline.js`).

- **Slides: the slide shown no longer jumps back to the first of its
  frame while typing.** In a burst of edits the engine ships the frame
  again an overlay at a time; meanwhile the pages found ended at the last
  one shipped, before the slide shown, and `follow()` went back to the
  first slide of the frame. It now stays when the frame's pages end at
  the last page of an output still being made (`outputComplete`), and
  `follow()` decides again once the run is done.

- **The cursor no longer drifts on characters of several bytes (kanji).**
  The tags count the bytes of the source (UTF-8), the editor's columns
  characters: `Tags.place` gave a byte column, `Tags.stretches` added a
  column to a byte offset, and the caret took tag differences for
  character counts. Each kanji (3 bytes) moved the cursor between the
  preview and the editor further along the line; accented letters too,
  by one. The conversions go through the text (`ui/tags.js`), the
  outline's column too.

- **Places stay right after typing new lines.** The last entry of the
  clock grows as the lines following its bytes are read, but it kept the
  version it was posted with: the text read in later versions (after a
  rollback into it, or past an edit not read yet) was moved again by the
  edits it already had, and everything after the typing was placed
  further down, by the length of the text typed (a line typed after
  another: its glyphs at the line below). `post_clock` (rmain.c) posts the
  last entry again, with the version of then, when it grew.

## 2026-11-08: outline

- **Completion and go to definition, from the engine.** `tex_query`
  (engine/src/rmain.c, after TeXpresso's engine_retcon.c) reads the input
  clock of the compartment: the control sequences defined at a place
  (their meanings and catcodes then), by prefix, the environments, and the
  place of the definition of a control sequence, in the project or in a
  file of the bundle; worker.js answers its `query` messages.
  `ui/complete.js`, after emacs/texpresso.el, completes control sequences
  after a backslash, environments in `\begin` and `\end` (the open one
  first), labels with their numbers in `\ref` and the like, citations,
  packages and classes. F12, Alt+. or a right-click goes to the
  definition, in the project (Alt+, comes back) or shown read only from
  the distribution. Up to 5000 control sequences are given: a bare
  backslash has about 2230 candidates in an ordinary article, and the
  first 2000 in hash order could leave out `\midrule`.

- **The completion is ranked by how documents use the names.**
  `usage.json` (`vendor/usage/build.sh`) counts, out of 328 arXiv papers
  of October 2026, the documents using each package, class, environment
  and command, in math and in text apart, and how much more a name is used
  in the preamble, in the environment around (`\caption` in a figure),
  after the command before (`\label` after `\section`, `\midrule` after
  `\toprule`) and as the document already uses it. Among the matches as
  good, the most used where the cursor is come first: `$\se` gives
  `\setminus`, `\se` `\section`; in math, `\begin{` gives aligned. The
  service worker keeps the table for offline use.

- **Hints of the commands, environments and packages.** What a command or
  an environment does, and links to its package's documentation
  (texdoc.org, CTAN): on the mouse resting on it a second, beside the
  option selected in the completion, in the right-click menu and in the
  title of a definition from the distribution. `vendor/hints`
  (`ui/hints.js`) describes LaTeX, the primitives and the 70 most used
  packages, in the file the engine says defines each command. The hint of
  a math symbol shows its character (`\leq`: ≤), also beside each
  completion option: `symbols.json`, 1414 of them, from unicode-math's
  table.

- **The package of an undefined command, suggested.** On a command the
  engine has undefined where it is, the hint says which package defines it
  (`\mathbb`: amssymb, also amsfonts, bbold), unless the document loads
  one of them. An "Undefined control sequence" of the problems gets an
  "Add \usepackage{NAME}" button, adding it to the preamble of the main
  file after its last `\usepackage`. `providers.json`: the packages
  defining each of 609 commands, found by asking the engine what each of
  the 166 packages of the arXiv sample adds to an article.

- **Each error at its own place, with its column.** An error was placed at
  the place of the error before it: TeX's error routine records an error
  in the clock after its diagnostic is finished, so `ttstub_diag_finish`
  took the previous one (the first had none; the others showed both
  places, "main.tex:3: main.tex:5: Missing $ inserted", and the problems
  listed them twice). The diagnostic now waits for the clock to record the
  error. Its place is in a file of the user: `tag_line` climbs from a file
  of the distribution to where the user's file read it (an error in
  amsmath.sty is at its `\usepackage` line). The column, at the backslash
  of the control sequence read last, is shown by the problems and the
  cursor put there; LuaTeX's errors get it too.

- **The trace of an error.** In the problems, a "trace" link shows the
  token at fault, the macro calls it was in, innermost first, and the
  place TeX was reading, each opening its place (a file of the
  distribution in the read-only view). The engine numbers the errors of
  its clock in the diagnostics (`#N#`) and answers `QUERY_TRACE` for one,
  mapping the frames only then. The macros of the format have no places,
  so they are not in it.

- **The outline of the document.** Outline, beside Files in the sidebar
  (`ui/outline.js`): the parts, chapters, sections... and the frames of a
  beamer presentation, from the macro calls of the input clock. Only those
  TeX ran (not in comments, `\iffalse`, files not read), in the order it
  ran them, `\input` files included; a sectioning command in a macro of
  the project is shown at the call of the macro. Clicking an entry goes to
  it; the one the cursor is in is marked. While the engine runs again,
  the entries it has not reached yet stay from its last run, moved by the
  edits. The calls are scanned once: after a backtrack, from the first
  that changed (9 ms for 38k calls after an edit).

- **The background analyses wait for the typing to pause.**
  `whenIdle(key, fn)` runs the tasks of a key once, when the engine goes
  on past the pages in the viewport: `TYPING_IDLE_MS` (300 ms, as
  worker.js) after the last edit, and not while the engine is held by the
  typing (its messages `typing` to `idled`). While typing, the outline
  only composes the changes; moving its entries, scanning the calls and
  marking the entry of the cursor happen once at the pause. Hidden, it
  keeps nothing and is computed again when shown.

- **A dark theme for the preview and the site.** The renderer recolors as
  it draws (`renderer/color.js`, `darkPalette`): white made the theme's
  background, black its text, the lightness of the other colors inverted
  with their hue kept; not the images, nor the soft masks. A setting, also
  in the View menu: Theme applies to the preview (on by default). The
  slide window and the exported PDF keep the document's colors. The site
  has a dark theme too, the system's or chosen with a button of the
  header, kept in localStorage (the typeset page of the demo stays
  white).

- **`deploy.sh site` deploys the site alone**, its Worker, leaving the app
  as it is (`build_site`, which `app` still runs). Only with a site on a
  host of its own (`SITE_URL`); otherwise the site goes with the app's
  Worker.

## 2026-11-08: public-beta4

- **Slides: typing over a selection made in the preview reaches the
  editor.** A click on the slide gave the keys to the slide navigation,
  also after a selection made there, so the typing over it went nowhere.
  A drag or a double or triple click now keeps the editor focused; a plain
  click still gives the arrows to the slides.

- **Test deployments without a landing page.** `deploy.sh`:
  `SITE_URL=none` puts the app alone at the root of its host, with its
  headers everywhere, and redirects its former folder there (the projects
  stay, the host being the same).

- **The feedback treated in `deploy/db.sh`.** `feedback` lists the
  messages densely (number, date, sender, version, status), those still
  open by default; `conversations` groups them by browser; `treat` marks
  messages (numbers or ranges) with a status (done, later, wontfix,
  spam...) and a note, `reopen` opens them again. The columns are added to
  an existing database by `migrate`, which `deploy.sh app` runs.

## 2026-11-08: public-beta3

- **Preview cursor: on the name of a macro call, before all it made.**
  With the caret on a call of a macro of the document
  (`\testmacro{alpha}`), the cursor of the preview jumped: the glyphs made
  by its definition are placed at the call, and came before those of its
  arguments. `ui/tags.js` now puts the caret before all the call made,
  its arguments too; just after a name with no arguments, after all it
  made. When no glyph has the call (LuaTeX gives calls only for the
  macros of the distribution), the first glyph of its arguments.

- **Preview cursor: of the places of a text written several times, the
  one nearest the last click or caret.** A macro writing its argument
  twice, or a definition used here and there, puts the same text at
  several places; of the glyphs as near the place, `tags.caret` now takes
  the one nearest where the caret was drawn or the preview clicked last,
  its page first, instead of the first one.

- **The settings list the dictionaries in a list of its own height**,
  the chosen ones first.

## 2026-11-08: public-beta2

- **LuaLaTeX in XDV: LuaTeX's PDF mode written as DVI.** The LuaTeX engine
  runs with `--output-format=xdv` (commode's luatex-xdv.patch): the PDF
  mode, `\ifpdf` true, LaTeX's luatex drivers, `\pdfextension` and the
  resources, written as DVI with the specials of dvipdfmx, which the
  renderer and xdvipdfmx read. The hook forcing the dvipdfmx drivers is
  gone. lio.c gets the shims of libpng and pplib (`kpse_io_png_init_io`,
  `kpse_io_ppdoc_load`) reading the images through the handles. Needs the
  libraries built from commode f1a50d3 and a new LuaTeX format
  (`deploy/luatex-format.sh`).

- **pgf's resources page by page, and pages drawn again when objects they
  refer to come later.** The format is made through
  texpresso-lualatex.ini again, which puts texpresso-xdv.tex in it: pgf's
  resources (ExtGState, Pattern, ColorSpace) go in the page resources,
  instead of three objects filled at the end of the document, for which
  the engine held each end of page until the next one (not with
  l3pdfmanagement, which has its own). And a page drawn with references to
  objects not defined yet is drawn again once they are
  (`PdfStore.missing`): the first pages were left opaque.

- **minted in LuaLaTeX, answered in the worker with highlight.js.**
  minted 3 runs latexminted by the restricted shell escape (now allowed
  for it, lkpse.c) and talks to it through files; `lio_system` reads the
  request, asks the host (`app/minted.js`) and writes the files it returns
  as outputs of TeX, not counted as stale reads by converge.
  `app/minted.js` emulates latexminted 0.6.0 (config, styledef,
  highlight, batch, clean, with minted's options and messages, and a
  cache of the highlighted code), so that minted highlights each block
  when it meets it instead of leaving `<MINTED>` until a second pass. The
  styles are those of Pygments 2.19.1 (`deploy/minted-data.py`); the code
  is split by highlight.js 11.12.0 (`app/vendor/highlight`), its scopes
  given Pygments' token types: 92% of the characters in the same group on
  20 languages, byte for byte with the plain text lexer.

- **luatexja's cache files no longer fail to open.** In luatex-cache
  (lio.c), a missing name with an extension is not a directory: lualibs's
  `file.is_readable` took luatexja's missing cache files for readable.

- **Transparency no longer turns the color black.** A pdfcolorstack
  whose literals are not colors (the transparent package's stack,
  `/TRP0 gs`) made the current color the top of that stack, which had
  none: black. piton's invisible indentation (white, transparency 0) was
  drawn as black dots. Such literals now leave the color and are run as
  PDF code, as dvipdfmx writes them (`renderer/color.js`, `xdv.js`).

- **Spelling.** Checked on the prose of LaTeX only (`ui/spell.js`):
  commands, math, comments, labels, references, citations and verbatim
  are left out. In the settings: off, by the browser (the default, given
  the language of babel or polyglossia), or by TeXpresso's own Hunspell
  checker (`ui/hunspell.js`, `spell-worker.js`) in the languages the
  document loads and those ticked, several at once (a word is right in any
  of them); words added are kept in this browser. 19 dictionaries, from
  nixpkgs' hunspellDicts, are made by `app/vendor/dictionaries/build.sh`,
  not in git (`deploy.sh` warns without them); the settings list each
  with its license and a link to its sources.

- **Each file opens where it was left**: its scroll position and cursor,
  kept in the project (`meta.views`) across reloads.

- **Hidden files.** Right-click ▸ Hide (Hide its files on a folder)
  moves files of the project to a Hidden files pane under the list, where
  a click opens one and ⊕ puts it back; TeX still reads them. The
  auxiliary files the project holds (.aux, .log, .toc, .bbl, .synctex.gz,
  minted's files, the PDF of the main file...) are hidden from the start,
  unless Hide auxiliary files is unticked. Kept per project
  (`meta.hidden`, `meta.hideAux`).

- **A slide window, for a projector.** ⧉ in slides mode opens the slide
  of the preview in a window of its own, to move to a projector or a
  second screen while editing; it follows the preview and shows the
  changes as they compile. The arrow keys move between slides there too,
  F or a double-click puts it in full screen.

- **Vim keys: u, Ctrl-R, `:undo` and `:redo` in a shared project.** They
  ran CodeMirror's history commands, but the files of a shared project
  have a `Y.UndoManager` (`ui/collab.js`) instead: they did nothing. They
  now run the commands of Ctrl-Z and its redo, as the Edit menu does.

## 2026-11-07: public-beta1

- **import.html is framed by the former address only, where it is
  served.** Cloudflare's HTML handling answers `import.html` and
  `dropbox.html` with a redirect to `/import` and `/dropbox` (307). The
  frame policy of import.html (`frame-ancestors` the site's origin) was
  set only on the .html path, so the page served at `/import` had none,
  and `deploy.sh check` reported both pages failing. The policy is set on
  `/import` too, and the check follows the redirect.

## 2026-11-07: luatex-beta6

- **The app on a host of its own, the site on another.** `deploy.sh`:
  with `APP_URL` at the root of a
  host and `SITE_URL`, the site gets a Worker of its own
  (`app/cloudflare/site-worker.js`, `WORKER_NAME-site`); the app's Worker
  keeps its name, so the rooms and the changes kept for the absent stay.
  The site's links to the app are made `APP_URL`'s by `app`
  (deploy/README.md, "The app on a host of its own": setup again for
  CORS, Dropbox's redirect URI).

- **The projects follow the app.** Browsers keep them per origin, so the
  app at the new address would start empty. `MOVED_FROM=/beta/` leaves the
  page of `site/moved/` at the former address: on its first visit in a
  browser it reads what was kept there (projects, their Dropbox and GitHub
  links, the accounts, the shared projects' databases, the settings) and
  hands it to `import.html` of the app in a hidden frame, which has the
  app's own storage (same site) and adds what is not there yet
  (`Project.bring`, `bringState`): nothing at the new address is replaced,
  and the copy at the former one stays. Then on to the app, with the
  `#join=...` of a shared link; later visits go there at once (`?again`
  brings them again). Syncs with folders of the disk are not brought (the
  browser keeps their handles per origin): the page says to link them
  again. The app's former service worker and cache are removed. On the
  app's host, `/beta` and `/test` redirect to `/`.

- **A welcome on the first visit** (no project, no `#join`, not
  `texpresso.welcomed`): what TeXpresso is, and three ways to start (the
  tour of `manual.tex`, a blank document, one's own files, which then
  replace the untouched example). The feedback panel waits for the next
  visit.

- **Links of the preview: a double-click follows them**, a click puts the
  caret there as anywhere on the page; a tap follows them on touch
  screens. The tooltip shows the address.

- **The manual and the tour describe the new interface** (menus, the
  engines, the projects dialog, links), with new screenshots
  (`tests/manual/shots.sh`).

- **The JavaScript is deployed minified** (`deploy/minify.mjs`, esbuild,
  whitespace and syntax only, names kept): 1.61 MB → 1.08 MB for 38
  scripts, about 107 KB less once compressed. The source maps of each
  version stay in `OUT/maps/VERSION`, out of the deployment;
  `node deploy/minify.mjs -stack MAPS < stack` gives the places in the
  sources of a crash report's stack. `NO_MINIFY=1` deploys them as they
  are.

## 2026-11-07: luatex-beta5

- **A menu bar: Project · Edit · View · Document** (`app/ui/menubar.js`,
  data-driven). The actions are read in menus with their keys rather than
  guessed from icons: the projects and their files, editing, the panes
  and the zoom, the main file, the engine and TeX Live. Rebuild, the main
  file, Export PDF, the settings and the projects' icons leave the header
  for it. On small screens one ☰ menu holds them all; F10 goes to the menu
  bar, the arrows move in it.

- **The projects in a dialog.** The header shows the project's name,
  which opens the projects of the browser, the last edited first, with
  their engine and when they were edited: open, rename, duplicate
  (`Project.copy`: files and settings, not the sharing) or delete. Also
  Project ▸ Open a project….

- **The engine in the header**, a menu of the engines (as Document ▸
  Engine). When the document seems to need the other one, the Problems
  pane says why and offers to switch: its main file asks for it
  (`% !TEX program = lualatex`), or TeX's errors are those of the other
  engine (`\directlua` undefined under XeLaTeX...). An archive opened as
  a new project takes the engine its main file asks for.

- **The files can be folded away**, for room on a laptop: the side panel
  button, at the left of the editor (or of the preview when it is alone
  or on the left; in the header on the smallest screens), folds the files
  pane, kept with the layout.

- **A tidier header.** Share left of the engine, opening its dialog;
  Edit · Both · PDF at the right; the manual (?) at the top right, so no
  Help menu; the bordered buttons of one height. Folders in the files
  pane show their icon, without an arrow; the Files bar loses its upload
  button (the folder one does it).

- **No "Show this line in the preview"** while the preview follows the
  cursor: it already shows it.

## 2026-11-06

- **Folders in the files pane: an icon, and a click opens or closes
  them.** A closed folder (▸) hides what is in it and shows how many
  files; the closed ones are kept per project in this browser
  (localStorage, `texpresso.closed:ID`). Opening a file inside opens its
  folders; a dragged file held over a closed folder for 0.7 s opens it.

- **GitHub: the token's Contents permission explained.** The token dialog
  lists the steps, with Contents: Read and write, which a new fine-grained
  token lacks; GitHub's refusal for it ("Resource not accessible by
  personal access token") now says which permission to add.

## 2026-11-05

- **arXiv sources, and tar archives, open like a zip.** arXiv's source
  download is a gzipped tar, or a single gzipped .tex, saved as
  `.tar.gz`, `.gz` or with no extension (`2401.12345`). `ui/zip.js` reads
  tar (ustar, pax and GNU long names; regular files only; each header's
  checksum checked) and gzip (the browser's `DecompressionStream`), and
  tells the kind from the bytes: a zip still needs `.zip` (a `.docx` is
  one), tar and gzip their extensions or none. A single gzipped file takes
  its name from the gzip header, or the archive's, as a `.tex` when it
  looks like TeX. Uploads, drops, the file view and Extract… take them.

- **Zip archives compressed with Zstandard (method 93) open.** A user's
  failed ("unsupported compression method 93"): recent 7-Zip forks and
  Python 3.14 write them. `ui/zip.js` uses the browser's
  `DecompressionStream('zstd')` when there is one (not in Chrome 156),
  otherwise fzstd 0.1.1 (`vendor/fzstd.mjs`, MIT, 24 KB, pure JS), loaded
  the first time such an archive comes; the service worker keeps it for
  offline use.

- **While the user types, the engine stops after the pages on screen.**
  Each edit rolls it back, so the pages after the viewport were computed
  only to be thrown away by the next keystroke: now, at the end of the
  last page in the viewport, the worker waits until the edits stop for
  300 ms (`TYPING_IDLE_MS`), then goes on; an edit meanwhile wakes it
  as before. The page sends the last page in the viewport with the page
  shown (`view`: `last`, Infinity when the space after the pages shows).
  On a 49-page document, typing at the top keeps the XDV under 50 KB
  (the whole: 1.2 MB).

- **Low power mode** (⚙): the engine always stops after the pages on
  screen, and goes on when a later one is shown (`shown`: the status
  says so); Export PDF asks for the whole document (`whole`) first.

- **Projects commit to GitHub and pull from it.** The branch button,
  after ☁, links the project to a repository (a branch, or a folder of
  it), on demand rather than synced: Commit… sends the project's changes
  as one commit with a message, Pull brings the branch's commits; the
  status counts the changes, and the branch is checked every minute and
  on focus (conditional requests: free when unchanged). `app/ui/github.js`,
  over the REST API: the tree of the head commit, blobs by their git
  SHA-1 (computed in the browser for the project's files: changed is a
  different sha), a commit as blobs, a tree on the base tree, a commit,
  and the ref moved without force (refused: the branch moved, pulled and
  again). A commit after the branch moved pulls first; a file changed on
  both sides takes the repository's version, the project's saved as
  NAME.conflict.EXT, and nothing is committed. An empty repository gets
  one root commit (the contents API makes the branch, a root commit with
  everything replaces it). Access: a fine-grained personal access token,
  kept in the browser: GitHub's OAuth would need a server. Independent of
  the folder or Dropbox sync. Tested against a mock of the API; not yet
  against GitHub itself.

- **Fix: a pull or sync pass could be undone by a reload.** The base
  (what was last synced) was saved at once, the project's files after a
  delay: reloaded in between, the old files looked edited, and went back
  to Dropbox or the folder. The project is now written first.

- **Fix: deployed without a Dropbox key, the app did not start.**
  `deploy.sh` (`set -eu`) wrote `dropbox: ,` in `config.js` when
  `DROPBOX_APP_KEY` was unset: the variable failed in its `$(...)`, the
  value came out empty, and a `config.js` that does not parse stops every
  module. It is now `null` then, and an empty value in `config.js`
  refuses the deploy. The page no longer imports `ui/dropbox.js`:
  it reads the key from `config.js` as a namespace (a `config.js`
  without the entry, older or written by hand, is fine) and loads the
  Dropbox code only with a key, a failure there leaving the rest of the
  app (and the folder sync) as it is.

- **Projects sync with a folder of Dropbox.** ☁, next to ⇄ in the files
  bar, links the project to a folder of the user's Dropbox, both ways,
  in any browser. The folder sync's passes moved to `app/ui/sync.js`, over
  a remote: `ui/folder.js` (the folder on disk, stamps mtime:size) and
  `ui/dropbox.js` (stamps: Dropbox revisions; the folder listed once,
  then its changes through a cursor, a long poll saying when; a write
  replaces the revision listed only, else the next pass sees a conflict).
  Login is OAuth with PKCE, in a window that comes back to
  `dropbox.html` and passes the code through a BroadcastChannel (the
  isolated page loses its opener); the tokens are kept in the browser
  (state store), refreshed when refused, and a refused refresh logs out
  (Reconnect). One sync per project. Deployed with `DROPBOX_APP_KEY`
  (deploy/README.md, Dropbox: the app to create); without it, no ☁.
  Tested against a mock of the API (login window included); not yet
  against Dropbox itself.

- **The engine's `src/dpx` brought up to upstream dvipdfm-x 20260404,**
  where its subset (image and PDF metadata for the layout) has the code
  upstream changed: a BMP whose header announces a size beyond the
  largest known header is refused (it overran a buffer); a PDF name
  longer than 127 bytes is truncated (it could overrun a buffer); a
  truncated flate stream, or one with a data error at its end, keeps
  what was decoded (`dmain.c`); the JPEG warning for different JFIF and
  Exif resolutions. Upstream's new page lookup (pages by named
  destination) is not ported: XeTeX only includes PDF pages by number,
  which upstream finds as before. The 216 XDVs of `tests/engine` are
  unchanged.

- **xdvipdfmx brought up to upstream dvipdfm-x 20260404.** The vendored
  `pdf_io` was dvipdfmx of TeX Live 2022; upstream's changes since then
  are ported into Tectonic's version (`engine/src/xdvipdfmx/README.md`
  lists what was left out). Among them: TrueType fonts get a format 4
  cmap next to the format 6 one; Unicode variation sequences (format 14
  cmaps) in CID TrueType fonts; an included PDF page keeps its
  transparency group, and can be chosen by name (`pdf:image named
  (name)`); a PostScript `clip` is followed by `n`, as PDF requires;
  `pdf:bcolor`/`ecolor` and `color push`/`pop` no longer pop each
  other's entries; virtual fonts with large character codes no longer
  allocate an entry per code; font subset tags come from MD5; bounds
  checks in the BMP reader; a clearer warning for JPEGs whose JFIF and
  Exif resolutions differ. On the 216 documents of `tests/engine`, the
  text of the PDFs is unchanged and pages render the same, except
  figures whose transparency group is now kept (3 documents, a few dozen
  pixels at 40 dpi with MuPDF). The program is 632 KB (614 KB before).

- **PDF export, with xdvipdfmx.** Export PDF, next to Rebuild, downloads
  the PDF of the document. `engine/src/xdvipdfmx` vendors Tectonic's
  xdvipdfmx (`tectonic_engine_xdvipdfmx` 0.4.4, `tectonic_pdf_io` 0.5.3:
  dvipdfmx of TeX Live 2022) and the C side of its bridge, built as a program of
  its own (`xdvipdfmx.{js,wasm}`, 614 KB, fetched at the first export and
  kept by the service worker for offline use): the engine's `src/dpx` is
  a modified subset of the same files. `host.c` implements the bridge:
  files are looked up as TeX's (`Module.host`, bundle files fetched
  synchronously), the XDV and the PDF stay in memory, and a fresh instance
  runs each export (xdvipdfmx keeps global state). The page's XDV has no
  postamble (the engine waits for edits instead of ending the run):
  `complete_xdv` writes it, and the PDF is byte-identical to the one made
  from the XDV the native engine completes. One change to Tectonic's code:
  an image that cannot be read or included (PostScript: no Ghostscript) is
  left out with a warning instead of stopping the export, as dvipdfmx does
  in compatibility mode; the page names those left out. On the corpus
  (native, from Tectonic's own XDVs), 212 of 216 documents convert (the 4
  others use `bbm`, a Metafont-only font); against Tectonic's reference
  PDFs, rendered at 40 dpi, 130 of the 167 without EPS images or a default
  paper size are identical, and the others differ by at most 0.12% of a
  page's pixels. The references used A4 where documents set no page size;
  the export, like the preview, uses letter. 0.2 s for the example
  document in the browser.

- **Missing browser features said, not hidden.** Without WebAssembly
  JSPI (the worker's test, unless `?backend=` forces one), a card says
  once per browser (`texpresso.jspi-warned` in localStorage) that the
  whole document is compiled at each change and suggests updating or
  another browser (the latest Chrome, Edge, Firefox and Safari have
  JSPI); then a discreet "(JSPI not available)" in the header links to
  the manual's new JSPI section. Without the File System Access API,
  ⇄ is no longer hidden: greyed, with a title, and a click says that
  folder sync needs Chrome or Chromium on a computer.

- **BibTeX runs by itself.** `engine/src/bibtex/` vendors Tectonic's C
  port of BibTeX (0.1.5, MIT: a translation of 0.99d; upstream has had
  no change of behaviour since), with its I/O bridge implemented in
  `dmain.c` (files from the VFS, outputs into it). `converge` runs it
  before the passes when the `\bibdata`/`\bibstyle`/`\citation` lines
  of the main `.aux` changed, or a `.bib` it read was edited (TeX never
  reads the `.bib`: `bib_input_changed` invalidates from the current
  cycle); its `.bbl` and `.blg` become base versions, and the run is
  invalidated from the first read of the `.bbl`. Skipped when a database
  is missing (arXiv sources ship the `.bbl` alone), and the `.bbl` is not
  replaced after a fatal error. `.bbl` is now kept by default in the
  page. BibTeX's globals are reset before each run and its allocations
  come from an arena freed after it (`BIBTEX_ARENA`): in one wasm
  instance, the second run otherwise saw the first one's state (spurious
  "to sort, need author or key" warnings). setjmp/longjmp now use wasm
  exceptions (`-sSUPPORT_LONGJMP=wasm`): Emscripten's default goes
  through JS `invoke_*` frames, which JSPI cannot suspend ("trying to
  suspend JS frames" at BibTeX's first file lookup). On the corpus, the
  11 documents shipping their `.bib` give a `.bbl` byte-identical to TeX
  Live's `bibtex` 0.99e from the same `.aux`.

- **`deploy.sh format` and `app` build the engine first**, as `release`
  did alone (`build_engine`, once per run): deployed after an engine
  change without `make engine`, the app shipped the wasm built before.
  Up to date, the two makes take a few hundredths of a second.

- **What TeX writes replaces a file of the project, as on disk.** A
  file of the project was read even after TeX rewrote it (`converge`
  skipped files with an input), and the change of e673e06 made it win
  over TeX's version, both wrong for a document that writes a file and
  reads it back, in the same run or the next one. Now TeX's version is
  read once written: `converge` treats a rewritten file of the host like
  its outputs (a pass from its first read when the contents differ), and
  `tex_set_file` keeps TeX's version when given the same contents, and
  drops it for others (an edit, newer). In the page, a file of the
  project TeX rewrote with other contents is in italics with ⟳ to take
  TeX's version (also "Update the project's file" in the outputs pane);
  TeX's version is kept for the next visit, unless the project's file is
  edited before (`kept.over`: the version it replaced). The worker now
  posts `outputs` at each end of the document. On the corpus (216
  documents, native engine, against the engine before): 148 identical
  XDVs; the 68 others ship a `.aux` that TeX rewrites differently, and
  64 of them are now closer in size to Tectonic's reference (which
  reruns as on disk).

- **Files written by TeX, listed and kept.** A pane under the files lists
  what the document writes (`.aux`, `.toc`, `.out`...): shown on a click;
  kept for the next visit, cleaned, added to the project or downloaded
  from a right-click; added by a drag onto the files. Kept files, by
  default those LaTeX reads back (aux, toc, lof, lot, out, nav, snm), are
  saved in the state store (`Project.outputs`, key `outputs:<id>`) and
  given to the next session as the base version of the output, as if
  written by a previous pass (`tex_seed_output`): on the manual, a reload
  needs no extra pass instead of several. The worker posts the files
  that changed when the document is finished (`tex_outputs`, message
  `outputs`). Clean starts the run again without the file. Fixed on the
  way, in `tex_set_file`: a file given by the page now replaces the base
  version TeX wrote in a previous pass, which reads preferred, so a file
  added to the project (or edited there) is the one read. Tested in
  Chromium, with both engine builds (JSPI and plain).

- **⇄ toggles the folder sync.** It stays pressed while the project is
  linked to a folder (synced, or waiting for Reconnect) and, pressed again,
  unlinks it (the files stay on both sides); its title names the folder.
  The ✕ next to the folder's name is gone. Tested in Chromium with a
  folder of the origin's private file system: on, on after a reload, off,
  off after a reload, the files left in the folder.

- **Edit · Both · PDF on wide screens.** The ◨ of the editor's bar only
  hid the preview; a switch in the header now shows the editor only, both,
  or the preview only (the files stay), as the views of smaller screens
  do. `layout.panes` replaces `layout.preview` (a hidden preview becomes
  Edit). Alt+Enter brings the preview back, a double-click on it the
  editor (Both). No shortcut: Alt+digit types characters on a Mac, and
  AltGr+digit (Ctrl+Alt) `~`, `#`, `@` on European keyboards. Fixed on the
  way, in `ui/preview.js`: shown again, the preview went back to the top
  of the document (a hidden container loses its scroll) and could show a
  wrong page number (tracked while the pages had their hidden sizes); it
  now comes back where it was.

- **A project synced with a folder on disk** (Chrome, Edge, Opera on
  desktop: the File System Access API). ⇄ in the Files bar links the
  project to a folder; while it is open, `app/ui/folder.js` compares each
  file with the version last synced (kept with the project, in the state
  store: `Project.folder`), every 2 s, on focus and after a change, and
  copies to the other side what changed on one, deletions included. The
  first time, the folder's files replace the project's, or the two are
  merged. Changed on both sides: the folder's version wins, the project's
  is kept as `NAME.conflict.EXT`. The open file takes changes through the
  editor (cursor and undo kept). Left out: hidden files, LaTeX outputs,
  the PDF next to its source, files over 50 MB. Many removals at once ask
  first; refused, the sync stops. Tested in Chromium with a folder of the
  origin's private file system (same handles): first merge, edits both
  ways, the open file, deletions, conflict, reload, mass removal.

- **CORS origins without a path.** An origin given with a path in
  `EXTRA_ORIGINS` (`https://test.example.com/beta/`) matched no request:
  an origin is a scheme and a host. `setup` now drops the path of every
  origin (given or already in the bucket's rule, which it fixes that
  way).

- **Offline from the first visit, the manual too; a richer install
  dialog.** The service worker kept only what the app had fetched, so
  offline the manual (and its pictures), the Vim mode and the PDF.js
  worker were missing until used once online. It now fetches them when
  it installs (`ON_DEMAND` in `app/sw.js`, the images read from
  `manual.html`). The manifest has screenshots (three wide, two narrow,
  from `app/manual/`) and categories: Chrome shows them in its install
  dialog. Checked in Chromium: installable, no manifest error; the
  server stopped after one visit, the app compiles and the manual shows
  its 15 pictures.

- **A test deployment next to production.** `deploy/test.conf.example`
  reads the production configuration and gives another host, Worker and
  D1 database, on the same bucket (deploy/README.md, "A test
  deployment"). For it, `setup` no longer replaces the bucket's CORS
  origins: it adds the app's and `EXTRA_ORIGINS` to those there (read
  with `wrangler r2 bucket cors list`; it stops if they cannot be read),
  so the setup of one deployment does not lock the other out.
  `CORS_REPLACE=1` replaces them as before.
  Seen on the first test deployment: files fetched from the test origin
  before `setup` added it stayed in the edge cache without
  `Access-Control-Allow-Origin` (cached by `Origin`, for a year). `check`
  now tells this apart (the bucket, asked past the cache, allows it) and
  says to purge the data host's cache; the README says to run `setup`
  first.

## 2026-11-04

- **`deploy/db.sh` works the first time.** Logged in with `wrangler
  login`, its first query after the access token expired failed with an
  invalid login, and the same command again worked. It now runs `wrangler
  whoami` first (not with `-l`), which renews the token, as `deploy.sh`
  always did in its check of the logins.

- **Pictures named `.pdf` that are PNGs (or JPEG, BMP) are included.**
  arXiv papers made with pdfLaTeX have them (pdfTeX looks at the
  contents), e.g. arXiv:2104.11857, whose seven figures all failed:
  graphicx gives a `.pdf` to `\XeTeXpdffile`, and the engine read it as
  a PDF only ("Unable to load picture or PDF file"). Now the engine
  (`find_pic_file` in `xetex-pic.c`) and the renderer (`images.js`) take
  the format from the first bytes; a real PDF goes on as before.

- **The tab locked out of a project can open another.** Below *Edit
  here*, the overlay of a project edited in another tab lists the other
  projects (latest first) with *Open*, and *New project*: no need to take
  the project back, or to find the menu above the overlay.

- **Typing fast no longer makes pages vanish.** Each edit rolls the
  engine back, so in a burst the last pages were dropped and came back,
  and the preview scrolled to the end of the page before. Now: the
  preview drops pages past the end of the document only after a second
  with no edit, once the document is finished and drawn; the cursor mark
  stays put while the engine has not reached its line (it no longer jumps
  to the page before); and, in `app/worker.js`, once edits have kept the
  page shown from being finished for 300 ms, the next ones (and the
  cursor) are held until it is, or the document is, or for 2 s at most,
  then given at once: the page shows the text of a moment ago, whole.
  Typing at the end of a 4-page TikZ document (100 keys, 40 ms apart),
  the last page is whole 41–50% of the time (38–39% without the hold),
  and 3% instead of 1% typing on the page before. `HOLD_IN_BURSTS =
  false` turns the hold off. Holding edits without the cursor made it
  worse (the engine's snapshot before the cursor line was taken in the
  wrong place: 2–3%). Seen meanwhile, already there before: after such a
  burst, the incremental DVI differs from a rebuild (with or without the
  hold; TikZ `rand`?).

- **The manual has screenshots, and a workflow.** `app/manual.html`
  (**?** next to the settings, in a tab of its own) opens with how a
  project goes, from bringing a document to sharing it and keeping a copy,
  and shows each part of the app: 15 pictures in `app/manual/` (WebP,
  670 KB), taken from the app itself by `tests/manual/shots.sh` (local
  server, headless Chromium, a paper and a beamer talk), to run again
  when the app changes in sight. New in the text: what a `.zip` brought
  asks, pictures and PDFs shown when opened, slides on by default for
  beamer, Both on tablets only. The example project's file is now
  `manual.tex` (a tour in LaTeX, pointing to the manual); projects made
  before keep their `main.tex`.

- **Mailbox: a Durable Object per room, instead of D1.** On Cloudflare,
  each room is now an object with its own SQLite storage
  (`MailboxRoom`): one request at a time, so no retried appends, and an
  alarm deletes the room when it expires. An object stores nothing until
  its room is made. The mailbox no longer needs the database; the tables
  `mailbox_rooms` and `mailbox_log` are no longer made (if they were
  deployed already, they are unused and can be dropped). Moving to a
  server of its own no longer copies the rooms (`mailbox-migrate.sh` and
  `mailboxd.py --import` are gone): with `MAILBOX_URL`, new rooms are made
  there, and the Worker's mailbox drains (it makes no room, and its
  writes no longer put back the expiry) while the app still looks for
  rooms in it (`mailboxDraining` of config.js), until `MAILBOX_DRAINED`,
  7 days later. `mailboxd.py --drain` does the same, and `--readonly` is
  gone. `tests/mailbox` tests the move too (drain).
- **Mailbox: a snapshot could hold changes that some never read.** A
  browser compacting put its whole project in the snapshot, with its
  changes not stored yet (others online, or storing had failed); those
  who had read the entries already never read the snapshot, and the
  browser, believing them stored, never stored them again: they missed
  these changes for good, while newcomers had them. A browser now
  compacts only when the room has all it has. Found by the drain test.
- **Mailbox: an entry with a gap made everyone believe the room complete.**
  An entry written against a room deleted and made again under the same
  name (just before the browser saw it, or by a page closing) starts
  where the former room was: the room lacks the changes before. Readers
  took its end for what the room has, so nobody stored the gap, and
  everyone kept the changes after it pending (not shown). What the room
  has now only advances with changes that follow those it has; a closed
  page sends nothing more.
- **Mailbox: a project that lost what it had read reads it all again.**
  Closed between saving what it read (localStorage) and IndexedDB storing
  the changes, a page would have believed it had them. At start, a
  project behind what it read forgets it.

- **A manual**, `app/manual.html`, opened from **?** in the header of the
  app: getting started, the editor and the preview, files and projects,
  slides, editing together and the changes kept for the absent, the
  settings, small screens, offline use, what leaves the browser, the
  limits (XeLaTeX only, no BibTeX/Biber nor external programs) and the
  keyboard shortcuts.
- **Mailbox: a room made again is another room.** Stopped then kept again,
  a room kept its name and started its numbers again: a browser that had
  not seen it go would have skipped its first entries, and believed it
  had what it had not. Rooms now say when they were made (`created`, to
  the millisecond), and a browser seeing another forgets what it read of
  the former. Found while stress testing the mailbox (`tests/mailbox`:
  browsers editing, crashing, losing their storage and their network, the
  room stopped and kept again), against both servers, as were the two
  below.
- **Mailbox: deletions made while reading were taken for the room's.** A
  browser reading entries notes, when the room had all its changes, the
  deletions it then has; text deleted during the read was noted with them,
  and never stored. Now noted only if nothing changed meanwhile.
- **Mailbox: a page closed while reading wrote over its successor.** A
  request still running when the page was replaced saved what it read
  over what the new page had saved. Nothing is saved once closed.
- **Shared projects can keep their changes for those who come back.**
  Changes went from browser to browser only while both were open: two
  people who were never online at the same time (Europe and Japan) never
  got each other's work. When the last other person leaves, the app now
  offers to keep the changes on the server (also in the Share dialog):
  the browser left alone then stores there what the room lacks (its
  changes and those it got from the others) after a pause, or when its
  tab is hidden or closes, compressed and encrypted
  with the key of the link (the server cannot read them), and those who
  come back read them, even with nobody online, as does someone opening
  the link for the first time. Opt-in, 7 days after the last change,
  20 MiB, no guarantee. The API is in `deploy/MAILBOX.md`: the Worker
  implements it in D1, `deploy/mailboxd.py` on a server of its own, and
  `deploy/mailbox-migrate.sh` moves the rooms from one to the other.
- **Vim keys** in the editor, a setting (⚙): CodeMirror's Vim mode
  (@replit/codemirror-vim), with its mode shown below the text and `:w`
  saving the edits. `vendor/codemirror/vim.js` is loaded only once turned
  on; the CodeMirror it shares with `codemirror.js` is now in a chunk of
  its own (`chunk-*.js`, named by its hash: `build.sh` removes the former
  one).
- **The preview can be hidden** on wide screens (◨ in the bar of the
  editor), remembered with the sizes of the panes. Showing a line in the
  preview (Alt+Enter, ⇥) shows it again. Smaller screens already had
  their Edit/Both/PDF buttons.

## 2026-11-03

- **Edits not saved after the browser closed the database.** Browsers
  close IndexedDB connections on their own (Firefox when a page is
  frozen, Safari in the background, site data cleared); the project kept
  its connection, and every save failed from then on, until a reload. A
  closed connection is now opened again, and the pending changes saved on
  it. Found by the crash reports ("The database connection is closing").
- **A new version of the database and the tabs of the former one.** A tab
  asked to give the database to a newer version of the app (another tab
  upgrading it) saves its edits, closes it and asks to be reloaded,
  rather than blocking that tab; an older version opened afterwards says
  the same, rather than running an empty project that saves nothing. A
  tab blocked by former tabs that do not give way (the versions before
  this one) asks to close them. On leaving, the edits not yet sent to the
  engine are saved too: those of the last 50 ms were not.
- **Unstable connections stopped the engine from loading.** Its list was
  tried 4 times in 4 s, its format (24 MB) and wasm once; one failure and
  the engine never loaded, until a reload. They are tried for about 40 s
  now, then the page starts the worker again 15 s later, or as soon as
  the browser is online again. The page's own copy of the list is loaded
  again when it failed (it was an empty list for the session: fonts the
  page downloads were missing).
- **The service worker no longer stands between the app and the network
  when the browser's storage fails**: it went to its cache before every
  request, and a failure there failed the request ("NetworkError"), every
  retry too, while other sites worked. Its copy of a response keeps it
  alive until written (`waitUntil`). Load failures are reported with
  whether a service worker controlled the page, and whether the browser
  was online.
- The browser's notice of a ResizeObserver loop is not a crash: the
  preview lays out at the next frame, and crash reports leave it out.
- **Prefetch lists lost files at random.** `make-prefetch.py` read the
  engine's stdout and stderr through one pipe, and a line of one could
  land in the middle of a line of the other: the file it named was not in
  the lists. The 2022 lists all had the bold font in them (lost from the
  plain document they are compared with), 1,277 of the 2026 ones changed.
- **Feedback**, while in beta: a chat panel, written in like a messenger,
  open at first (then as people leave it: collapsed by a click on its
  header, or closed), and a button below the file list (the header on
  small screens) that blinks when the panel is closed. A name and an
  e-mail are asked after the first message, optional, and remembered by
  the browser. Saved in a D1 table with the app's version, the project's
  bundle and a random id of the browser, to filter spam.
- **Crash reports**: the engine failing (or failing to load) and the
  app's uncaught errors are sent to the same database with their stack,
  the version, bundle, backend and browser, never the document; a crash
  once a day per browser, its repeats counted, and merged by the server.
  Turned off in the settings; the feedback panel says so.
- **One deployment for the site and the app**: the landing page is in
  `site/` (its static files, Pages Functions and redirects); the Worker
  serves it at the root of the host, the app at `/beta/`, and
  `site/public/_redirects` sends `/test/` there. Locally too:
  http://localhost:8000/beta/. The private beta is kept out of search
  engines (`robots.txt`, `X-Robots-Tag: noindex`).
- **Two `_headers` rules with one pattern: only one applies.** The app's
  headers now go in the site's rule for the app's folder, when there is
  one.

- **TeX Live 2022 offered again** (`tt2022`), next to 2026: tectonic's
  bundle the app used until now, as tectonic publishes it. Deployed
  first, so that 2026 stores only the 44,000 files it does not share
  with it. `make-prefetch.py` made no package lists since the repository
  moved (a link to the bundle left in the old place).
- **Bucket layout: bundles at revisions, files named `FILE~h`.** The
  bundle is renamed `tt2026` (TeX Live as tectonic's spec makes it);
  projects that recorded `tl2026` use it. A fix of a deployed bundle is a
  new `revision` in `bundles.toml`, stored under `files/tt2026/v2/` with
  only the files it changes; projects record the bundle, and use its
  latest revision. Files starting with their sha256 are named `FILE~h`,
  and the list's first line says so, instead of a `hashed` setting that
  could disagree with the bucket: the first upload had plain files
  under the same names. `~` needs no encoding in addresses, unlike `+`.
  Deployments upload the bundle again.
- **TeX Live 2026.** The bundle, from 2022, caused compatibility issues
  with current documents. It is now made from TeX Live 2026 by
  `bundles/make-bundle.py`, following tectonic's bundle spec, and
  reproducible: the same archive and spec give the same `SHA256SUM`
  (707d48d, e2b5062).
- **Bundles have names** (`tl2026`), and projects record theirs, so a new
  TeX Live does not change how existing documents compile; a project
  switches in the settings. One format per bundle (7993f25).
- **Bundle files cut short were read as the files.** Firefox (over HTTP/1.1)
  can accept a body shorter than announced: TeX then read a truncated
  file and failed at random places. Deployed files start with their
  sha256, checked before use; a mismatch is downloaded again (c3571ad).
- **Network failures stopped compilation** ("NetworkError" in Firefox):
  bundle downloads are tried again after 250 ms, 1 s and 3 s, then the
  page says which file could not be downloaded (dc7ebf9).
- **First load: one round trip per file.** TeX asks for files one at a
  time. The worker now downloads together what the document will read:
  a startup set, the packages of the preamble, and with each file the
  files it leads to (lists made by `bundles/make-prefetch.py`). With 100 ms
  per request, the first compilation takes 1.9 s instead of 9.0 s
  (8daf0a0).
- **Crashes on single packages**: 26 of the 6,975 packages and classes
  crashed the native engine when loaded alone (e5aa925). Now all of them
  compile, but for `tugboat.sty` and `tugproc.sty`, which loop in TeX
  Live's xelatex too. `tests/regressions/` has a short document for each
  cause:
  - *An error while another was being reported aborted the engine*
    (14 packages). Some errors leave their message open for `error()` to
    end (`\show...`, `scan_toks`), and `error()` did not end it. It does
    now, and beginning a message ends one still open.
  - *Errors were reported with their message twice* ("msg! msg"):
    `error_here_with_diagnostic` captured its own heading. The page
    removed the copy; the engine no longer makes it.
  - *Math without its symbol fonts crashed* (7 packages). `check_font`
    had its OpenType test inverted, and read the layout engine of TFM
    fonts, which have none; the formula is now deleted with TeX's error.
  - *A box in right-to-left text crashed* (3 packages, e.g.
    `\beginR A \hbox{x} B\endR`): the C port of `hlist_out` lost a
    `temp_ptr:=p` and reversed its LR stack node instead of the list,
    corrupting memory.
  - The native driver reported a loop at the first expansion poll (2^20
    tokens in a cycle); it waits for 100 polls now, as the page waits
    500 ms.

## 2026-11-02

- **TeX memory corrupted after a while, with hyphenated words.**
  `hyphenate` logged part of the text of the last piece of a native word
  only, so a rollback left it modified. After many edits, a box contained
  itself and `flush_node_list` overflowed the stack, and the engine
  restarted from scratch (31c54bd).
- **The page being looked at is drawn first**: at the end of each page,
  the engine flushes its outputs and polls the host, which draws the page
  shown before TeX goes on (980769b).

## 2026-11-01

Incremental compilation in the browser.

- **JSPI backend.** The engine waits for files with JSPI where available,
  without cross-origin isolation; synchronous downloads otherwise
  (cb626ae).
- **Lost replies blocked the engine forever.** The worker reset the shared
  flag after posting a request, so a reply arriving before `Atomics.wait`
  was missed; and a failed fetch got no reply at all (cb626ae).
- **The wasm build compiled the native code paths.** Emscripten 6 no
  longer defines `EMSCRIPTEN`; the sources test `__EMSCRIPTEN__` (cb626ae).
- **Fatal TeX errors crashed the engine** (e.g. a missing `\input` file):
  `tt_diag_finish` did not allow being called without an open diagnostic.
  Fatal errors are now reported, and the engine waits for a change that
  fixes them instead of aborting (5d0eb41, b5db3ea).
- **Incremental recompilation.** The engine keeps running after the end
  of the document, and on a change rolls back to the latest snapshot
  before the first byte it affects. Outputs written after the snapshot
  are truncated (4f65d97). Auxiliary files converge, at most 4 passes per
  change (b5db3ea). A snapshot at `\begin{document}` makes LaTeX passes
  restart after the preamble (a917eb8).
- **Random-walk test** of rollbacks in the native driver
  (`RANDOM_WALK=n`): rolling back to random points must give the same
  document, files, diagnostics and SyncTeX output (a917eb8, 1fcc892,
  2562a98).
- **Edits of a file set before TeX looked it up were ignored**: it was
  fetched into the wrong cache entry (1fcc892).
- **Use-after-free in `open_reader`**: it read a table cell after the
  table grew. Format generation crashed on it (a05eaf4).
- **Edits far from the end restarted from the beginning in long
  documents.** Snapshots were thinned by dropping every other one, so they
  ended up in the last pages; the snapshots of the cursor and of
  `\begin{document}` were dropped too. Snapshots now stay spread over the
  run: an edit in a 912-page document updates its page in about 40 ms
  instead of 2.6 s (f56502e).
- **Edits are applied in place** in the engine's gap buffers
  (`tex_patch_file`). `tt_input_ungetc` read past the gap, unseen while
  the gap was always empty (1e77ab5).
- **Case-insensitive lookups as a fallback**, for projects from Windows.
  The native `fs_fetch` read the extension before the one found for files
  of the working directory (95ad03c). `./name` is looked up as `name`
  (7bb05ae).
- **SyncTeX** records, rolled back with the other outputs (2562a98).

## 2026-02

- **New file lookup interface** between the engine and its host (VFS),
  with the JavaScript side to match (75aeece, b03bc91).
- **Use-after-free in `XeTeXFontInst::getOpSize`**: it freed the
  structure it was given, which its caller still used (2523d67).

## 2026-01

- **Use-after-free after the file table grew**: a new entry's path was
  taken from its cell after the table was resized (0108668).
- tXeTeX imported from Tectonic's XeTeX (3439cde).
