# Versions of the output

Design, not implemented (2026-12-04). How the app keeps the pages of the
output, and the places of their glyphs in the sources, across the
rollbacks of the engine: so that the pages after a rollback, drawn from
the outputs before it until the run reaches them again, can be clicked,
show the cursor and take the overlay of typing, like the others.

The rule throughout: no work in proportion to the document or to its
pages per key, per update of the output or per rollback, only in
proportion to what changed (the *delta*). The exceptions are listed at the
end.

## The problem

Test: `tests/ab/latermap.mjs` (a slow document of 60 chapters; a rollback
near the start, then the cursor, a click and typing on later chapters).
After a rollback:

1. **No page for the cursor.** The page of a source line is found through
   an index of the live clock log (`Tags.by_file`), which a rollback
   truncates: for a line past the cut, none (`near the cursor: none`). The
   mark stays where it was (on the page of another chapter), and the
   overlay, which looks for its page near the mark, is not shown.
2. **One earlier output only.** `Page_index.keep_earlier` keeps the tags of
   the output before the first rollback (`Output.snapshot`: the channels
   copied once, up to the cut, at their next write). A page drawn from a
   later output (typing: a rollback per key) has no tags: no click, no
   mark, no glyphs.
3. **The overlay maps a page drawn from an earlier output with the live
   tags** (`Overlay.drawn ~source`): no offsets, no overlay.

Two bugs of the overlay are independent of the rollbacks (fixed apart):
the record of a page is made for the file open when the page is drawn
(after switching files, no record until it is drawn again); and a file
opened after the engine read it has no text for the version of its pages
(`no doc vN`: the overlay from the second key on).

## What the channels are

The engine posts its outputs on channels (`engine/src/rmain.c`,
`post_output`); each is appended to at its end, and truncated by a
rollback (an empty write at the offset restored: `truncate_clock`, the
buffered channels after `log_entry_backtrack`); a run starts them at 0.
Except:

- `CHAN_PROGRESS`: 4 bytes at 0, the clock now.
- The last entry of the clock log is posted again in place when the clock
  moved within it, with the version of the texts now: it is *open* (its
  end is that of the clock, unknown to the host), and after a rollback into
  it, TeX reads on in the new version.

**Engine change.** Close the open entry instead: when the version of the
texts changes, and after a rollback into an entry, start a new entry (same
file and parent, the offset advanced by `clock - entry.clock`, the new
version). Every entry posted is then final, and every channel but the
progress is strictly append + truncate.

## Persistent structures

Every structure below that versions share is persistent: a version is a
root, taken in O(1), and the versions share all but what differs. Where
the elements are many and small, the leaves are large: a persistent
vector is a radix tree of 32 children per node whose leaves are fixed
chunks (typed arrays), with a mutable tail (the last chunk, written in
place until full or until a snapshot shares it), after Clojure's vectors:

| | cost |
|---|---|
| snapshot | O(1): `{ root; tail; n }`, the tail marked shared |
| append | in place in the tail; a full tail goes into the tree by path copying, O(log₃₂ n) |
| truncate to m | path copying to the leaf of m, and a copy of that leaf if a snapshot shares it past m: O(log n) + one leaf |
| get i | 2-3 levels, then the leaf |
| search by a key that grows with i | down by the first keys of the children, then in the leaf |

A node keeps what the searches need of its children (their first key,
the oldest version of their entries). Loops over consecutive elements
take a leaf at a time.

**The size of the leaves**, by what they hold: the unit copied when a
truncation falls inside a leaf shared, so a few tens of KB at most, and a
tree of 2-3 levels. Records of fixed size (the clock): 16-20 KB of them.
The DVI: a page is a leaf of bytes of its own (a rollback cuts between
pages, never in one: no bytes are ever copied on write), and the vector of
pages has leaves of 32 page records.

## The DVI

**Pages.** The document is a persistent vector of pages. A page is a
record that holds all it needs, and is never changed:

```
page = { bytes;          (* its own copy of its DVI bytes, those before its bop since the last page included *)
         fonts;          (* the font table at its end: a persistent map, id → definition *)
         state;          (* colors, size, link, open forms at its start *)
         tags;           (* runs of consecutive tags, contexts *)
         clock;          (* the clock log of its version (below): a root *)
         store;          (* the PDF store of its run at its end (below): a root *) }
```

- **Scanning.** The scanner reads the bytes after the last complete page
  only: the live buffer holds the tail (the page being written), the pages
  hold the rest. A rollback truncates the vector to the pages before the
  cut (and to one ending outside a form) and the tail; the scan resumes
  from the state of the last page kept. No buffer the size of the DVI is
  allocated again, or kept for older pages.
- **Versions.** An output before a rollback is the root of its vector,
  kept: `Render.viewer.earlier` becomes a list of page vectors, newest
  first, each longer, and a page past the live document is drawn from the
  newest one that has it (as now). A version goes when the run passes its
  last page.
- **Font table.** A persistent map; each page has the one at its end. A
  definition is O(log fonts); a rollback restores the table of the last
  page kept.
- **Export, tests.** The whole DVI is the preamble, the bytes of the pages
  in order, and the tail (the postamble, the document complete): the pages
  were contiguous in the output, their bop pointers hold
  (`Xdv.strip_tags` recomputes them anyway).
- **Forms.** A form (`pdf:bxobj` ... `pdf:exobj`) gets a copy of the bytes
  it recorded when it ends, from the pages and the tail.

**PDF store.** Not causal: pgf's resources are put at the end of the
document, objects are defined empty and filled later (`pdf:put`), and
pages refer to them before. In two layers:

1. **The store of the run**: persistent (objects are persistent values,
   dictionaries maps, arrays vectors), each page has the root at its end,
   a rollback restores that of the last page kept. Each special is applied
   to it: `pdf:put` merges into (or appends to) the value of the object
   *in this run*, never twice, never over a branch given up. No replay.
2. **The references**: a mutable map, never rolled back, name → number →
   latest value. After each special, the value it made is written there.
   The numbers of names are allocated there, once (a name keeps its
   number across runs; numbers allocated by order of mention would differ
   from one run to the next). Unnamed objects stay in the store of their
   run.

A page is drawn with the references: forward references are resolved as
soon as a version reached their definition, and objects filled later are
complete. Not yet defined: null and noted missing, the page drawn again
when they are (as now). Until the run reaches a definition again, a page
shows the value of the last version that made it (an edit of such a
resource shows when the run gets there).

## The clock

Three persistent vectors, from the channels:

- **entries** `{clock; file; offset; parent; version}`, 5 × u32, leaves of
  1024 (20 KB);
- **calls** `{parent; tag}`, 2 × u32, leaves of 2048 (16 KB);
- **files**: the names, resolved to the paths of the project (a few
  hundred: a persistent list, or a vector of small leaves).

The writes of the channels go to them directly (decoded once, never
flattened: no `Output` for these channels). A rollback truncates them; a
snapshot (`{entries; calls; files}`) is O(1).

**The clock of a page.** At each step the engine posts the clock, then
the DVI of a page finished (`rmain.c`: `post_clock`, then `flush_output`
when `page_done`): the entries of a page's tags come before its EOP.
Except when the DVI buffer fills in a step: its bytes are posted at once
(`outbuf_write`), an EOP among them possibly, before the clock of that
step; an update of the preview can come between the two messages. So: a
page scanned takes the snapshot of the clock if the clock posted
(`CHAN_PROGRESS`) is past its last tag; else it waits for the next update
(its summary too), and at a rollback, the pages waiting take the snapshot
before the truncation.

**Tags.** `Tags.view` of a snapshot (with the shared `Edits` and
`resolve`): everything from a glyph to the sources, by the entries and the
calls only: `entry_of` (down the tree by the first clocks), `offset_of`
(moved by `Edits.forward` to the text now), `place_of_glyph`, `source_at`,
`stack`; and the caret on a page given (`caret`, `range_rects`), its
entries those of the runs of the page (two searches per run), not an
index. The live log adds `changes`/`serial` for the outline
(`changed_since`). The index by file (`by_file`: buckets, long entries,
the last one) goes.

**Edits.** `Edits.prune` keeps the history back to the oldest version
that an entry of the live log, of a version kept, or of a page summary
refers to (the oldest version of a snapshot: at its root).

## Finding the pages of a place

**Page summaries.** For each page: for each file of the project it shows,
by the version of its text, the ranges of bytes, sorted and merged:

- from its runs: for a run `[a, b)`, the entries covering it (from
  `entry_of a`, while their clock is before b), the bytes each read in it,
  `[offset + max(a, clock) - clock, offset + min(b, end) - clock)` in its
  version;
- from its contexts: the macro calls outward (as `Tags.shows`), the byte of
  each call's tag.

Tens of numbers per page (a page reads one or two stretches of its
chapter, a few definitions and calls, the running head). Made once, when
the page and its clock are there (at the update that scans it: O(pages
new)), in a WeakMap by the page record; valid for good (the entries of a
page never change).

**Query.** The lines of a file, as byte offsets of the text now
(`Source_text.line_start`), are mapped back to each version found in the
summaries (`Edits.backward`, once per version per query), then searched
in each page's ranges (binary search).

**`showing ~from path lines`**: the pages showing the lines, nearest to
from first (the lower of two as near), a lazy sequence over the pages as
the preview has them (live, and those of versions alike). Its users:

| | |
|---|---|
| `page_near` | its first |
| the mark | the page of the hint and the nearest as now; if the caret is not exact there, the next pages of the sequence until an exact caret: the pages laid out already cost nothing (their glyphs cached), at most 8 are laid out for it per move of the cursor (the best caret found then). A line shown on many pages (a definition line in the preamble), or one exact on none (a comment), lays out a few pages, not all of them |
| slides | its first, then the pages next to it while they show the frame (its overlays are consecutive pages); the same for the frames before and after |
| `texpresso.pagesShowing` | all of it |

`Tags.pages_of` and `Tags.page_near` go.

## The preview, the overlay

- **Glyphs** of a page cached by the page record (a WeakMap), not reset at
  each output (today: at every update, the visible pages laid out again).
- **Page records**: from the first page that changed only; the element of
  a page made when it is mounted (today: a detached `div` per page).
- **Geometry**: the tops of the pages computed again from the first page
  whose size changed (today: all, when the count changes); prefix sums in a
  Fenwick tree if that is not enough.
- **Overlay**: a page's record made with the `Tags.view` of the page's
  clock; made again for the file open when it changes (or when the overlay
  needs it); the text of the version of a page kept for a file opened
  after (from what was sent).
- **Spelling on the pages, clicks, the stack, selections**: by the view of
  the page (`Page_index.tags_of page`).

## Costs

| | per key / update / rollback |
|---|---|
| DVI chunk | append to the tail |
| update | scan of the new pages, their summaries; vector append |
| rollback | truncate (pages, clock, store): O(log); a version kept: O(1) |
| draw a page | as now, with the references for the store |
| click, stack, overlay record, spelling of a page | per glyph: `entry_of` |
| the mark | the nearest pages; a few laid out at most |
| slides | the pages of the frames around the cursor |
| outline | the calls changed (`changed_since`) |
| status line | the last tag: `entry_of` |
| memory | one copy of the DVI (the pages); the clock shared by versions; summaries |

**Not O(delta).**

- Export and `texpresso.pagesShowing`: the whole document, by nature.
- The page of a place far from the page shown (a jump in the editor): the
  sequence walks the pages in between, a binary search in a summary each
  (summaries made at scan time: no layout, a few µs a page). An index of
  the summaries by file, persistent with the pages, if it shows.
- The first run, and the first send of the texts after a restart of the
  engine (outside this design).

## Order of the work

1. Engine: close the open clock entry. (Alone; the host unchanged.)
2. The persistent vector (leaves, tail, snapshot, truncate, search), with
   tests of its own.
3. The clock on it; `Tags.view`; caret from the page's runs; summaries and
   `showing`; `by_file`, `pages_of`, `keep_earlier` out. Pages still those
   of the DVI buffer, the clock of a version paired at the rollback.
4. The DVI as a vector of pages; the font table persistent; versions as
   roots; export from the pages.
5. The PDF store in two layers.
6. Preview: glyph caches by page, page records and geometry from the
   change, elements at mount.
7. Overlay: views of the pages; the two bugs apart.

Tests: `tests/ab/latermap.mjs` (to make into checks: mark on the right
page, click to the right paragraph, overlay shown, after one and several
rollbacks); the A/B scenarios; the Stacks book for the costs (release
build, TIMING: per key, per update, per rollback; memory).

## Decided, to measure

- The mark: today, when the caret is not exact near the hint, all the
  pages showing the line (or the one before) are laid out and the best
  caret of all taken; the nearest exact one first is that caret in
  practice (the caret prefers the glyph nearest the hint). It differs
  when none is exact (today: all laid out, the best inexact of all;
  then: of the 8 laid out and those cached) and in the cost.
- The leaves: 1024 entries, 2048 calls, a page; 32 children.
- Pages drawn again only when a reference was missing (as now); when a
  reference they used changes value, maybe later.
