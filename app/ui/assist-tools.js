// The tools of AI assistance (ui/agent.js): the files of the project, read
// and changed (each change under the user's review, ui/review.js), the
// problems and the log of the last run, waiting for TeX, and where the user
// is (the cursor, the selection, the page and the slide). No network, no
// shell: the text of a document may carry instructions, so the model only
// touches the project.
//
//   assistTools(app) → tools for new Agent({ tools })
//   app.files()        [{ path, size, text }]: text, a text file
//   app.main()         the main file
//   app.text(path)     the text of a file as edited, or null
//   app.problems()     [{ severity, file, line, column, message }]
//   app.log()          the TeX log of the last run
//   app.status()       'compiling', 'compiled' or 'failed'
//   app.edit(path, changesOf) → [{ from, to }] the lines changed, once made
//                      (when the user does not type): changesOf(text) →
//                      [{ from, to, insert }], offsets in the text then
//   app.create(path, text) → the path made, once made (as edit)
//   app.compiled()     resolves once TeX is done with the text as it is
//   app.pages          the pages of the output (from 0; sizes and places in bp):
//     count()          how many
//     size(page)       → { width, height }
//     image(page, width, region) → { width, height, media_type, data }: the
//                      page drawn width px wide, region [x0, y0, x1, y1] of it
//     sourceAt(page, x, y) → { path, line, column } or null (no tags)
//     placesOf(path, line) → [{ page, rects: [{ x0, y0, x1, y1 }] }] or null
//   app.bundle         the files of TeX Live:
//     text(name)       → its text or null; names() → [names]
//   app.where()        see whereText

const MAX_LINES = 1500, MAX_CHARS = 60000;
// The width of the images of the pages, in px: their coordinates are those
// of source_at and place_of; a region at most ZOOM times as wide
const PAGE_PX = 1000, ZOOM = 3;

// Lines numbered as in the editor, from line from
const numbered = (lines, from) => lines.map((l, i) => `${String(from + i).padStart(5)}  ${l}`).join('\n');

// The changes of edit_file, as offsets: each old text found once, the
// words common to the start and the end of the old and the new text left
// as they are
function changesOf(path, text, edits) {
    if (!Array.isArray(edits) || !edits.length) throw new Error('No edits.');
    const changes = edits.map(({ old_text: old, new_text: now }, i) => {
        if (typeof old !== 'string' || typeof now !== 'string') throw new Error(`Edit ${i + 1}: old_text and new_text are strings.`);
        let at;
        if (old === '') {
            if (text !== '') throw new Error(`Edit ${i + 1}: an empty old_text is only for an empty file.`);
            at = 0;
        } else {
            // (not found as is: the numbers of read_file's lines copied too?)
            const numbered = t => t.split('\n').every(l => /^ *\d+  /.test(l));
            if (!text.includes(old) && numbered(old)) {
                old = old.replace(/^ *\d+  /gm, '');
                if (numbered(now)) now = now.replace(/^ *\d+  /gm, '');
            }
            at = text.indexOf(old);
            if (at >= 0 && text.indexOf(old, at + 1) >= 0)
                throw new Error(`Edit ${i + 1}: old_text is in ${path} more than once: include more of the text around it.`);
            if (at < 0) {
                // Else the same words, the spaces and line breaks aside
                const found = [...text.matchAll(spacesAside(old))];
                if (found.length > 1) throw new Error(`Edit ${i + 1}: old_text is in ${path} more than once: include more of the text around it.`);
                if (!found.length) throw new Error(`Edit ${i + 1}: old_text is not in ${path}. ${mismatch(text, old)} `
                                                   + 'Copy the text exactly (read_file again: the file may have changed).');
                at = found[0].index;
                old = found[0][0];
            }
        }
        let p = 0, q = 0;
        while (p < old.length && p < now.length && old[p] === now[p]) p++;
        while (q < old.length - p && q < now.length - p && old[old.length - 1 - q] === now[now.length - 1 - q]) q++;
        // (whole words: "Every" → "Each" rather than "very" → "ach")
        const word = c => c !== undefined && /[\p{L}\p{N}_]/u.test(c);
        while (p > 0 && word(old[p - 1]) && (word(old[p]) || word(now[p]))) p--;
        while (q > 0 && word(old[old.length - q]) && (word(old[old.length - q - 1]) || word(now[now.length - q - 1]))) q--;
        return { from: at + p, to: at + old.length - q, insert: now.slice(p, now.length - q) };
    }).sort((a, b) => a.from - b.from);
    changes.forEach((c, i) => {
        if (i && c.from < changes[i - 1].to) throw new Error('Two edits overlap: make them one.');
    });
    return changes.filter(c => c.to > c.from || c.insert);
}

// Lines of a text: a range, or those matching a pattern (with some after)
function linesOf(name, text, { from_line = 1, to_line, pattern, after = 3 }) {
    const lines = text.split('\n');
    if (pattern) {
        const re = new RegExp(pattern);
        const shown = new Set();
        lines.forEach((l, i) => { if (re.test(l)) for (let j = i; j <= i + after && j < lines.length; j++) shown.add(j); });
        if (!shown.size) return `${name}: no line matches.`;
        const out = [];
        let previous = -2;
        for (const i of [...shown].sort((a, b) => a - b).slice(0, MAX_LINES)) {
            if (i !== previous + 1) out.push('   …');
            out.push(`${String(i + 1).padStart(5)}  ${lines[i]}`);
            previous = i;
        }
        return `${name}: ${lines.length} lines\n${out.join('\n')}`;
    }
    const from = Math.max(1, from_line | 0 || 1);
    let to = Math.min(lines.length, to_line ? to_line | 0 : lines.length, from + MAX_LINES - 1);
    let out = lines.slice(from - 1, to);
    // (long lines too)
    while (out.length > 1 && out.join('\n').length > MAX_CHARS) out = out.slice(0, Math.ceil(out.length / 2));
    to = from + out.length - 1;
    return `${name}: lines ${from}–${to} of ${lines.length}\n${numbered(out, from)}`
        + (to < lines.length && !to_line ? `\n[${lines.length - to} more lines: read from line ${to + 1}]` : '');
}

// A page number of the model (from 1), checked → the index
function pageIndex(app, page) {
    const count = app.pages.count();
    if (!count) throw new Error('The document has no pages yet.');
    if (!Number.isInteger(page) || page < 1 || page > count) throw new Error(`No page ${page}: the document has ${count}.`);
    return page - 1;
}

// A pattern of a text, any spaces and line breaks for its spaces
const spacesAside = old => new RegExp(old.trim().split(/\s+/)
    .map(w => w.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')).join('\\s+'), 'g');

// Where a text not found stops matching: its longest beginning found
function mismatch(text, old) {
    let lo = 0, hi = old.length;
    while (lo < hi) {
        const mid = (lo + hi + 1) >> 1;
        if (text.includes(old.slice(0, mid))) lo = mid;
        else hi = mid - 1;
    }
    if (lo < 10) return 'Not even its beginning is.';
    const at = text.indexOf(old.slice(0, lo)) + lo;
    const show = t => JSON.stringify(t.slice(0, 60));
    return `Its first ${lo} characters are, at line ${text.slice(0, at).split('\n').length}; then the file has `
        + `${show(text.slice(at))} where old_text has ${show(old.slice(lo))}.`;
}

const problemList = app => app.problems()
    .map(p => `${p.severity}\t${p.file ? `${p.file}${p.line ? ':' + p.line : ''}` : '-'}\t${p.message}`);

export function assistTools(app) {
    return [
        {
            name: 'list_files',
            description: 'The files of the project: path, size in bytes, and whether it is text. The main file is marked.',
            input_schema: { type: 'object', properties: {} },
            run() {
                const main = app.main();
                return app.files().map(f => `${f.path}\t${f.size}\t${f.text ? 'text' : 'binary'}${f.path === main ? '\tmain' : ''}`)
                    .join('\n') || 'No files.';
            },
        },
        {
            name: 'read_file',
            description: 'A text file of the project as currently edited (not yet saved edits included), its lines '
                + `numbered from 1. At most ${MAX_LINES} lines at a time: ask for a range of a long file.`,
            input_schema: { type: 'object', properties: {
                path: { type: 'string', description: 'As listed by list_files' },
                from_line: { type: 'integer', description: 'First line (default 1)' },
                to_line: { type: 'integer', description: 'Last line, included (default: the end, within the limit)' },
            }, required: ['path'] },
            run({ path, from_line, to_line }) {
                const text = app.text(path);
                if (text === null) throw new Error(`No text file ${path} in the project (see list_files).`);
                return linesOf(path, text, { from_line, to_line });
            },
        },
        {
            name: 'get_problems',
            description: 'The errors and warnings of the last run of TeX (as in the Problems pane), with their file and '
                + 'line, and whether TeX is still compiling.',
            input_schema: { type: 'object', properties: {} },
            run() {
                return `Status: ${app.status()}\n` + (problemList(app).join('\n') || 'No problems.');
            },
        },
        {
            name: 'edit_file',
            description: 'Changes a text file of the project: each old_text, found exactly once in the file as it is '
                + 'now, is replaced by its new_text. Made at once, in the editor, where the user sees it and keeps '
                + 'or undoes it; the document compiles with it. Then call wait_compiled to see whether it works. '
                + 'Keep the changes to what was asked; read the file first.',
            input_schema: { type: 'object', properties: {
                path: { type: 'string', description: 'As listed by list_files' },
                edits: { type: 'array', description: 'Replacements, in any order, not overlapping', items: {
                    type: 'object', properties: {
                        old_text: { type: 'string', description: 'The exact text to replace, with enough of the text around it to be found once' },
                        new_text: { type: 'string', description: 'Its replacement' },
                    }, required: ['old_text', 'new_text'] } },
            }, required: ['path', 'edits'] },
            async run({ path, edits }) {
                if (app.text(path) === null) throw new Error(`No text file ${path} in the project (see list_files).`);
                const ranges = await app.edit(path, text => changesOf(path, text, edits));
                if (!ranges.length) return 'Nothing to change: the new texts are the old ones.';
                const lines = app.text(path).split('\n');
                const shown = ranges.map(({ from, to }) => {
                    const a = Math.max(1, from - 2), b = Math.min(lines.length, to + 2);
                    return numbered(lines.slice(a - 1, b), a);
                });
                return `Changed ${path} (${ranges.length} place${ranges.length > 1 ? 's' : ''}), for the user to keep or `
                    + `undo. Now:\n${shown.join('\n   …\n')}`;
            },
        },
        {
            name: 'create_file',
            description: 'Creates a text file of the project (a chapter, a bibliography, a style), shown in the editor, '
                + 'where the user keeps or deletes it. Not for a file that exists: change it with edit_file. To be '
                + 'typeset, a new file must be read by the document: \\input or \\include it from another file.',
            input_schema: { type: 'object', properties: {
                path: { type: 'string', description: 'Relative to the project, folders included (chapters/intro.tex)' },
                content: { type: 'string' },
            }, required: ['path', 'content'] },
            async run({ path, content }) {
                if (typeof content !== 'string') throw new Error('content is a string.');
                const made = await app.create(path, content);
                const lines = content.split('\n').length;
                return `Created ${made} (${lines} line${lines > 1 ? 's' : ''}), for the user to keep or delete.`;
            },
        },
        {
            name: 'wait_compiled',
            description: 'Waits until TeX has compiled the document as it is now (after edit_file), then gives the '
                + 'errors and warnings, as get_problems.',
            input_schema: { type: 'object', properties: {} },
            async run() {
                const done = await Promise.race([app.compiled().then(() => true),
                                                 new Promise(resolve => setTimeout(resolve, 60000, false))]);
                return `Status: ${done ? app.status() : 'still compiling after a minute'}\n`
                    + (problemList(app).join('\n') || 'No problems.');
            },
        },
        {
            name: 'get_log',
            description: 'The TeX log of the last run: its last lines, or the lines matching a regular expression with '
                + 'some lines after each.',
            input_schema: { type: 'object', properties: {
                last: { type: 'integer', description: 'The number of last lines (default 150)' },
                pattern: { type: 'string', description: 'A JavaScript regular expression, instead of the last lines' },
                after: { type: 'integer', description: 'With pattern: lines shown after each match (default 4)' },
            } },
            run({ last = 150, pattern, after = 4 }) {
                const log = app.log(), lines = log.split('\n');
                if (pattern) return linesOf('The log', log, { pattern, after });
                const n = Math.min(Math.max(1, last | 0), MAX_LINES);
                return numbered(lines.slice(-n), Math.max(1, lines.length - n + 1));
            },
        },
        {
            name: 'render_page',
            description: `An image of a page of the output as the user sees it, ${PAGE_PX} px wide: to check the `
                + 'layout (overfull lines, figures, a slide that overflows). With region, a part of it drawn larger, '
                + `up to ${ZOOM} times. Coordinates, also those of source_at and place_of: px of the whole page's image, `
                + 'from its top left corner.',
            input_schema: { type: 'object', properties: {
                page: { type: 'integer', description: 'From 1' },
                region: { type: 'array', items: { type: 'number' }, description: '[x0, y0, x1, y1], to zoom in' },
            }, required: ['page'] },
            async run({ page, region }) {
                const index = pageIndex(app, page);
                const size = await app.pages.size(index);
                const scale = PAGE_PX / size.width, fullHeight = Math.round(size.height * scale);
                let bp = null, shown = `page ${page} of ${app.pages.count()}, ${PAGE_PX}×${fullHeight} px`;
                if (region) {
                    if (!Array.isArray(region) || region.length !== 4) throw new Error('region is [x0, y0, x1, y1].');
                    let [x0, y0, x1, y1] = region.map(Number);
                    x0 = Math.max(0, x0); y0 = Math.max(0, y0); x1 = Math.min(PAGE_PX, x1); y1 = Math.min(fullHeight, y1);
                    if (!(x1 > x0 && y1 > y0)) throw new Error(`An empty region: the page is ${PAGE_PX}×${fullHeight} px.`);
                    // (no smaller than 1/ZOOM of the page's width)
                    const w = Math.max(x1 - x0, PAGE_PX / ZOOM), h = Math.max(y1 - y0, PAGE_PX / ZOOM * (y1 - y0) / (x1 - x0));
                    x0 = Math.max(0, Math.min(x0, PAGE_PX - w)); y0 = Math.max(0, Math.min(y0, fullHeight - h));
                    bp = [x0, y0, x0 + w, y0 + h].map(v => v / scale);
                    shown = `page ${page}, its region [${[x0, y0, x0 + w, y0 + h].map(Math.round).join(', ')}] `
                        + `(px of the page's ${PAGE_PX}×${fullHeight} image), drawn ${Math.round(PAGE_PX / w * 10) / 10} times larger`;
                }
                const image = await app.pages.image(index, PAGE_PX, bp);
                return { text: `The image of ${shown}.`, images: [{ media_type: image.media_type, data: image.data }] };
            },
        },
        {
            name: 'source_at',
            description: 'The place in the sources (file, line, column) of what is drawn at a point of a page (or the text nearest it), '
                + `in px of render_page's image of the whole page (${PAGE_PX} px wide). Exact, from the engine; `
                + 'text made by a macro is placed at the macro call.',
            input_schema: { type: 'object', properties: {
                page: { type: 'integer', description: 'From 1' },
                x: { type: 'number' }, y: { type: 'number' },
            }, required: ['page', 'x', 'y'] },
            async run({ page, x, y }) {
                const index = pageIndex(app, page);
                const scale = PAGE_PX / (await app.pages.size(index)).width;
                const found = await app.pages.sourceAt(index, x / scale, y / scale);
                if (found === undefined) throw new Error('The engine of this project does not tell the places (no tags).');
                if (!found) return `Nothing of the sources at (${x}, ${y}) of page ${page}.`;
                const line = app.text(found.path)?.split('\n')[found.line - 1];
                return `${found.path}:${found.line}, column ${found.column + 1}` + (line === undefined ? '' : `:\n${numbered([line], found.line)}`);
            },
        },
        {
            name: 'place_of',
            description: 'Where a line of the sources is in the output: the pages, and the boxes of its text on '
                + `them, in px of render_page's images of the whole pages (${PAGE_PX} px wide).`,
            input_schema: { type: 'object', properties: {
                path: { type: 'string' },
                line: { type: 'integer', description: 'From 1' },
            }, required: ['path', 'line'] },
            async run({ path, line }) {
                if (app.text(path) === null) throw new Error(`No text file ${path} in the project (see list_files).`);
                const places = await app.pages.placesOf(path, line);
                if (places === null) throw new Error('The engine of this project does not tell the places (no tags).');
                if (!places.length) return `${path}:${line} is on no page (not typeset, or not yet).`;
                const out = [];
                for (const { page, rects } of places) {
                    const scale = PAGE_PX / (await app.pages.size(page)).width;
                    const boxes = rects.slice(0, 8).map(r => `[${[r.x0, r.y0, r.x1, r.y1].map(v => Math.round(v * scale)).join(', ')}]`);
                    out.push(`page ${page + 1}` + (boxes.length ? `: ${boxes.join(' ')}${rects.length > 8 ? ' …' : ''}`
                                                   : ' (by a macro: no box of its own)'));
                }
                return `${path}:${line} is on ${out.join('; ')}`;
            },
        },
        {
            name: 'bundle_file',
            description: 'A file of the TeX Live of the project (a package, a class, a font definition...), by its '
                + 'name as TeX finds it (beamer.cls, amsmath.sty): a range of lines, or the lines matching a '
                + 'regular expression (e.g. a \\def of a macro). Read only. A name not found lists those like it.',
            input_schema: { type: 'object', properties: {
                name: { type: 'string' },
                from_line: { type: 'integer' }, to_line: { type: 'integer' },
                pattern: { type: 'string', description: 'A JavaScript regular expression, instead of a range' },
            }, required: ['name'] },
            async run({ name, from_line, to_line, pattern }) {
                const text = await app.bundle.text(name);
                if (text !== null) return linesOf(name, text, { from_line, to_line, pattern });
                const names = await app.bundle.names();
                const stem = name.replace(/\.[^.]*$/, '').toLowerCase();
                const like = names.filter(n => n.toLowerCase().includes(stem)).slice(0, 30);
                throw new Error(`No ${name} in this TeX Live.` + (like.length ? ` Names like it: ${like.join(', ')}` : ''));
            },
        },
        {
            name: 'where',
            description: 'Where the user is now: the file open in the editor, the cursor and the selection, the pages '
                + 'of the document where the cursor\'s line is, the pages on screen in the preview, and for slides '
                + 'the frame of the cursor and the slide shown. Each message of the user comes with it; call it '
                + 'again when the user may have moved, or after the document changed.',
            input_schema: { type: 'object', properties: {} },
            run: () => whereText(app.where()),
        },
    ];
}

// Where the user is, as text (also sent with each message of the user):
// w = { file, cursor: { line, column }, selection: { from, to, text },
//       cursorPages, preview: { page, onScreen, count },
//       slides: { frame: { number, title, from, to }, slide, slideWindow } }
// (pages and slides from 1; cursorPages null: unknown)
export function whereText(w) {
    const out = [];
    if (w.file) {
        out.push(`Editor: ${w.file}, cursor at line ${w.cursor.line}, column ${w.cursor.column}.`);
        if (w.selection) {
            const { from, to, text } = w.selection;
            out.push(`Selection: line ${from.line}:${from.column} to ${to.line}:${to.column}:\n"""\n${text}\n"""`);
        }
        if (w.cursorPages) out.push(w.cursorPages.length ? `The cursor's line is on page ${list(w.cursorPages)} of the output.`
                                    : 'The cursor\'s line is on no page of the output (not typeset, or not yet).');
    } else out.push('Editor: no text file open.');
    if (w.preview.count) out.push(`Preview: page ${w.preview.page} of ${w.preview.count} shown`
                                  + (w.preview.onScreen.length > 1 ? ` (on screen: ${list(w.preview.onScreen)})` : '') + '.');
    else out.push('Preview: no pages yet.');
    if (w.slides) {
        const { frame, slide, slideWindow } = w.slides;
        out.push('The document is slides (beamer): a page is a slide.'
                 + (frame ? ` The cursor is in frame ${frame.number}${frame.title ? ` "${frame.title}"` : ''} (lines ${frame.from}–${frame.to})` : '')
                 + (slide ? `${frame ? ', ' : ' The cursor is '}on slide ${slide}.` : frame ? '.' : '')
                 + (slideWindow ? ` The slide window shows slide ${slideWindow}.` : ''));
    }
    return out.join('\n');
}

// 3, 4, 5, 9 → "3–5, 9"
function list(numbers) {
    const parts = [];
    for (let i = 0; i < numbers.length; i++) {
        let j = i;
        while (j + 1 < numbers.length && numbers[j + 1] === numbers[j] + 1) j++;
        parts.push(j > i ? `${numbers[i]}–${numbers[j]}` : `${numbers[i]}`);
        i = j;
    }
    return parts.join(', ');
}
