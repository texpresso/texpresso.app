// Tags: the places in the sources of the glyphs of the preview, exactly,
// from the input clock of the engine (the retcon profile, see
// engine/src/rmain.c).
//
// Each character the engine reads gets a position of its clock, a tag; the
// XDV carries the tags of the glyphs (renderer/xdv.js: page.tagged). The
// engine posts the log of the clock on three channels (CHAN_CLOCK,
// CHAN_FILES, CHAN_CALLS in rmain.c), which grow and roll back like the
// XDV:
// - the log: an entry (clock, file, offset, parent, version) wherever the
//   positions stop following the bytes of a file: a line of a file takes as
//   many positions as its bytes, and a character of a line is the position
//   of the line plus its index in the line (in code points); version: that
//   of the texts it was read in, its offsets moved with the edits since
//   (ui/edits.js);
// - the names of the files, by serial;
// - the contexts of the macro calls, (parent, tag): a glyph made by a
//   macro of the distribution is placed at the call made in the sources.
//
//   const tags = new Tags(resolve, edits); // resolve(name): the path of a file of the clock
//   tags.update(clock, files, calls)      // the bytes of the channels
//   tags.sourceAt(glyphs, x, y, textOf)   // → { file, line, column } or null
//   tags.sourceAt(glyphs, x, y, textOf, { caret: true })  // between characters
//   tags.caret(pages, file, line, column, textOf, hint)  // → { page, rects } or null
//                                         // hint: { page, x, y }, of the glyphs
//                                         // as good, the one nearest it
//   tags.rangeRects(glyphs, file, from, to, textOf)  // → rects
//   tags.pagesOf(pages, file, line0, line1, textOf)  // → indices of the pages
//
// Positions are lines from 1 and columns in code points from 0. Files are
// named by their paths (resolve: the name TeX was given, \input{chapter},
// to that of the project, chapter.tex). textOf(path) gives the bytes
// (UTF-8) of a file of the project as last sent to the engine, or null; glyphs
// are those of a page, pages [{ index, glyphs }] (caret) or the pages of
// the scanner (pagesOf, renderer/xdv.js: page.tags).

// The characters of a line of a text (UTF-8 bytes)
function lineChars(data, line) {
    const start = lineStart(data, line);
    let end = start;
    while (end < data.length && data[end] !== NL && data[end] !== 13) end++;
    return Array.from(decoder.decode(data.subarray(start, end)));
}

const u32 = (b, i) => (b[i] | b[i + 1] << 8 | b[i + 2] << 16 | b[i + 3] << 24) >>> 0;
const i32 = (b, i) => b[i] | b[i + 1] << 8 | b[i + 2] << 16 | b[i + 3] << 24;
const decoder = new TextDecoder();
const NL = 10;

// The byte at which line (from 1) of data starts
function lineStart(data, line) {
    let start = 0;
    for (let l = 1; l < line && start < data.length; start++)
        if (data[start] === NL) l++;
    return start;
}

// Columns are code points, offsets bytes (UTF-8): the code points of data
// in [from, to), and the byte column code points after from
function codePoints(data, from, to) {
    let n = 0;
    for (let k = from; k < to; k++) if ((data[k] & 0xc0) !== 0x80) n++;
    return n;
}
function byteAt(data, from, column) {
    let b = from;
    for (; b < data.length && data[b] !== NL; b++)
        if ((data[b] & 0xc0) !== 0x80 && column-- <= 0) break;
    return b;
}
// The code points from byte offset b to the one shift bytes away
// (negative when shift is)
function shiftIn(data, b, shift) {
    return shift >= 0 ? codePoints(data, b, b + shift) : -codePoints(data, b + shift, b);
}
const utf8Length = s => new TextEncoder().encode(s).length;

// Whether the characters of line (from 1) of data between column and the
// one shift characters away are spaces: those after it up to that one
// (shift > 0, the end of the line counting as one), or after that one up
// to it (shift < 0)
function spacesOnly(data, line, column, shift) {
    if (!data) return false;
    const start = lineStart(data, line);
    let end = start;
    while (end < data.length && data[end] !== NL && data[end] !== 13) end++;
    const chars = Array.from(decoder.decode(data.subarray(start, end)));
    const [from, to] = shift > 0 ? [column, column + shift] : [column + shift + 1, column];
    if (from < 0 || to > chars.length + 1) return false;
    for (let i = from; i < to; i++)
        if (i < chars.length && chars[i] !== ' ' && chars[i] !== '\t') return false;
    return true;
}

// How far a glyph of a page is from hint ({ page, x, y }): on another
// page, farther than all of this one
const hintDistance = (hint, page, g) => Math.abs(page - hint.page) * 1e7 + boxDistance(g, hint.x, hint.y);

function boxDistance(g, x, y) {
    const dx = x < g.x0 ? g.x0 - x : x > g.x1 ? x - g.x1 : 0;
    const dy = y < g.y0 ? g.y0 - y : y > g.y1 ? y - g.y1 : 0;
    // prefer the glyphs of the line
    return dx + 4 * dy;
}

export class Tags {
    constructor(resolve = name => name, edits = null) {
        this.resolve = resolve;
        this.edits = edits;
        this.update(new Uint8Array(0), new Uint8Array(0), new Uint8Array(0));
    }

    update(clock, files, calls) {
        this.log = [];
        let oldest = Infinity;
        for (let i = 0; i + 20 <= clock.length; i += 20) {
            const e = { clock: u32(clock, i), file: i32(clock, i + 4), offset: u32(clock, i + 8),
                        parent: u32(clock, i + 12), version: u32(clock, i + 16) };
            this.log.push(e);
            if (e.version < oldest) oldest = e.version;
        }
        this.files = files.length ? decoder.decode(files).split('\0').slice(0, -1).map(this.resolve) : [];
        this.calls = [];
        for (let i = 0; i + 8 <= calls.length; i += 8)
            this.calls.push({ parent: u32(calls, i), tag: u32(calls, i + 4) });
        // the end of the clock: past the last entry, unknown (open)
        this.end = Infinity;
        // (the entries posted later are read in the versions from the
        // engine's now on)
        if (this.edits && this.log.length) this.edits.prune(oldest);
    }

    get empty() { return this.log.length === 0; }

    entryEnd(i) {
        return i + 1 < this.log.length ? this.log[i + 1].clock : this.end;
    }

    // The entry of the log for tag
    entryOf(tag) {
        let lo = 0, hi = this.log.length;
        while (lo < hi) {
            const mid = (lo + hi) >> 1;
            if (this.log[mid].clock <= tag) lo = mid + 1;
            else hi = mid;
        }
        return lo - 1;
    }

    // The offset of tag, in the entry i, in version target of its file (the
    // last sent by default): -1 if an edit replaced it. A character of a
    // line is at the offset of the line plus its column.
    offsetOf(i, tag, target = Infinity) {
        const e = this.log[i], b = e.offset + (tag - e.clock), file = this.files[e.file];
        return this.edits && file !== undefined ? this.edits.forward(file, e.version, b, target) : b;
    }

    // The offset in the text of the entry i of an offset of the text last
    // sent: that of the first byte from it on that it has
    offsetIn(i, offset) {
        const e = this.log[i], file = this.files[e.file];
        return this.edits && file !== undefined ? this.edits.backward(file, e.version, offset) : offset;
    }

    // The place of tag in a file of the project: { file, line, column } or null
    place(tag, textOf) {
        if (!tag) return null;
        const i = this.entryOf(tag);
        if (i < 0) return null;
        const file = this.files[this.log[i].file];
        const data = file !== undefined && textOf(file);
        if (!data) return null;
        const b = this.offsetOf(i, tag);
        if (b < 0) return null;
        let start = Math.min(b, data.length);
        while (start > 0 && data[start - 1] !== NL && data[start - 1] !== 13) start--;
        let line = 1;
        for (let k = 0; k < start; k++) if (data[k] === NL) line++;
        return { file, line, column: codePoints(data, start, b) };
    }

    // The place of a glyph: of its tag, or of the innermost macro call made
    // in the project (the text made by macros of the distribution)
    placeOfGlyph(g, textOf) {
        let found = this.place(g.tag, textOf);
        for (let c = g.context; !found && c > 0 && c < this.calls.length; c = this.calls[c].parent)
            found = this.place(this.calls[c].tag, textOf);
        return found;
    }

    // The source of the glyph nearest to a point of a page (in bp). With
    // caret, the place of a caret there: after the character of the glyph
    // when the point is on its right half (a glyph of the text itself, not
    // made by a macro)
    sourceAt(glyphs, x, y, textOf, { caret = false } = {}) {
        const order = glyphs.map((g, i) => [boxDistance(g, x, y), i]).sort((a, b) => a[0] - b[0]);
        for (const [, i] of order.slice(0, 64)) {
            const g = glyphs[i], found = this.placeOfGlyph(g, textOf);
            if (!found) continue;
            if (caret && x > (g.x0 + g.x1) / 2 && this.place(g.tag, textOf)) found.column++;
            return found;
        }
        return null;
    }

    // The stretches of the clock that read the bytes from line0, column0 to
    // line1, column1 of file (all of them: a file read twice is there
    // twice): [{ lo, hi, from, to }], [lo, hi) being the stretch and [from,
    // to) the tags of the range in it
    stretches(file, line0, column0, line1, column1, textOf) {
        const data = textOf(file);
        if (!data) return [];
        const p0 = byteAt(data, lineStart(data, line0), column0), p1 = byteAt(data, lineStart(data, line1), column1), out = [];
        const within = new Map(); // version → [p0, p1] in the text of that version
        for (let i = 0; i < this.log.length; i++) {
            const e = this.log[i];
            if (this.files[e.file] !== file) continue;
            const end = this.entryEnd(i);
            // (in the text the entry was read in)
            let q = within.get(e.version);
            if (!q) within.set(e.version, q = [this.offsetIn(i, p0), this.offsetIn(i, p1)]);
            const from = Math.max(e.clock, e.clock + (q[0] - e.offset));
            const to = Math.min(end, e.clock + (q[1] - e.offset));
            if (from < to || (from === to && from >= e.clock && from < end))
                out.push({ lo: e.clock, hi: end, from, to });
        }
        return out;
    }

    // The tag standing for a glyph in the stretch [lo, hi): its own, or
    // that of the innermost macro call in it; null if none
    effective(g, lo, hi) {
        if (g.tag >= lo && g.tag < hi) return g.tag;
        for (let c = g.context; c > 0 && c < this.calls.length; c = this.calls[c].parent) {
            const t = this.calls[c].tag;
            if (t >= lo && t < hi) return t;
        }
        return null;
    }

    // The caret at line, column of file: before the glyph of the character
    // there, or after the glyph before it (the end of a word, of a line).
    // pages: [{ index, glyphs }], the page wanted first. The same text may
    // be there several times (a macro writing its argument twice, its
    // definition used here and there): of the glyphs as near the place, the
    // one nearest hint ({ page, x, y }: where the caret was, or a click),
    // else the first. { page, rects } or null
    //
    // A blank or the end of a line placed nowhere exactly (minted's code:
    // the code typeset is that of minted's file, whose spaces and line
    // ends may have no place in the sources): after the nearest character
    // before it that is placed, else before the next one, over blanks only;
    // at the start of a line, the end of the line before. Not the text the
    // stretch was read with, which may be elsewhere (the end of the
    // paragraph before the listing, the page before a float).
    caret(pages, file, line, column, textOf, hint = null) {
        const found = this.caretAt(pages, file, line, column, textOf, hint);
        if (found?.exact) return found;
        const data = textOf(file);
        if (!data) return found;
        const chars = lineChars(data, line);
        const blank = c => c === undefined || c === ' ' || c === '\t';
        if (blank(chars[column])) {
            for (let k = column - 1; k >= 0; k--) {
                if (blank(chars[k])) continue;
                const behind = this.caretAt(pages, file, line, k, textOf, hint, true);
                if (behind?.exact) return behind;
                break;
            }
            for (let k = column + 1; k < chars.length; k++) {
                if (blank(chars[k])) continue;
                const ahead = this.caretAt(pages, file, line, k, textOf, hint);
                if (ahead?.exact) return ahead;
                break;
            }
        }
        // (\end{minted} after the code: just after it; not an empty line)
        if (line > 1 && chars.length && chars.slice(0, column).every(blank)) {
            const before = lineChars(data, line - 1);
            for (let k = before.length - 1; k >= 0; k--) {
                if (blank(before[k])) continue;
                const behind = this.caretAt(pages, file, line - 1, k, textOf, hint, true);
                if (behind?.exact) return behind;
                break;
            }
        }
        // Else the glyph nearest in the file, if nearer there than the one
        // found in the stretch (the stretch of minted's environment has the
        // text before it, not the code, read later from minted's file);
        // none when none was found (the preamble: no caret)
        if (!found?.g) return found;
        const offset = byteAt(data, lineStart(data, line), column);
        const near = this.nearestInFile(pages, file, offset);
        const at = this.offsetInFile(found.g.tag, file);
        if (near && (at === null || near.distance < Math.abs(at - offset))) {
            const x = near.after ? near.g.x1 : near.g.x0;
            return { page: near.page, rects: [{ x0: x, x1: x, y0: near.g.y0, y1: near.g.y1 }], exact: false };
        }
        return found;
    }

    // The offset in file (the text last sent) of the character of tag, or
    // null (another file, replaced by an edit)
    offsetInFile(tag, file) {
        const i = this.entryOf(tag);
        if (i < 0 || this.files[this.log[i].file] !== file) return null;
        const b = this.offsetOf(i, tag);
        return b < 0 ? null : b;
    }

    // The glyph of file nearest to offset there, on pages: before it
    // rather than after at the same distance (the caret after it).
    // { page, g, after, distance } or null
    nearestInFile(pages, file, offset) {
        let best = null;
        for (const { index, glyphs } of pages)
            for (const g of glyphs) {
                const b = this.offsetInFile(g.tag, file);
                if (b === null) continue;
                const distance = Math.abs(b - offset) * 2 + (b >= offset ? 1 : 0);
                if (!best || distance < best.d)
                    best = { d: distance, page: index, g, after: b < offset, distance: Math.abs(b - offset) };
            }
        return best;
    }

    // The caret at line, column (behind: after the character there)
    caretAt(pages, file, line, column, textOf, hint = null, behind = false) {
        const stretches = this.stretches(file, line, column, line, column, textOf);
        const atCall = this.callCaret(pages, stretches, textOf(file), line, column);
        if (atCall) return atCall;
        let best = null;
        for (const { lo, hi, from: target } of stretches)
            for (const { index, glyphs } of pages)
                for (const g of glyphs) {
                    const t = this.effective(g, lo, hi);
                    if (t === null) continue;
                    // a glyph after the target is worth less than the one
                    // before it at the same distance: the caret follows text
                    const d = Math.abs(t - target) * 2 + (t > target ? 1 : 0);
                    if (best && d > best.d) continue;
                    const away = hint ? hintDistance(hint, index, g) : 0;
                    if (!best || d < best.d || away < best.away)
                        best = { d, away, page: index, g, after: t < target, shift: t - target };
                }
        if (!best) return null;
        // exact: at the glyph of the character, or just after the one
        // before it (d 2: the end of a word), or only spaces between them
        // in the text (TeX makes one space of them, or none at the end of a
        // line)
        // (in characters: the tags count bytes)
        const { g, after } = best, x = after || (behind && best.shift === 0) ? g.x1 : g.x0, data = textOf(file);
        const shift = data ? shiftIn(data, byteAt(data, lineStart(data, line), column), best.shift) : best.shift;
        const exact = shift === 0 || shift === -1 || spacesOnly(data, line, column, shift);
        return { page: best.page, rects: [{ x0: x, x1: x, y0: g.y0, y1: g.y1 }], exact, g };
    }

    // The caret on the name of a macro called there (\testmacro{alpha}):
    // before all that the call made, its arguments too, which the glyphs
    // made by its definition would otherwise come before (they are placed
    // at the call); just after a name with no arguments, after all it
    // made. { page, rects, exact } or null
    callCaret(pages, stretches, data, line, column) {
        if (!data) return null;
        const chars = lineChars(data, line);
        // The control sequence around column, [from, to) in columns: on its
        // backslash, in its name, or just after it
        const letter = c => /\p{L}|@/u.test(c ?? '');
        let from = column;
        while (from > 0 && letter(chars[from - 1])) from--;
        if (chars[from - 1] === '\\') from--;
        else if (chars[column] === '\\') from = column;
        else return null;
        let to = from + 1;
        while (to < chars.length && /\p{L}|@/u.test(chars[to])) to++;
        if (to === from + 1 && to < chars.length) to++; // \, \\ ...
        if (column > to) return null;
        // just after the name: arguments follow, or the caret goes after
        const after = column === to && !/[{[]/.test(chars[to] ?? '');
        // The end of its arguments on the line ({...} and [...] after it)
        let args = to;
        for (;;) {
            let k = args;
            while (chars[k] === ' ') k++;
            const close = { '{': '}', '[': ']' }[chars[k]];
            if (!close) break;
            let depth = 0, j = k;
            for (; j < chars.length; j++) {
                if (chars[j] === '\\') j++;
                else if (chars[j] === chars[k]) depth++;
                else if (chars[j] === close && --depth === 0) break;
            }
            if (j >= chars.length) break;
            args = j + 1;
        }
        for (const { lo, hi, from: target } of stretches) {
            // (tags count bytes)
            const call = target - utf8Length(chars.slice(from, column).join(''));
            if (call < lo || call >= hi) continue;
            for (const { index, glyphs } of pages) {
                let first = null, last = null;
                for (const g of glyphs) {
                    // (the text before the call is not made by it, though
                    // TeX may have it with the call: the characters before
                    // a command become glyphs when the command is read)
                    if (g.tag >= lo && g.tag < call) continue;
                    let made = false;
                    for (let c = g.context; !made && c > 0 && c < this.calls.length; c = this.calls[c].parent)
                        made = this.calls[c].tag === call;
                    if (!made) continue;
                    first ??= g;
                    last = g;
                }
                if (!first && after) continue;
                // No glyph has the call (LuaTeX: only the macros of the
                // distribution have their calls): the first glyph of its
                // arguments, if it shows them
                if (!first)
                    for (const g of glyphs)
                        if (g.tag >= call && g.tag < call + utf8Length(chars.slice(from, args).join('')) && g.tag < hi
                            && (!first || g.tag < first.tag)) first = g;
                if (!first) continue;
                const g = after ? last : first, x = after ? g.x1 : g.x0;
                return { page: index, rects: [{ x0: x, x1: x, y0: g.y0, y1: g.y1 }], exact: true };
            }
        }
        return null;
    }

    // The pages showing lines line0 to line1 of file: those with a tag of
    // them, or a macro call made in them
    pagesOf(pages, file, line0, line1, textOf) {
        const iv = this.stretches(file, line0, 0, line1 + 1, 0, textOf);
        if (!iv.length) return [];
        const hit = (lo, hi) => iv.some(s => lo < s.to && s.from < hi);
        const out = [];
        pages.forEach((page, index) => {
            const { runs, contexts } = page.tags ?? { runs: [], contexts: [] };
            let found = false;
            for (let i = 0; !found && i < runs.length; i += 2) found = hit(runs[i], runs[i + 1]);
            for (const c0 of contexts) {
                for (let c = c0; !found && c > 0 && c < this.calls.length; c = this.calls[c].parent)
                    found = hit(this.calls[c].tag, this.calls[c].tag + 1);
                if (found) break;
            }
            if (found) out.push(index);
        });
        return out;
    }

    // The rectangles of the glyphs from line0, column0 to line1, column1 of
    // file on a page, consecutive ones on a line merged
    rangeRects(glyphs, file, line0, column0, line1, column1, textOf) {
        const iv = this.stretches(file, line0, column0, line1, column1, textOf);
        const rects = [];
        if (!iv.length) return rects;
        const inRange = t => iv.some(s => t >= s.from && t < s.to);
        let open = false, baseline = 0;
        for (const g of glyphs) {
            let selected = inRange(g.tag);
            for (let c = g.context; !selected && c > 0 && c < this.calls.length; c = this.calls[c].parent)
                selected = inRange(this.calls[c].tag);
            if (!selected) { open = false; continue; }
            const last = rects.at(-1), h = g.y1 - g.y0;
            if (open && Math.abs(g.baseline - baseline) < 0.1 * h && g.x0 >= last.x0 - 1 && g.x0 <= last.x1 + h) {
                last.x0 = Math.min(last.x0, g.x0); last.x1 = Math.max(last.x1, g.x1);
                last.y0 = Math.min(last.y0, g.y0); last.y1 = Math.max(last.y1, g.y1);
                continue;
            }
            rects.push({ x0: g.x0, x1: g.x1, y0: g.y0, y1: g.y1 });
            open = true;
            baseline = g.baseline;
        }
        return rects;
    }
}
