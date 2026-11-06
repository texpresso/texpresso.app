// The overlay of the edits: the text typed shown in the preview at once,
// before the engine has typeset it.
//
// The page of the caret is drawn from its DVI edited: the characters typed
// set after the glyph of the character before them, those deleted removed,
// the rest of the line moving with them. In TFM fonts, and the OpenType
// fonts of LuaTeX, a character is an operation set_char (its code, or its
// glyph); in the native fonts of XeTeX, a word is an operation of glyphs,
// rewritten with the glyphs of the characters (from the cmap of the font)
// and the positions after them moved. It lasts
// until the engine has the page with the edits: each version of the page
// that the output gets (the engine lags behind the typing) is edited again,
// with the edits it does not have yet.
//
// A page is edited when it was drawn with the tags of its glyphs (ui/tags.js,
// renderer/xdv.js): their places in the text the engine read. That text is
// one of the versions sent to the engine, the newest whose characters are
// those of the glyphs around the edit. The edit is then the difference of
// that version and the text of the editor, if it is simple: on one line,
// plain text (no command, group, math shift or comment character, no
// line break), at characters each set by a glyph of their own (not a
// ligature), in a font whose glyphs the characters typed have. Otherwise,
// nothing is shown before the engine.
//
//   const overlay = new Overlay(preview, viewer, { tags, path, doc });
//   overlay.sent(path, doc)       // a version of a file sent to the engine
//   overlay.seed(path, doc)       // the text of a file before its first edit
//   overlay.drawn(index, page)    // a page of the output drawn (its layout)
//   overlay.update()              // after an edit, or a page drawn
//   overlay.clear()

import { unitInBp } from '../renderer/xdv.js';

const SET1 = 128, RIGHT4 = 146, XDV_GLYPHS = 253, XDV_TEXT_GLYPHS = 254;
const HISTORY = 16;     // the versions of a text kept
const WINDOW = 400;     // bytes around an edit whose glyphs are checked
const MAX_EDIT = 80;    // characters
const MIN_AGREEMENT = 0.85;
const encoder = new TextEncoder();
// Characters with a meaning for TeX, and line breaks: no overlay
const SPECIAL = /[\\{}$%&#^_~\n\r\t]/;
const isSpace = c => c === ' ';
const checkable = code => (code >= 48 && code <= 57) || (code >= 65 && code <= 90) || (code >= 97 && code <= 122);

export class Overlay {
    // tags(): the tags (ui/tags.js) or null; path(): the file in the editor;
    // doc(): its text (a CodeMirror Text)
    constructor(preview, viewer, { tags, path, doc }) {
        this.preview = preview;
        this.viewer = viewer;
        this.tags = tags;
        this.path = path;
        this.doc = doc;
        this.history = new Map();   // path → [Text], oldest first
        this.records = new Map();   // page index → { bytes, doc, glyphs, path }
        this.texts = new WeakMap(); // Text → { string, bytes }
        this.fonts = new Map();     // font definition → its info (see font)
    }

    sent(path, doc) {
        const list = this.history.get(path) ?? [];
        if (list.at(-1) === doc) return;
        list.push(doc);
        if (list.length > HISTORY) list.shift();
        this.history.set(path, list);
    }

    // The text of a file before its first edit (what the engine read, if
    // no version was sent)
    seed(path, doc) {
        if (!this.history.get(path)?.length) this.sent(path, doc);
    }

    // The page index of the output drawn: its glyphs, with their places in
    // the file of the editor (byte offsets in the text the engine read)
    drawn(index, page, source = { bytes: this.viewer.bytes, doc: this.viewer.doc }) {
        const tags = this.tags(), path = this.path();
        if (!tags || tags.empty || !path) { this.records.delete(index); return; }
        const glyphs = [];
        for (const g of page.tagged ?? []) {
            if (!g.dvi) continue;
            const i = tags.entryOf(g.tag);
            const e = i >= 0 ? tags.log[i] : null;
            const off = e && tags.files[e.file] === path && g.tag < tags.entryEnd(i) ? e.offset + (g.tag - e.clock) : -1;
            const font = this.font(g.dvi.font);
            glyphs.push({ ...g, off, ch: font ? font.char(g.dvi.code) : -1 });
        }
        this.records.set(index, { bytes: source.bytes, doc: source.doc, glyphs, path });
    }

    clear() {
        this.preview.setOverride(null);
    }

    // What the overlay needs of a font: { code(codePoint) → the code of its
    // glyph or 0, char(code) → its code point or -1, advance(code), space }
    // in DVI units; null if not known (a native font not loaded yet)
    font(def) {
        if (!def) return null;
        let info = this.fonts.get(def);
        if (info) return info;
        const fonts = this.viewer.fonts;
        if (def.kind === 'tfm' && !def.opentype) {
            const m = fonts.metrics(def);
            if (!m) return null;
            const width = c => c < 256 ? m.width(c, def.scale) : 0;
            info = { code: c => c >= 32 && c < 127 && width(c) > 0 ? c : 0, char: c => c, advance: width,
                     space: m.space?.(def.scale) || 0.3 * def.scale };
        } else {
            const cmap = fonts.cmap(def.name);
            if (!cmap) return null;
            const size = (def.opentype ? def.scale : def.size) * (def.extend ?? 65536) / 65536 / cmap.unitsPerEm;
            const advance = id => cmap.advance(id) * size;
            info = { code: c => cmap.glyph(c), char: cmap.char, advance,
                     space: advance(cmap.glyph(32)) || 0.25 * size * cmap.unitsPerEm };
        }
        this.fonts.set(def, info);
        return info;
    }

    update() {
        const override = this.make();
        if (override) this.preview.setOverride(override);
        else this.clear();
    }

    text(doc) {
        let t = this.texts.get(doc);
        if (!t) {
            const string = doc.toString();
            t = { string, bytes: encoder.encode(string) };
            t.ascii = t.bytes.length === string.length;
            this.texts.set(doc, t);
        }
        return t;
    }

    byteOffset(t, index) {
        return t.ascii ? index : encoder.encode(t.string.slice(0, index)).length;
    }

    // The override of the page of the caret, or null
    make(only = null) {
        const path = this.path(), now = this.doc();
        if (!path || !now) return null;
        const versions = [now, ...(this.history.get(path) ?? []).slice().reverse()];
        const mark = this.preview.markIndex ?? this.preview.current;
        const pages = only !== null ? [only] : [mark, mark - 1, mark + 1];
        const target = this.text(now);
        for (const index of pages) {
            const rec = this.records.get(index);
            if (!rec || rec.path !== path) continue;
            // the version of the page: the one whose characters are most
            // those of its glyphs around the edit (newest first)
            let best = null;
            for (const doc of versions) {
                const base = this.text(doc);
                const edit = diff(base.string, target.string);
                const ba = this.byteOffset(base, edit.a), bb = ba + encoder.encode(edit.del).length;
                const score = agreement(rec.glyphs, base.bytes, ba, bb);
                if (score >= MIN_AGREEMENT && (!best || score > best.score)) best = { doc, base, edit, ba, bb, score };
            }
            if (!best) continue;
            // The page has the text of the editor
            if (best.doc === now || (!best.edit.del && !best.edit.ins)) return null;
            return this.edit(index, rec, best.base, best.edit, best.ba, best.bb);
        }
        return null;
    }

    // The page rec edited: its DVI with edit (base: the text it was made of)
    edit(index, rec, base, { a, del, ins }, ba, bb) {
        if (del.length > MAX_EDIT || ins.length > MAX_EDIT || SPECIAL.test(del) || SPECIAL.test(ins)) return null;
        // not in the name of a command
        let k = a;
        while (k > 0 && /[A-Za-z@]/.test(base.string[k - 1])) k--;
        if (base.string[k - 1] === '\\') return null;

        const glyphs = rec.glyphs, at = off => glyphs.findIndex(g => g.off === off);
        // The glyphs of the characters deleted: one each (but the spaces)
        const removed = [], spaces = [];
        let o = ba;
        for (const ch of del) {
            const c = ch.codePointAt(0);
            if (c === 32) spaces.push(o);
            else {
                const i = at(o);
                if (i < 0 || glyphs[i].ch !== c) return null;
                removed.push(i);
            }
            o += utf8Length(c);
        }
        // The text typed goes after the glyph of the character before, or
        // before that of the character after (at the start of a word)
        const before = a > 0 ? base.string.codePointAt(a - (/[\udc00-\udfff]/.test(base.string[a - 1]) ? 2 : 1)) : 32;
        const p = before !== 32 ? at(ba - utf8Length(before)) : -1;
        const n = at(bb);
        let anchor, after;
        if (p >= 0 && glyphs[p].ch === before) { anchor = p; after = true; }
        else if (n >= 0) { anchor = n; after = false; }
        else return null;
        const A = glyphs[anchor], font = this.font(A.dvi.font);
        if (!font) return null;
        const word = !!A.dvi.word;
        // the glyphs removed are of the same kind (sets, or words)
        if (removed.some(i => !!glyphs[i].dvi.word !== word)) return null;

        // The characters typed: their glyphs, and spaces
        const typed = [];
        for (const c of ins) {
            const cp = c.codePointAt(0);
            if (cp === 32) { typed.push({ space: Math.round(font.space) }); continue; }
            const code = font.code(cp);
            if (!code) return null;
            typed.push({ code, advance: Math.round(font.advance(code)) });
        }
        // The spaces deleted: the glue between the glyphs around them
        const s = unitInBp(rec.doc);
        let gap = 0;
        for (const o of spaces) {
            const u = at(o - 1), v = at(o + 1);
            // (on a line: not a line break)
            if (u < 0 || v < 0 || v !== u + 1 || Math.abs(glyphs[v].baseline - glyphs[u].baseline) > 0.5) return null;
            gap += (glyphs[v].x0 - glyphs[u].x1) / s;
        }

        // The cuts of the page: [from, to, bytes], from its end
        const page = rec.doc.pages[index];
        if (!page) return null;
        const cuts = [];
        const right = v => [RIGHT4, ...s32(v)];
        let caret;
        if (!word) {
            // sets: typed after (or before) the anchor, deleted removed
            const ops = [];
            let last = -1;
            for (const t of typed) {
                if (t.space) { ops.push(...right(t.space)); continue; }
                last = ops.length;
                ops.push(...setChar(t.code));
            }
            if (gap) ops.push(...right(-Math.round(gap)));
            const pos = after ? A.dvi.end : A.dvi.pos;
            for (const i of removed) cuts.push([glyphs[i].dvi.pos, glyphs[i].dvi.end, []]);
            cuts.push([pos, pos, ops]);
            sortCuts(cuts);
            const start = moved(cuts, pos) - ops.length;
            if (last >= 0 && !isSpace(ins.at(-1))) caret = { pos: start + last, index: 0, after: true };
            else if (n >= 0) caret = { pos: moved(cuts, glyphs[n].dvi.pos), index: glyphs[n].dvi.index ?? 0, after: false };
            else caret = { pos: moved(cuts, A.dvi.pos), index: 0, after: true };
        } else {
            // words: each one rewritten, without its glyphs deleted, with
            // the glyphs typed at the anchor
            const words = new Map(); // pos → { removed: Set, insert: { k, typed } }
            const wordOf = g => {
                if (!words.has(g.dvi.pos)) words.set(g.dvi.pos, { pos: g.dvi.pos, end: g.dvi.end, removed: new Set(), insert: null });
                return words.get(g.dvi.pos);
            };
            for (const i of removed) wordOf(glyphs[i]).removed.add(glyphs[i].dvi.index);
            wordOf(A).insert = { k: A.dvi.index + (after ? 1 : 0), typed };
            let caretIndex = null;
            for (const w of words.values()) {
                const op = readGlyphs(rec.bytes, w.pos);
                if (!op || op.end !== w.end) return null;
                const out = { dx: [], dy: [], ids: [] };
                let shift = 0;
                const insert = j => {
                    if (w.insert?.k !== j) return;
                    const x = j < op.ids.length ? op.dx[j] : op.width, y = op.dy[Math.min(j, op.ids.length - 1)] ?? 0;
                    for (const t of w.insert.typed) {
                        if (t.space) { shift += t.space; continue; }
                        out.dx.push(x + shift); out.dy.push(y); out.ids.push(t.code);
                        shift += t.advance;
                        caretIndex = out.ids.length - 1;
                    }
                    if (isSpace(ins.at(-1)) || caretIndex === null) caretIndex = -(out.ids.length + 1);
                };
                for (let j = 0; j < op.ids.length; j++) {
                    insert(j);
                    if (w.removed.has(j)) shift -= (j + 1 < op.ids.length ? op.dx[j + 1] : op.width) - op.dx[j];
                    else { out.dx.push(op.dx[j] + shift); out.dy.push(op.dy[j]); out.ids.push(op.ids[j]); }
                }
                insert(op.ids.length);
                w.bytes = writeGlyphs(op.width + shift, out);
                w.count = out.ids.length;
                cuts.push([w.pos, w.end, w.bytes]);
            }
            // the spaces deleted: before the word after them
            if (gap) {
                const v = at(spaces.at(-1) + 1);
                cuts.push([glyphs[v].dvi.pos, glyphs[v].dvi.pos, right(-Math.round(gap))]);
            }
            sortCuts(cuts);
            const w = words.get(A.dvi.pos), pos = moved(cuts, A.dvi.pos);
            // after the last glyph typed, else before the glyph at the
            // place typed (-(k + 1)), or after the last one of the word
            if (caretIndex >= 0) caret = { pos, index: caretIndex, after: true };
            else if (-caretIndex - 1 < w.count) caret = { pos, index: -caretIndex - 1, after: false };
            else caret = { pos, index: w.count - 1, after: true };
        }

        let out = Array.from(rec.bytes.subarray(page.start, page.end));
        for (const [from, to, add] of cuts) {
            if (from < page.start || to > page.end) return null;
            out.splice(from - page.start, to - from, ...add);
        }
        const pageBytes = Uint8Array.from(out);
        const bytes = new Uint8Array(page.start + pageBytes.length);
        bytes.set(rec.bytes.subarray(0, page.start));
        bytes.set(pageBytes, page.start);
        const doc = { ...rec.doc, pages: rec.doc.pages.slice(0, index + 1) };
        doc.pages[index] = { ...page, end: page.start + pageBytes.length };

        return {
            index, bytes, doc, pageBytes,
            base: rec.bytes.subarray(page.start, page.end),
            onDrawn: layout => {
                const g = layout.tagged?.find(t => t.dvi?.pos === caret.pos && (t.dvi.index ?? 0) === caret.index);
                if (!g) return;
                const x = caret.after ? g.x1 : g.x0;
                this.preview.mark(index, [{ x0: x, x1: x, y0: g.y0, y1: g.y1 }], { kind: 'caret' });
            },
            rebase: (i, layout, source) => {
                this.drawn(i, layout, source);
                return this.make(i);
            },
        };
    }
}

// Cuts [from, to, bytes] in the order to apply them: from the end, a
// removal before an insertion at the same offset (it is not removed)
function sortCuts(cuts) {
    cuts.sort((x, y) => y[0] - x[0] || (y[1] - y[0]) - (x[1] - x[0]));
}

// The offset after the cuts of a byte not cut at old
function moved(cuts, old) {
    return old + cuts.reduce((d, [from, to, add]) => to <= old ? d + add.length - (to - from) : d, 0);
}

function setChar(code) {
    if (code < SET1) return [code];
    if (code < 256) return [SET1, code];
    return [SET1 + 1, code >> 8, code & 255];
}

// An operation of glyphs at pos: { width, dx, dy, ids, end }
function readGlyphs(b, pos) {
    let r = pos;
    const u16 = () => { const v = b[r] << 8 | b[r + 1]; r += 2; return v; };
    const i32 = () => { const v = b[r] << 24 | b[r + 1] << 16 | b[r + 2] << 8 | b[r + 3]; r += 4; return v; };
    const op = b[r++];
    if (op === XDV_TEXT_GLYPHS) r += 2 * u16();
    else if (op !== XDV_GLYPHS) return null;
    const width = i32(), n = u16(), dx = [], dy = [], ids = [];
    for (let i = 0; i < n; i++) { dx.push(i32()); dy.push(i32()); }
    for (let i = 0; i < n; i++) ids.push(u16());
    return { width, dx, dy, ids, end: r };
}

function writeGlyphs(width, { dx, dy, ids }) {
    const out = [XDV_GLYPHS, ...s32(width), ids.length >> 8, ids.length & 255];
    for (let i = 0; i < ids.length; i++) out.push(...s32(dx[i]), ...s32(dy[i]));
    for (const id of ids) out.push(id >> 8, id & 255);
    return out;
}

function utf8Length(c) {
    return c < 0x80 ? 1 : c < 0x800 ? 2 : c < 0x10000 ? 3 : 4;
}

// The difference of two strings: a, the start of the change, del the text
// replaced in a, ins the text in b
function diff(a, b) {
    let start = 0;
    const max = Math.min(a.length, b.length);
    while (start < max && a.charCodeAt(start) === b.charCodeAt(start)) start++;
    let end = 0;
    while (end < max - start && a.charCodeAt(a.length - 1 - end) === b.charCodeAt(b.length - 1 - end)) end++;
    return { a: start, del: a.slice(start, a.length - end), ins: b.slice(start, b.length - end) };
}

// How much the glyphs of the page around the change [ba, bb) of text are
// its characters (letters and digits): the fraction of them, 0 if too few.
// Not all are (in math, the tags are those of the characters around)
function agreement(glyphs, bytes, ba, bb) {
    let checked = 0, same = 0;
    for (const g of glyphs) {
        if (g.off < 0 || g.off < ba - WINDOW || g.off >= bb + WINDOW || !checkable(g.ch)) continue;
        if (g.off >= ba && g.off < bb) continue;
        checked++;
        if (bytes[g.off] === g.ch) same++;
    }
    return checked >= 8 ? same / checked : 0;
}

function s32(v) {
    return [(v >>> 24) & 255, (v >>> 16) & 255, (v >>> 8) & 255, v & 255];
}
