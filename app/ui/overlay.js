// The overlay of the edits: the text typed shown in the preview at once,
// before the engine has typeset it.
//
// The page of the caret is drawn from its DVI edited: the characters typed
// set (operations set_char) after the glyph of the character before them,
// those deleted removed, the rest of the line moving with them. It lasts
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
// line break), in a TFM font, at characters each set by a glyph of their
// own (not a ligature). Otherwise, nothing is shown before the engine.
//
//   const overlay = new Overlay(preview, viewer, { tags, path, doc });
//   overlay.sent(path, doc)       // a version of a file sent to the engine
//   overlay.seed(path, doc)       // the text of a file before its first edit
//   overlay.drawn(index, page)    // a page of the output drawn (its layout)
//   overlay.update()              // after an edit, or a page drawn
//   overlay.clear()

import { unitInBp } from '../renderer/xdv.js';

const SET1 = 128, RIGHT4 = 146;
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
            glyphs.push({ ...g, off });
        }
        this.records.set(index, { bytes: source.bytes, doc: source.doc, glyphs, path });
    }

    clear() {
        this.preview.setOverride(null);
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
        if ([...ins].some(c => c.charCodeAt(0) > 126)) return null;

        const glyphs = rec.glyphs, at = off => glyphs.findIndex(g => g.off === off);
        // The glyphs of the characters deleted: one each (but the spaces)
        const removed = [];
        for (let o = ba; o < bb; o++) {
            const c = base.bytes[o];
            if (c === 32) continue;
            const i = at(o);
            if (i < 0 || glyphs[i].dvi.code !== c) return null;
            removed.push(i);
        }
        // The text typed goes after the glyph of the character before, or
        // before that of the character after (at the start of a word)
        const p = ba > 0 && !isSpace(String.fromCharCode(base.bytes[ba - 1])) ? at(ba - 1) : -1;
        const n = at(bb);
        let anchor, pos;
        if (p >= 0 && glyphs[p].dvi.code === base.bytes[ba - 1]) { anchor = glyphs[p]; pos = anchor.dvi.end; }
        else if (n >= 0) { anchor = glyphs[n]; pos = anchor.dvi.pos; }
        else return null;
        const font = anchor.dvi.font, metrics = font && this.viewer.fonts.metrics(font);
        if (!metrics || font.opentype) return null;
        const s = unitInBp(rec.doc);

        // The operations typed: characters, and spaces as moves
        const ops = [];
        const space = Math.round(metrics.space?.(font.scale) || 0.3 * font.scale);
        for (const c of ins) {
            const code = c.charCodeAt(0);
            if (c === ' ') ops.push(RIGHT4, ...s32(space));
            else if (metrics.width(code, font.scale) > 0) ops.push(...(code < SET1 ? [code] : [SET1, code]));
            else return null;
        }
        // The spaces deleted: the glue between the glyphs around them
        let gap = 0;
        for (let o = ba; o < bb; o++) {
            if (base.bytes[o] !== 32) continue;
            const u = at(o - 1), v = at(o + 1);
            // (on a line: not a line break)
            if (u < 0 || v < 0 || v !== u + 1 || Math.abs(glyphs[v].baseline - glyphs[u].baseline) > 0.5) return null;
            gap += (glyphs[v].x0 - glyphs[u].x1) / s;
        }
        if (gap) ops.push(RIGHT4, ...s32(-Math.round(gap)));

        // The page with the edits (from its end: the offsets stay valid)
        const page = rec.doc.pages[index];
        if (!page || pos < page.start || pos > page.end) return null;
        const cuts = removed.map(i => [glyphs[i].dvi.pos, glyphs[i].dvi.end, []]);
        cuts.push([pos, pos, ops]);
        // (a removal before an insertion at the same offset: it is not removed)
        cuts.sort((x, y) => y[0] - x[0] || (y[1] - y[0]) - (x[1] - x[0]));
        let out = Array.from(rec.bytes.subarray(page.start, page.end));
        for (const [from, to, add] of cuts) out.splice(from - page.start, to - from, ...add);
        const pageBytes = Uint8Array.from(out);
        const bytes = new Uint8Array(page.start + pageBytes.length);
        bytes.set(rec.bytes.subarray(0, page.start));
        bytes.set(pageBytes, page.start);
        const doc = { ...rec.doc, pages: rec.doc.pages.slice(0, index + 1) };
        doc.pages[index] = { ...page, end: page.start + pageBytes.length };

        // The caret: after the last character typed, else before the
        // glyph after the edit (offsets in the page edited)
        const moved = old => old + cuts.reduce((d, [from, to, add]) => to <= old ? d + add.length - (to - from) : d, 0);
        let lastSet = -1;
        for (let j = 0; j < ops.length; j += ops[j] === RIGHT4 ? 5 : ops[j] === SET1 ? 2 : 1)
            if (ops[j] !== RIGHT4) lastSet = j;
        const opsStart = moved(pos) - ops.length;
        let caret;
        if (ins && !isSpace(ins.at(-1)) && lastSet >= 0) caret = { pos: opsStart + lastSet, after: true };
        else if (n >= 0) caret = { pos: moved(glyphs[n].dvi.pos), after: false };
        else caret = { pos: moved(anchor.dvi.pos), after: true };

        return {
            index, bytes, doc, pageBytes,
            base: rec.bytes.subarray(page.start, page.end),
            onDrawn: layout => {
                const g = layout.tagged?.find(t => t.dvi?.pos === caret.pos);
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
        if (g.off < 0 || g.off < ba - WINDOW || g.off >= bb + WINDOW || !checkable(g.dvi.code)) continue;
        if (g.off >= ba && g.off < bb) continue;
        checked++;
        if (bytes[g.off] === g.dvi.code) same++;
    }
    return checked >= 8 ? same / checked : 0;
}

function s32(v) {
    return [(v >>> 24) & 255, (v >>> 16) & 255, (v >>> 8) & 255, v & 255];
}
