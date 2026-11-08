// The overlay of the edits: the text typed shown in the preview at once,
// before the engine has typeset it.
//
// Each page of the output is made of a version of the texts: those sent to
// the engine are numbered (textVersion, index.html), and the engine says
// which it has with its output (rmain.c: post_output). The page of the caret
// is drawn with the edits made in the editor since its version (the change
// log of the editor, composed): its DVI edited, word by word. Each version
// of the page that the output gets (the engine lags behind the typing, and
// holds edits in bursts) is edited again with the changes since its own
// version, until it has the text of the editor.
//
// A changed place is widened to the words around it; their glyphs are
// replaced by the characters of the words in the editor (without ligatures
// or kerns, for the moment the engine takes), and a move keeps the rest of
// the line after them where the new words end. In TFM fonts, and the
// OpenType fonts of LuaTeX, a character is an operation set_char (its code,
// or its glyph); in the native fonts of XeTeX, the words are an operation of
// glyphs. The glyphs of characters come from the cmap of the font.
//
// The words are found by the tags of the glyphs (ui/tags.js,
// renderer/xdv.js): their places in the text of the version. Words with a
// command, a group, math or a comment, on two lines, or whose characters
// the font does not have are not shown before the engine: nor are the other
// edits of the page, then.
//
//   const overlay = new Overlay(preview, viewer, { tags, path, doc, head, versionOf, enabled });
//   overlay.edited(path, changes, before, after)  // an edit of the editor
//   overlay.sent(path, doc, version)  // a version of a file sent to the engine
//   overlay.drawn(index, page)        // a page of the output drawn (its layout)
//   overlay.update()                  // after an edit, or a page drawn
//   overlay.moveCaret()               // the caret, if the overlay is shown

import { unitInBp } from '../renderer/xdv.js';

const SET1 = 128, RIGHT4 = 146, XDV_GLYPHS = 253, XDV_TEXT_GLYPHS = 254;
const VERSIONS = 32;    // the versions of a text kept
const MAX_WORDS = 400;  // characters of the words of an edit
const MIN_AGREEMENT = 0.85;
const encoder = new TextEncoder();
// Characters with a meaning for TeX: not in the words edited
const SPECIAL = /[\\{}$%&#^_~\n\r\t]/;
const wordChar = c => c !== undefined && c !== ' ' && !SPECIAL.test(c);
// The environments whose spaces TeX keeps (when the page does not tell)
const VERBATIM = /\\(begin|end)\{(verbatim\*?|Verbatim\*?|BVerbatim|LVerbatim|lstlisting|minted|alltt)\}/g;
const LOOKBACK = 20000; // characters of the text searched for them
const MAX_LINES = 12;   // lines of the page searched for spaces kept or not
const checkable = code => (code >= 48 && code <= 57) || (code >= 65 && code <= 90) || (code >= 97 && code <= 122);

export class Overlay {
    // tags(): the tags (ui/tags.js) or null; path(): the file in the editor;
    // doc(), head(): its text (a CodeMirror Text) and the place of the
    // caret; versionOf(bytes): the version of the texts of an output;
    // enabled(): whether to show the edits (the settings)
    constructor(preview, viewer, { tags, path, doc, head, versionOf, enabled = () => true }) {
        Object.assign(this, { preview, viewer, tags, path, doc, head, versionOf, enabled });
        // path → { versions: [{ version, doc }], first: doc, log: [{ changes, doc }] }:
        // the versions sent, and the edits since the text first (each one
        // changes the text before it into its doc)
        this.files = new Map();
        this.records = new Map();   // page index → { bytes, doc, glyphs, path, version }
        this.texts = new WeakMap(); // Text → { string, bytes, ascii }
        this.fonts = new Map();     // font definition → its info (see font)
        this.shown = null;          // { override, layout }: the override shown, as drawn
    }

    file(path, doc) {
        let f = this.files.get(path);
        if (!f) this.files.set(path, f = { versions: [], first: doc, log: [] });
        return f;
    }

    edited(path, changes, before, after) {
        const f = this.file(path, before);
        if (!f.log.length) f.first = before;
        f.log.push({ changes, doc: after });
    }

    sent(path, doc, version) {
        const f = this.file(path, doc);
        f.versions.push({ version, doc });
        if (f.versions.length > VERSIONS) f.versions.shift();
        // the edits before the oldest version kept are no longer needed
        const oldest = f.versions[0].doc, k = f.log.findIndex(e => e.doc === oldest);
        if (k >= 0) {
            f.first = oldest;
            f.log.splice(0, k + 1);
        }
    }

    // The text of path in a version (the last one sent before), or null
    docAt(path, version) {
        return this.files.get(path)?.versions.findLast(v => v.version <= version)?.doc ?? null;
    }

    // The changes of the editor from doc to its text now, or null
    changesSince(path, doc) {
        const f = this.files.get(path);
        if (!f) return null;
        const k = doc === f.first ? 0 : f.log.findIndex(e => e.doc === doc) + 1;
        if (k === 0 && doc !== f.first) return null;
        let changes = null;
        for (const e of f.log.slice(k)) changes = changes ? changes.compose(e.changes) : e.changes;
        return changes;
    }

    // The page index of the output drawn: its glyphs, with their places in
    // the file of the editor (byte offsets in the text of its version)
    drawn(index, page, source = { bytes: this.viewer.bytes, doc: this.viewer.doc }) {
        const tags = this.tags(), path = this.path(), version = this.versionOf(source.bytes);
        if (!tags || tags.empty || !path || version === undefined) { this.records.delete(index); return; }
        const glyphs = [];
        for (const g of page.tagged ?? []) {
            if (!g.dvi) continue;
            const i = tags.entryOf(g.tag);
            const e = i >= 0 ? tags.log[i] : null;
            const off = e && tags.files[e.file] === path && g.tag < tags.entryEnd(i) ? tags.offsetOf(i, g.tag, version) : -1;
            const font = this.font(g.dvi.font);
            glyphs.push({ ...g, n: glyphs.length, off, ch: font ? font.char(g.dvi.code) : -1 });
        }
        this.records.set(index, { bytes: source.bytes, doc: source.doc, glyphs, path, version });
    }

    update() {
        const override = this.make();
        this.shown = override ? { override, layout: null } : null;
        this.preview.setOverride(override);
    }

    // The caret placed in the overlay shown (true), or none is shown
    moveCaret() {
        const shown = this.shown;
        if (!shown || this.preview.override !== shown.override) return false;
        if (shown.layout) shown.override.placeCaret(shown.layout);
        return true;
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

    // The override of the page of the caret (or of page only), or null
    make(only = null) {
        const path = this.path(), now = this.doc();
        if (!path || !now || !this.enabled()) return null;
        const mark = this.preview.markIndex ?? this.preview.current;
        const pages = only !== null ? [only] : [mark, mark - 1, mark + 1];
        for (const index of pages) {
            const rec = this.records.get(index);
            if (!rec || rec.path !== path) continue;
            const base = this.docAt(path, rec.version);
            if (!base) continue;
            if (base === now) return null;
            const changes = this.changesSince(path, base);
            if (!changes || changes.length !== base.length) continue;
            // (the version is that of the page)
            if (agreement(rec.glyphs, this.text(base).bytes) < MIN_AGREEMENT) continue;
            const edit = this.edit(index, rec, base, changes, now);
            if (edit !== undefined) return edit;
        }
        return null;
    }

    // Whether TeX keeps the spaces of the text at the line of glyph g0
    // (verbatim, listings) rather than making one of each run, from the
    // nearest lines of the page with glyphs of its font two spaces or more
    // apart in the text (base, of the page rec): kept, they are as far
    // apart as their columns. Else from the environment at offset at.
    literalSpaces(rec, base, g0, at) {
        const lines = new Map();
        for (const g of rec.glyphs) {
            if (g.off < 0 || g.dvi.font !== g0.dvi.font) continue;
            const key = Math.round(g.baseline * 2);
            if (!lines.has(key)) lines.set(key, []);
            lines.get(key).push(g);
        }
        const order = [...lines.keys()].sort((a, b) => Math.abs(a - g0.baseline * 2) - Math.abs(b - g0.baseline * 2));
        const bytes = base.bytes;
        for (const key of order.slice(0, MAX_LINES)) {
            const glyphs = lines.get(key).sort((u, v) => u.x0 - v.x0);
            let kept = 0, made = 0;
            for (let i = 0; i + 1 < glyphs.length; i++) {
                const u = glyphs[i], v = glyphs[i + 1], k = v.off - u.off;
                if (k < 3) continue;
                let spaces = true;
                for (let b = u.off + 1; b < v.off && spaces; b++) spaces = bytes[b] === 32;
                if (!spaces) continue;
                const w = u.x1 - u.x0;
                if (Math.abs(v.x0 - u.x0 - k * w) < 0.15 * w) kept++;
                else made++;
            }
            if (kept || made) return kept > 0 && made === 0;
        }
        const text = base.string.slice(Math.max(0, at - LOOKBACK), at);
        let inside = false;
        for (const m of text.matchAll(VERBATIM)) inside = m[1] === 'begin';
        return inside;
    }

    // The page rec (of the text base) with changes (to the text now): the
    // override, null if it cannot be shown, undefined if they are not on it
    edit(index, rec, baseDoc, changes, now) {
        const base = this.text(baseDoc), str = base.string;
        const offs = rec.glyphs.filter(g => g.off >= 0).map(g => g.off);
        if (!offs.length) return undefined;
        const lo = Math.min(...offs), hi = Math.max(...offs);

        // The places changed, widened to their words, merged
        const places = [];
        changes.iterChangedRanges((fromA, toA) => {
            let a = fromA, b = toA;
            while (a > 0 && wordChar(str[a - 1])) a--;
            while (b < str.length && wordChar(str[b])) b++;
            // no word there (typed after a space): the word before too
            if (!/[^ ]/.test(str.slice(a, b))) {
                while (a > 0 && str[a - 1] === ' ') a--;
                while (a > 0 && wordChar(str[a - 1])) a--;
            }
            const last = places.at(-1);
            if (last && a <= last.b) last.b = Math.max(last.b, b);
            else places.push({ a, b });
        });
        const s = unitInBp(rec.doc), cuts = [], edited = [];
        for (const p of places) {
            p.ba = this.byteOffset(base, p.a);
            p.bb = this.byteOffset(base, p.b);
            if (p.bb <= lo || p.ba > hi) continue;   // another page
            p.na = changes.mapPos(p.a, -1);
            p.nb = changes.mapPos(p.b, 1);
            const old = str.slice(p.a, p.b), text = now.sliceString(p.na, p.nb);
            if (old.length > MAX_WORDS || text.length > MAX_WORDS || SPECIAL.test(old) || SPECIAL.test(text)) return null;
            if (str[p.a - 1] === '\\') return null;
            // its glyphs: consecutive, on a line, from the first character;
            // with the ligatures among and next to them (their tags are
            // not those of their characters)
            const all = rec.glyphs, inPlace = g => g.off >= p.ba && g.off < p.bb;
            const ligature = g => !!g && !inPlace(g) && (g.ch < 33 || g.ch > 126);
            const abut = (u, v) => Math.abs(v.x0 - u.x1) < 0.5 && Math.abs(v.baseline - u.baseline) < 0.5;
            const tagged = all.filter(inPlace);
            if (!tagged.length) return null;
            let first = tagged[0].n, last = tagged.at(-1).n;
            while (ligature(all[first - 1]) && abut(all[first - 1], all[first])) first--;
            while (ligature(all[last + 1]) && abut(all[last], all[last + 1])) last++;
            const G = all.slice(first, last + 1);
            if (G[0].off !== p.ba && !ligature(G[0])) return null;
            if (G.some(g => !inPlace(g) && !ligature(g) || Math.abs(g.baseline - G[0].baseline) > 0.5)) return null;
            const font = this.font(G[0].dvi.font), word = !!G[0].dvi.word;
            if (!font || G.some(g => g.dvi.font !== G[0].dvi.font || !!g.dvi.word !== word)) return null;
            // the characters: their codes and advances, spaces as advances
            const chars = [];
            for (const c of text) {
                const cp = c.codePointAt(0);
                if (cp === 32) { chars.push({ space: true, advance: Math.round(font.space), units: 1 }); continue; }
                const code = font.code(cp);
                if (!code) return null;
                chars.push({ code, advance: Math.round(font.advance(code)), units: c.length });
            }
            // In text, TeX makes one space of a run of them, none at the
            // start or the end of a line: the spaces after the first of a
            // run take no room, nor those of a run next to a space kept
            // outside the place (verbatim keeps them all)
            if (!this.literalSpaces(rec, base, G[0], p.a)) {
                const outside = c => c === undefined || c === ' ' || c === '\n' || c === '\r' || c === '\t';
                for (let i = 0; i < chars.length; i++) {
                    if (!chars[i].space) continue;
                    let j = i;
                    while (j < chars.length && chars[j].space) j++;
                    const touches = (i === 0 && outside(str[p.a - 1])) || (j === chars.length && outside(str[p.b]));
                    for (let k = touches ? i : i + 1; k < j; k++) chars[k].advance = 0;
                    i = j;
                }
            }
            Object.assign(p, { G, chars, word });
            // the moves between the glyphs replaced (glue, kerns): undone
            const extent = (G.at(-1).x1 - G[0].x0) / s;
            if (!word) {
                const rest = Math.round(extent - G.reduce((w, g) => w + g.dvi.width, 0));
                const ops = [];
                p.starts = chars.map(ch => {
                    const start = ops.length;
                    ops.push(...(ch.space ? [RIGHT4, ...s32(ch.advance)] : setChar(ch.code)));
                    return start;
                });
                if (rest) ops.push(RIGHT4, ...s32(-rest));
                for (const g of G) cuts.push([g.dvi.pos, g.dvi.end, []]);
                cuts.push([G[0].dvi.pos, G[0].dvi.pos, ops]);
                p.ops = ops;
            } else {
                // the operations of the words: all their glyphs replaced
                const words = [...new Set(G.map(g => g.dvi.pos))].map(pos => readGlyphs(rec.bytes, pos));
                if (words.some(w => !w) || words.reduce((n, w) => n + w.ids.length, 0) !== G.length) return null;
                const rest = Math.round(extent - words.reduce((w, op) => w + op.width, 0));
                const out = { dx: [], dy: [], ids: [] };
                let x = 0;
                p.glyph = chars.map(ch => {
                    const i = ch.space ? -1 : out.ids.length;
                    if (!ch.space) { out.dx.push(x); out.dy.push(0); out.ids.push(ch.code); }
                    x += ch.advance;
                    return i;
                });
                const bytes = writeGlyphs(x, out);
                if (rest) bytes.push(RIGHT4, ...s32(-rest));
                words.forEach((w, i) => cuts.push([w.pos, w.end, i ? [] : bytes]));
            }
            edited.push(p);
        }
        if (!edited.length) return undefined;

        // The page edited
        const page = rec.doc.pages[index];
        if (!page) return null;
        sortCuts(cuts);
        const out = Array.from(rec.bytes.subarray(page.start, page.end));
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

        // The caret at head (in the text now): { pos, index, after }, a
        // glyph of the page edited and the side of it, or null
        const inverse = changes.invert(baseDoc);
        const glyphOf = (p, i, after) => {
            if (p.chars[i].space) return null;
            return p.word
                ? { pos: moved(cuts, p.G[0].dvi.pos), index: p.glyph[i], after }
                : { pos: moved(cuts, p.G[0].dvi.pos) - p.ops.length + p.starts[i], index: 0, after };
        };
        const removed = new Set(edited.flatMap(p => p.G));
        const caretOf = head => {
            for (const p of edited) {
                if (head < p.na || head > p.nb) continue;
                // k: the characters of the words before head
                let k = 0;
                for (let u = p.na; u < head && k < p.chars.length; k++) u += p.chars[k].units;
                if (k < p.chars.length && !p.chars[k].space) return glyphOf(p, k, false);
                if (k > 0 && !p.chars[k - 1].space) return glyphOf(p, k - 1, true);
            }
            // elsewhere (or between spaces): at the glyph of its place in
            // the text of the page, after the one before, before the one after
            const h = this.byteOffset(base, inverse.mapPos(head, 1));
            const at = off => rec.glyphs.find(g => g.off === off && !removed.has(g));
            for (const [g, after] of [[at(h), false], [at(h - 1), true], [at(h + 1), false]])
                if (g) return { pos: moved(cuts, g.dvi.pos), index: g.dvi.index ?? 0, after };
            return null;
        };

        const override = {
            index, bytes, doc, pageBytes,
            base: rec.bytes.subarray(page.start, page.end),
            placeCaret: layout => {
                const caret = caretOf(this.head());
                const g = caret && layout.tagged?.find(t => t.dvi?.pos === caret.pos && (t.dvi.index ?? 0) === caret.index);
                if (!g) return;
                const x = caret.after ? g.x1 : g.x0;
                this.preview.mark(index, [{ x0: x, x1: x, y0: g.y0, y1: g.y1 }], { kind: 'caret' });
            },
            onDrawn: layout => {
                if (this.shown?.override === override) this.shown.layout = layout;
                override.placeCaret(layout);
            },
            rebase: (i, layout, source) => {
                this.drawn(i, layout, source);
                const next = this.make(i);
                this.shown = next ? { override: next, layout: null } : null;
                return next;
            },
        };
        return override;
    }
}

// How much the glyphs of a page are the characters of the text at their
// places (letters and digits): the fraction of them. Not all are (in math,
// the tags are those of the characters around)
function agreement(glyphs, bytes) {
    let checked = 0, same = 0;
    for (const g of glyphs) {
        if (g.off < 0 || !checkable(g.ch)) continue;
        checked++;
        if (bytes[g.off] === g.ch) same++;
    }
    return checked >= 8 ? same / checked : 0;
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

// An operation of glyphs at pos: { pos, end, width, dx, dy, ids }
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
    return { pos, end: r, width, dx, dy, ids };
}

function writeGlyphs(width, { dx, dy, ids }) {
    const out = [XDV_GLYPHS, ...s32(width), ids.length >> 8, ids.length & 255];
    for (let i = 0; i < ids.length; i++) out.push(...s32(dx[i]), ...s32(dy[i]));
    for (const id of ids) out.push(id >> 8, id & 255);
    return out;
}

function s32(v) {
    return [(v >>> 24) & 255, (v >>> 16) & 255, (v >>> 8) & 255, v & 255];
}
