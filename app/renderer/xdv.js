// XDV (and plain DVI) parsing and interpretation.
//
// XdvScanner scans a possibly incomplete file incrementally, recording the pages, the
// font definitions and the PDF objects defined by specials. interpretPage()
// turns one page into a display list (see pdfcode.js) whose coordinates are
// in bp, origin at the top-left of the page.
//
// References: dvitype.web, and texpresso/src/dvi (dvi_interp.c for the XeTeX
// extensions, dvi_special.re2c.c and dvi_gstate.c for the specials of
// dvipdfmx).

import { ColorStacks } from './color.js';
import { PdfStore } from './pdfobj.js';
import { IDENTITY, compose, translate, scale, rotate, preTranslate, warnOnce,
         newState, newContext, emit, gsPush, gsPop, runPdfCode, drawXObject,
         setStackColor, fillPath, rectPath } from './pdfcode.js';

const SET1 = 128, SET_RULE = 132, PUT1 = 133, PUT_RULE = 137, NOP = 138,
      BOP = 139, EOP = 140, PUSH = 141, POP = 142, RIGHT1 = 143, W0 = 147,
      X0 = 152, DOWN1 = 157, Y0 = 161, Z0 = 166, FNT_NUM_0 = 171, FNT1 = 235,
      XXX1 = 239, FNT_DEF1 = 243, PRE = 247, POST = 248, POST_POST = 249,
      BEGIN_REFLECT = 250, END_REFLECT = 251, XDV_NATIVE_FONT_DEF = 252,
      XDV_GLYPHS = 253, XDV_TEXT_GLYPHS = 254;

const XDV_FLAG_COLORED = 0x0200, XDV_FLAG_VARIATIONS = 0x0800,
      XDV_FLAG_EXTEND = 0x1000, XDV_FLAG_SLANT = 0x2000,
      XDV_FLAG_EMBOLDEN = 0x4000;

const DVI_XDV5 = 5, DVI_XDV7 = 7;

// In XDV, the operation 250 (BEGIN_REFLECT in DVI, which XeTeX does not
// write) carries the tags of an engine with an input clock (TeXpresso's
// compartment): the context of the next native word (4 bytes), its runs of
// consecutive tags, each one its first tag (4) and length (2); a single
// run of length 0 opens a run of tags for the characters of TFM fonts
// set after it, each one the tag after the previous.
//
// In DVI (version 2), where 250 is not an operation, it carries the tags of
// the LuaTeX engine, in the same format.
const isXdv = version => version >= DVI_XDV5 && version <= DVI_XDV7;
const DVI_ID = 2;
const hasTags = version => isXdv(version) || version === DVI_ID;

class Reader {
    constructor(bytes, pos = 0) {
        this.bytes = bytes;
        this.view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
        this.pos = pos;
    }
    need(n) {
        if (this.pos + n > this.bytes.byteLength) throw new Truncated();
    }
    u8() { this.need(1); return this.bytes[this.pos++]; }
    u16() { this.need(2); const v = this.view.getUint16(this.pos); this.pos += 2; return v; }
    s16() { this.need(2); const v = this.view.getInt16(this.pos); this.pos += 2; return v; }
    u32() { this.need(4); const v = this.view.getUint32(this.pos); this.pos += 4; return v; }
    s32() { this.need(4); const v = this.view.getInt32(this.pos); this.pos += 4; return v; }
    // Unsigned / signed big-endian integer of n bytes (1 to 4).
    uN(n) {
        if (n === 4) return this.u32();
        let v = 0;
        for (let i = 0; i < n; i++) v = v * 256 + this.u8();
        return v;
    }
    sN(n) {
        if (n === 4) return this.s32();
        const v = this.uN(n), limit = 2 ** (8 * n - 1);
        return v >= limit ? v - 2 * limit : v;
    }
    skip(n) { this.need(n); this.pos += n; }
    // Bytes as a latin1 string (specials can contain binary PDF data)
    latin1(n) {
        this.need(n);
        let s = '';
        for (let i = 0; i < n; i += 8192)
            s += String.fromCharCode.apply(null, this.bytes.subarray(this.pos + i, this.pos + Math.min(n, i + 8192)));
        this.pos += n;
        return s;
    }
    string(n) {
        this.need(n);
        const s = utf8Decoder.decode(this.bytes.subarray(this.pos, this.pos + n));
        this.pos += n;
        return s;
    }
}

const utf8Decoder = new TextDecoder();

class Truncated extends Error {
    constructor() { super('truncated DVI'); }
}

function readFontDef(r, op) {
    const id = r.uN(op - FNT_DEF1 + 1);
    const checksum = r.u32(), scale = r.s32(), designSize = r.s32();
    const area = r.u8(), length = r.u8(), name = r.string(area + length);
    // LuaTeX's OpenType fonts, "[file]": their characters are glyph ids
    return { kind: 'tfm', id, checksum, scale, designSize, name, opentype: name.startsWith('[') };
}

function readNativeFontDef(r, version) {
    const id = r.s32();
    const size = r.s32(), flags = r.u16();
    const nameLen = r.u8();
    let fmLen = 0, stLen = 0;
    if (version === DVI_XDV5) { fmLen = r.u8(); stLen = r.u8(); }
    const name = r.string(nameLen);
    let index = 0;
    if (version === DVI_XDV5) r.skip(fmLen + stLen);
    else index = r.u32();
    const def = { kind: 'native', id, size, flags, name, index,
                  rgba: null, extend: 65536, slant: 0, embolden: 0 };
    if (flags & XDV_FLAG_COLORED) def.rgba = r.u32();
    if (flags & XDV_FLAG_EXTEND) def.extend = r.s32();
    if (flags & XDV_FLAG_SLANT) def.slant = r.s32();
    if (flags & XDV_FLAG_EMBOLDEN) def.embolden = r.s32();
    if (flags & XDV_FLAG_VARIATIONS) r.skip(r.s16() * 4);
    return def;
}

// Skip the operands of op, handling font definitions with onFontDef.
// Returns false when op is not part of a page body.
function skipOperands(r, op, version, onFontDef) {
    if (op < SET1 || op === NOP || op === PUSH || op === POP ||
        op === W0 || op === X0 || op === Y0 || op === Z0 ||
        (op >= FNT_NUM_0 && op < FNT1) || op === END_REFLECT)
        return true;
    if (op === BEGIN_REFLECT) {
        if (hasTags(version)) { r.skip(4); r.skip(6 * r.u16()); }
        return true;
    }
    if (op < SET_RULE) { r.skip(op - SET1 + 1); return true; }
    if (op === SET_RULE || op === PUT_RULE) { r.skip(8); return true; }
    if (op < PUT_RULE) { r.skip(op - PUT1 + 1); return true; }
    if (op >= RIGHT1 && op < FNT_NUM_0) {
        // RIGHT, W, X, DOWN, Y, Z: 1-4 byte operands, groups of 5 (4 for RIGHT/DOWN)
        const base = op < W0 ? RIGHT1 : op < X0 ? W0 + 1 : op < DOWN1 ? X0 + 1 :
                     op < Y0 ? DOWN1 : op < Z0 ? Y0 + 1 : Z0 + 1;
        r.skip(op - base + 1);
        return true;
    }
    if (op >= FNT1 && op < XXX1) { r.skip(op - FNT1 + 1); return true; }
    if (op >= XXX1 && op < FNT_DEF1) { r.skip(r.uN(op - XXX1 + 1)); return true; }
    if (op >= FNT_DEF1 && op < PRE) { onFontDef(readFontDef(r, op)); return true; }
    if (op === XDV_NATIVE_FONT_DEF) { onFontDef(readNativeFontDef(r, version)); return true; }
    if (op === XDV_TEXT_GLYPHS) {
        r.skip(2 * r.u16());
        // fall through to the glyph array
    }
    if (op === XDV_GLYPHS || op === XDV_TEXT_GLYPHS) {
        r.skip(4);
        r.skip(10 * r.u16());
        return true;
    }
    return false;
}


// Dimension in bp, e.g. "85.35826pt"
const BP_PER = { pt: 72 / 72.27, bp: 1, in: 72, cm: 72 / 2.54, mm: 72 / 25.4, pc: 12 * 72 / 72.27,
                 dd: 1238 / 1157 * 72 / 72.27, cc: 12 * 1238 / 1157 * 72 / 72.27, sp: 72 / 72.27 / 65536 };
const toBp = (value, unit) => parseFloat(value) * (BP_PER[unit.replace(/^true/, '')] ?? 1);

const FLOAT = '([-+]?(?:\\d+(?:\\.\\d*)?|\\.\\d+))';
const DIM = `${FLOAT}\\s*((?:true)?(?:pt|mm|cm|in|bp|pc|dd|cc|sp))`;
const XFORM_KEYS = [
    ['rotate', `rotate\\s+${FLOAT}`],
    ['clip', 'clip\\s+(-?\\d+)'],
    ['hide', 'hide'],
    ['xscale', `xscale\\s+${FLOAT}`],
    ['yscale', `yscale\\s+${FLOAT}`],
    ['scale', `scale\\s+${FLOAT}`],
    ['width', `width\\s+${DIM}`],
    ['height', `height\\s+${DIM}`],
    ['depth', `depth\\s+${DIM}`],
    ['bbox', `bbox${`\\s+${FLOAT}`.repeat(4)}`],
    ['pagebox', 'pagebox\\s+(mediabox|cropbox|artbox|bleedbox|trimbox)'],
    ['page', 'page\\s+(\\d+)'],
    ['matrix', `matrix${`\\s+${FLOAT}`.repeat(6)}`],
].map(([key, re]) => [key, new RegExp(`\\s*${re}`, 'y')]);

// Dimensions and transformations of dvipdfmx specials (parse_xform_or_dim):
// returns { xf, rest } where xf is { ctm, width, height, depth, bbox, clip,
// hide, page, pagebox }, dimensions in bp, NaN when absent.
export function parseXform(text) {
    const xf = { ctm: IDENTITY, width: NaN, height: NaN, depth: NaN, bbox: null,
                 clip: 0, hide: false, page: 0, pagebox: null };
    let r = 0, sx = 1, sy = 1, matrix = null, pos = 0;
    for (;;) {
        let found = null;
        for (const [key, re] of XFORM_KEYS) {
            re.lastIndex = pos;
            const m = re.exec(text);
            // A keyword must not be followed by other letters ("scale" vs "scaled")
            if (m && !/[a-z]/i.test(text[re.lastIndex] ?? '')) { found = [key, m, re.lastIndex]; break; }
        }
        if (!found) break;
        const [key, m, end] = found;
        pos = end;
        switch (key) {
            case 'rotate': r = +m[1]; break;
            case 'clip': xf.clip = +m[1]; break;
            case 'hide': xf.hide = true; break;
            case 'scale': sx = sy = +m[1]; break;
            case 'xscale': sx = +m[1]; break;
            case 'yscale': sy = +m[1]; break;
            case 'width': case 'height': case 'depth': xf[key] = toBp(m[1], m[2]); break;
            case 'bbox': xf.bbox = m.slice(1, 5).map(Number); break;
            case 'pagebox': xf.pagebox = m[1]; break;
            case 'page': xf.page = +m[1]; break;
            case 'matrix': matrix = m.slice(1, 7).map(Number); break;
        }
    }
    // Like dvipdfmx, an explicit matrix takes precedence over scale & rotate,
    // otherwise scaling is applied before rotation.
    if (matrix) xf.ctm = matrix;
    else if (sx !== 1 || sy !== 1 || r !== 0) xf.ctm = compose(scale(sx, sy), rotate(r));
    return { xf, rest: text.slice(pos) };
}

// Page size from "papersize=" or "pdf:pagesize" specials, in bp.
function parsePageSize(special) {
    let m = /^\s*pdf:\s*pagesize\s+width\s+([\d.]+)\s*(\w+)\s+height\s+([\d.]+)\s*(\w+)/.exec(special);
    if (!m) {
        m = /^\s*papersize\s*=\s*([\d.]+)\s*(\w+)\s*,\s*([\d.]+)\s*(\w+)/.exec(special);
        if (!m) return null;
    }
    return { width: toBp(m[1], m[2]), height: toBp(m[3], m[4]) };
}

// File name of pdf:image: "(name)" with backslash escapes, as UTF-8.
// Like texpresso, leading "./" are removed.
function parseFileName(text) {
    const m = /^\s*\(((?:\\.|[^\\)])*)\)/s.exec(text);
    if (!m) return null;
    let name = m[1].replace(/\\(.)/gs, '$1');
    try {
        name = new TextDecoder('utf-8', { fatal: true })
            .decode(Uint8Array.from(name, c => c.charCodeAt(0)));
    } catch { /* not UTF-8: keep latin1 */ }
    return name.replace(/^(?:\.\/+)+/, '');
}

// A PDF string "(...)" (with escapes) or "<hex>", or a name "/name", at the
// start of text, as a JS string: [value, rest] or null
function pdfStringAt(text) {
    let m = /^\s*\(((?:\\[\s\S]|[^\\)])*)\)/.exec(text);
    if (m) {
        const value = m[1].replace(/\\(?:([0-7]{1,3})|\r?\n|([\s\S]))/g, (_, oct, c) =>
            oct ? String.fromCharCode(parseInt(oct, 8))
                : c === undefined ? '' : ({ n: '\n', r: '\r', t: '\t', b: '\b', f: '\f' })[c] ?? c);
        return [value, text.slice(m[0].length)];
    }
    if ((m = /^\s*<([0-9a-fA-F\s]*)>/.exec(text))) {
        const hex = m[1].replace(/\s+/g, '');
        let value = '';
        for (let i = 0; i < hex.length; i += 2) value += String.fromCharCode(parseInt(hex.slice(i, i + 2).padEnd(2, '0'), 16));
        return [value, text.slice(m[0].length)];
    }
    if ((m = /^\s*\/([^\s\/<>\[\]()]+)/.exec(text)))
        return [m[1].replace(/#([0-9a-fA-F]{2})/g, (_, h) => String.fromCharCode(parseInt(h, 16))), text.slice(m[0].length)];
    return null;
}

// Latin-1 bytes as UTF-8 when they are
function utf8(text) {
    try {
        return new TextDecoder('utf-8', { fatal: true }).decode(Uint8Array.from(text, c => c.charCodeAt(0)));
    } catch {
        return text;
    }
}

// The name of a pdf:dest special
export const destName = args => pdfStringAt(args)?.[0] ?? null;

// The action of a link annotation: { uri } or { dest }, or null
export function linkAction(dict) {
    let m = /\/URI\s*(?=[(<])/.exec(dict);
    if (m) {
        const uri = pdfStringAt(dict.slice(m.index + m[0].length));
        if (uri) return { uri: utf8(uri[0]) };
    }
    if ((m = /\/S\s*\/GoToR\b|\/S\s*\/Launch\b/.exec(dict))) return null;
    if ((m = /\/(?:D|Dest)\s*(?=[(<\/])/.exec(dict))) {
        const dest = pdfStringAt(dict.slice(m.index + m[0].length));
        if (dest) return { dest: dest[0] };
    }
    return null;
}

const pdfKeyword = text => /^\s*pdf:\s*([a-z]+)\b\s*(.*)$/s.exec(text);

// Specials with a document-wide effect: objects, forms and named images.
// start is the DVI offset of the special (opcode), end the offset after it.
function storeSpecial(store, text, start, end, font) {
    const m = pdfKeyword(text);
    if (!m) return;
    const args = m[2];
    switch (m[1]) {
        case 'obj': case 'object': store.obj(args); break;
        case 'put': store.put(args); break;
        case 'stream': store.stream(args); break;
        case 'bxobj': case 'beginxobj': case 'bform':
            store.beginForm(args, end, font, rest => parseXform(rest).xf);
            break;
        case 'exobj': case 'endxobj': case 'eform': store.endForm(args, start); break;
        case 'image': case 'img': case 'epdf': {
            const named = store.parseName(args);
            if (!named) break;
            const { xf, rest } = parseXform(named[1]);
            const file = parseFileName(rest);
            if (file !== null) store.image(named[0], xf, file);
            break;
        }
    }
}

const LETTER = { width: 612, height: 792 };

// Length of the common prefix of two byte arrays
function commonPrefix(a, b) {
    const n = Math.min(a.length, b.length);
    let i = 0;
    // Compare 4 bytes at a time when the arrays allow it
    if (a.byteOffset % 4 === 0 && b.byteOffset % 4 === 0) {
        const a32 = new Uint32Array(a.buffer, a.byteOffset, n >> 2);
        const b32 = new Uint32Array(b.buffer, b.byteOffset, n >> 2);
        while (i < a32.length && a32[i] === b32[i]) i++;
        i <<= 2;
    }
    while (i < n && a[i] === b[i]) i++;
    return i;
}

// Incremental scan of a growing (and sometimes rolled back) XDV file, after
// texpresso's incdvi: the pages, font definitions and PDF objects found so far
// are kept, and an update rescans only from the last page not affected by the
// change.
//
//   const scanner = new XdvScanner();
//   let doc = scanner.update(bytes);        // compares with the previous bytes
//   doc = scanner.update(bytes, changedFrom); // or trusts the caller
//
// doc is { version, num, den, mag, pages: [{ start, end, counts, colors, size }],
// fonts: Map, store, complete }; a new object per update, whose unchanged
// pages are the same objects as before.
// A page is listed once its EOP has been seen. colors is the state of the
// color stacks at the beginning of the page (they persist across pages); size
// is the page size in bp (the last one specified, letter by default).
// store holds the objects defined by all the pages.
//
// Font definitions and store specials are logged with their offsets, so that
// the fonts and the store can be rebuilt without rescanning the pages when a
// change drops some of them. The store specials of a page are applied at its
// EOP: a page being written does not touch the store.
export class XdvScanner {
    constructor() {
        this.reset();
    }

    reset() {
        this.bytes = new Uint8Array(0);
        this.header = null;   // { version, num, den, mag, end }
        this.pages = [];
        this.states = [];     // state after page i: { colors, size, font, forms, link }
        this.fontLog = [];    // { pos, def }
        this.storeLog = [];   // { pos, text, start, end, font }, of complete pages
        this.fonts = new Map();
        this.store = new PdfStore();
        this.complete = false;
    }

    update(bytes, changedFrom = commonPrefix(this.bytes, bytes)) {
        changedFrom = Math.min(changedFrom, bytes.length, this.bytes.length);
        this.bytes = bytes;
        if (!this.header || changedFrom < this.header.end) {
            this.reset();
            this.bytes = bytes;
        }
        this.complete = false;
        // Keep the pages before the change, and resume after one of them
        // ending outside of a form (texpresso's rewind_scan)
        let k = this.pages.length;
        while (k > 0 && this.pages[k - 1].end > changedFrom) k--;
        while (k > 0 && this.states[k - 1].forms) k--;
        this.pages.length = this.states.length = k;
        const resume = k ? this.pages[k - 1].end : this.header ? this.header.end : 0;
        this.rewind(resume);
        try {
            this.scan(resume, k ? this.states[k - 1] : null);
            this.complete = true;
        } catch (err) {
            if (!(err instanceof Truncated)) throw err;
        }
        // Forms not terminated in the available part of the document
        this.store.forms = [];
        const { version = 0, num = 25400000, den = 473628672, mag = 1000 } = this.header ?? {};
        return { version, num, den, mag, pages: this.pages.slice(), fonts: this.fonts,
                 store: this.store, complete: this.complete };
    }

    // Forget the definitions made at or after offset pos
    rewind(pos) {
        const drop = log => {
            let n = log.length;
            while (n > 0 && log[n - 1].pos >= pos) n--;
            if (n === log.length) return false;
            log.length = n;
            return true;
        };
        if (drop(this.fontLog)) {
            this.fonts = new Map();
            for (const { def } of this.fontLog) this.fonts.set(def.id, def);
        }
        if (drop(this.storeLog)) {
            this.store = new PdfStore();
            for (const e of this.storeLog) storeSpecial(this.store, e.text, e.start, e.end, e.font);
            this.store.forms = [];
        }
    }

    scan(pos, state) {
        const bytes = this.bytes, r = new Reader(bytes);
        const onFontDef = def => {
            this.fontLog.push({ pos: r.pos, def });
            this.fonts.set(def.id, def);
        };
        if (!this.header) {
            if (r.u8() !== PRE) throw new Error('not a DVI file');
            const version = r.u8();
            const num = r.u32(), den = r.u32(), mag = r.u32();
            r.skip(r.u8());
            this.header = { version, num, den, mag, end: r.pos };
        } else
            r.pos = pos;
        const version = this.header.version;
        const colors = state ? state.colors.clone() : new ColorStacks();
        let size = state ? state.size : LETTER, font = state ? state.font : null;
        // The arguments of the link open (pdf:bann without pdf:eann yet), which
        // continues on the next page
        let link = state ? state.link : null;

        for (;;) {
            const op = r.u8();
            if (op === NOP) continue;
            if (op >= FNT_DEF1 && op < PRE || op === XDV_NATIVE_FONT_DEF) {
                skipOperands(r, op, version, onFontDef);
                continue;
            }
            if (op === POST) return;
            if (op !== BOP) throw new Error(`unexpected opcode ${op} at ${r.pos - 1}`);
            const start = r.pos - 1;
            const counts = [];
            for (let i = 0; i < 10; i++) counts.push(r.s32());
            r.skip(4);
            const pageColors = colors.clone();
            const pageLink = link;
            let pageSize = size;
            const specials = [], dests = [];
            // The tags of the page (operation 250): runs [first, end) of
            // consecutive tags, flat, and the contexts of macro calls; tfm,
            // the tag of the next character of a TFM font, or -1
            const runs = [], contexts = new Set();
            let tfm = -1;
            const addRun = (first, end) => {
                if (runs.length && runs[runs.length - 1] === first) runs[runs.length - 1] = end;
                else runs.push(first, end);
            };
            for (;;) {
                const pos = r.pos, op = r.u8();
                if (op === EOP) break;
                if (op === BEGIN_REFLECT && hasTags(version)) {
                    const context = r.u32(), n = r.u16();
                    if (context) contexts.add(context);
                    tfm = -1;
                    for (let i = 0; i < n; i++) {
                        const first = r.u32(), len = r.u16();
                        if (n === 1 && len === 0) tfm = first;
                        else addRun(first, first + len);
                    }
                    continue;
                }
                if (tfm >= 0 && (op < SET1 + 4 || op >= PUT1 && op < PUT1 + 4)) addRun(tfm, ++tfm);
                if (op >= FNT_NUM_0 && op < FNT1) { font = op - FNT_NUM_0; continue; }
                if (op >= FNT1 && op < XXX1) { font = r.uN(op - FNT1 + 1); continue; }
                if (op >= XXX1 && op < FNT_DEF1) {
                    const len = r.uN(op - XXX1 + 1);
                    r.need(len);
                    // Only "color", "pdf:", "pdfcolorstack" and "papersize" matter here
                    const c = bytes[r.pos];
                    if (c === 0x63 /* c */ || c === 0x70 /* p */ || c === 0x20) {
                        const text = r.latin1(len);
                        if (colors.special(text)) continue;
                        const ps = parsePageSize(text);
                        if (ps) pageSize = size = ps;
                        else if (pdfKeyword(text))
                            specials.push({ pos, text, start: pos, end: r.pos, font });
                    } else
                        r.skip(len);
                    continue;
                }
                if (!skipOperands(r, op, version, onFontDef))
                    throw new Error(`unexpected opcode ${op} at ${r.pos - 1}`);
            }
            for (const e of specials) {
                const m = pdfKeyword(e.text);
                if (/^(beginann|bannot|bann)$/.test(m[1])) link = m[2];
                else if (/^(endann|eannot|eann)$/.test(m[1])) link = null;
                if (m[1] === 'dest' || m[1] === 'destination') {
                    const name = destName(m[2]);
                    if (name !== null) dests.push(name);
                    continue;
                }
                storeSpecial(this.store, e.text, e.start, e.end, e.font);
                this.storeLog.push(e);
            }
            // dests: the names of the destinations of the page (hyperref)
            // link: the arguments of a link started on a previous page
            // tags: its tags, { runs, contexts } (ui/tags.js: pagesOf)
            this.pages.push({ start, end: r.pos, counts, colors: pageColors, size: pageSize, dests, link: pageLink,
                              tags: { runs, contexts: [...contexts] } });
            this.states.push({ colors: colors.clone(), size, font, forms: this.store.forms.length, link });
        }
    }
}

// The XDV without the tags of an engine with an input clock (operations
// 250, see above), for another reader (xdvipdfmx, where 250 is
// BEGIN_REFLECT): the pointers that the bytes removed shift are recomputed
// (the previous bop of each bop, the last bop in post, post in post_post).
// The bytes themselves when there are none.
export function stripTags(bytes) {
    const r = new Reader(bytes);
    let version;
    try {
        if (r.u8() !== PRE) return bytes;
        version = r.u8();
        r.skip(12);
        r.skip(r.u8());
    } catch (e) {
        if (e instanceof Truncated) return bytes;
        throw e;
    }
    if (!hasTags(version)) return bytes;
    const out = new Uint8Array(bytes.length);
    let n = 0, from = 0, stripped = false;
    // The bytes before at, since the last operation 250, go to out[n...]
    const copy = at => { out.set(bytes.subarray(from, at), n); n += at - from; };
    const moved = new Map();  // old offset of a bop or of post → new
    const pointers = [];      // [new offset of a pointer, its old target]
    try {
        while (r.pos < bytes.length) {
            const at = r.pos, op = r.u8(), here = n + at - from;
            if (op === BEGIN_REFLECT) {
                copy(at);
                r.skip(4);
                r.skip(6 * r.u16());
                from = r.pos;
                stripped = true;
            } else if (op === BOP) {
                moved.set(at, here);
                r.skip(40);
                pointers.push([here + 41, r.s32()]);
            } else if (op === POST) {
                moved.set(at, here);
                pointers.push([here + 1, r.s32()]);
                r.skip(24);
            } else if (op === POST_POST) {
                pointers.push([here + 1, r.s32()]);
                break;
            } else if (op !== EOP && !skipOperands(r, op, version, () => {})) {
                return bytes;
            }
        }
    } catch (e) {
        if (!(e instanceof Truncated)) throw e;
    }
    if (!stripped) return bytes;
    copy(bytes.length);
    const view = new DataView(out.buffer);
    for (const [at, old] of pointers)
        if (moved.has(old) && at + 4 <= n) view.setInt32(at, moved.get(old));
    return out.subarray(0, n);
}

export function parseXdv(bytes) {
    return new XdvScanner().update(bytes);
}

// Size of a DVI unit in big points (1/72 in).
export function unitInBp(doc) {
    return doc.num / doc.den * doc.mag / 1000 * 1e-7 / 0.0254 * 72;
}

// Interpretation of DVI content, for a page or a form XObject recorded from
// DVI (pdf:bxobj ... pdf:exobj, replayed by pdf:uxobj).
class Interpreter {
    constructor(bytes, doc, metrics, colors) {
        this.bytes = bytes;
        this.doc = doc;
        this.metrics = metrics;
        this.colors = colors;
        this.s = unitInBp(doc);
        this.dc = newContext(doc.store, (st, form) => this.replay(st, form));
        this.bscale = [];
        // Forms being recorded on the page: nothing is drawn
        this.forms = [];
        // Links: { action, rects } with rects in bp, y down from the top of
        // the page, one per line; destinations: name → { x, y }
        this.links = [];
        this.link = null;
        this.dests = new Map();
        // Tags (see isXdv): the glyphs of the page with the tags of their
        // characters, { tag, context, word, glyph, character, x0, y0, x1,
        // y1, baseline } in bp, y down; the tags of the next native word,
        // and the run of the TFM characters
        this.tagged = [];
        this.tags = { context: 0, runs: null, words: 0, tfmNext: -1, tfmIndex: 0 };
        this.replaying = 0;
    }

    // The box of text from h0 to h1 (DVI units, from the current point) at
    // a baseline dy below it, of a font size (bp), on the page
    textBox(st, h0, h1, dy, size) {
        // (the corners of the box, through the CTM, without arrays: once
        // per glyph)
        const s = this.s, x = (st.h - st.origin.h) * s, y = -(st.v - st.origin.v) * s, base = y - dy * s;
        const m = st.gs.ctm, a = m[0], b = m[1], c = m[2], d = m[3], e = m[4], f = m[5];
        const xa = x + h0 * s, xb = x + h1 * s, ya = base - 0.25 * size, yb = base + 0.8 * size;
        const ax0 = a * xa, ax1 = a * xb, cy0 = c * ya, cy1 = c * yb;
        const bx0 = b * xa, bx1 = b * xb, dy0 = d * ya, dy1 = d * yb;
        return { x0: Math.min(ax0 + cy0 + e, ax1 + cy0 + e, ax0 + cy1 + e, ax1 + cy1 + e),
                 x1: Math.max(ax0 + cy0 + e, ax1 + cy0 + e, ax0 + cy1 + e, ax1 + cy1 + e),
                 y0: Math.min(bx0 + dy0 + f, bx1 + dy0 + f, bx0 + dy1 + f, bx1 + dy1 + f),
                 y1: Math.max(bx0 + dy0 + f, bx1 + dy0 + f, bx0 + dy1 + f, bx1 + dy1 + f),
                 baseline: b * xa + d * base + f };
    }

    get recordingTags() { return !this.forms.length && !this.replaying; }

    // The operation 250 at r
    readTags(r) {
        const context = r.u32(), n = r.u16(), runs = [];
        for (let i = 0; i < n; i++) runs.push([r.u32(), r.u16()]);
        if (!this.recordingTags) return;
        if (n === 1 && runs[0][1] === 0) {
            this.tags.tfmNext = runs[0][0];
            this.tags.tfmIndex = 0;
            this.tags.words++;
        } else {
            this.tags.context = context;
            this.tags.runs = runs;
        }
    }

    // A character of a TFM font, of a width (DVI units), set by the
    // operation at [pos, end) of the bytes; dvi: { pos, end, code, font,
    // width }, for the overlay of the edits (ui/overlay.js)
    tagChar(st, width, code, pos, end) {
        const t = this.tags;
        if (t.tfmNext < 0 || !this.recordingTags) return;
        const size = (st.font?.scale ?? 0) * this.s;
        this.tagged.push({ tag: t.tfmNext++, context: 0, word: t.words - 1, glyph: 0,
                           character: t.tfmIndex++, ...this.textBox(st, 0, width, 0, size),
                           dvi: { pos, end, code, font: st.font, width } });
    }

    // The glyphs of a native word: XDV does not map glyphs to characters,
    // so they are matched one to one when they are as many, proportionally
    // otherwise (ligatures, decompositions), as in texpresso's dvi_prim.c.
    // The word is the operation at [pos, end): dvi { pos, end, code (the
    // glyph), font, index (in the word), word: true }
    tagGlyphs(st, width, dx, dy, ids, pos, end) {
        const t = this.tags, runs = t.runs;
        t.runs = null;
        if (!runs || !this.recordingTags) return;
        const chars = runs.reduce((n, run) => n + run[1], 0), n = dx.length;
        if (!chars || !n) return;
        const size = (st.font?.size ?? 0) * this.s, word = t.words++;
        for (let i = 0; i < n; i++) {
            const k = n === chars ? i : Math.floor(i * chars / n);
            let tag = 0;
            for (let r = 0, base = 0; r < runs.length; base += runs[r][1], r++)
                if (k < base + runs[r][1]) { tag = runs[r][0] + (k - base); break; }
            const h1 = i + 1 < n ? dx[i + 1] : width;
            this.tagged.push({ tag, context: t.context, word, glyph: i, character: k,
                               ...this.textBox(st, dx[i], h1, dy[i], size),
                               dvi: { pos, end, code: ids[i], font: st.font, index: i, word: true } });
        }
    }

    // A point of the current user space on the page
    toPage(st, x, y) {
        const [a, b, c, d, e, f] = st.gs.ctm;
        return [a * x + c * y + e, b * x + d * y + f];
    }

    // Material of the user-space box (x0, y0)-(x1, y1) is part of the
    // current link: extend its rectangle on this line, or start one
    extendLink(st, x0, y0, x1, y1) {
        if (!this.link || this.forms.length) return;
        const corners = [this.toPage(st, x0, y0), this.toPage(st, x1, y0), this.toPage(st, x0, y1), this.toPage(st, x1, y1)];
        const box = {
            x0: Math.min(...corners.map(p => p[0])), x1: Math.max(...corners.map(p => p[0])),
            y0: Math.min(...corners.map(p => p[1])), y1: Math.max(...corners.map(p => p[1])),
        };
        const rects = this.link.rects, last = rects.at(-1);
        const middle = (box.y0 + box.y1) / 2;
        if (last && middle >= last.y0 && middle <= last.y1 && box.x1 >= last.x0 - 1) {
            last.x0 = Math.min(last.x0, box.x0); last.x1 = Math.max(last.x1, box.x1);
            last.y0 = Math.min(last.y0, box.y0); last.y1 = Math.max(last.y1, box.y1);
        } else
            rects.push(box);
    }

    // The box of text at the current point, of a given width (DVI units)
    extendLinkText(st, dx, dy, width) {
        if (!this.link || !st.font) return;
        const s = this.s, [x, y] = this.currentPoint(st);
        const size = (st.font.scale ?? st.font.size ?? 0) * s;
        const left = x + dx * s, base = y - dy * s;
        this.extendLink(st, left, base - 0.25 * size, left + Math.max(width * s, 0.3 * size), base + 0.75 * size);
    }

    // A DVI content state, see newState in pdfcode.js
    static dviState(st, font = null) {
        return Object.assign(st, {
            h: 0, v: 0, w: 0, x: 0, y: 0, z: 0, regStack: [],
            font, origin: { h: 0, v: 0 }, originStack: [],
        });
    }

    // Position of the DVI cursor in the current user space
    currentPoint(st) {
        const s = this.s;
        return [(st.h - st.origin.h) * s, -(st.v - st.origin.v) * s];
    }

    ctm(st) {
        return preTranslate(st.gs.ctm, ...this.currentPoint(st));
    }

    // Concatenate a transformation, applied around the current point
    concatAround(st, m) {
        const [x, y] = this.currentPoint(st);
        st.gs.ctm = compose(compose(compose(translate(-x, -y), m), translate(x, y)), st.gs.ctm);
    }

    replay(sub, { start, end, font }) {
        if (end > this.bytes.length) return;
        Interpreter.dviState(sub, this.doc.fonts.get(font) ?? null);
        this.replaying++;
        try { this.run(sub, start, end); } finally { this.replaying--; }
    }

    charWidth(font, code) {
        if (!font || font.kind !== 'tfm') return 0;
        const m = this.metrics(font);
        return m ? m.width(code, font.scale) : 0;
    }

    glyph(st, glyph, dx = 0, dy = 0) {
        const font = st.font;
        if (!font || !this.dc.out) return;
        const s = this.s, gs = st.gs;
        const gx = (st.h - st.origin.h) * s + dx * s, gy = -(st.v - st.origin.v) * s - dy * s;
        // Glyph matrices (fonts.js) are in DVI units, y down: their CTM is
        // compose([s, 0, 0, -s, gx, gy], gs.ctm), written out (once per glyph)
        const [a, b, c, d, e, f] = gs.ctm;
        emit(this.dc, { type: 'glyph', font, glyph,
                        ctm: [a * s + c * 0, b * s + d * 0, a * 0 + c * -s, b * 0 + d * -s,
                              a * gx + c * gy + e, b * gx + d * gy + f],
                        color: gs.fill, alpha: gs.fillAlpha, blend: gs.blend });
        if (this.link) this.extendLinkText(st, dx, dy, font.kind === 'tfm' ? this.charWidth(font, glyph) : 0);
    }

    rule(st, r, move) {
        const height = r.s32(), width = r.s32();
        if (height > 0 && width > 0 && this.dc.out) {
            const s = this.s, [x, y] = this.currentPoint(st);
            fillPath(this.dc, st, rectPath(x, y, x + width * s, y + height * s));
            this.extendLink(st, x, y, x + width * s, y + height * s);
        }
        if (move) st.h += width;
    }

    // Interpret DVI from start to end (or EOP)
    run(st, start, end = Infinity) {
        const r = new Reader(this.bytes, start);
        const fonts = this.doc.fonts;
        const setChar = (code, move, pos) => {
            this.glyph(st, code);
            const width = this.charWidth(st.font, code);
            this.tagChar(st, width, code, pos, r.pos);
            if (move) st.h += width;
        };
        while (r.pos < end) {
            const pos = r.pos, op = r.u8();
            if (op < SET1) { setChar(op, true, pos); continue; }
            if (op >= FNT_NUM_0 && op < FNT1) { st.font = fonts.get(op - FNT_NUM_0) ?? null; continue; }
            switch (op) {
                case SET1: case SET1 + 1: case SET1 + 2: case SET1 + 3:
                    setChar(r.uN(op - SET1 + 1), true, pos); break;
                case SET_RULE: this.rule(st, r, true); break;
                case PUT1: case PUT1 + 1: case PUT1 + 2: case PUT1 + 3:
                    setChar(r.uN(op - PUT1 + 1), false, pos); break;
                case PUT_RULE: this.rule(st, r, false); break;
                case NOP: break;
                case EOP: return;
                case PUSH: st.regStack.push([st.h, st.v, st.w, st.x, st.y, st.z]); break;
                case POP:
                    if (st.regStack.length) [st.h, st.v, st.w, st.x, st.y, st.z] = st.regStack.pop();
                    break;
                case RIGHT1: case RIGHT1 + 1: case RIGHT1 + 2: case RIGHT1 + 3:
                    st.h += r.sN(op - RIGHT1 + 1); break;
                case W0: st.h += st.w; break;
                case W0 + 1: case W0 + 2: case W0 + 3: case W0 + 4:
                    st.w = r.sN(op - W0); st.h += st.w; break;
                case X0: st.h += st.x; break;
                case X0 + 1: case X0 + 2: case X0 + 3: case X0 + 4:
                    st.x = r.sN(op - X0); st.h += st.x; break;
                case DOWN1: case DOWN1 + 1: case DOWN1 + 2: case DOWN1 + 3:
                    st.v += r.sN(op - DOWN1 + 1); break;
                case Y0: st.v += st.y; break;
                case Y0 + 1: case Y0 + 2: case Y0 + 3: case Y0 + 4:
                    st.y = r.sN(op - Y0); st.v += st.y; break;
                case Z0: st.v += st.z; break;
                case Z0 + 1: case Z0 + 2: case Z0 + 3: case Z0 + 4:
                    st.z = r.sN(op - Z0); st.v += st.z; break;
                case FNT1: case FNT1 + 1: case FNT1 + 2: case FNT1 + 3:
                    st.font = fonts.get(r.uN(op - FNT1 + 1)) ?? null; break;
                case XXX1: case XXX1 + 1: case XXX1 + 2: case XXX1 + 3: {
                    const text = r.latin1(r.uN(op - XXX1 + 1));
                    try {
                        this.special(st, text, pos, r.pos);
                    } catch (err) {
                        warnOnce(`error in special "${text.slice(0, 60)}": ${err.message}`);
                    }
                    break;
                }
                case FNT_DEF1: case FNT_DEF1 + 1: case FNT_DEF1 + 2: case FNT_DEF1 + 3:
                    // (already collected by XdvScanner)
                    r.skip(op - FNT_DEF1 + 1 + 12); r.skip(r.u8() + r.u8()); break;
                case XDV_NATIVE_FONT_DEF: readNativeFontDef(r, this.doc.version); break;
                case XDV_GLYPHS: case XDV_TEXT_GLYPHS: {
                    if (op === XDV_TEXT_GLYPHS) r.skip(2 * r.u16());
                    const width = r.s32(), n = r.u16();
                    const dx = [], dy = [];
                    for (let i = 0; i < n; i++) { dx.push(r.s32()); dy.push(r.s32()); }
                    const ids = [];
                    for (let i = 0; i < n; i++) {
                        ids.push(r.u16());
                        this.glyph(st, ids[i], dx[i], dy[i]);
                    }
                    this.tagGlyphs(st, width, dx, dy, ids, pos, r.pos);
                    if (this.link && n) this.extendLinkText(st, 0, 0, width);
                    st.h += width;
                    break;
                }
                case BEGIN_REFLECT:
                    if (hasTags(this.doc.version)) this.readTags(r);
                    break;
                case END_REFLECT: break;
                default: throw new Error(`unexpected opcode ${op} at ${pos}`);
            }
        }
    }

    special(st, text, start, end) {
        const dc = this.dc;
        if (this.colors.special(text)) {
            if (this.colors.code) runPdfCode(dc, st, this.colors.code);
            else setStackColor(st.gs, this.colors.current);
            return;
        }
        let m;
        if ((m = /^\s*x:\s*([a-z]+)\b\s*(.*)$/s.exec(text))) return this.xetex(st, m[1], m[2]);
        if ((m = pdfKeyword(text))) return this.pdf(st, m[1], m[2], start, end);
        if ((m = /^\s*background\s+(.*)$/s.exec(text))) return this.background(st, m[1]);
        if (/^\s*(?:landscape|papersize=|src:|pos:|om:|dvipdfmx:|html:|header=|ps:|PSfile=|"|!)/.test(text))
            return;
        warnOnce(`unhandled special "${text.slice(0, 40)}"`);
    }

    xetex(st, op, args) {
        const nums = args.trim().split(/\s+/).map(Number);
        switch (op) {
            case 'gsave': gsPush(st); break;
            case 'grestore': gsPop(this.dc, st); break;
            case 'scale': this.concatAround(st, scale(nums[0], nums[1])); break;
            case 'bscale':
                if (Math.abs(nums[0]) < 1e-7 || Math.abs(nums[1]) < 1e-7) break;
                this.bscale.push([1 / nums[0], 1 / nums[1]]);
                this.concatAround(st, scale(nums[0], nums[1]));
                break;
            case 'escale':
                if (this.bscale.length) this.concatAround(st, scale(...this.bscale.pop()));
                break;
            case 'rotate': this.concatAround(st, rotate(nums[0])); break;
            case 'backgroundcolor': this.background(st, args); break;
        }
    }

    // Fill the page with a color
    background(st, spec) {
        const color = new ColorStacks();
        if (!color.special(`color ${spec}`) || !color.current) return;
        const saved = st.gs;
        st.gs = { ...saved, ctm: st.base, fill: color.current.fill, fillPattern: null,
                  fillAlpha: 1, blend: 'source-over' };
        fillPath(this.dc, st, rectPath(-1e5, -1e5, 1e5, 1e5));
        st.gs = saved;
    }

    pdf(st, op, args, start, end) {
        const dc = this.dc;
        switch (op) {
            case 'image': case 'img': case 'epdf': {
                const named = dc.store.parseName(args);
                const { xf, rest } = parseXform(named ? named[1] : args);
                const file = parseFileName(rest);
                if (file === null) throw new Error('expecting a file name');
                if (!xf.hide)
                    emit(dc, { type: 'image', ctm: this.ctm(st), file, xf, alpha: st.gs.fillAlpha });
                break;
            }
            case 'begintransform': case 'begintrans': case 'btrans': case 'bt': {
                const { xf } = parseXform(args);
                if (gsPush(st)) this.concatAround(st, xf.ctm);
                break;
            }
            case 'endtransform': case 'endtrans': case 'etrans': case 'et':
                gsPop(dc, st);
                break;
            case 'bcontent':
                if (!gsPush(st)) break;
                st.originStack.push(st.origin);
                st.gs.ctm = this.ctm(st);
                st.origin = { h: st.h, v: st.v };
                break;
            case 'econtent':
                if (!st.originStack.length) break;
                st.origin = st.originStack.pop();
                gsPop(dc, st);
                break;
            case 'bgcolor': case 'bgc': case 'bbc': case 'bbg':
                this.background(st, args);
                break;
            case 'code': case 'direct': case 'page':
                runPdfCode(dc, st, args);
                break;
            case 'literal': {
                let direct = false, m;
                while ((m = /^\s*(direct|reverse)\b/.exec(args))) {
                    if (m[1] === 'direct') direct = true;
                    args = args.slice(m[0].length);
                }
                if (direct) { runPdfCode(dc, st, args); break; }
                const [x, y] = this.currentPoint(st);
                st.gs.ctm = preTranslate(st.gs.ctm, x, y);
                runPdfCode(dc, st, args);
                st.gs.ctm = preTranslate(st.gs.ctm, -x, -y);
                break;
            }
            case 'content': {
                // Like dvipdfmx, this is "q cm CODE Q": CODE does not have to be
                // balanced (trimclip opens a group with "pdf:content q" and
                // closes it with "pdf:literal direct Q")
                if (!gsPush(st)) break;
                const [x, y] = this.currentPoint(st);
                st.gs.ctm = preTranslate(st.gs.ctm, x, y);
                runPdfCode(dc, st, args);
                gsPop(dc, st);
                break;
            }
            case 'bxobj': case 'beginxobj': case 'bform':
                // Defined by XdvScanner. The content of the form is not drawn on
                // the page, and changes to the graphic state are local to it.
                if (!dc.store.parseName(args)) break;
                this.forms.push({ st, out: dc.out, gs: { ...st.gs }, gsStack: st.gsStack.slice(),
                                  origin: st.origin, originStack: st.originStack.slice() });
                dc.out = null;
                break;
            case 'exobj': case 'endxobj': case 'eform': {
                const f = this.forms.pop();
                if (!f) break;
                dc.out = f.out;
                Object.assign(f.st, { gs: f.gs, gsStack: f.gsStack, origin: f.origin, originStack: f.originStack });
                break;
            }
            case 'uxobj': case 'usexobj': {
                const named = dc.store.parseName(args);
                if (!named) throw new Error('pdf:uxobj: expecting a name');
                const xobj = dc.store.objects.get(named[0]);
                if (!xobj) { warnOnce(`pdf:uxobj: undefined object ${args.trim().split(/\s/)[0]}`); break; }
                drawXObject(dc, st, xobj, this.ctm(st), parseXform(named[1]).xf);
                break;
            }
            // Links (hyperref): the material between bann and eann, or a box
            // of the size given to ann
            case 'beginann': case 'bannot': case 'bann':
                this.link = { action: linkAction(args), rects: [] };
                break;
            case 'endann': case 'eannot': case 'eann':
                if (this.link?.action && this.link.rects.length) this.links.push(this.link);
                this.link = null;
                break;
            case 'annotation': case 'annotate': case 'annot': case 'ann': {
                const action = linkAction(args);
                if (!action) break;
                const dim = name => {
                    const m = new RegExp(`\\b${name}\\s+(-?[\\d.]+)\\s*(pt|bp|in|cm|mm|pc|dd|cc|sp)?`).exec(args);
                    return m ? toBp(m[1], m[2] ?? 'bp') : 0;
                };
                const saved = this.link, [x, y] = this.currentPoint(st);
                this.link = { action, rects: [] };
                this.extendLink(st, x, y - dim('depth'), x + dim('width'), y + dim('height'));
                if (this.link.rects.length) this.links.push(this.link);
                this.link = saved;
                break;
            }
            case 'xannot': case 'extendann': case 'xann':
                break;
            case 'destination': case 'dest': {
                const name = destName(args);
                if (name !== null && !this.forms.length) {
                    const [x, y] = this.toPage(st, ...this.currentPoint(st));
                    this.dests.set(name, { x, y });
                }
                break;
            }
            // Defined by XdvScanner
            case 'obj': case 'object': case 'put': case 'stream':
            // Already interpreted: colors and page size
            case 'bcolor': case 'ecolor': case 'scolor': case 'pagesize':
            // Interactive features & metadata: nothing to render
            case 'outline': case 'out': case 'article': case 'art': case 'bead': case 'thread':
            case 'docinfo': case 'docview': case 'names':
            case 'link': case 'nolink': case 'tounicode': case 'mapline': case 'mapfile':
            case 'majorversion': case 'minorversion': case 'encrypt': case 'pageresources':
            case 'trailerid': case 'close': case 'bop': case 'eop': case 'bxgstate': case 'exgstate':
            case 'fstream':
                break;
            default:
                warnOnce(`unhandled special pdf:${op}`);
        }
    }
}

// Interpret one page. metrics(def) must return the TFM metrics of a TFM font
// (see tfm.js), or null if unknown (characters then have zero width).
//
// Returns { width, height, items }: the page size in bp, and the display list
// (see pdfcode.js), in bp, y down, origin at the top-left corner.
export function interpretPage(bytes, doc, pageIndex, metrics) {
    const page = doc.pages[pageIndex];
    const { width, height } = page.size;
    const colors = page.colors.clone();
    const interp = new Interpreter(bytes, doc, metrics, colors);
    // A link started on a previous page continues on this one
    let continued = null;
    if (page.link !== null && page.link !== undefined)
        continued = interp.link = { action: linkAction(page.link), rects: [] };
    // Like dvipdfmx, page content starts by moving the origin of user space to
    // the DVI origin, one inch right and down from the top-left corner.
    // Raw PDF code (pdf:code, pdf:literal direct) is relative to this point.
    const base = [1, 0, 0, -1, 0, height];
    const st = Interpreter.dviState(newState(preTranslate(base, 72, height - 72), base, null));
    setStackColor(st.gs, colors.pageColor());
    for (const code of colors.pageCode()) runPdfCode(interp.dc, st, code);
    interp.run(st, page.start + 45);
    // Go back to the page if forms are not terminated; unbalanced clips are
    // closed by the renderer.
    if (interp.forms.length) interp.dc.out = interp.forms[0].out;
    if (interp.link?.action && interp.link.rects.length) interp.links.push(interp.link);
    // The running head comes before the rest of a continued link: lines
    // separated from it by more than a line spacing are not part of it
    if (continued) {
        const r = continued.rects;
        while (r.length > 1 && r[1].y0 - r[0].y1 > 1.5 * Math.max(r[0].y1 - r[0].y0, r[1].y1 - r[1].y0))
            r.shift();
    }
    return { width, height, items: interp.dc.out, links: interp.links, dests: interp.dests,
             tagged: interp.tagged };
}
