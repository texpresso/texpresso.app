// XDV (and plain DVI) parsing and interpretation.
//
// parseXdv() scans a possibly incomplete file once, recording the pages and
// the font definitions. interpretPage() turns one page into a display list
// whose coordinates are in DVI units, origin at the top-left of the page.
//
// References: dvitype.web, and texpresso/src/dvi/dvi_interp.c for the XeTeX
// extensions.

const SET1 = 128, SET_RULE = 132, PUT1 = 133, PUT_RULE = 137, NOP = 138,
      BOP = 139, EOP = 140, PUSH = 141, POP = 142, RIGHT1 = 143, W0 = 147,
      X0 = 152, DOWN1 = 157, Y0 = 161, Z0 = 166, FNT_NUM_0 = 171, FNT1 = 235,
      XXX1 = 239, FNT_DEF1 = 243, PRE = 247, POST = 248, POST_POST = 249,
      BEGIN_REFLECT = 250, END_REFLECT = 251, XDV_NATIVE_FONT_DEF = 252,
      XDV_GLYPHS = 253, XDV_TEXT_GLYPHS = 254;

const XDV_FLAG_COLORED = 0x0200, XDV_FLAG_VARIATIONS = 0x0800,
      XDV_FLAG_EXTEND = 0x1000, XDV_FLAG_SLANT = 0x2000,
      XDV_FLAG_EMBOLDEN = 0x4000;

const DVI_XDV5 = 5;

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
    string(n) {
        this.need(n);
        const s = new TextDecoder().decode(this.bytes.subarray(this.pos, this.pos + n));
        this.pos += n;
        return s;
    }
}

class Truncated extends Error {
    constructor() { super('truncated DVI'); }
}

function readFontDef(r, op) {
    const id = r.uN(op - FNT_DEF1 + 1);
    const checksum = r.u32(), scale = r.s32(), designSize = r.s32();
    const area = r.u8(), name = r.u8();
    return { kind: 'tfm', id, checksum, scale, designSize, name: r.string(area + name) };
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
        (op >= FNT_NUM_0 && op < FNT1) || op === BEGIN_REFLECT || op === END_REFLECT)
        return true;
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

// Returns { version, num, den, mag, pages: [{ start, end, counts }], fonts: Map, complete }.
// A page is listed once its EOP has been seen.
export function parseXdv(bytes) {
    const r = new Reader(bytes);
    const doc = { version: 0, num: 25400000, den: 473628672, mag: 1000,
                  pages: [], fonts: new Map(), complete: false };
    const onFontDef = def => doc.fonts.set(def.id, def);
    try {
        if (r.u8() !== PRE) throw new Error('not a DVI file');
        doc.version = r.u8();
        doc.num = r.u32(); doc.den = r.u32(); doc.mag = r.u32();
        r.skip(r.u8());

        for (;;) {
            const op = r.u8();
            if (op === NOP) continue;
            if (op >= FNT_DEF1 && op < PRE || op === XDV_NATIVE_FONT_DEF) {
                skipOperands(r, op, doc.version, onFontDef);
                continue;
            }
            if (op === POST) break;
            if (op !== BOP) throw new Error(`unexpected opcode ${op} at ${r.pos - 1}`);
            const start = r.pos - 1;
            const counts = [];
            for (let i = 0; i < 10; i++) counts.push(r.s32());
            r.skip(4);
            for (;;) {
                const op = r.u8();
                if (op === EOP) break;
                if (!skipOperands(r, op, doc.version, onFontDef))
                    throw new Error(`unexpected opcode ${op} at ${r.pos - 1}`);
            }
            doc.pages.push({ start, end: r.pos, counts });
        }
        doc.complete = true;
    } catch (err) {
        if (!(err instanceof Truncated)) throw err;
    }
    return doc;
}

// Size of a DVI unit in big points (1/72 in).
export function unitInBp(doc) {
    return doc.num / doc.den * doc.mag / 1000 * 1e-7 / 0.0254 * 72;
}

// Page size from "papersize=" or "pdf:pagesize" specials, in DVI units.
function parsePageSize(special, doc) {
    let m = /^\s*pdf:\s*pagesize\s+width\s+([\d.]+)\s*(\w+)\s+height\s+([\d.]+)\s*(\w+)/.exec(special);
    if (!m) {
        m = /^\s*papersize\s*=\s*([\d.]+)\s*(\w+)\s*,\s*([\d.]+)\s*(\w+)/.exec(special);
        if (!m) return null;
    }
    const bpPer = { pt: 72 / 72.27, bp: 1, in: 72, cm: 72 / 2.54, mm: 72 / 25.4, truept: 72 / 72.27 };
    const ub = unitInBp(doc);
    const toUnits = (v, unit) => parseFloat(v) * (bpPer[unit] ?? 1) / ub;
    return { width: toUnits(m[1], m[2]), height: toUnits(m[3], m[4]) };
}

// Colors from xcolor/dvipdfmx "color push/pop/set" specials, as CSS colors.
function parseColor(spec) {
    const t = spec.trim().split(/\s+/);
    const n = t.slice(1).map(parseFloat);
    const c = v => Math.round(Math.min(1, Math.max(0, v)) * 255);
    switch (t[0]) {
        case 'rgb': return `rgb(${c(n[0])},${c(n[1])},${c(n[2])})`;
        case 'gray': return `rgb(${c(n[0])},${c(n[0])},${c(n[0])})`;
        case 'cmyk': {
            const k = n[3];
            return `rgb(${c((1 - n[0]) * (1 - k))},${c((1 - n[1]) * (1 - k))},${c((1 - n[2]) * (1 - k))})`;
        }
        default: return null;
    }
}

// Affine transforms [a, b, c, d, e, f]: (x, y) → (a x + c y + e, b x + d y + f).
// compose(m1, m2) applies m1 first.
const IDENTITY = [1, 0, 0, 1, 0, 0];

function compose(m1, m2) {
    const [a1, b1, c1, d1, e1, f1] = m1, [a2, b2, c2, d2, e2, f2] = m2;
    return [a2 * a1 + c2 * b1, b2 * a1 + d2 * b1,
            a2 * c1 + c2 * d1, b2 * c1 + d2 * d1,
            a2 * e1 + c2 * f1 + e2, b2 * e1 + d2 * f1 + f2];
}

const translate = (x, y) => [1, 0, 0, 1, x, y];
const scale = (sx, sy) => [sx, 0, 0, sy, 0, 0];
const rotate = deg => {
    const t = deg * Math.PI / 180, cos = Math.cos(t), sin = Math.sin(t);
    return [cos, sin, -sin, cos, 0, 0]; // counterclockwise, y up
};

// Dimension in bp, e.g. "85.35826pt"
function toBp(value, unit) {
    const bpPer = { pt: 72 / 72.27, bp: 1, in: 72, cm: 72 / 2.54, mm: 72 / 25.4, pc: 12 * 72 / 72.27,
                    dd: 1238 / 1157 * 72 / 72.27, cc: 12 * 1238 / 1157 * 72 / 72.27, sp: 72 / 72.27 / 65536 };
    return parseFloat(value) * (bpPer[unit.replace(/^true/, '')] ?? 1);
}

// Transformation keys of dvipdfmx specials (see spc_util.c), as a matrix in
// bp, y up. bbox is the rectangle the width/height keys refer to.
function parseTransform(keys, bbox = null) {
    const num = '([-+\\d.]+)';
    const get = (key, pattern = num) => new RegExp(`(?:^|\\s)${key}\\s+${pattern}`).exec(keys);
    const dim = key => {
        const m = get(key, `${num}\\s*(true)?(pt|bp|in|cm|mm|pc|dd|cc|sp)`);
        return m ? toBp(m[1], m[3]) : null;
    };
    const k = key => { const m = get(key); return m ? +m[1] : null; };

    let sx = k('xscale') ?? k('scale') ?? 1, sy = k('yscale') ?? k('scale') ?? 1;
    const width = dim('width'), height = dim('height');
    if (bbox && (width !== null || height !== null)) {
        const bw = bbox[2] - bbox[0], bh = bbox[3] - bbox[1];
        sx = width !== null ? width / bw : height / bh;
        sy = height !== null ? height / bh : width / bw;
    }
    let m = bbox ? translate(-bbox[0], -bbox[1]) : IDENTITY;
    m = compose(m, scale(sx, sy));
    const angle = k('rotate');
    if (angle !== null) m = compose(m, rotate(angle));
    const matrix = get('matrix', Array(6).fill(num).join('\\s+'));
    if (matrix) m = compose(m, matrix.slice(1).map(Number));
    return m;
}

// Pictures, "pdf:image <keys> (file)", in two flavours:
// - from \XeTeXpicfile / \XeTeXpdffile (pic_out in xetex-shipout.c):
//   "matrix a b c d tx ty page n [pagebox box]";
// - from graphicx (xetex.def), dvipdfmx style:
//   "bbox llx lly urx ury clip 0|1 width w ...", placing the lower-left
//   corner of bbox at the current point, scaled to width/height.
// Returns { matrix, clip, page, pagebox, file }: matrix maps the image space
// (bp, y up) to the current point (bp, y up); clip is a rectangle of the image
// space, or null.
function parseImage(special) {
    const m = /^\s*pdf:image\s+(.*)\((.*)\)\s*$/s.exec(special);
    if (!m) return null;
    const keys = m[1];
    const bbox = /(?:^|\s)bbox\s+(\S+)\s+(\S+)\s+(\S+)\s+(\S+)/.exec(keys)?.slice(1).map(Number) ?? null;
    return {
        matrix: parseTransform(keys, bbox),
        clip: bbox && /(?:^|\s)clip\s+1/.test(keys) ? bbox : null,
        page: Math.max(1, +(/page\s+(\d+)/.exec(keys)?.[1] ?? 1)),
        pagebox: /pagebox\s+(\w+)/.exec(keys)?.[1] ?? 'cropbox',
        file: m[2].replace(/^\.\//, ''),
    };
}

// Interpret one page. metrics(def) must return the TFM metrics of a TFM font
// (see tfm.js), or null if unknown (characters then have zero width).
//
// Returns { width, height, items } with items:
// - { type: 'glyph', font, glyph, x, y }  (glyph id for native fonts, char code for TFM fonts)
// - { type: 'rule', x, y, width, height }  (y is the top edge)
// - { type: 'color', color }  (CSS color, or null for the default)
// - { type: 'image', x, y, file, page, pagebox, matrix, clip }  (see parseImage)
// Glyphs, rules and images also have a ctm: the transformation (in DVI
// units, y down) set by graphics specials, or null for the identity.
export function interpretPage(bytes, doc, pageIndex, metrics) {
    const page = doc.pages[pageIndex];
    const r = new Reader(bytes, page.start + 45);
    // The DVI origin is one inch from the top-left corner.
    const inch = 72 / unitInBp(doc);
    let h = 0, v = 0, w = 0, x = 0, y = 0, z = 0;
    const stack = [];
    let font = null;
    const colorStack = [];
    let size = { width: 8.5 * inch, height: 11 * inch };
    const items = [];
    let ctm = null;
    const ctmStack = [];
    const unit = unitInBp(doc);

    // Apply a transform given in bp, y up, around the current point.
    const transform = m => {
        const [a, b, c, d, e, f] = m;
        const px = h + inch, py = v + inch;
        const local = compose(compose(translate(-px, -py), [a, -b, -c, d, e / unit, -f / unit]),
                              translate(px, py));
        ctm = compose(local, ctm ?? IDENTITY);
    };

    const charWidth = (code) => {
        if (!font || font.kind !== 'tfm') return 0;
        const m = metrics(font);
        return m ? m.width(code, font.scale) : 0;
    };
    const setChar = (code, move) => {
        if (font) items.push({ type: 'glyph', font, glyph: code, x: h + inch, y: v + inch, ctm });
        if (move) h += charWidth(code);
    };
    const rule = (move) => {
        const height = r.s32(), width = r.s32();
        if (height > 0 && width > 0)
            items.push({ type: 'rule', x: h + inch, y: v + inch - height, width, height, ctm });
        if (move) h += width;
    };
    const special = (text) => {
        const ps = parsePageSize(text, doc);
        if (ps) { size = ps; return; }
        const image = parseImage(text);
        if (image) { items.push({ type: 'image', x: h + inch, y: v + inch, ...image, ctm }); return; }
        // Graphics state (graphicx scaling and rotation, see xetex.def)
        let g;
        if ((g = /^\s*(?:pdf:btrans|x:gsave)\b(.*)$/s.exec(text))) {
            ctmStack.push(ctm);
            if (g[1].trim()) transform(parseTransform(g[1]));
            return;
        }
        if (/^\s*(?:pdf:etrans|x:grestore)\b/.test(text)) { ctm = ctmStack.pop() ?? null; return; }
        if ((g = /^\s*x:scale\s+(\S+)\s+(\S+)/.exec(text))) { transform(scale(+g[1], +g[2])); return; }
        if ((g = /^\s*x:rotate\s+(\S+)/.exec(text))) { transform(rotate(+g[1])); return; }
        const m = /^\s*color\s+(push|pop|set)\s*(.*)$/.exec(text);
        if (!m) return;
        if (m[1] === 'pop') colorStack.pop();
        else if (m[1] === 'push') colorStack.push(parseColor(m[2]));
        else colorStack.splice(0, colorStack.length, parseColor(m[2]));
        items.push({ type: 'color', color: colorStack.at(-1) ?? null });
    };
    const glyphs = (withText) => {
        if (withText) r.skip(2 * r.u16());
        const width = r.s32(), n = r.u16();
        const dx = [], dy = [];
        for (let i = 0; i < n; i++) { dx.push(r.s32()); dy.push(r.s32()); }
        for (let i = 0; i < n; i++) {
            const glyph = r.u16();
            if (font) items.push({ type: 'glyph', font, glyph, x: h + dx[i] + inch, y: v + dy[i] + inch, ctm });
        }
        h += width;
    };

    for (;;) {
        const op = r.u8();
        if (op < SET1) { setChar(op, true); continue; }
        if (op >= FNT_NUM_0 && op < FNT1) { font = doc.fonts.get(op - FNT_NUM_0) ?? null; continue; }
        switch (op) {
            case SET1: case SET1 + 1: case SET1 + 2: case SET1 + 3:
                setChar(r.uN(op - SET1 + 1), true); break;
            case SET_RULE: rule(true); break;
            case PUT1: case PUT1 + 1: case PUT1 + 2: case PUT1 + 3:
                setChar(r.uN(op - PUT1 + 1), false); break;
            case PUT_RULE: rule(false); break;
            case NOP: break;
            case EOP: return { ...size, items };
            case PUSH: stack.push([h, v, w, x, y, z]); break;
            case POP: [h, v, w, x, y, z] = stack.pop(); break;
            case RIGHT1: case RIGHT1 + 1: case RIGHT1 + 2: case RIGHT1 + 3:
                h += r.sN(op - RIGHT1 + 1); break;
            case W0: h += w; break;
            case W0 + 1: case W0 + 2: case W0 + 3: case W0 + 4:
                w = r.sN(op - W0); h += w; break;
            case X0: h += x; break;
            case X0 + 1: case X0 + 2: case X0 + 3: case X0 + 4:
                x = r.sN(op - X0); h += x; break;
            case DOWN1: case DOWN1 + 1: case DOWN1 + 2: case DOWN1 + 3:
                v += r.sN(op - DOWN1 + 1); break;
            case Y0: v += y; break;
            case Y0 + 1: case Y0 + 2: case Y0 + 3: case Y0 + 4:
                y = r.sN(op - Y0); v += y; break;
            case Z0: v += z; break;
            case Z0 + 1: case Z0 + 2: case Z0 + 3: case Z0 + 4:
                z = r.sN(op - Z0); v += z; break;
            case FNT1: case FNT1 + 1: case FNT1 + 2: case FNT1 + 3:
                font = doc.fonts.get(r.uN(op - FNT1 + 1)) ?? null; break;
            case XXX1: case XXX1 + 1: case XXX1 + 2: case XXX1 + 3:
                special(r.string(r.uN(op - XXX1 + 1))); break;
            case FNT_DEF1: case FNT_DEF1 + 1: case FNT_DEF1 + 2: case FNT_DEF1 + 3:
                readFontDef(r, op); break; // already collected by parseXdv
            case XDV_NATIVE_FONT_DEF: readNativeFontDef(r, doc.version); break;
            case XDV_GLYPHS: glyphs(false); break;
            case XDV_TEXT_GLYPHS: glyphs(true); break;
            case BEGIN_REFLECT: case END_REFLECT: break; // TODO: TeX--XeT
            default: throw new Error(`unexpected opcode ${op} at ${r.pos - 1}`);
        }
    }
}
