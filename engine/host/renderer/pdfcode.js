// Graphic state and interpretation of PDF code (pdf:code, pdf:literal...,
// form XObjects, patterns), producing display list items. Port of
// dvi_gstate.c, dvi_pdfcode.c, dvi_paint.c and dvi_xobject.c of texpresso.
//
// Matrices are [a, b, c, d, e, f]: (x, y) → (a x + c y + e, b x + d y + f);
// compose(m1, m2) applies m1 first (fz_concat). The ctm of the graphic state
// maps user space (bp, y up) to the page (bp, y down, origin at the top-left).
//
// Items of the display list (paths are lists of ['M', x, y], ['L', x, y],
// ['C', x1, y1, x2, y2, x3, y3], ['Z'], in the coordinates their ctm maps):
// - { type: 'fill', path, evenOdd, ctm, paint, alpha, blend }
// - { type: 'stroke', path, ctm, paint, alpha, blend, width, cap, join, miter, dash, phase }
// - { type: 'glyph', font, glyph, ctm, color, alpha, blend }
// - { type: 'image', ctm, file, xf, alpha }
// - { type: 'shade', shading, ctm, alpha, blend }
// - { type: 'clip', path, evenOdd, ctm }: pushes a clip;
// - { type: 'group', alpha, blend }: pushes a transparency group;
// - { type: 'mask', items, luminosity, backdrop }: pushes a soft mask;
// - { type: 'pop' }: pops the last pushed clip, group or mask.
// paint is { color } (a CSS color) or { color, pattern } where pattern is
// { type: 1, items, bbox, xstep, ystep, ptm } (tiling, items in pattern space)
// or { type: 2, shading, ptm }.

import { PdfName, PdfDict, parseContent } from './pdfobj.js';
import { cssColor, componentsToRgb } from './color.js';
import { loadColorSpace } from './shading.js';

export const IDENTITY = [1, 0, 0, 1, 0, 0];

export function compose(m1, m2) {
    const [a1, b1, c1, d1, e1, f1] = m1, [a2, b2, c2, d2, e2, f2] = m2;
    return [a2 * a1 + c2 * b1, b2 * a1 + d2 * b1,
            a2 * c1 + c2 * d1, b2 * c1 + d2 * d1,
            a2 * e1 + c2 * f1 + e2, b2 * e1 + d2 * f1 + f2];
}

export function invert(m) {
    const [a, b, c, d, e, f] = m;
    const det = a * d - b * c;
    if (!det) return null;
    return [d / det, -b / det, -c / det, a / det, (c * f - d * e) / det, (b * e - a * f) / det];
}

export const translate = (x, y) => [1, 0, 0, 1, x, y];
export const scale = (sx, sy) => [sx, 0, 0, sy, 0, 0];
export const rotate = deg => {
    const t = deg * Math.PI / 180, cos = Math.cos(t), sin = Math.sin(t);
    return [cos, sin, -sin, cos, 0, 0]; // counterclockwise, y up
};
export const preTranslate = (m, x, y) => compose(translate(x, y), m);

const warned = new Set();
export function warnOnce(message) {
    if (warned.has(message)) return;
    warned.add(message);
    console.warn(`renderer: ${message}`);
}

const DEVICE_RGB = { n: 3, pattern: false, toRgb: c => componentsToRgb(c) };
const DEVICE_GRAY = { n: 1, pattern: false, toRgb: c => componentsToRgb(c) };
const DEVICE_CMYK = { n: 4, pattern: false, toRgb: c => componentsToRgb(c) };

export function newGraphicState(ctm) {
    return {
        ctm,
        lineWidth: 1, lineCap: 0, lineJoin: 0, miterLimit: 10, dash: [], dashPhase: 0,
        fill: [0, 0, 0], stroke: [0, 0, 0],
        fillCs: DEVICE_GRAY, strokeCs: DEVICE_GRAY,
        fillPattern: null, strokePattern: null,
        fillAlpha: 1, strokeAlpha: 1, blend: 'source-over',
        clipDepth: 0, colorLocked: false,
    };
}

// Set the colors from the color stacks ({ fill, stroke } or null)
export function setStackColor(gs, color) {
    if (gs.colorLocked) return;
    gs.fill = color?.fill ?? [0, 0, 0];
    gs.stroke = color?.stroke ?? [0, 0, 0];
    gs.fillCs = gs.strokeCs = DEVICE_RGB;
    gs.fillPattern = gs.strokePattern = null;
}

// The interpretation state of a content (page, form or pattern cell):
// - gs, gsStack: graphic state and its stack (q/Q, pdf:btrans/etrans...);
// - base: the default coordinate space, for patterns;
// - resources: the resource dictionary of the content (or null for pages);
// DVI contents add the registers, the font and the origin (see xdv.js).
export function newState(ctm, base, resources) {
    return { gs: newGraphicState(ctm), gsStack: [], base, resources };
}

// A state for a sub-content (form XObject or pattern cell)
export function enterSubstate(st, ctm, resources) {
    return { ...newState(ctm, ctm, resources ?? st.resources), gs: { ...st.gs, ctm } };
}

// The context of interpretation, shared by a page and its sub-contents:
// - out: the display list being produced, null when nothing is drawn (the
//   content of a form being recorded);
// - path, pathClip: the current path, and pending clipping (W / W*);
// - replayDepth: nesting of forms and patterns;
// - replayDvi(st, start, end): interpret a form recorded from DVI.
export function newContext(store, replayDvi) {
    return { store, out: [], path: [], pathClip: 0, replayDepth: 0, replayDvi, patterns: new Map() };
}

export function emit(dc, item) {
    if (dc.out) dc.out.push(item);
}

export function gsPush(st) {
    if (st.gsStack.length >= 256) {
        warnOnce('graphic state stack overflow');
        return false;
    }
    st.gsStack.push({ ...st.gs });
    return true;
}

export function popClips(dc, from, to) {
    for (let i = to; i < from; i++) emit(dc, { type: 'pop' });
}

export function gsPop(dc, st) {
    if (!st.gsStack.length) {
        warnOnce('graphic state stack underflow');
        return false;
    }
    const depth = st.gs.clipDepth;
    st.gs = st.gsStack.pop();
    popClips(dc, depth, st.gs.clipDepth);
    return true;
}

export function lookupResource(dc, st, category, name) {
    const { store } = dc;
    const local = st.resources && store.get(store.get(st.resources, category), name);
    return local ?? store.get(store.get(store.pageResources, category), name);
}

export const rectPath = (x0, y0, x1, y1) =>
    [['M', x0, y0], ['L', x1, y0], ['L', x1, y1], ['L', x0, y1], ['Z']];

// Clip to a rectangle (not counted in the clip depth of the state)
export function clipRect(dc, rect, ctm) {
    emit(dc, { type: 'clip', path: rectPath(...rect), evenOdd: false, ctm });
}

/************/
/* Painting */
/************/

function paintOf(dc, st, pattern, color) {
    const css = cssColor(color);
    if (!pattern) return { color: css };
    const p = loadPattern(dc, st, pattern, color);
    return p ? { color: css, pattern: p } : null;
}

// The pattern of a fill or stroke: tiling cells are interpreted once per
// pattern and color.
function loadPattern(dc, st, pat, color) {
    const { store } = dc;
    const get = key => store.get(pat, key);
    const ptm = compose(numbers(get('Matrix'), IDENTITY), st.base);
    if (get('PatternType') === 2)
        return { type: 2, shading: get('Shading'), ptm };
    const bbox = numbers(get('BBox'), null);
    const xstep = Math.abs(get('XStep') ?? 0), ystep = Math.abs(get('YStep') ?? 0);
    if (!bbox || !xstep || !ystep || dc.replayDepth >= 16) return null;
    const uncolored = get('PaintType') === 2;
    const key = uncolored ? color.join() : '';
    let cells = dc.patterns.get(pat);
    if (!cells) dc.patterns.set(pat, cells = new Map());
    if (!cells.has(key)) {
        const sub = newState(IDENTITY, IDENTITY, get('Resources') ?? st.resources);
        sub.gs.clipDepth = 0;
        if (uncolored) {
            // Uncolored pattern: the color is given when the pattern is selected
            sub.gs.fill = sub.gs.stroke = color;
            sub.gs.fillCs = sub.gs.strokeCs = DEVICE_RGB;
            sub.gs.colorLocked = true;
        }
        const items = withOutput(dc, [], () => runPdfCode(dc, sub, pat.stream ?? ''));
        cells.set(key, items);
    }
    return { type: 1, items: cells.get(key), bbox, xstep, ystep, ptm };
}

// Run f with dc.out set to items, the path saved; returns items
export function withOutput(dc, items, f) {
    const { out, path, pathClip } = dc;
    dc.out = items;
    dc.path = [];
    dc.pathClip = 0;
    dc.replayDepth += 1;
    try {
        f();
    } finally {
        dc.out = out;
        dc.path = path;
        dc.pathClip = pathClip;
        dc.replayDepth -= 1;
    }
    return items;
}

const PAINT_FILL = 1, PAINT_STROKE = 2, PAINT_EVEN_ODD = 4, PAINT_CLOSE = 8;

// Finish the current path: paint it, then apply pending clipping
function paint(dc, st, op) {
    const path = dc.path, gs = st.gs;
    if (op & PAINT_CLOSE) path.push(['Z']);
    if (dc.out && path.length) {
        if (op & PAINT_FILL) {
            const paint = paintOf(dc, st, gs.fillPattern, gs.fill);
            if (paint)
                emit(dc, { type: 'fill', path, evenOdd: !!(op & PAINT_EVEN_ODD), ctm: gs.ctm,
                           paint, alpha: gs.fillAlpha, blend: gs.blend });
        }
        if (op & PAINT_STROKE) {
            const paint = paintOf(dc, st, gs.strokePattern, gs.stroke);
            if (paint)
                emit(dc, { type: 'stroke', path, ctm: gs.ctm, paint, alpha: gs.strokeAlpha, blend: gs.blend,
                           width: gs.lineWidth, cap: gs.lineCap, join: gs.lineJoin,
                           miter: gs.miterLimit, dash: gs.dash, phase: gs.dashPhase });
        }
        if (dc.pathClip) {
            emit(dc, { type: 'clip', path, evenOdd: dc.pathClip === 2, ctm: gs.ctm });
            gs.clipDepth += 1;
        }
    }
    dc.path = [];
    dc.pathClip = 0;
}

// Fill a path (rules), keeping the current path
export function fillPath(dc, st, path) {
    const saved = [dc.path, dc.pathClip];
    dc.path = path;
    dc.pathClip = 0;
    paint(dc, st, PAINT_FILL);
    [dc.path, dc.pathClip] = saved;
}

const numbers = (v, d) => Array.isArray(v) && v.every(x => typeof x === 'number') ? v : d;

/******************************/
/* External graphic state     */
/******************************/

const BLEND_MODES = {
    Normal: 'source-over', Compatible: 'source-over', Multiply: 'multiply', Screen: 'screen',
    Overlay: 'overlay', Darken: 'darken', Lighten: 'lighten', ColorDodge: 'color-dodge',
    ColorBurn: 'color-burn', HardLight: 'hard-light', SoftLight: 'soft-light',
    Difference: 'difference', Exclusion: 'exclusion', Hue: 'hue', Saturation: 'saturation',
    Color: 'color', Luminosity: 'luminosity',
};

function applySoftMask(dc, st, smask) {
    const { store } = dc;
    smask = store.resolve(smask);
    if (!dc.out || !(smask instanceof PdfDict)) return;
    const form = store.get(smask, 'G');
    if (!(form instanceof PdfDict)) return;
    const luminosity = store.get(smask, 'S')?.name !== 'Alpha';
    const bc = numbers(store.get(smask, 'BC'), null);
    const sub = { ...st, gs: { ...newGraphicState(st.gs.ctm), clipDepth: st.gs.clipDepth } };
    const items = withOutput(dc, [], () => drawForm(dc, sub, form, st.gs.ctm, true));
    emit(dc, { type: 'mask', items, luminosity, backdrop: bc ? componentsToRgb(bc) : [0, 0, 0] });
    // The mask applies until the graphic state is restored
    st.gs.clipDepth += 1;
}

// The "gs" operator
function applyExtGState(dc, st, name) {
    const { store } = dc;
    const dict = lookupResource(dc, st, 'ExtGState', name);
    if (!(dict instanceof PdfDict)) {
        warnOnce(`unknown graphic state ${name}`);
        return;
    }
    const gs = st.gs;
    for (const [key, raw] of dict.entries()) {
        const val = store.resolve(raw);
        switch (key) {
            case 'LW': gs.lineWidth = val; break;
            case 'LC': gs.lineCap = val; break;
            case 'LJ': gs.lineJoin = val; break;
            case 'ML': gs.miterLimit = val; break;
            case 'D':
                if (Array.isArray(val)) {
                    gs.dash = numbers(store.resolve(val[0]), []);
                    gs.dashPhase = val[1] ?? 0;
                }
                break;
            case 'CA': gs.strokeAlpha = Math.min(1, Math.max(0, val)); break;
            case 'ca': gs.fillAlpha = Math.min(1, Math.max(0, val)); break;
            case 'BM': {
                const mode = Array.isArray(val) ? store.resolve(val[0]) : val;
                gs.blend = BLEND_MODES[mode?.name] ?? 'source-over';
                break;
            }
            case 'SMask': applySoftMask(dc, st, val); break;
        }
    }
}

/***************************/
/* Color spaces            */
/***************************/

function colorSpace(dc, st, name) {
    switch (name) {
        case 'DeviceGray': case 'G': return DEVICE_GRAY;
        case 'DeviceRGB': case 'RGB': return DEVICE_RGB;
        case 'DeviceCMYK': case 'CMYK': return DEVICE_CMYK;
    }
    const obj = lookupResource(dc, st, 'ColorSpace', name);
    return loadColorSpace(dc.store, obj ?? new PdfName(name));
}

function initialColor(cs) {
    if (cs.pattern || cs.n === 0) return [0, 0, 0];
    return cs.toRgb(Array(cs.n).fill(cs.subtractive ? 1 : 0));
}

/*******************/
/* Form XObjects   */
/*******************/

// Draw a form XObject, with its coordinate space mapped by ctm
export function drawForm(dc, st, form, ctm, mask = false) {
    const { store } = dc;
    if (!dc.out || dc.replayDepth >= 16) return;
    const fromDvi = form.dvi;
    if (!fromDvi && form.stream === null) return;
    ctm = compose(numbers(store.get(form, 'Matrix'), IDENTITY), ctm);
    const bbox = numbers(store.get(form, 'BBox'), null);
    const group = store.get(form, 'Group');
    const sub = enterSubstate(st, ctm, store.get(form, 'Resources'));
    let clipped = false, grouped = false;
    if (bbox && bbox[2] > bbox[0] && bbox[3] > bbox[1]) {
        clipRect(dc, bbox, ctm);
        clipped = true;
    }
    if (mask) {
        sub.gs.fillAlpha = sub.gs.strokeAlpha = 1;
        sub.gs.blend = 'source-over';
    } else if (group instanceof PdfDict) {
        // Transparency group: the current alpha and blend mode apply to the
        // group as a whole
        emit(dc, { type: 'group', alpha: st.gs.fillAlpha, blend: st.gs.blend });
        grouped = true;
        sub.gs.fillAlpha = sub.gs.strokeAlpha = 1;
        sub.gs.blend = 'source-over';
    }
    const out = dc.out;
    withOutput(dc, out, () => {
        if (fromDvi) dc.replayDvi(sub, fromDvi);
        else runPdfCode(dc, sub, form.stream);
        // Including the clips left by unbalanced q/Q
        popClips(dc, sub.gs.clipDepth, st.gs.clipDepth);
    });
    if (grouped) emit(dc, { type: 'pop' });
    if (clipped) emit(dc, { type: 'pop' });
}

// Draw a XObject of the store (form or named image); xf is the
// transformation of pdf:uxobj, if any
export function drawXObject(dc, st, xobj, ctm, xf = null) {
    if (!dc.out) return;
    if (xobj.file !== undefined) {
        // Image defined by pdf:image @name
        const spec = { ...xobj.xf };
        if (xf) {
            if (!isNaN(xf.width)) spec.width = xf.width;
            if (!isNaN(xf.height)) spec.height = xf.height;
            ctm = compose(xf.ctm, ctm);
        }
        emit(dc, { type: 'image', ctm, file: xobj.file, xf: spec, alpha: st.gs.fillAlpha });
    } else if (dc.store.get(xobj, 'Subtype')?.name === 'Image') {
        warnOnce('image XObjects defined in PDF code are not supported');
    } else {
        if (xf) ctm = compose(xf.ctm, ctm);
        drawForm(dc, st, xobj, ctm);
    }
}

/****************************/
/* Interpretation of PDF    */
/****************************/

export function runPdfCode(dc, st, code) {
    let cp = [0, 0]; // current point, for the v operator
    let start = [0, 0];
    const path = () => dc.path;
    parseContent(code, (op, args) => {
        const gs = st.gs;
        const n = k => {
            if (args.length !== k || args.some(a => typeof a !== 'number'))
                throw new Error(`${op}: expecting ${k} numbers`);
            return args;
        };
        switch (op) {
            /* Graphic state */
            case 'q': gsPush(st); break;
            case 'Q': gsPop(dc, st); break;
            case 'cm': gs.ctm = compose(n(6), gs.ctm); break;
            case 'w': gs.lineWidth = n(1)[0]; break;
            case 'j': gs.lineJoin = n(1)[0]; break;
            case 'J': gs.lineCap = n(1)[0]; break;
            case 'M': gs.miterLimit = n(1)[0]; break;
            case 'd':
                gs.dash = numbers(args[0], []);
                gs.dashPhase = typeof args[1] === 'number' ? args[1] : 0;
                break;
            case 'gs':
                if (args[0] instanceof PdfName) applyExtGState(dc, st, args[0].name);
                break;
            case 'ri': case 'i': break;

            /* Path construction */
            case 'm': { const [x, y] = n(2); path().push(['M', x, y]); cp = start = [x, y]; break; }
            case 'l': { const [x, y] = n(2); path().push(['L', x, y]); cp = [x, y]; break; }
            case 'c': { const a = n(6); path().push(['C', ...a]); cp = [a[4], a[5]]; break; }
            case 'v': { const a = n(4); path().push(['C', cp[0], cp[1], ...a]); cp = [a[2], a[3]]; break; }
            case 'y': { const a = n(4); path().push(['C', a[0], a[1], a[2], a[3], a[2], a[3]]); cp = [a[2], a[3]]; break; }
            case 'h': path().push(['Z']); cp = start; break;
            case 're': {
                // Not a canvas rect: the direction matters for the non-zero rule
                const [x, y, w, h] = n(4);
                path().push(...rectPath(x, y, x + w, y + h));
                cp = start = [x, y];
                break;
            }

            /* Path painting */
            case 'S': paint(dc, st, PAINT_STROKE); break;
            case 's': paint(dc, st, PAINT_CLOSE | PAINT_STROKE); break;
            case 'f': case 'F': paint(dc, st, PAINT_FILL); break;
            case 'f*': paint(dc, st, PAINT_FILL | PAINT_EVEN_ODD); break;
            case 'B': paint(dc, st, PAINT_FILL | PAINT_STROKE); break;
            case 'B*': paint(dc, st, PAINT_FILL | PAINT_EVEN_ODD | PAINT_STROKE); break;
            case 'b': paint(dc, st, PAINT_CLOSE | PAINT_FILL | PAINT_STROKE); break;
            case 'b*': paint(dc, st, PAINT_CLOSE | PAINT_FILL | PAINT_EVEN_ODD | PAINT_STROKE); break;
            case 'n': paint(dc, st, 0); break;

            /* Clipping, applied by the next painting operator */
            case 'W': dc.pathClip = 1; break;
            case 'W*': dc.pathClip = 2; break;

            /* Colors */
            case 'g': case 'G': case 'rg': case 'RG': case 'k': case 'K': {
                if (gs.colorLocked) break;
                const lower = op.toLowerCase();
                const count = lower === 'g' ? 1 : lower === 'rg' ? 3 : 4;
                const rgb = componentsToRgb(n(count));
                const cs = count === 1 ? DEVICE_GRAY : count === 3 ? DEVICE_RGB : DEVICE_CMYK;
                if (op === lower) { gs.fill = rgb; gs.fillCs = cs; gs.fillPattern = null; }
                else { gs.stroke = rgb; gs.strokeCs = cs; gs.strokePattern = null; }
                break;
            }
            case 'cs': case 'CS': {
                if (gs.colorLocked) break;
                if (!(args[0] instanceof PdfName)) throw new Error(`${op}: expecting a name`);
                const cs = colorSpace(dc, st, args[0].name);
                if (op === 'cs') { gs.fillCs = cs; gs.fill = initialColor(cs); gs.fillPattern = null; }
                else { gs.strokeCs = cs; gs.stroke = initialColor(cs); gs.strokePattern = null; }
                break;
            }
            case 'sc': case 'scn': case 'SC': case 'SCN': {
                if (gs.colorLocked) break;
                const fill = op[0] === 's';
                const cs = fill ? gs.fillCs : gs.strokeCs;
                let pattern = null, comps = args;
                if (args.length && args.at(-1) instanceof PdfName) {
                    const pat = lookupResource(dc, st, 'Pattern', args.at(-1).name);
                    if (pat instanceof PdfDict) pattern = pat;
                    else warnOnce(`unknown pattern ${args.at(-1).name}`);
                    comps = args.slice(0, -1);
                }
                comps = comps.filter(c => typeof c === 'number');
                let rgb = fill ? gs.fill : gs.stroke;
                if (comps.length >= cs.n && (cs.n > 0)) rgb = cs.toRgb(comps);
                if (fill) { gs.fill = rgb; gs.fillPattern = pattern; }
                else { gs.stroke = rgb; gs.strokePattern = pattern; }
                break;
            }

            /* Shadings and XObjects */
            case 'sh': {
                if (!(args[0] instanceof PdfName)) throw new Error('sh: expecting a name');
                if (!dc.out) break;
                const shading = lookupResource(dc, st, 'Shading', args[0].name);
                if (!shading) { warnOnce(`unknown shading ${args[0].name}`); break; }
                emit(dc, { type: 'shade', shading, ctm: gs.ctm, alpha: gs.fillAlpha, blend: gs.blend });
                break;
            }
            case 'Do': {
                if (!(args[0] instanceof PdfName)) throw new Error('Do: expecting a name');
                const xobj = lookupResource(dc, st, 'XObject', args[0].name);
                if (xobj instanceof PdfDict) drawXObject(dc, st, xobj, gs.ctm);
                else warnOnce(`unknown XObject ${args[0].name}`);
                break;
            }

            /* Ignored: marked content, compatibility, type 3 fonts */
            case 'MP': case 'DP': case 'BMC': case 'BDC': case 'EMC':
            case 'BX': case 'EX': case 'd0': case 'd1':
                break;

            default:
                // Text operators are not supported
                warnOnce(`unsupported PDF operator ${op}`);
        }
    }, dc.store, err => warnOnce(`pdf code: ${err.message}`));
}
