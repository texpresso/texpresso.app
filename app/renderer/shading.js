// Color spaces, functions and shadings of PDF code (sh operator and shading
// patterns), drawn with canvas gradients (see dvi_paint.c in texpresso, which
// delegates them to MuPDF).
//
// Supported: axial (type 2) and radial (type 3) shadings, with sampled
// (type 0, uncompressed), exponential (type 2) and stitching (type 3)
// functions.

import { PdfName, PdfDict } from './pdfobj.js';
import { componentsToRgb, cssColor } from './color.js';

const warned = new Set();
function warnOnce(message) {
    if (warned.has(message)) return;
    warned.add(message);
    console.warn(`renderer: ${message}`);
}

const deviceSpaces = {
    DeviceGray: 1, G: 1, CalGray: 1,
    DeviceRGB: 3, RGB: 3, CalRGB: 3,
    DeviceCMYK: 4, CMYK: 4,
};

// A color space: { n, pattern, toRgb(components) }. pattern is set for
// /Pattern and [/Pattern base]; base is then the space of uncolored patterns.
export function loadColorSpace(store, cs, resources = null) {
    cs = store.resolve(cs);
    if (cs instanceof PdfName) {
        const name = cs.name;
        if (name === 'Pattern') return { n: 0, pattern: true, base: null, toRgb: () => [0, 0, 0] };
        if (deviceSpaces[name]) return deviceSpace(deviceSpaces[name]);
        // A name of the resources
        const named = resources && store.get(store.get(resources, 'ColorSpace'), name);
        if (named) return loadColorSpace(store, named, null);
        warnOnce(`unknown color space ${name}`);
        return deviceSpace(1);
    }
    if (Array.isArray(cs) && cs.length) {
        const family = store.resolve(cs[0])?.name;
        switch (family) {
            case 'Pattern': {
                const base = cs.length > 1 ? loadColorSpace(store, cs[1], resources) : null;
                return { n: base ? base.n : 0, pattern: true, base, toRgb: base ? base.toRgb : () => [0, 0, 0] };
            }
            case 'CalRGB': return deviceSpace(3);
            case 'CalGray': return deviceSpace(1);
            case 'Lab': return deviceSpace(3); // TODO
            case 'ICCBased': {
                const n = store.get(cs[1], 'N') ?? 3;
                return deviceSpace(n);
            }
            case 'Separation': case 'DeviceN': {
                const names = store.resolve(cs[1]);
                const n = family === 'Separation' ? 1 : Array.isArray(names) ? names.length : 1;
                const alt = loadColorSpace(store, cs[2], resources);
                const tint = cs[3];
                return { n, pattern: false, subtractive: true, toRgb: c => alt.toRgb(evalFunction(store, tint, c)) };
            }
            case 'Indexed': {
                const base = loadColorSpace(store, cs[1], resources);
                const lookup = store.resolve(cs[3]);
                const bytes = typeof lookup?.bytes === 'string' ? lookup.bytes : lookup?.stream ?? '';
                return {
                    n: 1, pattern: false, toRgb: c => {
                        const i = Math.round(c[0]) * base.n;
                        const comps = [];
                        for (let j = 0; j < base.n; j++) comps.push((bytes.charCodeAt(i + j) || 0) / 255);
                        return base.toRgb(comps);
                    },
                };
            }
            default:
                if (deviceSpaces[family]) return deviceSpace(deviceSpaces[family]);
        }
    }
    warnOnce('unsupported color space');
    return deviceSpace(1);
}

function deviceSpace(n) {
    return { n, pattern: false, toRgb: c => componentsToRgb(c.slice(0, n)) };
}

const num = (v, d = 0) => typeof v === 'number' ? v : d;

// Evaluate a function (or an array of 1-output functions) at the inputs x
export function evalFunction(store, fn, x) {
    fn = store.resolve(fn);
    if (Array.isArray(fn))
        return fn.flatMap(f => evalFunction(store, f, x));
    if (!(fn instanceof PdfDict)) return x;
    const get = key => store.resolve(fn.get(key));
    const domain = get('Domain') ?? [0, 1];
    x = x.map((v, i) => Math.min(num(domain[2 * i + 1], 1), Math.max(num(domain[2 * i]), v)));
    let out;
    switch (get('FunctionType')) {
        case 0: out = sampled(fn, get, x); break;
        case 2: {
            const c0 = get('C0') ?? [0], c1 = get('C1') ?? [1], n = num(get('N'), 1);
            const t = x[0] ** n;
            out = c0.map((v, i) => v + t * (num(c1[i]) - v));
            break;
        }
        case 3: {
            const fns = get('Functions') ?? [], bounds = get('Bounds') ?? [];
            const encode = get('Encode') ?? [];
            const t = x[0];
            let k = 0;
            while (k < bounds.length && t >= bounds[k]) k++;
            const lo = k === 0 ? num(domain[0]) : bounds[k - 1];
            const hi = k === bounds.length ? num(domain[1], 1) : bounds[k];
            const e0 = num(encode[2 * k]), e1 = num(encode[2 * k + 1], 1);
            const u = hi === lo ? e0 : e0 + (t - lo) * (e1 - e0) / (hi - lo);
            out = evalFunction(store, fns[k], [u]);
            break;
        }
        default:
            warnOnce(`unsupported function type ${get('FunctionType')}`);
            out = [x[0]];
    }
    const range = get('Range');
    if (range)
        out = out.map((v, i) => Math.min(num(range[2 * i + 1], 1), Math.max(num(range[2 * i]), v)));
    return out;
}

// Sampled function, 1 input only (shadings), uncompressed data
function sampled(fn, get, x) {
    const size = get('Size') ?? [2], bps = num(get('BitsPerSample'), 8);
    const range = get('Range') ?? [0, 1];
    const n = range.length / 2;
    const data = fn.stream ?? '';
    if (get('Filter')) {
        warnOnce('compressed sampled functions are not supported');
        return Array(n).fill(0);
    }
    const domain = get('Domain') ?? [0, 1];
    const encode = get('Encode') ?? [0, size[0] - 1];
    const decode = get('Decode') ?? range;
    const max = 2 ** bps - 1;
    const sample = (i, j) => {
        const bit = (i * n + j) * bps;
        let v = 0;
        for (let b = 0; b < bps; b++) {
            const p = bit + b;
            v = v * 2 + ((data.charCodeAt(p >> 3) >> (7 - (p & 7))) & 1);
        }
        return v;
    };
    const d0 = num(domain[0]), d1 = num(domain[1], 1);
    let e = num(encode[0]) + (x[0] - d0) * (num(encode[1]) - num(encode[0])) / (d1 - d0 || 1);
    e = Math.min(size[0] - 1, Math.max(0, e));
    const i0 = Math.floor(e), i1 = Math.min(size[0] - 1, i0 + 1), f = e - i0;
    const out = [];
    for (let j = 0; j < n; j++) {
        const s = sample(i0, j) * (1 - f) + sample(i1, j) * f;
        out.push(num(decode[2 * j]) + s * (num(decode[2 * j + 1], 1) - num(decode[2 * j])) / max);
    }
    return out;
}

const SAMPLES = 64;
const BIG = 1e4;

// Paint a shading on ctx, whose transform maps the shading space. The area
// to paint is limited by the current clip (and the BBox of the shading).
// recolor maps its colors (CSS), for dark pages.
export function paintShading(ctx, store, shading, recolor = css => css) {
    shading = store.resolve(shading);
    if (!(shading instanceof PdfDict)) return;
    const get = key => store.resolve(shading.get(key));
    const type = get('ShadingType');
    if (type !== 2 && type !== 3) {
        warnOnce(`unsupported shading type ${type}`);
        return;
    }
    const cs = loadColorSpace(store, get('ColorSpace') ?? new PdfName('DeviceRGB'));
    const coords = (get('Coords') ?? []).map(v => num(v));
    const [t0, t1] = (get('Domain') ?? [0, 1]).map(v => num(v));
    const extend = get('Extend') ?? [false, false];
    const fn = get('Function');
    const color = t => recolor(cssColor(cs.toRgb(evalFunction(store, fn, [t]))));

    ctx.save();
    const bbox = get('BBox');
    if (Array.isArray(bbox) && bbox.length === 4) {
        const [x0, y0, x1, y1] = bbox.map(v => num(v));
        ctx.beginPath();
        ctx.rect(x0, y0, x1 - x0, y1 - y0);
        ctx.clip();
    }

    let gradient;
    ctx.beginPath();
    if (type === 2) {
        const [x0, y0, x1, y1] = coords;
        gradient = ctx.createLinearGradient(x0, y0, x1, y1);
        // The band between the lines perpendicular to the axis, extended
        const dx = x1 - x0, dy = y1 - y0;
        const len = Math.hypot(dx, dy) || 1;
        const big = BIG * Math.max(1, 1 / len);
        const s0 = extend[0] ? -big : 0, s1 = extend[1] ? 1 + big : 1;
        const p = (s, u) => [x0 + s * dx - u * dy, y0 + s * dy + u * dx];
        ctx.moveTo(...p(s0, -big));
        ctx.lineTo(...p(s1, -big));
        ctx.lineTo(...p(s1, big));
        ctx.lineTo(...p(s0, big));
        ctx.closePath();
    } else {
        const [x0, y0, r0, x1, y1, r1] = coords;
        gradient = ctx.createRadialGradient(x0, y0, Math.max(0, r0), x1, y1, Math.max(0, r1));
        // Without extension, only between the circles (assuming one contains
        // the other, as in pgf shadings)
        const outer = r1 >= r0 ? [x1, y1, r1, extend[1]] : [x0, y0, r0, extend[0]];
        const inner = r1 >= r0 ? [x0, y0, r0, extend[0]] : [x1, y1, r1, extend[1]];
        if (outer[3]) ctx.rect(-BIG * (1 + outer[2]), -BIG * (1 + outer[2]),
                               2 * BIG * (1 + outer[2]), 2 * BIG * (1 + outer[2]));
        else ctx.arc(outer[0], outer[1], outer[2], 0, 2 * Math.PI);
        if (!inner[3] && inner[2] > 0) {
            ctx.moveTo(inner[0] + inner[2], inner[1]);
            ctx.arc(inner[0], inner[1], inner[2], 0, 2 * Math.PI);
        }
    }
    for (let i = 0; i <= SAMPLES; i++)
        gradient.addColorStop(i / SAMPLES, color(t0 + (t1 - t0) * i / SAMPLES));
    ctx.fillStyle = gradient;
    ctx.fill('evenodd');
    ctx.restore();
}
