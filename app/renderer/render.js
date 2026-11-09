// Rendering XDV pages on a canvas.
//
//   const viewer = new XdvViewer(loadFile);
//   viewer.update(bytes);                      // possibly incomplete XDV
//   await viewer.renderPage(0, canvas, zoom);  // zoom 1 = 96 dpi
//   await viewer.renderPage(0, canvas, zoom, { width, height })
//
// zoom can also be a function of the page width (in bp), e.g. to fit a width.
// The canvas has devicePixelRatio pixels per CSS pixel, or the given size in
// pixels: the size it is displayed at, so that it is not resampled.

import { XdvScanner, interpretPage } from './xdv.js';
import { FontManager, transformBox } from './fonts.js';
import { ImageManager } from './images.js';
import { compose, invert, scale, preTranslate, warnOnce } from './pdfcode.js';
import { cssColor } from './color.js';
import { paintShading } from './shading.js';

const CSS_PX_PER_BP = 96 / 72;
const CAPS = ['butt', 'round', 'square'];
const JOINS = ['miter', 'round', 'bevel'];

// Visit the items of a display list, including masks and pattern cells
function visit(items, f) {
    for (const item of items) {
        f(item);
        if (item.items) visit(item.items, f);
        if (item.paint?.pattern?.items) visit(item.paint.pattern.items, f);
    }
}

const paths = new WeakMap();
function path2d(path) {
    let p = paths.get(path);
    if (!p) {
        p = new Path2D();
        for (const [op, ...a] of path) {
            if (op === 'M') p.moveTo(a[0], a[1]);
            else if (op === 'L') p.lineTo(a[0], a[1]);
            else if (op === 'C') p.bezierCurveTo(a[0], a[1], a[2], a[3], a[4], a[5]);
            else p.closePath();
        }
        paths.set(path, p);
    }
    return p;
}

const det = m => Math.abs(m[0] * m[3] - m[1] * m[2]);

// Where a picture goes, following dvipdfmx (embed_pdf and embed_image in
// texpresso): returns the matrix from the image space to the user space of
// the image item, and a clip rectangle in image space (or null).
function placeImage(xf, box) {
    const { width: w, height: h, depth } = xf;
    // (a raster image with a bbox, as graphicx's trim, viewport and clip
    // give: placed by it, as a PDF, in the bp of its natural size)
    if (box.kind === 'raster' && !xf.bbox) {
        // Without dimensions, the natural size; otherwise keep the aspect ratio
        let sw = w, sh = h;
        const ar = box.width / box.height;
        if (isNaN(sw) && isNaN(sh)) { sw = box.width; sh = box.height; }
        else if (isNaN(sw)) sw = sh * ar;
        else if (isNaN(sh)) sh = sw / ar;
        return { matrix: compose(scale(sw / box.width, sh / box.height), xf.ctm), clip: null };
    }
    // PDF: scaled from the rotated page box, or the user bbox
    const ref = xf.bbox ?? [box.x, box.y, box.x + box.width, box.y + box.height];
    const bw = ref[2] - ref[0] || 1, bh = ref[3] - ref[1] || 1;
    const d = isNaN(depth) ? 0 : depth;
    let sx = 1, sy = 1, dp = 0;
    if (!isNaN(w) && !isNaN(h)) { sx = w / bw; sy = (h + d) / bh; dp = d; }
    else if (!isNaN(w)) sx = sy = w / bw;
    else if (!isNaN(h)) { sx = sy = (h + d) / bh; dp = d; }
    let m = [sx, 0, 0, sy, 0, -dp];
    if (xf.bbox) m = preTranslate(m, -ref[0], -ref[1]);
    return { matrix: compose(m, xf.ctm), clip: xf.clip && xf.bbox ? xf.bbox : null };
}

// Damage tracking: when a canvas is drawn again at the same size, only the
// region where the items differ from those drawn last time is painted again
// (the items over it drawn on another canvas, then copied).

// Structural equality of two items or of their values
function sameValue(a, b, depth = 0) {
    if (a === b || (a !== a && b !== b)) return true; // (NaN too)
    if (!a || !b || typeof a !== 'object' || typeof b !== 'object' || depth > 8) return false;
    const list = Array.isArray(a) || ArrayBuffer.isView(a);
    if (list !== (Array.isArray(b) || ArrayBuffer.isView(b))) return false;
    if (list) {
        if (a.length !== b.length) return false;
        for (let i = 0; i < a.length; i++)
            if (!sameValue(a[i], b[i], depth + 1)) return false;
        return true;
    }
    if (Object.getPrototypeOf(a) !== Object.getPrototypeOf(b)) return false;
    const keys = Object.keys(a);
    if (keys.length !== Object.keys(b).length) return false;
    for (const k of keys)
        if (!sameValue(a[k], b[k], depth + 1)) return false;
    return true;
}

// (glyphs, nearly all the items, compared quickly: see pdfcode.js)
function sameItem(a, b) {
    if (a.type !== 'glyph' || b.type !== 'glyph') return sameValue(a, b);
    const m = a.ctm, n = b.ctm;
    return a.glyph === b.glyph && m[4] === n[4] && m[5] === n[5] && m[0] === n[0] && m[1] === n[1]
        && m[2] === n[2] && m[3] === n[3] && a.alpha === b.alpha && a.blend === b.blend
        && (a.font === b.font || sameValue(a.font, b.font)) && sameValue(a.color, b.color);
}

const NO_BOX = null; // draws nothing

// The bounds of the points of a path ([op, ...coordinates]) through m
function pathBox(path, m) {
    let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
    for (const c of path)
        for (let i = 1; i + 1 < c.length; i += 2) {
            const x = m[0] * c[i] + m[2] * c[i + 1] + m[4], y = m[1] * c[i] + m[3] * c[i + 1] + m[5];
            x0 = Math.min(x0, x); x1 = Math.max(x1, x);
            y0 = Math.min(y0, y); y1 = Math.max(y1, y);
        }
    return x0 <= x1 ? [x0, y0, x1, y1] : NO_BOX;
}

// The bounds of an item on the page (in bp, y down), NO_BOX, or undefined
// when unknown (it may draw anywhere)
function itemBox(item, fonts) {
    switch (item.type) {
        case 'glyph': {
            // (a face not loaded: unknown, it may have drawn before)
            const box = fonts.glyphBox(item.font, item.glyph);
            return box ? transformBox(box, item.ctm) : box;
        }
        case 'fill':
            return pathBox(item.path, item.ctm);
        case 'stroke': {
            const box = pathBox(item.path, item.ctm);
            if (!box) return box;
            const m = item.ctm, k = Math.max(Math.hypot(m[0], m[1]), Math.hypot(m[2], m[3]));
            const w = item.width * Math.max(item.miter ?? 10, 1) * k / 2;
            return [box[0] - w, box[1] - w, box[2] + w, box[3] + w];
        }
    }
    return undefined;
}

// The region where two lists of items differ: [x0, y0, x1, y1] in bp, NO_BOX
// when they draw the same, or undefined when it is unknown
function damage(before, after, fonts) {
    const n = Math.min(before.length, after.length);
    let start = 0, end = 0;
    while (start < n && sameItem(before[start], after[start])) start++;
    while (end < n - start && sameItem(before[before.length - 1 - end], after[after.length - 1 - end])) end++;
    let box = NO_BOX;
    for (const [items, to] of [[before, before.length - end], [after, after.length - end]])
        for (let i = start; i < to; i++) {
            const b = itemBox(items[i], fonts);
            if (b === undefined) return undefined;
            if (b) box = box ? [Math.min(box[0], b[0]), Math.min(box[1], b[1]),
                                Math.max(box[2], b[2]), Math.max(box[3], b[3])] : b;
        }
    return box;
}

const meets = (a, b) => a[0] < b[2] && b[0] < a[2] && a[1] < b[3] && b[1] < a[3];

// Draws display lists (see pdfcode.js) on a canvas. device maps the page
// (bp) to the pixels of the canvas.
class Painter {
    constructor(canvas, device, env) {
        this.canvas = canvas;
        this.ctx = canvas.getContext('2d');
        this.device = device;
        this.env = env; // { fonts, store, images: Map(item → { drawable, matrix, clip }), recolor }
        // the colors of the dark pages (darkPalette), of all but the images
        this.recolor = env.recolor ?? (css => css);
        this.stack = [];
    }

    transform(ctm) {
        const m = compose(ctm, this.device);
        this.ctx.setTransform(m[0], m[1], m[2], m[3], m[4], m[5]);
        return m;
    }

    layer() {
        const canvas = document.createElement('canvas');
        canvas.width = this.canvas.width;
        canvas.height = this.canvas.height;
        return canvas;
    }

    draw(items) {
        for (const item of items) {
            try {
                this.item(item);
            } catch (err) {
                warnOnce(`cannot draw ${item.type}: ${err.message}`);
            }
        }
    }

    // Close the clips, groups and masks left open
    finish() {
        while (this.stack.length) this.pop();
    }

    pop() {
        const top = this.stack.pop();
        if (!top) return;
        if (top.kind === 'clip') { top.ctx.restore(); return; }
        const layer = this.ctx.canvas;
        this.ctx = top.ctx;
        const ctx = this.ctx;
        if (top.kind === 'mask') {
            const mask = this.renderMask(top.item);
            const lctx = layer.getContext('2d');
            lctx.setTransform(1, 0, 0, 1, 0, 0);
            lctx.globalAlpha = 1;
            lctx.globalCompositeOperation = 'destination-in';
            lctx.drawImage(mask, 0, 0);
        }
        ctx.save();
        ctx.setTransform(1, 0, 0, 1, 0, 0);
        ctx.globalAlpha = top.alpha ?? 1;
        ctx.globalCompositeOperation = top.blend ?? 'source-over';
        ctx.drawImage(layer, 0, 0);
        ctx.restore();
    }

    // A soft mask, as the alpha channel of a canvas
    renderMask({ items, luminosity, backdrop }) {
        const canvas = this.layer();
        // (the alpha from the colors as they are)
        const painter = new Painter(canvas, this.device, { ...this.env, recolor: null });
        if (luminosity) {
            painter.ctx.fillStyle = cssColor(backdrop);
            painter.ctx.fillRect(0, 0, canvas.width, canvas.height);
        }
        painter.draw(items);
        painter.finish();
        if (luminosity && canvas.width && canvas.height) {
            const ctx = painter.ctx;
            ctx.setTransform(1, 0, 0, 1, 0, 0);
            const image = ctx.getImageData(0, 0, canvas.width, canvas.height);
            const d = image.data;
            for (let i = 0; i < d.length; i += 4) {
                d[i + 3] = 0.3 * d[i] + 0.59 * d[i + 1] + 0.11 * d[i + 2];
                d[i] = d[i + 1] = d[i + 2] = 0;
            }
            ctx.putImageData(image, 0, 0);
        }
        return canvas;
    }

    // Set the fill or stroke style; m is the transformation of the item
    style(paint, m, key) {
        const ctx = this.ctx;
        const pattern = paint.pattern && this.pattern(paint.pattern, m);
        ctx[key] = pattern ?? this.recolor(paint.color);
    }

    // A canvas pattern, mapped to the current transformation m
    pattern(p, m) {
        const inv = invert(m);
        if (!inv) return null;
        if (p.type === 2) {
            // Shading pattern: drawn on the whole canvas, in device space
            const canvas = this.layer();
            const ctx = canvas.getContext('2d');
            const t = compose(p.ptm, this.device);
            ctx.setTransform(t[0], t[1], t[2], t[3], t[4], t[5]);
            paintShading(ctx, this.env.store, p.shading, this.recolor);
            const pattern = this.ctx.createPattern(canvas, 'no-repeat');
            pattern.setTransform(new DOMMatrix(inv));
            return pattern;
        }
        // Tiling pattern: one tile at device resolution
        const t = compose(p.ptm, this.device);
        const { xstep, ystep, bbox } = p;
        const tw = Math.max(1, Math.min(2048, Math.ceil(xstep * Math.hypot(t[0], t[1]))));
        const th = Math.max(1, Math.min(2048, Math.ceil(ystep * Math.hypot(t[2], t[3]))));
        const tile = document.createElement('canvas');
        tile.width = tw;
        tile.height = th;
        const tileScale = scale(tw / xstep, th / ystep);
        // Copies of the cell overlapping the tile
        const i0 = Math.floor(-bbox[2] / xstep), i1 = Math.ceil((xstep - bbox[0]) / xstep);
        const j0 = Math.floor(-bbox[3] / ystep), j1 = Math.ceil((ystep - bbox[1]) / ystep);
        for (let i = Math.max(i0, -4); i <= Math.min(i1, 4); i++)
            for (let j = Math.max(j0, -4); j <= Math.min(j1, 4); j++) {
                const painter = new Painter(tile, compose([1, 0, 0, 1, i * xstep, j * ystep], tileScale), this.env);
                painter.ctx.save();
                painter.transform([1, 0, 0, 1, 0, 0]);
                painter.ctx.beginPath();
                painter.ctx.rect(bbox[0], bbox[1], bbox[2] - bbox[0], bbox[3] - bbox[1]);
                painter.ctx.clip();
                painter.draw(p.items);
                painter.finish();
                painter.ctx.restore();
            }
        const pattern = this.ctx.createPattern(tile, 'repeat');
        // Tile pixels → pattern space → device → current user space
        pattern.setTransform(new DOMMatrix(compose(compose(scale(xstep / tw, ystep / th), t), inv)));
        return pattern;
    }

    composite(alpha, blend) {
        this.ctx.globalAlpha = alpha ?? 1;
        this.ctx.globalCompositeOperation = blend ?? 'source-over';
    }

    item(item) {
        const ctx = this.ctx;
        switch (item.type) {
            case 'fill': {
                const m = this.transform(item.ctm);
                this.composite(item.alpha, item.blend);
                this.style(item.paint, m, 'fillStyle');
                ctx.fill(path2d(item.path), item.evenOdd ? 'evenodd' : 'nonzero');
                break;
            }
            case 'stroke': {
                const m = this.transform(item.ctm);
                this.composite(item.alpha, item.blend);
                this.style(item.paint, m, 'strokeStyle');
                // A width of 0 is the thinnest line: one pixel
                ctx.lineWidth = item.width > 0 ? item.width : 1 / Math.sqrt(det(m) || 1);
                ctx.lineCap = CAPS[item.cap] ?? 'butt';
                ctx.lineJoin = JOINS[item.join] ?? 'miter';
                ctx.miterLimit = item.miter;
                ctx.setLineDash(item.dash.some(d => d > 0) ? item.dash : []);
                ctx.lineDashOffset = item.phase;
                ctx.stroke(path2d(item.path));
                break;
            }
            case 'glyph': {
                const g = this.env.fonts.glyph(item.font, item.glyph);
                if (!g) break;
                const [a, b, c, d] = g.matrix;
                this.transform(compose([a, b, c, d, 0, 0], item.ctm));
                this.composite(item.alpha, item.blend);
                ctx.fillStyle = this.recolor(g.color ?? cssColor(item.color));
                ctx.fill(g.path);
                break;
            }
            case 'image': {
                const placed = this.env.images.get(item);
                if (!placed) break;
                const { drawable: { source, x, y, width, height }, matrix, clip } = placed;
                ctx.save();
                this.transform(compose(matrix, item.ctm));
                this.composite(item.alpha, 'source-over');
                if (clip) {
                    ctx.beginPath();
                    ctx.rect(clip[0], clip[1], clip[2] - clip[0], clip[3] - clip[1]);
                    ctx.clip();
                }
                ctx.translate(x, y + height);
                ctx.scale(width / source.width, -height / source.height);
                ctx.drawImage(source, 0, 0);
                ctx.restore();
                break;
            }
            case 'shade':
                ctx.save();
                this.transform(item.ctm);
                this.composite(item.alpha, item.blend);
                paintShading(ctx, this.env.store, item.shading, this.recolor);
                ctx.restore();
                break;
            case 'clip':
                ctx.save();
                this.transform(item.ctm);
                ctx.clip(path2d(item.path), item.evenOdd ? 'evenodd' : 'nonzero');
                this.stack.push({ kind: 'clip', ctx });
                break;
            case 'group':
            case 'mask': {
                const layer = this.layer();
                this.stack.push({ kind: item.type, ctx, item,
                                  alpha: item.type === 'group' ? item.alpha : 1,
                                  blend: item.type === 'group' ? item.blend : 'source-over' });
                this.ctx = layer.getContext('2d');
                break;
            }
            case 'pop':
                this.pop();
                break;
        }
    }
}

export class XdvViewer {
    constructor(loadFile) {
        this.fonts = new FontManager(loadFile);
        this.images = new ImageManager(loadFile);
        this.scanner = new XdvScanner();
        this.bytes = new Uint8Array(0);
        this.doc = this.scanner.update(this.bytes);
        // Damage tracking (see damage): canvas → what was drawn on it last,
        // { items, width, height }
        this.partialRedraw = true;
        this.drawn = new WeakMap();
    }

    // changedFrom: the offset of the first byte that may differ from the
    // previous update (by default, found by comparing them)
    update(bytes, changedFrom) {
        this.bytes = bytes;
        this.doc = this.scanner.update(bytes, changedFrom);
    }

    get pageCount() {
        return this.doc.pages.length;
    }

    // The page interpreted, without drawing: { width, height, items, links, dests }
    async layout(index) {
        await this.fonts.prepareMetrics(this.doc);
        return interpretPage(this.bytes, this.doc, index, def => this.fonts.metrics(def));
    }

    // The page of a destination (hyperref), or -1
    destPage(name) {
        return this.doc.pages.findIndex(page => page.dests?.includes(name));
    }

    // source: { bytes, doc } to draw in place of the output (ui/overlay.js).
    // The page returned has damage: the region painted again, [x0, y0, x1,
    // y1] in pixels, or null when all was. recolor: the colors of dark
    // pages (darkPalette in color.js), null for those of the document.
    async renderPage(index, canvas, zoom = 1, pixels = null, source = null, recolor = null) {
        const { fonts, images } = this, { doc, bytes } = source ?? this;
        await fonts.prepareMetrics(doc);
        const missing = doc.store.missing = new Set();
        const page = interpretPage(bytes, doc, index, def => fonts.metrics(def));
        if (typeof zoom === 'function') zoom = zoom(page.width);

        // Canvas pixels per bp
        const dpr = globalThis.devicePixelRatio ?? 1;
        const width = pixels?.width ?? Math.ceil(page.width * CSS_PX_PER_BP * zoom * dpr);
        const height = pixels?.height ?? Math.ceil(page.height * CSS_PX_PER_BP * zoom * dpr);
        const kx = width / page.width, ky = height / page.height, k = Math.max(kx, ky);

        const faces = new Set(), pictures = [];
        visit(page.items, item => {
            if (item.type === 'glyph') faces.add(item.font);
            else if (item.type === 'image') pictures.push(item);
        });
        const placed = new Map(); // image item → { drawable, matrix, clip }
        await Promise.all([
            fonts.prepareFaces([...faces]),
            ...pictures.map(async item => {
                if (item.xf.pagebox && item.xf.pagebox !== 'cropbox')
                    warnOnce(`pagebox ${item.xf.pagebox} is not supported, using the crop box`);
                const page = item.xf.page || 1;
                const box = await images.box(item.file, page);
                if (!box) return;
                const { matrix, clip } = placeImage(item.xf, box);
                const pxPerBp = k * Math.sqrt(det(compose(matrix, item.ctm)));
                const drawable = await images.get(item.file, page, pxPerBp);
                if (drawable) placed.set(item, { drawable, matrix, clip });
            }),
        ]);
        // The region to paint again, in pixels (null: all)
        let region = null;
        const last = this.drawn.get(canvas);
        this.drawn.delete(canvas);
        // (drawn with objects then missing: all again)
        if (this.partialRedraw && last && !last.missing.size && last.width === width && last.height === height
            && last.colors === (recolor?.key ?? null)
            && canvas.width === width && canvas.height === height) {
            const box = damage(last.items, page.items, fonts);
            if (box === NO_BOX) region = [0, 0, 0, 0];
            else if (box) {
                // (a margin for the antialiasing)
                const x0 = Math.max(0, Math.floor(box[0] * kx) - 2), y0 = Math.max(0, Math.floor(box[1] * ky) - 2);
                const x1 = Math.min(width, Math.ceil(box[2] * kx) + 2), y1 = Math.min(height, Math.ceil(box[3] * ky) + 2);
                if ((x1 - x0) * (y1 - y0) < width * height / 2)
                    region = x0 < x1 && y0 < y1 ? [x0, y0, x1, y1] : [0, 0, 0, 0];
            }
        }
        page.damage = region;
        if (!region) {
            canvas.width = width;
            canvas.height = height;
            canvas.style.width = `${canvas.width / dpr}px`;
            canvas.style.height = `${canvas.height / dpr}px`;
        }
        if (region && region[0] === region[2]) { // nothing changed
            this.drawn.set(canvas, { items: page.items, width, height, missing, colors: recolor?.key ?? null });
            page.missing = [...missing];
            return page;
        }

        const env = { fonts, store: doc.store, images: placed, recolor };
        const paper = recolor ? recolor('rgb(255,255,255)') : 'white';
        if (!region) {
            const ctx = canvas.getContext('2d');
            ctx.setTransform(1, 0, 0, 1, 0, 0);
            ctx.globalAlpha = 1;
            ctx.globalCompositeOperation = 'source-over';
            ctx.fillStyle = paper;
            ctx.fillRect(0, 0, canvas.width, canvas.height);
            const painter = new Painter(canvas, scale(kx, ky), env);
            ctx.save();
            painter.draw(page.items);
            painter.finish();
            ctx.restore();
        } else {
            // The region drawn on another canvas, at the same place (drawn
            // elsewhere, the glyphs are not antialiased the same, nor cut by a
            // clip), then copied
            const [x0, y0, x1, y1] = region, w = x1 - x0, h = y1 - y0;
            const patch = this.patch ??= document.createElement('canvas');
            if (patch.width < width || patch.height < height) {
                patch.width = Math.max(patch.width, width);
                patch.height = Math.max(patch.height, height);
            }
            const pctx = patch.getContext('2d');
            pctx.setTransform(1, 0, 0, 1, 0, 0);
            pctx.globalAlpha = 1;
            pctx.globalCompositeOperation = 'source-over';
            pctx.fillStyle = paper;
            pctx.fillRect(x0, y0, w, h);
            // the items that draw nowhere near it left out
            const near = [x0 / kx, y0 / ky, x1 / kx, y1 / ky];
            const items = page.items.filter(item => {
                const b = itemBox(item, fonts);
                return b === undefined || (b && meets(b, near));
            });
            const painter = new Painter(patch, scale(kx, ky), env);
            pctx.save();
            painter.draw(items);
            painter.finish();
            pctx.restore();
            const ctx = canvas.getContext('2d');
            ctx.setTransform(1, 0, 0, 1, 0, 0);
            ctx.globalAlpha = 1;
            ctx.globalCompositeOperation = 'source-over'; // (opaque: a copy)
            ctx.drawImage(patch, x0, y0, w, h, x0, y0, w, h);
        }
        if (doc.store.missing === missing) doc.store.missing = null;
        this.drawn.set(canvas, { items: page.items, width, height, missing, colors: recolor?.key ?? null });
        page.missing = [...missing];
        return page;
    }
}
