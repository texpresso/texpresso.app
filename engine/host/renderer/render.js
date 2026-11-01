// Rendering XDV pages on a canvas.
//
//   const viewer = new XdvViewer(loadFile);
//   viewer.update(bytes);                      // possibly incomplete XDV
//   await viewer.renderPage(0, canvas, zoom);  // zoom 1 = 96 dpi
//
// zoom can also be a function of the page width (in bp), e.g. to fit a width.

import { parseXdv, interpretPage, unitInBp } from './xdv.js';
import { FontManager } from './fonts.js';
import { ImageManager } from './images.js';

const CSS_PX_PER_BP = 96 / 72;

export class XdvViewer {
    constructor(loadFile) {
        this.fonts = new FontManager(loadFile);
        this.images = new ImageManager(loadFile);
        this.bytes = new Uint8Array(0);
        this.doc = parseXdv(this.bytes);
    }

    update(bytes) {
        this.bytes = bytes;
        this.doc = parseXdv(bytes);
    }

    get pageCount() {
        return this.doc.pages.length;
    }

    async renderPage(index, canvas, zoom = 1) {
        const { doc, bytes, fonts, images } = this;
        await fonts.prepareMetrics(doc);
        const page = interpretPage(bytes, doc, index, def => fonts.metrics(def));
        if (typeof zoom === 'function') zoom = zoom(page.width * unitInBp(doc));

        // Canvas pixels per DVI unit
        const dpr = globalThis.devicePixelRatio ?? 1;
        const bp = 1 / unitInBp(doc); // DVI units per bp
        const k = CSS_PX_PER_BP * zoom * dpr / bp;

        const drawables = new Map(); // image item → drawable
        await Promise.all([
            fonts.prepareFaces(page.items.filter(i => i.type === 'glyph').map(i => i.font)),
            ...page.items.filter(i => i.type === 'image').map(async item => {
                const [a, b, c, d] = item.matrix;
                const pxPerBp = k * bp * Math.sqrt(Math.abs(a * d - b * c));
                drawables.set(item, await images.get(item, pxPerBp));
            }),
        ]);
        canvas.width = Math.ceil(page.width * k);
        canvas.height = Math.ceil(page.height * k);
        canvas.style.width = `${canvas.width / dpr}px`;
        canvas.style.height = `${canvas.height / dpr}px`;

        const ctx = canvas.getContext('2d');
        ctx.setTransform(1, 0, 0, 1, 0, 0);
        ctx.fillStyle = 'white';
        ctx.fillRect(0, 0, canvas.width, canvas.height);

        // Map DVI units to canvas pixels, through the item's ctm.
        const base = item => {
            ctx.setTransform(k, 0, 0, k, 0, 0);
            if (item.ctm) ctx.transform(...item.ctm);
        };

        let color = 'black';
        for (const item of page.items) {
            switch (item.type) {
                case 'color':
                    color = item.color ?? 'black';
                    break;
                case 'rule':
                    base(item);
                    ctx.fillStyle = color;
                    ctx.fillRect(item.x, item.y, item.width, item.height);
                    break;
                case 'image': {
                    const img = drawables.get(item);
                    if (!img) break;
                    const { source } = img;
                    // DVI position, then bp y up, then the pdf:image matrix,
                    // then the image rectangle (top-left corner, y down).
                    ctx.save();
                    base(item);
                    ctx.translate(item.x, item.y);
                    ctx.scale(bp, -bp);
                    ctx.transform(...item.matrix);
                    if (item.clip) {
                        const [x0, y0, x1, y1] = item.clip;
                        ctx.beginPath();
                        ctx.rect(x0, y0, x1 - x0, y1 - y0);
                        ctx.clip();
                    }
                    ctx.translate(img.x, img.y + img.height);
                    ctx.scale(img.width / source.width, -img.height / source.height);
                    ctx.drawImage(source, 0, 0);
                    ctx.restore();
                    break;
                }
                case 'glyph': {
                    const g = fonts.glyph(item.font, item.glyph);
                    if (!g) break;
                    const [a, b, c, d] = g.matrix;
                    if (item.ctm) {
                        base(item);
                        ctx.transform(a, b, c, d, item.x, item.y);
                    } else
                        ctx.setTransform(k * a, k * b, k * c, k * d, k * item.x, k * item.y);
                    ctx.fillStyle = g.color ?? color;
                    ctx.fill(g.path);
                    break;
                }
            }
        }
        return page;
    }
}
