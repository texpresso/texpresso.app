// Rendering XDV pages on a canvas.
//
//   const viewer = new XdvViewer(loadFile);
//   viewer.update(bytes);                      // possibly incomplete XDV
//   await viewer.renderPage(0, canvas, zoom);  // zoom 1 = 96 dpi

import { parseXdv, interpretPage, unitInBp } from './xdv.js';
import { FontManager } from './fonts.js';

const CSS_PX_PER_BP = 96 / 72;

export class XdvViewer {
    constructor(loadFile) {
        this.fonts = new FontManager(loadFile);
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
        const { doc, bytes, fonts } = this;
        await fonts.prepareMetrics(doc);
        const page = interpretPage(bytes, doc, index, def => fonts.metrics(def));
        await fonts.prepareFaces(page.items.filter(i => i.type === 'glyph').map(i => i.font));

        // Canvas pixels per DVI unit
        const dpr = globalThis.devicePixelRatio ?? 1;
        const k = unitInBp(doc) * CSS_PX_PER_BP * zoom * dpr;
        canvas.width = Math.ceil(page.width * k);
        canvas.height = Math.ceil(page.height * k);
        canvas.style.width = `${canvas.width / dpr}px`;
        canvas.style.height = `${canvas.height / dpr}px`;

        const ctx = canvas.getContext('2d');
        ctx.setTransform(1, 0, 0, 1, 0, 0);
        ctx.fillStyle = 'white';
        ctx.fillRect(0, 0, canvas.width, canvas.height);

        let color = 'black';
        for (const item of page.items) {
            switch (item.type) {
                case 'color':
                    color = item.color ?? 'black';
                    break;
                case 'rule':
                    ctx.setTransform(k, 0, 0, k, 0, 0);
                    ctx.fillStyle = color;
                    ctx.fillRect(item.x, item.y, item.width, item.height);
                    break;
                case 'glyph': {
                    const g = fonts.glyph(item.font, item.glyph);
                    if (!g) break;
                    const [a, b, c, d] = g.matrix;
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
