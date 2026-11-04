// Pictures included with \XeTeXpicfile / \XeTeXpdffile (graphicx).
//
// Each picture has an "image space" in bp, y up, that the renderer places on
// the page (see placeImage in render.js). As in xdvipdfmx:
// - a PDF page covers its crop box, in PDF user space;
// - a raster image covers [0, w] × [0, h], its natural size given by its
//   resolution (72 dpi when unspecified).
//
// Files are obtained with loadFile(name) → Promise<Uint8Array | null>.

import * as pdfjs from '../vendor/pdfjs/pdf.min.mjs';

const PDFJS = new URL('../vendor/pdfjs/', import.meta.url).href;
pdfjs.GlobalWorkerOptions.workerSrc = PDFJS + 'pdf.worker.min.mjs';

// Resolution in bp per pixel along x and y, from PNG pHYs or JPEG JFIF.
function rasterDensity(bytes) {
    const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.byteLength);
    const perMeter = ppm => ppm ? 72 / 0.0254 / ppm : 1;
    if (view.getUint32(0) === 0x89504e47) { // PNG
        for (let pos = 8; pos + 12 <= bytes.length;) {
            const len = view.getUint32(pos), type = view.getUint32(pos + 4);
            if (type === 0x70485973 /* pHYs */ && bytes[pos + 16] === 1)
                return [perMeter(view.getUint32(pos + 8)), perMeter(view.getUint32(pos + 12))];
            if (type === 0x49444154 /* IDAT */) break;
            pos += 12 + len;
        }
    } else if (view.getUint16(0) === 0xffd8) { // JPEG
        for (let pos = 2; pos + 4 <= bytes.length && bytes[pos] === 0xff;) {
            const marker = bytes[pos + 1], len = view.getUint16(pos + 2);
            if (marker === 0xe0 && view.getUint32(pos + 4) === 0x4a464946 /* JFIF */) {
                const units = bytes[pos + 11];
                const x = view.getUint16(pos + 12), y = view.getUint16(pos + 14);
                const dpi = units === 1 ? 1 : units === 2 ? 2.54 : 0;
                if (dpi && x && y) return [72 / (x * dpi), 72 / (y * dpi)];
            }
            if (marker === 0xda) break; // start of scan
            pos += 2 + len;
        }
    }
    // TODO: EXIF resolution, as jpeg_get_bbox does
    return [1, 1];
}

export class ImageManager {
    constructor(loadFile) {
        this.loadFile = loadFile;
        this.files = new Map(); // file → Promise of { raster } | { pdf } | null
        this.renders = new Map(); // key → Promise of drawable
    }

    open(file) {
        if (!this.files.has(file))
            this.files.set(file, this.loadFile(file).then(async bytes => {
                if (!bytes) {
                    console.warn(`renderer: missing image ${file}`);
                    return null;
                }
                try {
                    // The contents decide: a PNG can be named .pdf (as in the engine)
                    const raster = (bytes[0] === 0x89 && bytes[1] === 0x50)    // PNG
                        || (bytes[0] === 0xff && bytes[1] === 0xd8)            // JPEG
                        || (bytes[0] === 0x42 && bytes[1] === 0x4d);           // BMP
                    if (!raster && (/\.pdf$/i.test(file) || bytes[0] === 0x25 /* % */)) {
                        const pdf = await pdfjs.getDocument({
                            data: bytes.slice(), // transferred to the pdf.js worker
                            cMapUrl: PDFJS + 'cmaps/', cMapPacked: true,
                            standardFontDataUrl: PDFJS + 'standard_fonts/',
                            wasmUrl: PDFJS + 'wasm/', iccUrl: PDFJS + 'iccs/',
                        }).promise;
                        return { pdf };
                    }
                    const [dx, dy] = rasterDensity(bytes);
                    const bitmap = await createImageBitmap(new Blob([bytes]));
                    return { raster: { source: bitmap, x: 0, y: 0, width: bitmap.width * dx, height: bitmap.height * dy } };
                } catch (err) {
                    console.warn(`renderer: cannot load image ${file}:`, err);
                    return null;
                }
            }));
        return this.files.get(file);
    }

    // The file changed: load it again when needed. The document can name it
    // with another case.
    forget(file) {
        const lower = file.toLowerCase();
        for (const name of this.files.keys())
            if (name.replace(/^(?:\.\/+)+/, '').toLowerCase() === lower) this.files.delete(name);
        for (const key of this.renders.keys())
            if (key.slice(0, key.indexOf('\n')).replace(/^(?:\.\/+)+/, '').toLowerCase() === lower)
                this.renders.delete(key);
    }

    // The rectangle { x, y, width, height } covered by a picture in its image
    // space (bp, y up): the crop box of a PDF page, rotated, or the natural
    // size of a raster image. Returns null if the picture cannot be loaded.
    async box(file, pageNumber) {
        const opened = await this.open(file);
        if (!opened) return null;
        if (opened.raster) return { kind: 'raster', ...opened.raster, source: undefined };
        try {
            const page = await opened.pdf.getPage(Math.min(Math.max(1, pageNumber), opened.pdf.numPages));
            const [x0, y0, x1, y1] = page.view;
            const rotated = page.rotate % 180 !== 0;
            return { kind: 'pdf', x: x0, y: y0,
                     width: rotated ? y1 - y0 : x1 - x0, height: rotated ? x1 - x0 : y1 - y0 };
        } catch (err) {
            console.warn(`renderer: cannot load ${file} page ${pageNumber}:`, err);
            return null;
        }
    }

    // Returns { source, x, y, width, height }: a drawable covering the
    // rectangle (x, y, width, height) of the image space. pxPerBp is the
    // wanted resolution, in device pixels per bp of image space.
    async get(file, pageNumber, pxPerBp) {
        const opened = await this.open(file);
        if (!opened) return null;
        if (opened.raster) return opened.raster;

        // Render PDF pages at the next power of two of the needed resolution.
        const scale = 2 ** Math.min(4, Math.max(-2, Math.ceil(Math.log2(pxPerBp))));
        const key = `${file}\n${pageNumber}\n${scale}`;
        if (!this.renders.has(key))
            this.renders.set(key, this.renderPdfPage(opened.pdf, pageNumber, scale).catch(err => {
                console.warn(`renderer: cannot render ${file} page ${pageNumber}:`, err);
                return null;
            }));
        return this.renders.get(key);
    }

    async renderPdfPage(pdf, pageNumber, scale) {
        const page = await pdf.getPage(Math.min(Math.max(1, pageNumber), pdf.numPages));
        const viewport = page.getViewport({ scale });
        const canvas = document.createElement('canvas');
        canvas.width = Math.ceil(viewport.width);
        canvas.height = Math.ceil(viewport.height);
        await page.render({ canvas, canvasContext: canvas.getContext('2d'), viewport }).promise;

        // Crop box in user space, rotated like the displayed page: like the
        // /Rotate matrix of dvipdfmx, the lower-left corner stays in place.
        const [x0, y0, x1, y1] = page.view;
        const rotated = page.rotate % 180 !== 0;
        return {
            source: canvas,
            x: x0, y: y0,
            width: rotated ? y1 - y0 : x1 - x0,
            height: rotated ? x1 - x0 : y1 - y0,
        };
    }
}
