// SyncTeX: from a point of the preview to the source, and back.
//
// The engine writes SyncTeX records on its SYN channel (texpresso's variant,
// see xetex-synctex.c), which grows and rolls back like the XDV. The index
// (inputs and page offsets) is kept up to date incrementally; the records of
// a page are parsed only when it is searched.
//
//   const synctex = new Synctex();
//   synctex.update(bytes, changedFrom);
//   synctex.backward(page, x, y)          // → { file, line } or null
//   synctex.forward(file, line, current)  // → { page, line, rects } or null
//   synctex.pagesOf(file, line)           // → indexes of the pages with records of the line
//
// Coordinates are in bp from the top-left corner of the page, like the
// renderer's. Files are the names given to TeX: project files as is, files of
// the distribution prefixed with "bundle://".

const SP_PER_BP = 65536 * 72.27 / 72;
const NL = 10;

const decoder = new TextDecoder();

// "./name" → "name"
const cleanName = name => name.replace(/^(?:\.\/+)+/, '');

// Records of a page: boxes ("[" vbox, "(" hbox, "v"/"h" void boxes, "r"
// rules, with a size) and points ("x" current, "k" kern, "g" glue, "$"
// math). Lines are "K tag,line[,column]:x,y[:width[,height,depth]]".
const BOX_OPEN = { '[': 'vbox', '(': 'hbox' };
const BOX_VOID = { v: 'vbox', h: 'hbox', r: 'rule' };
const POINTS = new Set(['x', 'k', 'g', '$']);
const RECORD = /^(-?\d+),(-?\d+)(?:,-?\d+)?:(-?\d+),(=|-?\d+)(?::(-?\d+)(?:,(-?\d+),(-?\d+))?)?/;

function parseRecords(text) {
    const records = [];
    let lastY = 0;
    for (const line of text.split('\n')) {
        const c = line[0];
        if (c === ']' || c === ')') { records.push({ kind: 'close' }); continue; }
        const box = BOX_OPEN[c] ?? BOX_VOID[c];
        if (!box && !POINTS.has(c)) continue;
        const m = RECORD.exec(line.slice(1));
        if (!m) continue;
        const y = m[4] === '=' ? lastY : +m[4];
        lastY = y;
        records.push({
            kind: BOX_OPEN[c] ? 'open' : box ? 'void' : 'point', box: box ?? null,
            tag: +m[1], line: +m[2], x: +m[3], y,
            width: +(m[5] ?? 0), height: +(m[6] ?? 0), depth: +(m[7] ?? 0),
        });
    }
    return records;
}

// Extent of a box record, in sp
const boxRect = r => ({ x0: r.x, x1: r.x + r.width, y0: r.y - r.height, y1: r.y + r.depth });

export class Synctex {
    constructor() {
        this.reset();
    }

    reset() {
        this.bytes = new Uint8Array(0);
        this.scanned = 0;   // offset of the first line not indexed
        this.inputs = [];   // tag - 1 → { offset, name }
        this.pages = [];    // { start, end } byte offsets of "{n" ... "}n"
        this.magnification = 1000;
        this.cache = new Map(); // page index → records
    }

    get pageCount() {
        return this.pages.filter(p => p.end !== null).length;
    }

    update(bytes, changedFrom = 0) {
        changedFrom = Math.min(changedFrom, bytes.length, this.scanned);
        this.bytes = bytes;
        // Forget what starts after the change, and resume at the beginning of
        // the line it is in
        let start = changedFrom;
        while (start > 0 && bytes[start - 1] !== NL) start--;
        while (this.inputs.length && this.inputs.at(-1).offset >= start) this.inputs.pop();
        while (this.pages.length && this.pages.at(-1).start >= start) this.pages.pop();
        const last = this.pages.at(-1);
        // (end is exclusive: a page ending at start is complete)
        if (last && last.end !== null && last.end > start) last.end = null;
        for (const i of this.cache.keys())
            if (!this.pages[i] || this.pages[i].end === null) this.cache.delete(i);
        this.scanned = start;

        for (let bol = start; ;) {
            const eol = bytes.indexOf(NL, bol);
            if (eol < 0) break;
            this.indexLine(bol, eol);
            bol = this.scanned = eol + 1;
        }
    }

    indexLine(bol, eol) {
        const c = this.bytes[bol];
        if (c === 0x7b /* { */) this.pages.push({ start: bol, end: null });
        else if (c === 0x7d /* } */) {
            const page = this.pages.at(-1);
            if (page && page.end === null) page.end = eol + 1;
        } else if (c === 0x49 /* I */ || c === 0x4d /* M */) {
            const line = decoder.decode(this.bytes.subarray(bol, eol));
            let m;
            if ((m = /^Input:(\d+):(.*)$/.exec(line)) && +m[1] === this.inputs.length + 1)
                this.inputs.push({ offset: bol, name: cleanName(m[2]) });
            else if ((m = /^Magnification:(\d+)/.exec(line)) && +m[1] > 0)
                this.magnification = +m[1];
        }
    }

    name(tag) {
        return this.inputs[tag - 1]?.name ?? null;
    }

    records(index) {
        const page = this.pages[index];
        if (!page || page.end === null) return null;
        let records = this.cache.get(index);
        if (!records) {
            records = parseRecords(decoder.decode(this.bytes.subarray(page.start, page.end)));
            this.cache.set(index, records);
        }
        return records;
    }

    // sp per bp, with the magnification of the document
    get scale() { return SP_PER_BP * 1000 / this.magnification; }

    toBp(rect) {
        const s = this.scale;
        return { x0: rect.x0 / s, y0: rect.y0 / s, x1: rect.x1 / s, y1: rect.y1 / s };
    }

    // The source position of the point (x, y) of a page, or null.
    // accept(file) restricts the results to some files (the project's).
    backward(index, x, y, accept = () => true) {
        const records = this.records(index);
        if (!records) return null;
        const X = x * this.scale, Y = y * this.scale;
        const ok = r => r.tag > 0 && r.line > 0 && accept(this.name(r.tag));
        // The nearest point on the line (innermost hbox) under the pointer,
        // preferring points before it: a point marks the material after it.
        let best = null, bestScore = Infinity;
        // Otherwise, the smallest box containing the point
        let box = null, boxArea = Infinity;
        const stack = [];
        const consider = (r, band) => {
            if (!ok(r) || Y < band.y0 || Y > band.y1) return;
            const right = r.x + r.width;
            const score = X >= r.x && X <= right ? 0 : X > right ? X - right : 4 * (r.x - X);
            if (score <= bestScore) { best = r; bestScore = score; }
        };
        for (const r of records) {
            if (r.kind === 'close') { stack.pop(); continue; }
            const parent = stack.at(-1);
            const band = parent?.box === 'hbox' ? parent.rect : null;
            if (r.kind === 'open') {
                const rect = boxRect(r);
                const inside = X >= rect.x0 && X <= rect.x1 && Y >= rect.y0 && Y <= rect.y1;
                if (inside && ok(r)) {
                    const area = (rect.x1 - rect.x0) * (rect.y1 - rect.y0);
                    if (area <= boxArea) { box = r; boxArea = area; }
                }
                stack.push({ box: r.box, rect });
                continue;
            }
            if (r.kind === 'void') consider(r, band ?? boxRect(r));
            else if (band) consider(r, band);
        }
        const r = best ?? box;
        return r ? { file: this.name(r.tag), line: r.line } : null;
    }

    // The pages with a record of a line, any (beamer typesets a frame with
    // the line of its \end{frame})
    pagesOf(file, line) {
        const tags = new Set();
        this.inputs.forEach((input, i) => { if (input.name === file) tags.add(i + 1); });
        const pages = [];
        if (!tags.size) return pages;
        for (let index = 0; index < this.pages.length; index++)
            if (this.records(index)?.some(r => r.line === line && tags.has(r.tag))) pages.push(index);
        return pages;
    }

    // The place of a source line in the pages: { page, line, rects } where
    // line is the line found (the nearest one when the line itself produced
    // no record) and rects the extents of the matching lines of text, in bp.
    // When several pages match, the current one is preferred, then the
    // first.
    forward(file, line, current = 0) {
        const tags = new Set();
        this.inputs.forEach((input, i) => { if (input.name === file) tags.add(i + 1); });
        if (!tags.size) return null;
        // The lines of the file in each page, from points (their lines are
        // precise) and from boxes (an hbox of a paragraph has the line
        // where the paragraph ended). In an hbox, a point covers the
        // material up to the next record: the segments of a line are merged
        // per hbox.
        const points = [], boxes = []; // { page, line, rects }
        for (let index = 0; index < this.pages.length; index++) {
            const records = this.records(index);
            if (!records) continue;
            const stack = [];  // { box, rect, id, seg, empty }
            let first = null;  // the shipout location (start of the page)
            let boxId = 0;
            const found = [new Map(), new Map()]; // line → Map(key → rect)
            const add = (map, l, key, rect) => {
                let rects = map.get(l);
                if (!rects) map.set(l, rects = new Map());
                const old = rects.get(key);
                rects.set(key, old ? { x0: Math.min(old.x0, rect.x0), y0: Math.min(old.y0, rect.y0),
                                       x1: Math.max(old.x1, rect.x1), y1: Math.max(old.y1, rect.y1) } : rect);
            };
            // End the segment of an hbox at x
            const endSegment = (parent, x) => {
                const seg = parent.seg;
                parent.seg = null;
                if (!seg) return;
                const { y0, y1 } = parent.rect;
                add(found[0], seg.line, parent.id, { x0: Math.min(seg.x, x), x1: Math.max(seg.x, x), y0, y1 });
            };
            const matching = r => tags.has(r.tag) && !(r.tag === first?.tag && r.line === first.line);
            for (const r of records) {
                const parent = stack.at(-1);
                if (r.kind === 'close') {
                    if (parent?.box === 'hbox') endSegment(parent, parent.rect.x1);
                    stack.pop();
                    continue;
                }
                if (parent?.box === 'hbox') {
                    endSegment(parent, r.x);
                    // Records of the page's first box mark where the page was
                    // shipped out, not its content. The first record of a
                    // line of text comes after its first word.
                    if (matching(r) && !(r.kind === 'open' && r.box === 'vbox'))
                        parent.seg = { line: r.line, x: parent.empty ? parent.rect.x0 : r.x };
                    parent.empty = false;
                } else if (r.kind !== 'open' && matching(r)) {
                    // In a vlist: glue, kerns, rules or void boxes
                    const rect = r.kind === 'void' ? boxRect(r) : { x0: r.x, x1: r.x + r.width, y0: r.y, y1: r.y };
                    add(found[0], r.line, `${rect.x0},${rect.y0}`, rect);
                }
                if (r.kind === 'open') {
                    first ??= r;
                    stack.push({ box: r.box, rect: boxRect(r), id: ++boxId, seg: null, empty: true });
                    if (r.box === 'hbox' && matching(r)) add(found[1], r.line, boxId, boxRect(r));
                }
            }
            found.forEach((map, i) => {
                for (const [l, rects] of map)
                    (i ? boxes : points).push({ page: index, line: l, rects: [...rects.values()].map(r => this.toBp(r)) });
            });
        }
        const entries = points.length ? points : boxes;
        // The line itself, preferably on the current page, or the nearest
        // one. TeX records material where it ends (a display, an argument
        // spanning lines), so a following line wins when equally distant.
        const matches = entries.filter(e => e.line === line);
        let nearest = null;
        for (const e of entries) {
            const d = Math.abs(e.line - line) + (e.line < line ? 0.5 : 0);
            if (!nearest || d < nearest.d) nearest = { d, e };
        }
        const result = matches.find(m => m.page === current) ?? matches[0] ?? nearest?.e;
        if (!result) return null;
        // Keep the rects of text lines, not the empty ones (glue between
        // paragraphs) when there are both
        const lines = result.rects.filter(r => r.y1 > r.y0);
        if (lines.length) result.rects = lines;
        return result;
    }
}
