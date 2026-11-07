// Font loading for the XDV renderer.
//
// - TFM fonts (fnt_def): widths from <name>.tfm, outlines from the Type 1
//   font given by pdftex.map (with optional re-encoding, slant and extend),
//   or <name>.pfb when there is no map entry.
// - Native fonts (XeTeX): OpenType/TrueType files, parsed with opentype.js.
//
// Files are obtained with loadFile(name) → Promise<Uint8Array | null>.

import opentype from '../vendor/opentype.module.js';
import { parseTfm } from './tfm.js';
import { parseType1 } from './type1.js';

const decoder = new TextDecoder('latin1');

// Parse pdftex.map into Map(tfm name → { file, encoding, slant, extend }).
function parseFontMap(text) {
    const map = new Map();
    for (const line of text.split('\n')) {
        if (!line || '%#*;'.includes(line[0])) continue;
        const entry = { file: null, encoding: null, slant: 0, extend: 1 };
        // Fields: tfm name, PostScript name, "<instructions>", <files
        const fields = line.match(/"[^"]*"|\S+/g) ?? [];
        for (const f of fields.slice(1)) {
            if (f[0] === '"') {
                entry.slant = +(/([-\d.]+)\s+SlantFont/.exec(f)?.[1] ?? 0);
                entry.extend = +(/([-\d.]+)\s+ExtendFont/.exec(f)?.[1] ?? 1);
            } else if (f[0] === '<') {
                const file = f.replace(/^<[<\[]?/, '');
                if (/\.enc$/i.test(file)) entry.encoding = file;
                else entry.file = file;
            }
        }
        if (!map.has(fields[0])) map.set(fields[0], entry);
    }
    return map;
}

// Encoding vector of a .enc file: /Name [ /glyph ... ] def
function parseEnc(text) {
    const body = text.replace(/%.*$/gm, '');
    const open = body.indexOf('['), close = body.indexOf(']', open);
    return [...body.slice(open + 1, close).matchAll(/\/([^\s/\[\]]+)/g)].map(m => m[1]);
}

function pathFromCommands(commands) {
    const p = new Path2D();
    for (const c of commands) {
        switch (c[0]) {
            case 'M': p.moveTo(c[1], c[2]); break;
            case 'L': p.lineTo(c[1], c[2]); break;
            case 'C': p.bezierCurveTo(c[1], c[2], c[3], c[4], c[5], c[6]); break;
            case 'Q': p.quadraticCurveTo(c[1], c[2], c[3], c[4]); break;
            case 'Z': p.closePath(); break;
        }
    }
    return p;
}

// The bounding box of the control points, [x0, y0, x1, y1], or null
function boxOfCommands(commands) {
    let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
    for (const c of commands)
        for (let i = 1; i + 1 < c.length; i += 2) {
            x0 = Math.min(x0, c[i]); x1 = Math.max(x1, c[i]);
            y0 = Math.min(y0, c[i + 1]); y1 = Math.max(y1, c[i + 1]);
        }
    return x0 <= x1 ? [x0, y0, x1, y1] : null;
}

// The bounds of box [x0, y0, x1, y1] transformed by m
export function transformBox(b, m) {
    const xa = m[0] * b[0], xb = m[0] * b[2], ya = m[1] * b[0], yb = m[1] * b[2];
    const xc = m[2] * b[1], xd = m[2] * b[3], yc = m[3] * b[1], yd = m[3] * b[3];
    return [Math.min(xa, xb) + Math.min(xc, xd) + m[4], Math.min(ya, yb) + Math.min(yc, yd) + m[5],
            Math.max(xa, xb) + Math.max(xc, xd) + m[4], Math.max(ya, yb) + Math.max(yc, yd) + m[5]];
}

function openTypeCommands(glyph) {
    return glyph.path.commands.map(c =>
        c.type === 'C' ? ['C', c.x1, c.y1, c.x2, c.y2, c.x, c.y] :
        c.type === 'Q' ? ['Q', c.x1, c.y1, c.x, c.y] :
        c.type === 'Z' ? ['Z'] : [c.type, c.x, c.y]);
}

// Native font names may be written as "[path/file.otf]", "file.otf" or
// "file" (extension omitted).
function nativeFileNames(name) {
    const file = name.replace(/^\[|\]$/g, '').replace(/^"|"$/g, '').split('/').pop();
    return /\.(otf|ttf)$/i.test(file) ? [file] : [file + '.otf', file + '.ttf', file];
}

export class FontManager {
    constructor(loadFile) {
        this.loadFile = loadFile;
        this.cache = new Map(); // file name → Promise of parsed result (or null)
        this.metricsByName = new Map(); // tfm name → metrics | null
        this.faces = new Map(); // font def key → face | null
        this.fontMap = null;
        this.openTypes = new Map(); // native font name → OpenType font, once loaded
        this.cmaps = new Map();     // native font name → cmap (see cmap)
    }

    load(name, parse, quiet = false) {
        if (!this.cache.has(name))
            this.cache.set(name, this.loadFile(name).then(bytes => {
                if (!bytes) {
                    if (!quiet) console.warn(`renderer: missing font file ${name}`);
                    return null;
                }
                try {
                    return parse(bytes);
                } catch (err) {
                    console.warn(`renderer: cannot parse ${name}:`, err);
                    return null;
                }
            }));
        return this.cache.get(name);
    }

    loadFontMap() {
        this.fontMap ??= this.load('pdftex.map', bytes => parseFontMap(decoder.decode(bytes)))
            .then(map => map ?? new Map());
        return this.fontMap;
    }

    // Load what is needed to interpret pages: metrics of all TFM fonts (of
    // LuaTeX's OpenType fonts, the advances of their glyphs).
    async prepareMetrics(doc) {
        await Promise.all([...doc.fonts.values()]
            .filter(def => def.kind === 'tfm' && !this.metricsByName.has(def.name))
            .map(async def => {
                this.metricsByName.set(def.name, def.opentype ? await this.openTypeMetrics(def)
                                                              : await this.load(def.name + '.tfm', parseTfm));
            }));
    }

    // The OpenType font of a native font name
    async openType(name) {
        const parse = bytes =>
            opentype.parse(bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.byteLength));
        for (const file of nativeFileNames(name)) {
            const font = await this.load(file, parse, true);
            if (font) {
                this.openTypes.set(name, font);
                return font;
            }
        }
        console.warn(`renderer: missing native font ${name}`);
        return null;
    }

    async openTypeMetrics(def) {
        const font = await this.openType(def.name);
        if (!font) return null;
        return {
            width: (id, scale) => id < font.numGlyphs ? font.glyphs.get(id).advanceWidth / font.unitsPerEm * scale : 0,
        };
    }

    metrics(def) {
        return this.metricsByName.get(def.name) ?? null;
    }

    // Load what is needed to draw the given fonts.
    async prepareFaces(defs) {
        await Promise.all([...new Set(defs)]
            .filter(def => !this.faces.has(def))
            .map(async def => {
                this.faces.set(def, def.kind === 'tfm' && !def.opentype ? await this.type1Face(def)
                                                                        : await this.nativeFace(def));
            }));
    }

    async type1Face(def) {
        const entry = (await this.loadFontMap()).get(def.name);
        const font = await this.load(entry?.file ?? def.name + '.pfb', parseType1);
        if (!font) return null;
        const encoding = entry?.encoding
            ? await this.load(entry.encoding, bytes => parseEnc(decoder.decode(bytes)))
            : null;
        const names = encoding ?? font.encoding;
        return {
            unitsPerEm: font.unitsPerEm,
            size: def.scale,
            extend: entry?.extend ?? 1,
            slant: entry?.slant ?? 0,
            color: null,
            commands: code => font.outline(names[code] ?? '.notdef'),
            paths: new Map(),
        };
    }

    // An XDV native font, or a LuaTeX OpenType font (a TFM font definition,
    // its size the scale)
    async nativeFace(def) {
        const font = await this.openType(def.name);
        if (!font) return null;
        if (def.index) console.warn(`renderer: font collections are not supported (${def.name})`);
        const rgba = def.rgba ?? null;
        return {
            unitsPerEm: font.unitsPerEm,
            size: def.opentype ? def.scale : def.size,
            extend: (def.extend ?? 65536) / 65536,
            slant: (def.slant ?? 0) / 65536,
            color: rgba === null ? null :
                `rgba(${rgba >>> 24},${rgba >>> 16 & 255},${rgba >>> 8 & 255},${(rgba & 255) / 255})`,
            commands: id => id < font.numGlyphs ? openTypeCommands(font.glyphs.get(id)) : null,
            paths: new Map(),
        };
    }

    // The characters and glyphs of a native font already loaded (by a page
    // drawn), or null: { glyph(codePoint) → id or 0, char(id) → code point
    // or -1, advance(id) in font units, unitsPerEm }
    cmap(name) {
        if (this.cmaps.has(name)) return this.cmaps.get(name);
        const font = this.openTypes.get(name);
        if (!font) return null;
        const map = font.tables.cmap?.glyphIndexMap ?? {}, chars = new Map();
        for (const [c, id] of Object.entries(map))
            if (!chars.has(id) || +c < chars.get(id)) chars.set(id, +c);
        const cmap = {
            unitsPerEm: font.unitsPerEm,
            glyph: c => map[c] ?? 0,
            char: id => chars.get(id) ?? -1,
            advance: id => id < font.numGlyphs ? font.glyphs.get(id).advanceWidth ?? 0 : 0,
        };
        this.cmaps.set(name, cmap);
        return cmap;
    }

    // { path: Path2D in glyph units (y up), box: its bounds [x0, y0, x1, y1]
    // (or null: empty), matrix: [a, b, c, d] to DVI units (y down), color }
    glyph(def, glyph) {
        const face = this.faces.get(def);
        if (!face) return null;
        let outline = face.paths.get(glyph);
        if (outline === undefined) {
            const commands = face.commands(glyph);
            outline = commands ? { path: pathFromCommands(commands), box: boxOfCommands(commands) } : null;
            face.paths.set(glyph, outline);
        }
        if (!outline) return null;
        const s = face.size / face.unitsPerEm;
        return { path: outline.path, box: outline.box,
                 matrix: [s * face.extend, 0, s * face.slant, -s], color: face.color };
    }

    // The bounds of a glyph in DVI units (y down) [x0, y0, x1, y1], null when
    // it draws nothing, undefined when its face is not loaded
    glyphBox(def, glyph) {
        const face = this.faces.get(def);
        if (!face) return face === null ? null : undefined;
        face.boxes ??= new Map();
        let box = face.boxes.get(glyph);
        if (box === undefined) {
            const g = this.glyph(def, glyph);
            box = g?.box ? transformBox(g.box, [...g.matrix, 0, 0]) : null;
            face.boxes.set(glyph, box);
        }
        return box;
    }
}
