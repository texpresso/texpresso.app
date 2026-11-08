// Color stacks, persisting across pages like in dvipdfmx (see
// texpresso/src/dvi/dvi_color.c).
//
// - the main stack: "color push C", "color pop", "color C" (clears the stack),
//   "pdf:bcolor C [S]" (push), "pdf:scolor C [S]" (set), "pdf:ecolor" (pop);
// - pdfcolorstacks: "pdfcolorstackinit N [page] [direct] (literal)", then
//   "pdfcolorstack N push (literal)", "pop", "set (literal)", "current".
//
// A color is { fill, stroke }, each an [r, g, b] triple in [0, 1]; null
// means the default (black). Parsing starts from the current color, so that
// a literal setting only the fill color keeps the stroke color.

const BLACK = { fill: [0, 0, 0], stroke: [0, 0, 0] };
const clamp = v => Math.min(1, Math.max(0, v));
const rgb = (r, g, b) => [clamp(r), clamp(g), clamp(b)];
export const cmykToRgb = (c, m, y, k) => rgb((1 - c) * (1 - k), (1 - m) * (1 - k), (1 - y) * (1 - k));

// Components of gray, rgb or cmyk colors
export function componentsToRgb(n) {
    if (n.length >= 4) return cmykToRgb(...n);
    if (n.length >= 3) return rgb(n[0], n[1], n[2]);
    if (n.length >= 1) return rgb(n[0], n[0], n[0]);
    return [0, 0, 0];
}

export function cssColor(c) {
    return `rgb(${Math.round(c[0] * 255)},${Math.round(c[1] * 255)},${Math.round(c[2] * 255)})`;
}

// "rgb 1 0 0", "gray 0.5", "cmyk 0 1 1 0"; dvipdfmx also accepts "[1 0 0]"
// style arrays as in pdf:bcolor. Returns undefined when not understood.
function parseComponents(spec) {
    const t = spec.trim().replace(/[\[\]]/g, ' ').trim().split(/\s+/);
    const model = t[0];
    const named = /^[a-z]/i.test(model);
    const n = (named ? t.slice(1) : t).map(Number);
    if (n.some(Number.isNaN)) return undefined;
    switch (named ? model : ['', 'gray', '', 'rgb', 'cmyk'][n.length]) {
        case 'rgb': return n.length >= 3 ? rgb(n[0], n[1], n[2]) : undefined;
        case 'gray': return n.length >= 1 ? rgb(n[0], n[0], n[0]) : undefined;
        case 'cmyk': return n.length >= 4 ? cmykToRgb(...n) : undefined;
        default: return undefined;
    }
}

function parseColor(spec) {
    const c = parseComponents(spec);
    return c && { fill: c, stroke: c };
}

// pdf:bcolor FILL [STROKE], each a number list or an array
function parseSetColor(args) {
    const m = /^\s*(\[[^\]]*\]|[\d.\s]+?)\s*(\[[^\]]*\]|[\d.\s]+)?\s*$/.exec(args);
    if (!m) return parseColor(args);
    const fill = parseComponents(m[1]);
    const stroke = m[2] ? parseComponents(m[2]) : fill;
    return fill && stroke && { fill, stroke };
}

// PDF literal such as "0 g 0 G" or "1 0 0 rg 1 0 0 RG"
export function parsePdfColor(literal, base = null) {
    const tokens = literal.trim().split(/\s+/);
    let { fill, stroke } = base ?? BLACK, found = false;
    for (let i = 0; i < tokens.length; i++) {
        const args = n => tokens.slice(i - n, i).map(Number);
        switch (tokens[i]) {
            case 'g': fill = componentsToRgb(args(1)); break;
            case 'G': stroke = componentsToRgb(args(1)); break;
            case 'rg': fill = componentsToRgb(args(3)); break;
            case 'RG': stroke = componentsToRgb(args(3)); break;
            case 'k': fill = componentsToRgb(args(4)); break;
            case 'K': stroke = componentsToRgb(args(4)); break;
            default: continue;
        }
        found = true;
    }
    return found ? { fill, stroke } : undefined;
}

const pdfLiteral = text => /\((.*)\)/s.exec(text)?.[1];

// A literal of a stack that is not a color (null: none, a color)
const isCode = literal => !!literal?.trim() && parsePdfColor(literal) === undefined;

class Stack {
    constructor(origin = null) {
        this.origin = origin;
        this.items = [];
        this.page = false;
        // pdfcolorstacks: the literals, of the origin then of the items
        // (some are not colors: transparency's "/TRP0 gs")
        this.literals = [null];
    }
    clone() {
        const s = new Stack(this.origin);
        s.items = this.items.slice();
        s.page = this.page;
        s.literals = this.literals.slice();
        return s;
    }
    get literal() { return this.literals.at(-1); }
    get top() { return this.items.length ? this.items.at(-1) : this.origin; }
    set top(color) {
        if (this.items.length) this.items[this.items.length - 1] = color;
        else this.origin = color;
    }
}

export class ColorStacks {
    constructor() {
        this.main = new Stack();
        this.stacks = new Map(); // pdfcolorstack index → Stack
        this.current = null;
        // The PDF code of the last special that is not a color (a stack of
        // transparency), for the renderer to run, or null
        this.code = null;
    }

    clone() {
        const c = new ColorStacks();
        c.main = this.main.clone();
        for (const [i, s] of this.stacks) c.stacks.set(i, s.clone());
        c.current = this.current;
        return c;
    }

    // The color at the beginning of a page: the main stack, then the stacks
    // declared with "page".
    pageColor() {
        let color = this.main.top;
        for (const s of this.stacks.values())
            if (s.page && !isCode(s.literal)) color = s.top;
        return color;
    }

    // The PDF code that is not a color at the beginning of a page: that of
    // the stacks declared with "page"
    pageCode() {
        return [...this.stacks.values()].filter(s => s.page && isCode(s.literal)).map(s => s.literal);
    }

    // Interpret a special. Returns true if it is a color special, after
    // updating this.current; false otherwise.
    special(text) {
        let m, stack = this.main, color;
        this.code = null;
        if ((m = /^\s*color\s+(push|pop)\b\s*(.*)$/s.exec(text))) {
            // An unknown color is pushed as the current one, so that the
            // matching pop stays balanced.
            if (m[1] === 'pop') stack.items.pop();
            else stack.items.push(parseColor(m[2]) ?? stack.top);
        } else if ((m = /^\s*color\s+(.*)$/s.exec(text))) {
            if ((color = parseColor(m[1])) !== undefined) {
                stack.items = [];
                stack.origin = color;
            }
        } else if ((m = /^\s*pdf:\s*(bcolor|scolor|ecolor)\b\s*(.*)$/s.exec(text))) {
            // Arguments: FILL [STROKE], each a number list or an array
            if (m[1] === 'ecolor') stack.items.pop();
            else if ((color = parseSetColor(m[2])) !== undefined) {
                if (m[1] === 'bcolor') stack.items.push(color);
                else stack.top = color;
            }
        } else if ((m = /^\s*pdfcolorstackinit\s+(\d+)\s*(.*)$/s.exec(text))) {
            const literal = pdfLiteral(m[2]) ?? '';
            stack = new Stack(parsePdfColor(literal) ?? null);
            stack.page = /^\s*page\b/.test(m[2]);
            stack.literals = [literal];
            this.stacks.set(+m[1], stack);
            // (a stack of other code: nothing to run when declared)
            if (isCode(literal)) return true;
        } else if ((m = /^\s*pdfcolorstack\s+(\d+)\s+(push|pop|set|current)\b\s*(.*)$/s.exec(text))) {
            stack = this.stacks.get(+m[1]);
            if (!stack) return true; // undefined stack: ignored
            if (m[2] === 'pop') {
                if (stack.items.length) {
                    stack.items.pop();
                    stack.literals.pop();
                }
            } else if (m[2] !== 'current') {
                // An unknown literal keeps the color: the pop stays balanced
                const literal = pdfLiteral(m[3]) ?? '';
                color = parsePdfColor(literal, stack.top) ?? stack.top;
                if (m[2] === 'push') {
                    stack.items.push(color);
                    stack.literals.push(literal);
                } else {
                    stack.top = color;
                    stack.literals[stack.literals.length - 1] = literal;
                }
            }
            // What dvipdfmx writes is the literal of the top: a color, or
            // other PDF code, which does not change the color
            if (isCode(stack.literal)) {
                this.code = stack.literal;
                return true;
            }
        } else
            return false;
        this.current = stack.top;
        return true;
    }
}

// The colors of the pages in a dark theme: white made bg, black fg (CSS
// colors), the lightness of the others inverted with their hue kept (an
// inversion, then a hue rotation of 180° as CSS's hue-rotate). Returns a
// function of CSS colors (rgb() or rgba(), as cssColor and the fonts make
// them; others kept), with its key.
const HUE_HALF_TURN = [[-0.574, 1.430, 0.144], [0.426, 0.430, 0.144], [0.426, 1.430, -0.856]];
export function darkPalette(bg, fg) {
    const parse = css => css.match(/^rgba?\(\s*([\d.]+)[\s,]+([\d.]+)[\s,]+([\d.]+)(?:[\s,/]+([\d.]+%?))?\s*\)$/);
    const [b, f] = [bg, fg].map(css => parse(css)?.slice(1, 4).map(v => v / 255) ?? null);
    if (!b || !f) return null;
    const cache = new Map();
    const recolor = css => {
        let out = cache.get(css);
        if (out !== undefined) return out;
        const m = parse(css);
        if (!m) out = css;
        else {
            const x = [m[1], m[2], m[3]].map(v => v / 255);
            const c = HUE_HALF_TURN.map((row, i) => {
                const h = row[0] * x[0] + row[1] * x[1] + row[2] * x[2];
                return Math.round(clamp(f[i] - (f[i] - b[i]) * h) * 255);
            });
            out = m[4] === undefined ? `rgb(${c.join(',')})` : `rgba(${c.join(',')},${m[4]})`;
        }
        if (cache.size > 4096) cache.clear();
        cache.set(css, out);
        return out;
    };
    recolor.key = `${bg} ${fg}`;
    return recolor;
}
