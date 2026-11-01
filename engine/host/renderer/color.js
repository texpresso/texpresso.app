// Color stacks, persisting across pages like in dvipdfmx (see
// texpresso/src/dvi/dvi_color.c).
//
// - the main stack: "color push C", "color pop", "color C" (clears the stack),
//   "pdf:bcolor C [S]" (push), "pdf:scolor C [S]" (set), "pdf:ecolor" (pop);
// - pdfcolorstacks: "pdfcolorstackinit N [page] [direct] (literal)", then
//   "pdfcolorstack N push (literal)", "pop", "set (literal)", "current".
//
// Colors are CSS strings, null meaning the default (black). Only the fill
// color is tracked: glyphs and rules are filled.

const clamp = v => Math.round(Math.min(1, Math.max(0, v)) * 255);
const rgb = (r, g, b) => `rgb(${clamp(r)},${clamp(g)},${clamp(b)})`;
const cmyk = (c, m, y, k) => rgb((1 - c) * (1 - k), (1 - m) * (1 - k), (1 - y) * (1 - k));

// "rgb 1 0 0", "gray 0.5", "cmyk 0 1 1 0"; dvipdfmx also accepts "[1 0 0]"
// style arrays as in pdf:bcolor. Returns undefined when not understood.
function parseColor(spec) {
    const t = spec.trim().replace(/[\[\]]/g, ' ').trim().split(/\s+/);
    const model = t[0];
    const n = (model.match(/^[a-z]/i) ? t.slice(1) : t).map(Number);
    if (n.some(Number.isNaN)) return undefined;
    switch (model.match(/^[a-z]/i) ? model : ['', 'gray', '', 'rgb', 'cmyk'][n.length]) {
        case 'rgb': return n.length >= 3 ? rgb(n[0], n[1], n[2]) : undefined;
        case 'gray': return n.length >= 1 ? rgb(n[0], n[0], n[0]) : undefined;
        case 'cmyk': return n.length >= 4 ? cmyk(...n) : undefined;
        default: return undefined;
    }
}

// PDF literal such as "0 g 0 G" or "1 0 0 rg 1 0 0 RG": the fill color, or
// the stroke color if there is no fill operator.
function parsePdfColor(literal) {
    const tokens = literal.trim().split(/\s+/);
    let fill, stroke;
    for (let i = 0; i < tokens.length; i++) {
        const args = n => tokens.slice(i - n, i).map(Number);
        switch (tokens[i]) {
            case 'g': fill = rgb(...Array(3).fill(args(1)[0])); break;
            case 'G': stroke = rgb(...Array(3).fill(args(1)[0])); break;
            case 'rg': fill = rgb(...args(3)); break;
            case 'RG': stroke = rgb(...args(3)); break;
            case 'k': fill = cmyk(...args(4)); break;
            case 'K': stroke = cmyk(...args(4)); break;
        }
    }
    return fill ?? stroke;
}

const pdfLiteral = text => /\((.*)\)/s.exec(text)?.[1];

class Stack {
    constructor(origin = null) {
        this.origin = origin;
        this.items = [];
        this.page = false;
    }
    clone() {
        const s = new Stack(this.origin);
        s.items = this.items.slice();
        s.page = this.page;
        return s;
    }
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
            if (s.page) color = s.top;
        return color;
    }

    // Interpret a special. Returns true if it is a color special, after
    // updating this.current; false otherwise.
    special(text) {
        let m, stack = this.main, color;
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
            const fill = /^\s*(\[[^\]]*\]|[\d.\s]+)/.exec(m[2])?.[1];
            if (m[1] === 'ecolor') stack.items.pop();
            else if (fill && (color = parseColor(fill)) !== undefined) {
                if (m[1] === 'bcolor') stack.items.push(color);
                else stack.top = color;
            }
        } else if ((m = /^\s*pdfcolorstackinit\s+(\d+)\s*(.*)$/s.exec(text))) {
            stack = new Stack(parsePdfColor(pdfLiteral(m[2]) ?? '') ?? null);
            stack.page = /^\s*page\b/.test(m[2]);
            this.stacks.set(+m[1], stack);
        } else if ((m = /^\s*pdfcolorstack\s+(\d+)\s+(push|pop|set|current)\b\s*(.*)$/s.exec(text))) {
            stack = this.stacks.get(+m[1]);
            if (!stack) return true; // undefined stack: ignored
            if (m[2] === 'pop') stack.items.pop();
            else if (m[2] !== 'current' && (color = parsePdfColor(pdfLiteral(m[3]) ?? '')) !== undefined) {
                if (m[2] === 'push') stack.items.push(color);
                else stack.top = color;
            }
        } else
            return false;
        this.current = stack.top;
        return true;
    }
}
