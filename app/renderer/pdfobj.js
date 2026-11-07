// PDF objects in specials (pdf:obj, pdf:put, pdf:stream, pdf:code...), and
// the document-level object store of dvipdfmx (see dvi_pdfstore.c and
// dvi_xobject.c in texpresso).
//
// Values: numbers, booleans and null are JS values; names are PdfName,
// strings PdfString (bytes as a latin1 string), arrays JS arrays,
// dictionaries PdfDict (with .stream for streams), references PdfRef
// ("@name" of dvipdfmx, or "N G R").

export class PdfName {
    constructor(name) { this.name = name; }
}

export class PdfString {
    constructor(bytes) { this.bytes = bytes; }
}

export class PdfRef {
    constructor(num) { this.num = num; }
}

export class PdfDict {
    constructor() { this.map = new Map(); this.stream = null; }
    get(key) { return this.map.get(key); }
    set(key, value) { this.map.set(key, value); }
    has(key) { return this.map.has(key); }
    delete(key) { this.map.delete(key); }
    entries() { return this.map.entries(); }
}

export class PdfOp {
    constructor(op) { this.op = op; }
}

const DICT_END = Symbol('>>'), ARRAY_END = Symbol(']');

const isWhite = c => c === 32 || c === 10 || c === 13 || c === 9 || c === 12 || c === 0;
const isDelim = c => c === 40 || c === 41 || c === 60 || c === 62 || c === 91 || c === 93 ||
                     c === 123 || c === 125 || c === 47 || c === 37;
// Characters of dvipdfmx names (@name)
const isIdent = c => c > 32 && c < 127 && !isDelim(c);

// Tokens of PDF syntax over a latin1 string.
export class Lexer {
    constructor(text, pos = 0, end = text.length) {
        this.text = text;
        this.pos = pos;
        this.end = end;
    }

    skipSpace() {
        const t = this.text;
        while (this.pos < this.end) {
            const c = t.charCodeAt(this.pos);
            if (isWhite(c)) this.pos++;
            else if (c === 37) { // comment
                while (this.pos < this.end && t[this.pos] !== '\n' && t[this.pos] !== '\r') this.pos++;
            } else break;
        }
    }

    atEnd() {
        this.skipSpace();
        return this.pos >= this.end;
    }

    // The next token: a value, PdfOp for keywords, DICT_END or ARRAY_END,
    // '<<' / '[' as strings for openers, or undefined at the end.
    token() {
        this.skipSpace();
        if (this.pos >= this.end) return undefined;
        const t = this.text, start = this.pos, c = t.charCodeAt(start);
        if (c === 40) return this.literalString();
        if (c === 60) {
            if (t[start + 1] === '<') { this.pos += 2; return '<<'; }
            return this.hexString();
        }
        if (c === 62) { this.pos += t[start + 1] === '>' ? 2 : 1; return DICT_END; }
        if (c === 91) { this.pos++; return '['; }
        if (c === 93) { this.pos++; return ARRAY_END; }
        if (c === 123 || c === 125) { this.pos++; return new PdfOp(t[start]); }
        if (c === 47) {
            this.pos++;
            while (this.pos < this.end && !isWhite(t.charCodeAt(this.pos)) && !isDelim(t.charCodeAt(this.pos))) this.pos++;
            return new PdfName(t.slice(start + 1, this.pos).replace(/#([0-9a-fA-F]{2})/g,
                (_, h) => String.fromCharCode(parseInt(h, 16))));
        }
        if (c === 64) { // @name
            this.pos++;
            while (this.pos < this.end && isIdent(t.charCodeAt(this.pos))) this.pos++;
            return { at: t.slice(start + 1, this.pos) };
        }
        while (this.pos < this.end && !isWhite(t.charCodeAt(this.pos)) && !isDelim(t.charCodeAt(this.pos))) this.pos++;
        if (this.pos === start) { this.pos++; return new PdfOp(t[start]); }
        const word = t.slice(start, this.pos);
        if (/^[+-]?(\d+\.?\d*|\.\d+)$/.test(word)) return parseFloat(word);
        if (word === 'true') return true;
        if (word === 'false') return false;
        if (word === 'null') return null;
        return new PdfOp(word);
    }

    literalString() {
        const t = this.text;
        let depth = 0, out = '';
        this.pos++;
        while (this.pos < this.end) {
            const ch = t[this.pos++];
            if (ch === '\\') {
                const e = t[this.pos++];
                const esc = { n: '\n', r: '\r', t: '\t', b: '\b', f: '\f' }[e];
                if (esc) out += esc;
                else if (e >= '0' && e <= '7') {
                    let oct = e;
                    while (oct.length < 3 && t[this.pos] >= '0' && t[this.pos] <= '7') oct += t[this.pos++];
                    out += String.fromCharCode(parseInt(oct, 8) & 255);
                } else if (e === '\r') { if (t[this.pos] === '\n') this.pos++; }
                else if (e !== '\n' && e !== undefined) out += e;
            } else if (ch === '(') { depth++; out += ch; }
            else if (ch === ')') { if (depth-- === 0) break; out += ch; }
            else out += ch;
        }
        return new PdfString(out);
    }

    hexString() {
        const t = this.text;
        const close = t.indexOf('>', this.pos);
        const end = close < 0 || close > this.end ? this.end : close;
        let hex = t.slice(this.pos + 1, end).replace(/[^0-9a-fA-F]/g, '');
        if (hex.length % 2) hex += '0';
        this.pos = end + 1;
        let out = '';
        for (let i = 0; i < hex.length; i += 2) out += String.fromCharCode(parseInt(hex.slice(i, i + 2), 16));
        return new PdfString(out);
    }
}

// Parse one object; store resolves "@name" (created if missing).
// Returns undefined at the end of input.
export function parseObject(lexer, store, tok = lexer.token()) {
    if (tok === '<<') {
        const dict = new PdfDict();
        for (;;) {
            const key = lexer.token();
            if (key === DICT_END || key === undefined) break;
            if (!(key instanceof PdfName)) continue;
            const value = parseObject(lexer, store);
            if (value === undefined) break;
            dict.set(key.name, value);
        }
        return dict;
    }
    if (tok === '[') {
        const array = [];
        for (;;) {
            const t = lexer.token();
            if (t === ARRAY_END || t === undefined) break;
            const value = parseObject(lexer, store, t);
            // "N G R" references
            if (value instanceof PdfOp && value.op === 'R' && array.length >= 2) {
                array.splice(-2, 2, new PdfRef(`${array.at(-2)} ${array.at(-1)}`));
                continue;
            }
            array.push(value);
        }
        return array;
    }
    if (tok && tok.at !== undefined) return store ? store.ref(tok.at) : null;
    return tok;
}

// Parse a content stream: calls onOp(operator, operands) for each operator.
// Errors of onOp are reported to onError, and interpretation continues.
export function parseContent(text, onOp, store, onError = err => { throw err; }) {
    const lexer = new Lexer(text);
    let operands = [];
    for (;;) {
        const tok = lexer.token();
        if (tok === undefined) break;
        if (tok instanceof PdfOp) {
            if (tok.op === 'BI') { // inline image: skipped
                const ei = text.indexOf('EI', lexer.pos);
                lexer.pos = ei < 0 ? lexer.end : ei + 2;
                operands = [];
                continue;
            }
            try {
                onOp(tok.op, operands);
            } catch (err) {
                onError(err);
            }
            operands = [];
        } else if (tok === DICT_END || tok === ARRAY_END)
            continue;
        else
            operands.push(parseObject(lexer, store, tok));
    }
}

// Merge src into dst; with deep, sub-dictionaries are merged too (used for
// resources: "pdf:put @resources << /ExtGState << ... >> >>").
function mergeDict(dst, src, deep) {
    for (const [key, value] of src.entries()) {
        const old = dst.get(key);
        if (deep && old instanceof PdfDict && value instanceof PdfDict && old !== value)
            mergeDict(old, value, false);
        else
            dst.set(key, value);
    }
}

// Find the "stream" keyword following a dictionary
function findStreamKeyword(text, from) {
    for (let p = text.indexOf('stream', from); p >= 0; p = text.indexOf('stream', p + 1)) {
        const after = text.charCodeAt(p + 6);
        if (p + 6 < text.length && !isWhite(after)) continue;
        let q = p;
        while (q > from && isWhite(text.charCodeAt(q - 1))) q--;
        if (text.slice(q - 2, q) === '>>') return p;
    }
    return -1;
}

// The objects of a document, and the specials that define them.
export class PdfStore {
    constructor() {
        this.names = new Map();   // @name → object number
        this.objects = new Map(); // object number → value
        this.count = 0;
        this.pageResources = new PdfDict();
        // The objects referred to but not defined yet, while a page is drawn
        // (render.js): LuaTeX's XDV defines pgf's resources at the end
        this.missing = null;
        // Forms being recorded (pdf:bxobj ... pdf:exobj)
        this.forms = [];
    }

    ref(name) {
        if (name === 'resources') return this.currentResources();
        let num = this.names.get(name);
        if (num === undefined) this.names.set(name, num = ++this.count);
        return new PdfRef(num);
    }

    lookupName(name) {
        const num = this.names.get(name);
        return num === undefined ? null : this.resolve(new PdfRef(num));
    }

    resolve(value) {
        for (let i = 0; i < 8 && value instanceof PdfRef; i++) {
            const num = value.num;
            value = this.objects.get(num) ?? null;
            if (value === null) this.missing?.add(num);
        }
        return value ?? null;
    }

    // Resolved dictionary entry
    get(dict, key) {
        dict = this.resolve(dict);
        return dict instanceof PdfDict ? this.resolve(dict.get(key)) : null;
    }

    currentResources() {
        if (this.forms.length) {
            const form = this.forms.at(-1).dict;
            if (!(form.get('Resources') instanceof PdfDict)) form.set('Resources', new PdfDict());
            return form.get('Resources');
        }
        return this.pageResources;
    }

    // Parse "@name" at the beginning of args: [num, rest] or null
    parseName(args) {
        const m = /^\s*@([!"#$&'*+,\-.0-9:;=?@A-Z\\^_`a-z|~]+)/.exec(args);
        if (!m) return null;
        return [this.ref(m[1]).num, args.slice(m[0].length)];
    }

    // pdf:obj @name OBJECT | pdf:obj @name DICT stream DATA endstream
    obj(args) {
        const named = this.parseName(args);
        if (!named) return;
        const [num, rest] = named;
        const kw = findStreamKeyword(rest, 0);
        const value = parseObject(new Lexer(rest, 0, kw >= 0 ? kw : rest.length), this);
        if (value === undefined) return;
        if (kw >= 0 && value instanceof PdfDict) {
            let data = kw + 6;
            if (rest[data] === '\r') data++;
            if (rest[data] === '\n') data++;
            let end = rest.lastIndexOf('endstream');
            if (end < data) end = rest.length;
            if (end > data && /[\r\n]/.test(rest[end - 1])) end--;
            if (end > data && /[\r\n]/.test(rest[end - 1])) end--;
            value.stream = rest.slice(data, end);
        }
        this.objects.set(num, value);
    }

    // pdf:put @name OBJECT... | pdf:put @resources DICT
    put(args) {
        let target, num = 0, resources = false, rest;
        const m = /^\s*@resources(?=[\s<]|$)/.exec(args);
        if (m) {
            target = this.currentResources();
            resources = true;
            rest = args.slice(m[0].length);
        } else {
            const named = this.parseName(args);
            if (!named) return;
            [num, rest] = named;
            target = this.objects.get(num);
        }
        const lexer = new Lexer(rest);
        for (let value; (value = parseObject(lexer, this)) !== undefined;) {
            if (target === undefined && num) {
                this.objects.set(num, value);
                target = value;
            } else if (target instanceof PdfDict && value instanceof PdfDict)
                mergeDict(target, value, resources);
            else if (Array.isArray(target))
                Array.isArray(value) ? target.push(...value) : target.push(value);
        }
    }

    // pdf:stream @name (DATA) [DICT]
    stream(args) {
        const named = this.parseName(args);
        if (!named) return;
        const [num, rest] = named;
        const lexer = new Lexer(rest);
        const data = parseObject(lexer, this);
        if (!(data instanceof PdfString)) return;
        let dict = parseObject(lexer, this);
        if (!(dict instanceof PdfDict)) dict = new PdfDict();
        dict.delete('Filter');
        dict.delete('DecodeParms');
        dict.stream = data.bytes;
        this.objects.set(num, dict);
    }

    // pdf:image @name ...: a named image, for pdf:uxobj
    image(num, xf, file) {
        const dict = new PdfDict();
        dict.set('Type', new PdfName('XObject'));
        dict.set('Subtype', new PdfName('Image'));
        dict.file = file;
        dict.xf = xf;
        this.objects.set(num, dict);
    }

    // pdf:bxobj @name [dimensions]; start is the DVI offset after the special
    beginForm(args, start, font, parseDims) {
        const named = this.parseName(args);
        if (!named) return false;
        const [num, rest] = named;
        const xf = parseDims(rest);
        const bbox = xf.bbox ?? [0, isNaN(xf.depth) ? 0 : -xf.depth,
                                 isNaN(xf.width) ? 0 : xf.width, isNaN(xf.height) ? 0 : xf.height];
        const dict = new PdfDict();
        dict.set('Type', new PdfName('XObject'));
        dict.set('Subtype', new PdfName('Form'));
        dict.set('BBox', bbox);
        dict.set('Resources', new PdfDict());
        this.forms.push({ num, dict, start, font });
        return true;
    }

    // pdf:exobj [DICT]; end is the DVI offset of the special
    endForm(args, end) {
        const form = this.forms.pop();
        if (!form) return false;
        const attr = parseObject(new Lexer(args), this);
        if (attr instanceof PdfDict) mergeDict(form.dict, attr, false);
        form.dict.dvi = { start: form.start, end, font: form.font };
        this.objects.set(form.num, form.dict);
        return true;
    }
}
