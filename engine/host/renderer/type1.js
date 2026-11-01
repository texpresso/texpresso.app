// Type 1 fonts (PFB or PFA): encoding and glyph outlines.
// Reference: Adobe Type 1 Font Format.
//
// Outlines are arrays of commands in glyph units (usually 1000/em), y up:
//   ['M', x, y], ['L', x, y], ['C', x1, y1, x2, y2, x, y], ['Z']

const STANDARD_ENCODING = (() => {
    const enc = new Array(256).fill('.notdef');
    const ascii = 'space exclam quotedbl numbersign dollar percent ampersand quoteright ' +
        'parenleft parenright asterisk plus comma hyphen period slash zero one two three ' +
        'four five six seven eight nine colon semicolon less equal greater question at ' +
        'A B C D E F G H I J K L M N O P Q R S T U V W X Y Z bracketleft backslash ' +
        'bracketright asciicircum underscore quoteleft a b c d e f g h i j k l m n o p q ' +
        'r s t u v w x y z braceleft bar braceright asciitilde';
    ascii.split(' ').forEach((name, i) => { enc[32 + i] = name; });
    const high = {
        161: 'exclamdown', 162: 'cent', 163: 'sterling', 164: 'fraction', 165: 'yen',
        166: 'florin', 167: 'section', 168: 'currency', 169: 'quotesingle',
        170: 'quotedblleft', 171: 'guillemotleft', 172: 'guilsinglleft',
        173: 'guilsinglright', 174: 'fi', 175: 'fl', 177: 'endash', 178: 'dagger',
        179: 'daggerdbl', 180: 'periodcentered', 182: 'paragraph', 183: 'bullet',
        184: 'quotesinglbase', 185: 'quotedblbase', 186: 'quotedblright',
        187: 'guillemotright', 188: 'ellipsis', 189: 'perthousand', 191: 'questiondown',
        193: 'grave', 194: 'acute', 195: 'circumflex', 196: 'tilde', 197: 'macron',
        198: 'breve', 199: 'dotaccent', 200: 'dieresis', 202: 'ring', 203: 'cedilla',
        205: 'hungarumlaut', 206: 'ogonek', 207: 'caron', 208: 'emdash', 225: 'AE',
        227: 'ordfeminine', 232: 'Lslash', 233: 'Oslash', 234: 'OE', 235: 'ordmasculine',
        241: 'ae', 245: 'dotlessi', 248: 'lslash', 249: 'oslash', 250: 'oe', 251: 'germandbls',
    };
    for (const [code, name] of Object.entries(high)) enc[code] = name;
    return enc;
})();

const latin1 = bytes => {
    let s = '';
    for (let i = 0; i < bytes.length; i += 8192)
        s += String.fromCharCode.apply(null, bytes.subarray(i, i + 8192));
    return s;
};

function decrypt(bytes, key, skip) {
    const out = new Uint8Array(Math.max(0, bytes.length - skip));
    let r = key;
    for (let i = 0; i < bytes.length; i++) {
        const c = bytes[i];
        if (i >= skip) out[i - skip] = c ^ (r >> 8);
        r = ((c + r) * 52845 + 22719) & 0xffff;
    }
    return out;
}

// Split into cleartext and (still encrypted) eexec portion.
function splitFont(bytes) {
    if (bytes[0] === 0x80) {
        // PFB: segments of [0x80, type, length (4 bytes, little endian)]
        const clear = [], binary = [];
        let pos = 0;
        while (pos + 6 <= bytes.length && bytes[pos] === 0x80 && bytes[pos + 1] !== 3) {
            const type = bytes[pos + 1];
            const len = bytes[pos + 2] | bytes[pos + 3] << 8 | bytes[pos + 4] << 16 | bytes[pos + 5] << 24;
            const seg = bytes.subarray(pos + 6, pos + 6 + len);
            (type === 1 && binary.length === 0 ? clear : binary).push(seg);
            pos += 6 + len;
        }
        const concat = parts => {
            const out = new Uint8Array(parts.reduce((n, p) => n + p.length, 0));
            let o = 0;
            for (const p of parts) { out.set(p, o); o += p.length; }
            return out;
        };
        return { clear: latin1(concat(clear)), encrypted: concat(binary) };
    }
    // PFA: hexadecimal eexec section after "eexec"
    const text = latin1(bytes);
    const at = text.indexOf('eexec');
    if (at < 0) throw new Error('not a Type 1 font');
    const hex = text.slice(at + 5).replace(/\s+/g, '').replace(/0{64,}.*$/s, '');
    const encrypted = new Uint8Array(hex.length >> 1);
    for (let i = 0; i < encrypted.length; i++)
        encrypted[i] = parseInt(hex.substr(2 * i, 2), 16);
    return { clear: text.slice(0, at), encrypted };
}

function parseEncoding(clear) {
    if (/\/Encoding\s+StandardEncoding\s+def/.test(clear))
        return STANDARD_ENCODING.slice();
    const enc = new Array(256).fill('.notdef');
    for (const m of clear.matchAll(/dup\s+(\d+)\s*\/([^\s/\[\]{}()<>]+)\s+put/g))
        if (+m[1] < 256) enc[+m[1]] = m[2];
    return enc;
}

// Read `count` entries "<prefix> <len> RD <len bytes>" starting at pos.
function readBinaryEntries(text, bytes, pos, count, prefix) {
    const re = new RegExp(prefix + '\\s+(\\d+)\\s+\\S+\\s', 'g');
    const entries = [];
    for (let i = 0; i < count; i++) {
        re.lastIndex = pos;
        const m = re.exec(text);
        if (!m) break;
        const start = m.index + m[0].length, len = +m[m.length - 1];
        entries.push([m[1], bytes.subarray(start, start + len)]);
        pos = start + len;
    }
    return { entries, pos };
}

export function parseType1(bytes) {
    const { clear, encrypted } = splitFont(bytes);
    const priv = decrypt(encrypted, 55665, 4);
    const text = latin1(priv);

    const lenIV = +(/\/lenIV\s+(\d+)/.exec(text)?.[1] ?? 4);
    const decode = cs => decrypt(cs, 4330, lenIV);

    const subrs = [];
    let pos = 0;
    const subrsAt = /\/Subrs\s+(\d+)/.exec(text);
    if (subrsAt) {
        const res = readBinaryEntries(text, priv, subrsAt.index, +subrsAt[1], 'dup\\s+(\\d+)');
        for (const [i, cs] of res.entries) subrs[+i] = decode(cs);
        pos = res.pos;
    }

    const charStrings = new Map();
    const csRe = /\/CharStrings\s+(\d+)[^]*?begin/g;
    csRe.lastIndex = pos;
    const csAt = csRe.exec(text);
    if (!csAt) throw new Error('Type 1 font without CharStrings');
    const res = readBinaryEntries(text, priv, csAt.index + csAt[0].length, +csAt[1], '\\/([^\\s/]+)');
    for (const [name, cs] of res.entries) charStrings.set(name, decode(cs));

    const fontMatrix = /\/FontMatrix\s*\[\s*([^\]]+)\]/.exec(clear)?.[1].trim().split(/\s+/).map(Number);

    return {
        encoding: parseEncoding(clear),
        // Glyph units per em (from FontMatrix, normally 1000).
        unitsPerEm: fontMatrix && fontMatrix[0] ? 1 / fontMatrix[0] : 1000,
        outline: name => charStrings.has(name) ? outline(charStrings, subrs, name) : null,
    };
}

function outline(charStrings, subrs, name) {
    const path = [];
    let x = 0, y = 0;
    let sbx = 0;
    let flex = null; // points collected during a flex sequence
    const stack = [];
    const psStack = [];
    let done = false;

    const moveTo = () => {
        if (flex) flex.push([x, y]);
        else path.push(['M', x, y]);
    };

    const run = (cs, dx = 0, dy = 0) => {
        for (let i = 0; i < cs.length && !done;) {
            const v = cs[i++];
            if (v >= 32) {
                if (v <= 246) stack.push(v - 139);
                else if (v <= 250) stack.push((v - 247) * 256 + cs[i++] + 108);
                else if (v <= 254) stack.push(-(v - 251) * 256 - cs[i++] - 108);
                else { stack.push((cs[i] << 24 | cs[i + 1] << 16 | cs[i + 2] << 8 | cs[i + 3])); i += 4; }
                continue;
            }
            switch (v) {
                case 1: case 3: break; // hstem, vstem
                case 4: y += stack.pop(); moveTo(); break; // vmoveto
                case 5: x += stack[0]; y += stack[1]; path.push(['L', x, y]); break; // rlineto
                case 6: x += stack[0]; path.push(['L', x, y]); break; // hlineto
                case 7: y += stack[0]; path.push(['L', x, y]); break; // vlineto
                case 8: { // rrcurveto
                    const [a, b, c, d, e, f] = stack;
                    const x1 = x + a, y1 = y + b, x2 = x1 + c, y2 = y1 + d;
                    x = x2 + e; y = y2 + f;
                    path.push(['C', x1, y1, x2, y2, x, y]);
                    break;
                }
                case 9: path.push(['Z']); break; // closepath
                case 10: { // callsubr
                    const n = stack.pop();
                    if (subrs[n]) run(subrs[n]);
                    continue; // keep the operand stack
                }
                case 11: return; // return
                case 12: {
                    const e = cs[i++];
                    switch (e) {
                        case 0: case 1: case 2: break; // dotsection, vstem3, hstem3
                        case 6: { // seac
                            const [asb, adx, ady, bchar, achar] = stack;
                            const base = charStrings.get(STANDARD_ENCODING[bchar]);
                            const accent = charStrings.get(STANDARD_ENCODING[achar]);
                            const accentDx = adx + sbx - asb;
                            stack.length = 0;
                            if (base) { x = y = 0; run(base); }
                            done = false;
                            if (accent) {
                                const start = path.length;
                                x = y = 0;
                                run(accent);
                                for (let k = start; k < path.length; k++)
                                    for (let j = 1; j < path[k].length; j += 2) {
                                        path[k][j] += accentDx;
                                        path[k][j + 1] += ady;
                                    }
                            }
                            done = true;
                            return;
                        }
                        case 7: sbx = stack[0]; x = sbx + dx; y = stack[1] + dy; break; // sbw
                        case 12: { // div
                            const b = stack.pop(), a = stack.pop();
                            stack.push(a / b);
                            continue;
                        }
                        case 16: { // callothersubr
                            const other = stack.pop(), n = stack.pop();
                            const args = stack.splice(stack.length - n, n);
                            if (other === 1) flex = [];
                            else if (other === 0 && flex) {
                                // reference point, then two curves
                                const p = flex;
                                flex = null;
                                if (p.length >= 7)
                                    path.push(['C', ...p[1], ...p[2], ...p[3]],
                                              ['C', ...p[4], ...p[5], ...p[6]]);
                                psStack.push(args[2], args[1]);
                            } else if (other === 3) psStack.push(3);
                            else if (other !== 2) psStack.push(...args.reverse());
                            continue;
                        }
                        case 17: stack.push(psStack.pop() ?? 0); continue; // pop
                        case 33: x = stack[0]; y = stack[1]; break; // setcurrentpoint
                    }
                    break;
                }
                case 13: sbx = stack[0]; x = sbx + dx; y = dy; break; // hsbw
                case 14: done = true; return; // endchar
                case 21: x += stack[0]; y += stack[1]; moveTo(); break; // rmoveto
                case 22: x += stack[0]; moveTo(); break; // hmoveto
                case 30: { // vhcurveto
                    const [a, b, c, d] = stack;
                    const x1 = x, y1 = y + a, x2 = x1 + b, y2 = y1 + c;
                    x = x2 + d; y = y2;
                    path.push(['C', x1, y1, x2, y2, x, y]);
                    break;
                }
                case 31: { // hvcurveto
                    const [a, b, c, d] = stack;
                    const x1 = x + a, y1 = y, x2 = x1 + b, y2 = y1 + c;
                    x = x2; y = y2 + d;
                    path.push(['C', x1, y1, x2, y2, x, y]);
                    break;
                }
            }
            stack.length = 0;
        }
    };

    run(charStrings.get(name));
    return path;
}
