// The outline of the document: its parts, chapters, sections... and the
// frames of a beamer presentation, as TeX ran them, from the macro calls
// of the input clock (ui/tags.js: the calls, (parent, tag)). Each call of a
// sectioning command made in a file of the project is there, in the order
// TeX made them: not those in comments, \iffalse... or files not read; the
// files read with \input or \include where they are read.
//
// A call made in the body of a macro of the project (\section in the
// definition of \mysection) is shown at the call of that macro: its tag,
// the place of its definition, is before that of the call, while a call
// read in the text (of a file \input) comes after the call of its parent.
// The commands of the distribution have no calls in the project: a
// \section* of \tableofcontents is not there.
//
//   const outline = new Outline()
//   outline.entries(tags, textOf)  // → [{ level, kind, file, line, column, title }]
//                                  // (line from 1, column in code points from 0)
// kind is the name of the sectioning command, or 'frame'; level, its depth
// (part 0, chapter 1... frame 7). textOf(path): the bytes of a file of the
// project as the engine read them, or null (see tags.js).

export const LEVELS = {
    part: 0, addpart: 0, chapter: 1, addchap: 1, section: 2, addsec: 2, subsection: 3, subsubsection: 4,
    paragraph: 5, subparagraph: 6, frame: 7, frametitle: 7,
};

const decoder = new TextDecoder();
const NL = 10, CR = 13;

export class Outline {
    constructor() {
        this.calls = null;   // the calls scanned
        this.log = null;     // the log of the clock then
        this.scanned = 0;    // how many
        this.found = [];     // [{ call, shown, kind }]: shown, the call at which it is shown
        this.lines = new WeakMap(); // bytes → the offsets of their lines
    }

    // The bytes of the line of tag in a file of the project, with the offset
    // of the line start and the column of tag (code points), or null
    at(tags, tag, textOf) {
        if (!tag) return null;
        const i = tags.entryOf(tag);
        if (i < 0) return null;
        const file = tags.files[tags.log[i].file];
        const data = file !== undefined && textOf(file);
        if (!data) return null;
        const b = tags.offsetOf(i, tag);
        if (b < 0) return null;
        let start = Math.min(b, data.length);
        while (start > 0 && data[start - 1] !== NL && data[start - 1] !== CR) start--;
        let end = Math.min(b, data.length);
        while (end < data.length && data[end] !== NL && data[end] !== CR) end++;
        // (column in code points)
        let column = 0;
        for (let k = start; k < b; k++) if ((data[k] & 0xc0) !== 0x80) column++;
        return { file, data, start, end, column };
    }

    // The sectioning command called at tag: its name, or null
    nameAt(tags, tag, textOf) {
        const p = this.at(tags, tag, textOf);
        if (!p) return null;
        const chars = Array.from(decoder.decode(p.data.subarray(p.start, p.end)));
        // (on the name or its backslash)
        let c = Math.min(p.column, chars.length - 1);
        while (c > 0 && /[A-Za-z@]/.test(chars[c]) && chars[c - 1] !== '\\') c--;
        if (chars[c] !== '\\' && chars[c - 1] === '\\') c--;
        const m = /^\\([A-Za-z@]+)\s*(?:\{\s*([A-Za-z]+)\s*\})?/.exec(chars.slice(c, c + 40).join(''));
        if (!m) return null;
        if (m[1] === 'begin') return m[2] === 'frame' ? 'frame' : null;
        return m[1] in LEVELS && m[1] !== 'frame' ? m[1] : null;
    }

    // The first position of the clock whose text may have changed since the
    // last scan: that of the first entry of the log that differs (read
    // again after a backtrack), or Infinity
    changedFrom(log) {
        const old = this.log;
        if (!old || old === log) return Infinity;
        const same = (a, b) => a.clock === b.clock && a.file === b.file && a.offset === b.offset && a.version === b.version;
        let k = 0;
        while (k < log.length && k < old.length && same(log[k], old[k])) k++;
        return Math.min(log[k]?.clock ?? Infinity, old[k]?.clock ?? Infinity);
    }

    // The calls new since the last scan (all of them, after a backtrack)
    scan(tags, textOf) {
        const calls = tags.calls, old = this.calls;
        // After a backtrack: the calls before it are the same (a prefix),
        // the scan goes on from the first that changed. A position of the
        // clock read again names other text: a call there is another one
        // (\par of a line inserted before \section has its tag)
        const changed = this.changedFrom(tags.log);
        const same = i => calls[i].parent === old[i].parent && calls[i].tag === old[i].tag;
        let n = old ? Math.min(this.scanned, calls.length) : 0;
        if (n > 1 && !same(n - 1)) {
            let lo = 1, hi = n - 1;
            while (lo < hi) {
                const mid = (lo + hi) >> 1;
                if (same(mid)) lo = mid + 1;
                else hi = mid;
            }
            n = lo;
        }
        if (changed !== Infinity)
            for (let i = 1; i < n; i++)
                if (calls[i].tag >= changed) { n = i; break; }
        if (n < this.scanned) {
            this.scanned = n;
            this.found = this.found.filter(f => f.call < n);
        }
        this.calls = calls;
        this.log = tags.log;
        for (let i = Math.max(1, this.scanned); i < calls.length; i++) {
            const kind = this.nameAt(tags, calls[i].tag, textOf);
            if (!kind) continue;
            // In the body of a macro of the project: shown at its call
            let shown = i;
            for (let p = calls[shown].parent; p > 0 && p < shown && calls[shown].tag < calls[p].tag; p = calls[p].parent) {
                if (!this.at(tags, calls[p].tag, textOf)) break;
                shown = p;
            }
            this.found.push({ call: i, shown, kind });
        }
        this.scanned = calls.length;
    }

    entries(tags, textOf) {
        this.scan(tags, textOf);
        const out = [], seen = new Set();
        for (const { shown, kind } of this.found) {
            // (a macro making two sections: shown once, the first)
            if (seen.has(shown)) continue;
            seen.add(shown);
            const p = this.at(tags, this.calls[shown].tag, textOf);
            if (!p) continue;
            const text = decoder.decode(p.data.subarray(p.start, Math.min(p.data.length, p.end + 2000)));
            const chars = Array.from(text);
            const from = chars.slice(0, p.column).join('').length;
            const title = titleOf(text.slice(from), kind);
            const entry = { level: LEVELS[kind], kind: kind === 'frametitle' ? 'frame' : kind, file: p.file,
                            line: this.lineOf(p.data, p.start), column: p.column, title };
            // \frametitle names the frame before it, if it had no title
            const prev = out.at(-1);
            if (kind === 'frametitle' && prev?.kind === 'frame' && !prev.title && prev.file === entry.file) {
                prev.title = title;
                continue;
            }
            out.push(entry);
        }
        return out;
    }

    // The line (from 1) of the byte offset of data
    lineOf(data, offset) {
        let starts = this.lines.get(data);
        if (!starts) {
            starts = [0];
            for (let i = 0; i < data.length; i++) if (data[i] === NL) starts.push(i + 1);
            this.lines.set(data, starts);
        }
        let lo = 0, hi = starts.length;
        while (lo < hi) {
            const mid = (lo + hi) >> 1;
            if (starts[mid] <= offset) lo = mid + 1;
            else hi = mid;
        }
        return lo;
    }
}

// The title of the call at the start of text (\section*[short]{Title},
// \begin{frame}<2->[options]{Title}, \mysection{Title}): its first
// argument in braces, as plain text; '' if none
export function titleOf(text, kind) {
    let i = text.indexOf('\\') + 1;
    while (i < text.length && /[A-Za-z@]/.test(text[i])) i++;
    const skip = () => { while (i < text.length && /\s/.test(text[i])) i++; };
    const group = (open, close) => {
        let depth = 0, j = i;
        for (; j < text.length; j++) {
            if (text[j] === '\\') { j++; continue; }
            if (text[j] === '%') { while (j < text.length && text[j] !== '\n') j++; continue; }
            if (text[j] === open) depth++;
            else if (text[j] === close && --depth === 0) break;
        }
        const inner = text.slice(i + 1, j);
        i = j + 1;
        return inner;
    };
    skip();
    if (kind === 'frame' && text[i] === '{') group('{', '}'); // {frame}
    skip();
    if (text[i] === '*') { i++; skip(); }
    for (;;) {
        if (text[i] === '<') group('<', '>');
        else if (text[i] === '[') group('[', ']');
        else break;
        skip();
    }
    return text[i] === '{' ? plain(group('{', '}')) : '';
}

// TeX as plain text, roughly: the arguments of the commands kept, the
// commands, braces and labels left out
function plain(tex) {
    return tex.replace(/%[^\n]*/g, '')
        .replace(/\\(?:label|index|footnote|thanks|protect|nolinebreak|linebreak)\b\s*(?:\[[^\]]*\])?(?:\{[^{}]*\})?/g, '')
        .replace(/\\\\|~|\\[ ,;:!]/g, ' ')
        .replace(/\\([&%$#_{}])/g, '$1')
        .replace(/\\[A-Za-z@]+\*?\s*/g, '')
        .replace(/[{}]/g, '')
        .replace(/\s+/g, ' ')
        .trim();
}
