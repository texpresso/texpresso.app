// Beamer documents: the frames of a source, for the outline of the editor.
//
//   isBeamer(text)   // the text loads the beamer class
//   frames(text)     // [{ from, to, title }]: lines of \begin{frame} and \end{frame}

export const isBeamer = text => /^[^%\n]*\\documentclass\s*(\[[^\]]*\])?\s*\{beamer\}/m.test(text);

// The text of a line before its comment
const code = line => line.replace(/(^|[^\\])%.*$/, '$1');

// The contents of the group starting at text[i] = open, or null
function group(text, i, open, close) {
    if (text[i] !== open) return null;
    let depth = 0;
    for (let j = i; j < text.length; j++) {
        if (text[j] === '\\') { j++; continue; }
        if (text[j] === open) depth++;
        else if (text[j] === close && --depth === 0) return { text: text.slice(i + 1, j), end: j + 1 };
    }
    return null;
}

// The title given after \begin{frame}: <overlays>[options]{title}
function titleAfterBegin(rest) {
    let i = 0;
    for (;;) {
        while (rest[i] === ' ' || rest[i] === '\t') i++;
        const g = group(rest, i, '<', '>') ?? group(rest, i, '[', ']');
        if (!g) break;
        i = g.end;
    }
    return group(rest, i, '{', '}')?.text ?? null;
}

const clean = title => title.replace(/\\[a-zA-Z@]+\*?\s*/g, ' ').replace(/[{}~]/g, ' ').replace(/\s+/g, ' ').trim();

export function frames(text) {
    const lines = text.split('\n');
    const result = [];
    let current = null;
    for (let n = 0; n < lines.length; n++) {
        const line = code(lines[n]);
        const begin = /\\begin\s*\{frame\}/.exec(line);
        if (begin && !current) {
            const title = titleAfterBegin(line.slice(begin.index + begin[0].length));
            current = { from: n + 1, to: null, title: title === null ? null : clean(title) };
            result.push(current);
        }
        if (current && current.title === null) {
            const m = /\\frametitle\s*(?:<[^>]*>)?\s*(?:\[[^\]]*\])?\s*\{/.exec(line);
            if (m) current.title = clean(group(line, m.index + m[0].length - 1, '{', '}')?.text ?? '');
        }
        if (current && /\\end\s*\{frame\}/.test(line) && !(begin && n + 1 === current.from && line.indexOf('\\end') < begin.index)) {
            current.to = n + 1;
            current = null;
        }
    }
    if (current) current.to = lines.length;
    return result;
}
