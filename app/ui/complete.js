// Completion and definitions from the engine, as TeXpresso's editor modes
// (emacs/texpresso.el): the engine knows the control sequences defined at
// each place of the document, with the catcodes there, and where each was
// defined (tex_query in engine/src/rmain.c, through worker.js).
//
//   const source = texCompletion({ ask, path, labels, files })
//     ask(question): a promise of the fields of the engine's answer (null:
//       no engine), question { kind, path, line, column, arg, flag }
//     path(): the path of the file edited
//     labels(): the \label{NAME} of the sources, [{ name, path, line }]
//     files(): a promise of the names of the files of the bundle
// Their options show the hint of the command or package (ui/hints.js).
//   definitionAt(state, pos, ask, path): a promise of the definition of the
//     control sequence at pos: { name, path, line, column } (column in bytes,
//     see fromBytes; path bundle://NAME for a file of the bundle), or
//     { name, reason }

import { hintFor, packageHint, hintElement, symbols } from './hints.js';

export const QUERY = { complete: 0, prefix: 1, environments: 2, definition: 3, trace: 4 };

// The commands whose arguments are completed, by kind
const ARGUMENTS = {
    environment: ['begin', 'end'],
    package: ['usepackage', 'RequirePackage'],
    class: ['documentclass', 'LoadClass'],
    label: ['ref', 'eqref', 'pageref', 'cref', 'Cref', 'cpageref', 'Cpageref', 'autoref', 'Autoref',
            'nameref', 'vref', 'Vref', 'labelcref', 'crefrange'],
    citation: ['cite', 'citep', 'citet', 'citealt', 'citealp', 'citeauthor', 'citeyear', 'nocite',
               'Cite', 'Citep', 'Citet', 'parencite', 'textcite', 'autocite', 'footcite'],
};
const KIND_OF = new Map(Object.entries(ARGUMENTS).flatMap(([kind, names]) => names.map(n => [n, kind])));
const DELIMITER = /[{},\\%]/;

// The argument of a command of ARGUMENTS before column col of the line:
// { kind, command, start } (start: the name being typed, after the brace or
// the comma of a list), or null
export function argumentContext(text, col) {
    let i = col;
    while (i > 0 && !DELIMITER.test(text[i - 1]) && col - i < 200) i--;
    let start = i;
    while (start < col && /[ \t]/.test(text[start])) start++;
    let j = i;
    // the elements before, in a list
    while (text[j - 1] === ',') {
        j--;
        while (j > 0 && !DELIMITER.test(text[j - 1])) j--;
    }
    if (text[j - 1] !== '{') return null;
    j--;
    // the options, the star
    while (text[j - 1] === ']') {
        const open = text.lastIndexOf('[', j - 1);
        if (open < 0) break;
        j = open;
    }
    if (text[j - 1] === '*') j--;
    const end = j;
    while (j > 0 && /[a-zA-Z]/.test(text[j - 1])) j--;
    if (text[j - 1] !== '\\') return null;
    const command = text.slice(j, end), kind = KIND_OF.get(command);
    return kind ? { kind, command, start } : null;
}

// The environment open at offset end of text (of the \begin{NAME} and
// \end{NAME} before it, out of the comments), or null
export function openEnvironment(text, end) {
    const stack = [];
    const re = /%[^\n]*|\\\\|\\(begin|end)\{([^}\n]*)\}/g;
    re.lastIndex = 0;
    for (let m; (m = re.exec(text)) && m.index < end;) {
        if (!m[1] || m.index + m[0].length > end) continue;
        if (m[1] === 'begin') stack.push(m[2]);
        else stack.pop();
    }
    return stack.at(-1) ?? null;
}

const base = path => path.slice(path.lastIndexOf('/') + 1);

// The items of an answer: groups of 5 fields (name, kind, path, line, text)
function items(fields, from = 0) {
    const out = [];
    for (let i = from; i + 5 <= fields.length; i += 5)
        out.push({ name: fields[i], kind: fields[i + 1], path: fields[i + 2], line: +fields[i + 3], text: fields[i + 4] });
    return out;
}

// Where an item is defined, for its detail: "file.tex:12", "format"
function place(item) {
    if (item.path) return `${base(item.path.replace(/^bundle:\/\//, ''))}:${item.line}`;
    return item.kind === 'macro' ? 'format' : '';
}

// The groups of a macro's text at the top level ({1.2}{3}{Title}...)
function groups(text) {
    const out = [];
    for (let i = 0; i < text.length; i++) {
        if (text[i] !== '{') continue;
        let depth = 0, j = i;
        for (; j < text.length; j++) {
            if (text[j] === '{') depth++;
            else if (text[j] === '}' && --depth === 0) break;
        }
        out.push(text.slice(i + 1, j).replace(/[{}]/g, ''));
        i = j;
    }
    return out;
}

// The detail of a label (its number and page) or a citation (its text),
// from the macro \r@NAME or \b@KEY
function labelDetail(kind, text) {
    const g = groups(text ?? '');
    if (kind === 'label')
        return `label ${g[0] || '?'}${g[1] ? `, page ${g[1]}` : ''}${g[2] ? `, ${g[2]}` : ''}`;
    return `citation ${g.filter(Boolean).join(' ') || text}`;
}

const TYPES = { macro: 'function', primitive: 'keyword' };
const MAX = 5000; // (as the engine: more were left out)

// How often documents use each package, class, environment and command
// (vendor/usage/usage.json, from a sample of arXiv): the options are ranked
// by it, more used first among the matches as good, as used where the
// cursor is (see rank). CodeMirror's scores are apart by 100 between kinds
// of matches, by 1 per character of length within: a boost below 99 only
// orders the matches as good.
let usage = null;
const loadUsage = () => usage ??= fetch(new URL('../vendor/usage/usage.json', import.meta.url))
    .then(r => r.ok ? r.json() : null).catch(() => null);

// Whether offset pos of text is in math: in $…$, \[…\], \(…\), a math
// environment, out of \text{…} and the like (as vendor/usage/build.sh
// counts them), read from the start of the paragraph (math has no blank
// line)
const MATH_ENVIRONMENTS = new Set(['equation', 'align', 'gather', 'multline', 'flalign', 'alignat', 'eqnarray', 'math',
    'displaymath', 'dmath', 'IEEEeqnarray'].flatMap(e => [e, e + '*']));
const TEXT_ARGUMENT = new Set(['text', 'textrm', 'textbf', 'textit', 'textsf', 'texttt', 'textup', 'textnormal', 'mbox',
    'hbox', 'intertext', 'shortintertext', 'tag']);
export function inMath(text, pos) {
    let blank = 0;
    for (const m of text.slice(0, pos).matchAll(/\n[ \t]*\n/g)) blank = m.index;
    const stack = [{ mode: 'text', depth: -1, delimiter: null }];
    let depth = 0, pending = null;
    const re = /%[^\n]*|\\(?:(begin|end)\s*\{([^{}\s]*)\}|([A-Za-z]+)|([^]))|(\$\$?)|([{}])/g;
    re.lastIndex = blank;
    for (let m; (m = re.exec(text)) && m.index + m[0].length <= pos;) {
        const top = stack.at(-1), mode = top.mode;
        const [, name, env, cs, symbol, dollar, brace] = m;
        if (brace === '{') {
            depth++;
            if (pending) stack.push({ mode: pending, depth, delimiter: null });
        }
        else if (brace === '}') {
            if (stack.length > 1 && top.depth === depth) stack.pop();
            depth--;
        }
        pending = null;
        if (name === 'begin') {
            if (MATH_ENVIRONMENTS.has(env) && mode === 'text') stack.push({ mode: 'math', depth: -1, delimiter: `env:${env}` });
        }
        else if (name === 'end') {
            if (top.delimiter === `env:${env}`) stack.pop();
        }
        else if (cs) {
            if (TEXT_ARGUMENT.has(cs) && mode === 'math') pending = 'text';
            else if (cs === 'ensuremath' && mode === 'text') pending = 'math';
        }
        else if (symbol === '(' || symbol === '[') stack.push({ mode: 'math', depth: -1, delimiter: symbol });
        else if (symbol === ')' || symbol === ']') {
            if (top.delimiter === (symbol === ')' ? '(' : '[')) stack.pop();
        }
        else if (dollar) {
            if (top.delimiter === dollar) stack.pop();
            else if (mode === 'text') stack.push({ mode: 'math', depth: -1, delimiter: dollar });
        }
    }
    return stack.at(-1).mode === 'math';
}

// The command before offset end of text at its level of braces, in the
// same math or text (as vendor/usage/build.sh reads it): a name,
// begin{ENV}, end{ENV} or null
export function previousCommand(text, end) {
    const re = /%[^\n]*|\\(?:(begin|end)\s*\{([^{}\s]*)\}|([A-Za-z]+)|([()[\]])|[^])|([{}])|\$/g;
    re.lastIndex = Math.max(0, end - 4000);
    let depth = 0;
    const last = new Map([[0, null]]);
    for (let m; (m = re.exec(text)) && m.index < end;) {
        if (m.index + m[0].length > end) break;
        if (m[5] === '{') last.set(++depth, null);
        else if (m[5] === '}') {
            last.delete(depth--);
            if (!last.has(depth)) last.set(depth, null);
        }
        else if (m[1]) last.set(depth, `${m[1]}{${m[2]}}`);
        else if (m[3]) last.set(depth, m[3]);
        else if (m[4] || m[0] === '$') last.set(depth, null); // (into or out of math)
    }
    return last.get(depth) ?? null;
}

// Where the cursor is, for the ranking: in math, in the preamble (or a
// package), the innermost environment, the command before
function contextAt(state, end, path) {
    const head = state.doc.sliceString(0, end);
    const environment = openEnvironment(head, end);
    return {
        // (in math: a paragraph back at most)
        math: inMath(head.slice(-20000), Math.min(end, 20000)),
        preamble: /\.(sty|cls)$/i.test(path) || (head.includes('\\documentclass') && !head.includes('\\begin{document}')),
        environment: environment === 'document' ? null : environment,
        previous: previousCommand(head, end),
    };
}

// How many times the document uses each command (\name) and environment
// (begin{name}): counted again every 2 s at most as it is edited
let ownUses = { doc: null, time: 0, counts: new Map() };
function usesOf(doc) {
    if (ownUses.doc === doc || (ownUses.doc && Date.now() - ownUses.time < 2000)) return ownUses.counts;
    const counts = new Map(), text = doc.toString();
    for (const m of text.matchAll(/\\(?:begin\s*\{([^{}\s]+)\}|([A-Za-z@]+))/g)) {
        const key = m[1] ? `begin{${m[1]}}` : m[2];
        counts.set(key, (counts.get(key) ?? 0) + 1);
    }
    ownUses = { doc, time: Date.now(), counts };
    return counts;
}

// The boost of a command or environment (kind) where the cursor is: its
// share of the documents using it there (in math, the preamble, the body:
// 0 to 25), how much more it is used in the environment or after the
// command before (its lift: up to 70), how many times this document uses
// it (up to 20)
function rank(table, ctx, uses, kind, name) {
    const base = kind === 'commands' ? (ctx.math ? 'math' : ctx.preamble ? 'preamble' : 'commands')
        : ctx.math ? 'mathEnvironments' : 'environments';
    let lift = table?.inEnvironment?.[ctx.environment]?.[kind]?.[name] ?? 1;
    if (kind === 'commands') lift = Math.max(lift, table?.after?.[ctx.previous]?.[name] ?? 1);
    const own = uses.get(kind === 'commands' ? name : `begin{${name}}`) ?? 0;
    return Math.min(98, boost(table, base, name) + Math.min(70, Math.round(8 * Math.log2(lift)))
                        + Math.min(20, Math.round(5 * Math.log2(1 + own))));
}

const share = (table, kind, name) => (table?.[kind]?.[name] ?? 0) / (table?.documents || 1);
const boost = (table, kind, name) => Math.round(12.5 * Math.log10(1 + 99 * share(table, kind, name)));

export function texCompletion({ ask, path, labels, files }) {
    return async context => {
        const { state, pos } = context;
        const line = state.doc.lineAt(pos), col = pos - line.from, before = line.text.slice(0, col);
        const where = { path: path(), line: line.number, column: col };
        if (!where.path) return null;

        const arg = argumentContext(line.text, col);
        const table = await loadUsage();
        const uses = usesOf(state.doc);
        if (arg) {
            const prefix = line.text.slice(arg.start, col);
            let to = col;
            while (to < line.text.length && !/[{},\\%\s]/.test(line.text[to])) to++;
            const result = options => options.length ? {
                from: line.from + arg.start, to: line.from + to, options, validFor: /^[^{},\\%\s]*$/,
            } : null;
            switch (arg.kind) {
                case 'environment': {
                    const fields = await ask({ ...where, kind: QUERY.environments, arg: prefix });
                    if (!fields) return null;
                    const open = arg.command === 'end' ? openEnvironment(state.doc.sliceString(0, pos), pos) : null;
                    const ctx = contextAt(state, line.from + arg.start, where.path);
                    return result(items(fields).map(it => ({
                        label: it.name, type: 'class',
                        detail: it.name === open ? 'open environment' : `environment, ${place(it)}`,
                        boost: it.name === open ? 99 : rank(table, ctx, uses, 'environments', it.name),
                        info: () => hintFor(it.name, it, 'environments').then(h => h && hintElement(h)),
                    })));
                }
                case 'label':
                case 'citation': {
                    const pre = arg.kind === 'label' ? 'r@' : 'b@';
                    const fields = await ask({ ...where, kind: QUERY.prefix, arg: pre + prefix, flag: 1 });
                    const seen = new Set(), options = [];
                    for (const it of items(fields ?? [])) {
                        const name = it.name.slice(2);
                        // cleveref also defines \r@NAME@cref; \ref of an
                        // unknown label makes it \relax
                        if (name.endsWith('@cref') || it.kind !== 'macro' || seen.has(name)) continue;
                        seen.add(name);
                        options.push({ label: name, type: arg.kind === 'label' ? 'variable' : 'text',
                                       detail: labelDetail(arg.kind, it.text) });
                    }
                    // the labels of the sources, not in the .aux read yet
                    if (arg.kind === 'label')
                        for (const l of labels())
                            if (!seen.has(l.name) && l.name.startsWith(prefix)) {
                                seen.add(l.name);
                                options.push({ label: l.name, type: 'variable', detail: `label, ${base(l.path)}:${l.line}` });
                            }
                    return result(options);
                }
                case 'package':
                case 'class': {
                    const suffix = arg.kind === 'package' ? '.sty' : '.cls';
                    const names = new Set();
                    for (const name of await files().catch(() => []))
                        if (name.endsWith(suffix) && name.startsWith(prefix)) names.add(name.slice(0, -suffix.length));
                    const kind = arg.kind === 'package' ? 'packages' : 'classes';
                    const ranked = [...names].sort((a, b) => share(table, kind, b) - share(table, kind, a) || (a < b ? -1 : a > b));
                    return result(ranked.slice(0, MAX).map(name =>
                        ({ label: name, type: 'namespace', detail: arg.kind, boost: boost(table, kind, name),
                           info: () => packageHint(name, arg.kind).then(hintElement) })));
                }
            }
            return null;
        }

        // A control sequence: after a backslash (the engine checks the
        // catcodes there)
        if (!/\\[^\s\\{}[\]()$&#^_%~]*$/.test(before) && !context.explicit) return null;
        const fields = await ask({ ...where, kind: QUERY.complete, arg: before });
        if (!fields?.length || context.aborted) return null;
        const prefix = fields[0], found = items(fields, 1);
        if (!found.length) return null;
        const symbol = await symbols();
        // (the context before the backslash)
        const ctx = contextAt(state, Math.max(0, pos - prefix.length - 1), where.path);
        return {
            from: pos - prefix.length,
            options: found.map(it => ({ label: it.name, type: TYPES[it.kind] ?? 'keyword',
                                        detail: [symbol[it.name], [it.kind, place(it)].filter(Boolean).join(', ')].filter(Boolean).join('  '),
                                        boost: rank(table, ctx, uses, 'commands', it.name),
                                        info: () => hintFor(it.name, it).then(h => h && hintElement(h)) })),
            // (the whole list: filtered as the name is typed; more, asked again)
            validFor: found.length < MAX ? /^[\p{L}@_:]*$/u : undefined,
        };
    };
}

// The UTF-16 index of the byte offset b of text (UTF-8)
export function fromBytes(text, b) {
    const bytes = new TextEncoder().encode(text);
    return new TextDecoder().decode(bytes.subarray(0, Math.min(b, bytes.length))).length;
}

export async function definitionAt(state, pos, ask, path) {
    const line = state.doc.lineAt(pos);
    const column = [...line.text.slice(0, pos - line.from)].length;
    const fields = await ask({ kind: QUERY.definition, path, line: line.number, column, arg: line.text });
    if (!fields) return null;
    const [name, where, a, b] = fields;
    if (!where) return { name: name || null, reason: a };
    return { name, path: where, line: +a, column: +b }; // (column: in bytes)
}
