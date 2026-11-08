// Hints on the commands, environments and packages: what they do, and the
// documentation of the package defining them (vendor/hints/, see its
// build.sh). The description of \frac and of align, defined in
// amsmath.sty, is in amsmath.sty.json ({ commands, environments }); those
// of LaTeX are in latex.ltx.json, the primitives of the engines in
// primitives.json; the packages and classes are described in
// packages.desc.json. The package of a file is its folder in TeX Live
// (packages.json), its documentation on texdoc.org and CTAN.
//
//   hintFor(name, where, kind): a promise of the hint of the control
//     sequence name (\frac), or of the environment name (kind
//     'environments'), where { path, kind } it is defined, as the engine
//     says (path: bundle://FILE for a file of the distribution, a file of
//     the project, or none: the format; kind: macro or primitive), or null
//     where it is not known: { name, args, text, file, package }, package
//     { name, docs, ctan } (its addresses), or null
//     A command undefined where it is (where { path: '?', undefined: true,
//     loaded }: loaded(package), a promise of whether the document loads
//     it) gets the packages defining it (providers.json, the most used
//     first) that the document does not load: { ..., suggest: [names] }.
//     The hint of a math symbol has its character (symbols.json): symbol.
//     (Later: the math commands without a character, \frac, \sqrt, could
//     show an example in MathML, which the browsers render themselves.)
//   providersOf(name): a promise of the packages defining the command
//   symbols(): a promise of the characters of the math symbols, by name
//   packageHint(name, kind): the hint of the package (or class) name
//   hintElement(hint): the hint shown, an element
//   hoverHints(hintAt, delay): the hint of the control sequence or
//     environment the mouse stays on (hintAt(view, target): a promise of a
//     hint, or null; target, see hintTargetAt)

import { EditorView, ViewPlugin } from '../vendor/codemirror/codemirror.js';

const BASE = new URL('../vendor/hints/', import.meta.url);
const get = (name, as) => fetch(new URL(name, BASE)).then(r => r.ok ? r[as]() : null).catch(() => null);

let tables = null;
const described = new Map(); // file → a promise of its table (or null)
function load() {
    return tables ??= Promise.all([get('hints.lst', 'text'), get('packages.json', 'json'), get('local.json', 'json')])
    .then(([list, packages, local]) => {
        const files = new Set((list ?? '').split('\n').filter(Boolean));
        const packageOf = new Map();
        for (const [p, names] of Object.entries(packages ?? {})) for (const n of names) packageOf.set(n, p);
        return { files, packageOf, local: local ?? {} };
    });
}
async function table(file) {
    const { files } = await load();
    if (!files.has(file)) return null;
    if (!described.has(file)) described.set(file, get(`${file}.json`, 'json'));
    return described.get(file);
}

// The names of the packages of TeX Live that are not those on CTAN
const CTAN = { base: 'latex-base', tools: 'latex-tools', graphics: 'latex-graphics' };
const LATEX = { name: 'LaTeX', docs: 'https://texdoc.org/pkg/latex2e', ctan: 'https://ctan.org/pkg/latex2e-help-texinfo' };

// The package of a file of the distribution. Its documentation: texdoc
// finds that of a package or class by its name (array.sty, of tools), that
// of another file by its package's (tikz.code.tex, of pgf)
async function packageFor(file) {
    if (file === 'latex.ltx') return LATEX;
    const { packageOf } = await load();
    const stem = file.replace(/\.(sty|cls|code\.tex|ltx|def)$/, '');
    const name = packageOf.get(file) ?? stem;
    const docs = /\.(sty|cls)$/.test(file) ? stem : name;
    return { name: name === 'base' ? 'LaTeX' : name, docs: `https://texdoc.org/pkg/${encodeURIComponent(docs)}`,
             ctan: `https://ctan.org/pkg/${encodeURIComponent(CTAN[name] ?? name)}` };
}

export async function hintFor(name, where, kind = 'commands') {
    const bare = kind === 'commands' ? name.replace(/^\\/, '') : name;
    const path = where?.path ?? '';
    const bundle = path.startsWith('bundle://');
    let file = bundle ? path.slice('bundle://'.length) : null;
    // The tables where it is described: that of its file, else as LaTeX
    // or the engine have it (a class or package redefining a command of
    // LaTeX does the same thing). Not those of LaTeX for a command of the
    // project. Where the definition is not known (path '?': \draw is
    // defined only in a tikzpicture; no engine), that of the package
    // defining it where it is (local.json).
    const local = (await load()).local[kind]?.[bare];
    if (where?.undefined && kind === 'commands') {
        const suggested = await suggestion(bare, where);
        if (suggested) return suggested;
    }
    const order = file ? [file, 'latex.ltx', 'primitives'] : path === '?' ? [local]
        : path ? [] : where?.kind === 'primitive' ? ['primitives', 'latex.ltx'] : ['latex.ltx', 'primitives'];
    if (!where) order.push(local);
    let entry = null, found = null;
    for (const t of order) {
        entry = t && (await table(t))?.[kind]?.[bare];
        if (entry) { found = t; break; }
    }
    if (!file && found === local && local) file = local;
    const pkg = file ? await packageFor(file) : found === 'latex.ltx' && where?.kind !== 'primitive' ? LATEX : null;
    if (!entry && !pkg) return null;
    const symbol = kind === 'commands' ? (await symbols())[bare] : undefined;
    if (!entry && !pkg && !symbol) return null;
    const [args, text] = Array.isArray(entry) ? entry : ['', entry ?? ''];
    return { name: kind === 'commands' ? `\\${bare}` : `\\begin{${bare}}`, args, text, file, package: pkg, symbol };
}

let symbolTable = null;
export const symbols = () => symbolTable ??= get('symbols.json', 'json').then(t => t ?? {});

let providers = null;
export async function providersOf(name) {
    return (await (providers ??= get('providers.json', 'json')))?.[name.replace(/^\\/, '')] ?? [];
}

// An undefined command: the packages to load for it. None when one of them
// is loaded (the command is defined only in an environment, or later).
async function suggestion(bare, where) {
    const names = await providersOf(bare);
    const loaded = await Promise.all(names.map(p => where.loaded?.(p) ?? false));
    if (!names.length || loaded.some(Boolean)) return null;
    let entry = null;
    for (const t of [...names.map(n => `${n}.sty`), (await load()).local.commands?.[bare], 'latex.ltx'])
        if (t && (entry = (await table(t))?.commands?.[bare])) break;
    const [args, text] = Array.isArray(entry) ? entry : ['', entry ?? ''];
    const pkg = { ...await packageFor(`${names[0]}.sty`), name: names[0] };
    return { name: `\\${bare}`, args, text, file: null, package: pkg, suggest: names, symbol: (await symbols())[bare] };
}

let descriptions = null;
export async function packageHint(name, kind = 'package') {
    const pkg = await packageFor(`${name}.${kind === 'class' ? 'cls' : 'sty'}`);
    const text = (await (descriptions ??= get('packages.desc.json', 'json')))?.[kind === 'class' ? 'classes' : 'packages']?.[name];
    return { name: '', args: '', text: text ?? '', file: null, package: pkg };
}

export function hintElement(hint) {
    const box = document.createElement('div');
    box.className = 'tex-hint';
    if (hint.name && (hint.text || hint.args || hint.symbol)) {
        const head = box.appendChild(document.createElement('div'));
        head.className = 'tex-hint-head';
        if (hint.symbol)
            Object.assign(head.appendChild(document.createElement('span')), { className: 'tex-hint-symbol', textContent: hint.symbol });
        head.appendChild(document.createElement('code')).textContent = hint.name + (/^\w/.test(hint.args) ? ' ' : '') + hint.args;
    }
    // (the description of a symbol that is only the symbol: shown once)
    if (hint.text && hint.text !== hint.symbol) box.appendChild(document.createElement('p')).textContent = hint.text;
    if (hint.suggest) {
        const p = box.appendChild(document.createElement('p'));
        const code = document.createElement('code');
        code.textContent = `\\usepackage{${hint.suggest[0]}}`;
        p.append('Not defined here: ', code, ' defines it',
                 hint.suggest.length > 1 ? ` (also ${hint.suggest.slice(1).join(', ')}).` : '.');
    }
    const pkg = hint.package;
    if (pkg) {
        const links = box.appendChild(document.createElement('p'));
        links.className = 'tex-hint-links';
        const link = (href, label) => {
            const a = document.createElement('a');
            Object.assign(a, { href, target: '_blank', rel: 'noopener', textContent: label });
            return a;
        };
        links.append(`${pkg.name}: `, link(pkg.docs, 'documentation'), ' · ', link(pkg.ctan, 'CTAN'));
    }
    return box;
}

// What a hint is about at pos: a control sequence, { from, to } (from: on
// the backslash), or the name of an environment, { from, to, environment }
export function hintTargetAt(state, pos) {
    const line = state.doc.lineAt(pos), col = pos - line.from;
    const env = [...line.text.matchAll(/\\(?:begin|end)\{([^{}\s]+)\}/g)]
        .find(m => m.index + m[0].length - m[1].length - 1 <= col && col < m.index + m[0].length - 1);
    if (env) {
        const from = line.from + env.index + env[0].length - env[1].length - 1;
        return { from, to: from + env[1].length, environment: env[1] };
    }
    const m = [...line.text.matchAll(/\\(?:[\p{L}@]+|[^\p{L}\s])/gu)]
        .find(m => m.index <= col && col < m.index + m[0].length);
    return m ? { from: line.from + m.index, to: line.from + m.index + m[0].length } : null;
}

export function hoverHints(hintAt, delay = 1000) {
    return ViewPlugin.fromClass(class {
        constructor(view) {
            this.view = view;
            this.timer = null;
            this.shown = null; // { box, from, to }
            this.asked = 0;
            this.box = null;
        }
        move(e) {
            if (this.shown?.box.contains(e.target)) return;
            clearTimeout(this.timer);
            const pos = this.view.posAtCoords({ x: e.clientX, y: e.clientY }, false);
            const cs = pos === null ? null : hintTargetAt(this.view.state, pos);
            if (this.shown && !(cs && cs.from === this.shown.from)) this.hide();
            if (!cs || this.shown || e.buttons) return;
            this.timer = setTimeout(() => this.ask(cs), delay);
        }
        async ask(cs) {
            const asked = ++this.asked;
            const hint = await hintAt(this.view, cs).catch(() => null);
            if (asked !== this.asked || !hint) return;
            const start = this.view.coordsAtPos(cs.from);
            if (!start) return;
            const box = hintElement(hint);
            box.classList.add('tex-hint-hover');
            box.addEventListener('mouseleave', e => { if (!this.view.contentDOM.contains(e.relatedTarget)) this.hide(); });
            document.body.appendChild(box);
            const width = box.offsetWidth, height = box.offsetHeight;
            const left = Math.max(8, Math.min(start.left, innerWidth - width - 8));
            const top = start.bottom + height + 8 < innerHeight ? start.bottom + 2 : start.top - height - 2;
            Object.assign(box.style, { left: `${left}px`, top: `${Math.max(8, top)}px` });
            this.shown = { box, ...cs };
        }
        hide() {
            clearTimeout(this.timer);
            this.asked++;
            this.shown?.box.remove();
            this.shown = null;
        }
        update(update) { if (update.docChanged || update.viewportChanged) this.hide(); }
        destroy() { this.hide(); }
    }, {
        eventHandlers: {
            mousemove(e) { this.move(e); },
            mouseleave(e) { if (!this.shown?.box.contains(e.relatedTarget)) this.hide(); },
            mousedown() { this.hide(); },
            keydown() { this.hide(); },
            wheel() { this.hide(); },
        },
    });
}
