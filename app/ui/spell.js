// Spell checking in the editor, by the browser's spell checker: the text
// of the editor is checked (spellcheck="true"), except what is not prose
// in a LaTeX source (spellcheck="false" on it): commands, math, comments,
// labels, references, citations, file and package names, lengths, colors,
// verbatim... The languages are those of the browser; the one of the
// document (babel, polyglossia) is given as the lang of the text, which
// some browsers follow.
//
//   spellChecking(kind, lang)   // an editor extension: kind 'latex' or 'prose'
//   skipRanges(text)            // [[from, to]] not to check in a LaTeX source
//   languagesOf(text)           // ['fr', 'en'...] from babel or polyglossia, the main one first
//   languageOf(text)            // the main one, or null
//
// Or by TeXpresso's own (ui/hunspell.js, in spell-worker.js), with the
// dictionaries of vendor/dictionaries: misspelled words are underlined,
// in one language or several.
//
//   const speller = new Speller(onChange)   // onChange(): the words to check again
//   speller.use(files)                      // the dictionaries ('en_US'...): those missing
//   customSpelling(speller, kind)           // an editor extension
//   misspelledAt(view, pos)                 // { from, to, word } or null
//   speller.suggest(word), speller.addWord(word)

import { EditorView, Decoration, ViewPlugin, StateEffect } from '../vendor/codemirror/codemirror.js';

// The arguments of these commands are not prose: how many of the required
// ones (their optional ones neither)
const ARGS = new Map(Object.entries({
    label: 1, ref: 1, eqref: 1, pageref: 1, autoref: 1, cref: 1, Cref: 1, crefrange: 2, nameref: 1, vref: 1,
    cite: 1, citep: 1, citet: 1, citealp: 1, citealt: 1, citeauthor: 1, citeyear: 1, parencite: 1, textcite: 1,
    autocite: 1, footcite: 1, nocite: 1, Cite: 1, Parencite: 1, Textcite: 1, Autocite: 1, smartcite: 1, fullcite: 1,
    includegraphics: 1, input: 1, include: 1, includeonly: 1, InputIfFileExists: 1, includepdf: 1,
    usepackage: 1, RequirePackage: 1, documentclass: 1, LoadClass: 1, PassOptionsToPackage: 2,
    bibliography: 1, bibliographystyle: 1, addbibresource: 1, graphicspath: 1,
    url: 1, href: 1, hyperref: 0, hypersetup: 1, hypertarget: 1, hyperlink: 1,
    setlength: 2, addtolength: 2, settowidth: 2, setcounter: 2, addtocounter: 2, stepcounter: 1,
    refstepcounter: 1, newcounter: 1, value: 1, arabic: 1, roman: 1, Roman: 1, alph: 1, Alph: 1,
    vspace: 1, hspace: 1, vskip: 0, hskip: 0, rule: 2, fontsize: 2, linespread: 1, kern: 0,
    usetikzlibrary: 1, tikzset: 1, pgfplotsset: 1, usepgfplotslibrary: 1, tikz: 1,
    definecolor: 3, colorlet: 2, color: 1, textcolor: 1, colorbox: 1, fcolorbox: 2, pagecolor: 1,
    pagestyle: 1, thispagestyle: 1, pagenumbering: 1, geometry: 1, newgeometry: 1,
    newcommand: 1, renewcommand: 1, providecommand: 1, DeclareRobustCommand: 1, newenvironment: 1,
    renewenvironment: 1, newtheorem: 1, theoremstyle: 1, DeclareMathOperator: 2, NewDocumentCommand: 2,
    RenewDocumentCommand: 2, NewDocumentEnvironment: 2, def: 0, let: 0,
    lstinputlisting: 1, inputminted: 2, lstset: 1, setminted: 1, usemintedstyle: 1,
    usetheme: 1, usecolortheme: 1, usefonttheme: 1, useinnertheme: 1, useoutertheme: 1,
    setbeamertemplate: 1, setbeamercolor: 2, setbeamerfont: 2, setbeamercovered: 1,
    setmainfont: 1, setsansfont: 1, setmonofont: 1, setmathfont: 1, newfontfamily: 2, fontspec: 1,
    setmainlanguage: 1, setotherlanguage: 1, setdefaultlanguage: 1, selectlanguage: 1, foreignlanguage: 1,
    multicolumn: 2, multirow: 2, cline: 1, cmidrule: 1, parbox: 1, resizebox: 2, scalebox: 1, rotatebox: 1,
    raisebox: 1, makebox: 0, framebox: 0, adjustbox: 1, mbox: 0, ensuremath: 1,
    bibitem: 1, cmd: 1, texttt: 0, verb: 0, lstinline: 0, mintinline: 1, path: 1, SI: 2, si: 1, num: 1,
    qty: 2, unit: 1, ang: 1, siunitx: 1, sisetup: 1, newacronym: 2, gls: 1, Gls: 1, glspl: 1, Glspl: 1,
    acrshort: 1, acrlong: 1, acrfull: 1, ac: 1, acp: 1, Ac: 1, index: 1, glossary: 1,
}));
// Environments whose contents are not prose
const VERBATIM = new Set(['verbatim', 'verbatim*', 'Verbatim', 'BVerbatim', 'LVerbatim', 'lstlisting', 'minted',
    'comment', 'filecontents', 'filecontents*', 'alltt', 'luacode', 'luacode*', 'pycode', 'Piton', 'tcblisting']);
const MATH = new Set(['equation', 'equation*', 'align', 'align*', 'alignat', 'alignat*', 'gather', 'gather*',
    'multline', 'multline*', 'flalign', 'flalign*', 'eqnarray', 'eqnarray*', 'math', 'displaymath', 'dmath',
    'dmath*', 'tikzpicture', 'tikzcd', 'pspicture', 'picture', 'axis', 'circuitikz', 'forest', 'CD', 'xy']);
// Environments whose required arguments are not prose
const ENV_ARGS = new Map(Object.entries({
    tabular: 1, 'tabular*': 2, tabularx: 2, tabulary: 2, array: 1, longtable: 1, tblr: 1, minipage: 1,
    wrapfigure: 2, wraptable: 2, multicols: 1, 'multicols*': 1, thebibliography: 1, tcolorbox: 0,
    subfigure: 1, otherlanguage: 1, 'otherlanguage*': 1, mdframed: 0, columns: 0, column: 1,
}));

const isLetter = c => c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c === '@';

// The end of the group opened at text[i] (open), or -1
function groupEnd(text, i, open, close) {
    let depth = 0;
    for (let j = i; j < text.length; j++) {
        const c = text[j];
        if (c === '\\') j++;
        else if (c === open) depth++;
        else if (c === close && --depth === 0) return j + 1;
    }
    return -1;
}
const spaces = (text, i) => {
    while (i < text.length && (text[i] === ' ' || text[i] === '\t' || text[i] === '\n' || text[i] === '\r')) i++;
    return i;
};
// The end of the optional arguments from i ([...], <...> for beamer)
function optionsEnd(text, i) {
    for (;;) {
        const j = spaces(text, i);
        const end = text[j] === '[' ? groupEnd(text, j, '[', ']')
            : text[j] === '<' ? groupEnd(text, j, '<', '>') : -1;
        if (end < 0) return i;
        i = end;
    }
}
// The end of n arguments from i, optional ones among them (a single token
// counts as one)
function argsEnd(text, i, n) {
    i = optionsEnd(text, i);
    for (let k = 0; k < n; k++) {
        const j = spaces(text, i);
        if (text[j] === '{') {
            const end = groupEnd(text, j, '{', '}');
            if (end < 0) return text.length;
            i = end;
        } else if (text[j] === '\\') {
            let e = j + 1;
            if (isLetter(text[e])) while (e < text.length && isLetter(text[e])) e++;
            else e++;
            i = e;
        } else if (j < text.length && text[j] !== '}') i = j + 1;
        else return i;
        i = optionsEnd(text, i);
    }
    return i;
}

export function skipRanges(text) {
    const ranges = [];
    const skip = (from, to) => {
        if (to <= from) return;
        const last = ranges.at(-1);
        if (last && last[1] >= from) last[1] = Math.max(last[1], to);
        else ranges.push([from, to]);
    };
    // The end of \end{env} after i, or the end of the text
    const endOf = (env, i) => {
        const k = text.indexOf(`\\end{${env}}`, i);
        return k < 0 ? text.length : k + env.length + 6;
    };
    const n = text.length;
    let i = 0;
    while (i < n) {
        const c = text[i];
        if (c === '%') {
            const e = text.indexOf('\n', i);
            skip(i, e < 0 ? n : e);
            i = e < 0 ? n : e;
        } else if (c === '$') {
            const display = text[i + 1] === '$';
            let j = i + (display ? 2 : 1);
            for (; j < n; j++) {
                if (text[j] === '\\') j++;
                else if (text[j] === '$') break;
            }
            const end = Math.min(n, j + (display ? 2 : 1));
            skip(i, end);
            i = end;
        } else if (c === '\\') {
            const d = text[i + 1];
            if (d === '(' || d === '[') {
                const k = text.indexOf(d === '(' ? '\\)' : '\\]', i + 2);
                const end = k < 0 ? n : k + 2;
                skip(i, end);
                i = end;
                continue;
            }
            if (!isLetter(d)) {
                skip(i, i + 2);
                i += 2;
                continue;
            }
            let j = i + 1;
            while (j < n && isLetter(text[j])) j++;
            const name = text.slice(i + 1, j);
            if (text[j] === '*') j++;
            if (name === 'begin' || name === 'end') {
                const k = spaces(text, j);
                const close = text[k] === '{' ? groupEnd(text, k, '{', '}') : -1;
                if (close < 0) {
                    skip(i, j);
                    i = j;
                    continue;
                }
                const env = text.slice(k + 1, close - 1).trim();
                let end = close;
                if (name === 'begin') {
                    if (VERBATIM.has(env) || MATH.has(env)) end = endOf(env, close);
                    else end = argsEnd(text, close, ENV_ARGS.get(env) ?? 0);
                }
                skip(i, end);
                i = end;
            } else if (name === 'verb' || name === 'lstinline' || name === 'mintinline') {
                // \verb|...|, \lstinline[...]{...}, \mintinline{lang}|...|
                const k = argsEnd(text, j, name === 'mintinline' ? 1 : 0);
                const delim = text[k];
                let end = n;
                if (delim === '{') end = groupEnd(text, k, '{', '}');
                else if (delim) {
                    const e = text.indexOf(delim, k + 1), nl = text.indexOf('\n', k + 1);
                    end = e < 0 || nl >= 0 && nl < e ? (nl < 0 ? n : nl) : e + 1;
                }
                if (end < 0) end = n;
                skip(i, end);
                i = end;
            } else {
                const end = ARGS.has(name) ? argsEnd(text, j, ARGS.get(name)) : j;
                skip(i, end);
                i = end;
            }
        } else i++;
    }
    return ranges;
}

// babel's names of languages, and polyglossia's
const LANGS = {
    english: 'en', american: 'en-US', USenglish: 'en-US', british: 'en-GB', UKenglish: 'en-GB',
    canadian: 'en-CA', australian: 'en-AU', newzealand: 'en-NZ',
    french: 'fr', francais: 'fr', acadian: 'fr-CA', canadien: 'fr-CA', german: 'de', ngerman: 'de',
    austrian: 'de-AT', naustrian: 'de-AT', swissgerman: 'de-CH', nswissgerman: 'de-CH',
    spanish: 'es', italian: 'it', portuguese: 'pt', portuges: 'pt', brazilian: 'pt-BR', brazil: 'pt-BR',
    dutch: 'nl', danish: 'da', swedish: 'sv', norwegian: 'nb', norsk: 'nb', nynorsk: 'nn', finnish: 'fi',
    polish: 'pl', czech: 'cs', slovak: 'sk', slovene: 'sl', croatian: 'hr', serbian: 'sr', russian: 'ru',
    ukrainian: 'uk', bulgarian: 'bg', greek: 'el', turkish: 'tr', hungarian: 'hu', magyar: 'hu',
    romanian: 'ro', catalan: 'ca', basque: 'eu', galician: 'gl', irish: 'ga', welsh: 'cy', icelandic: 'is',
    estonian: 'et', latvian: 'lv', lithuanian: 'lt', hebrew: 'he', arabic: 'ar', persian: 'fa',
    indonesian: 'id', bahasa: 'id', malay: 'ms', vietnamese: 'vi', afrikaans: 'af', latin: 'la',
};

// The languages of a LaTeX source, the main one first: babel's (main=, or
// its last option, or the class's options it takes), polyglossia's
export function languagesOf(text) {
    const code = text.replace(/(^|[^\\])%.*$/gm, '$1');
    const names = [];
    const poly = code.match(/\\set(?:default|main)language\s*(?:\[[^\]]*\])?\s*\{\s*([A-Za-z]+)\s*\}/);
    if (poly) names.push(poly[1]);
    for (const m of code.matchAll(/\\setotherlanguages?\s*(?:\[[^\]]*\])?\s*\{([^}]*)\}/g))
        names.push(...m[1].split(',').map(o => o.trim()));
    const babel = code.match(/\\usepackage\s*(?:\[([^\]]*)\])?\s*\{[^}]*\bbabel\b[^}]*\}/);
    if (babel) {
        let options = babel[1] ? babel[1].split(',').map(o => o.trim()).filter(Boolean) : [];
        const cls = code.match(/\\documentclass\s*\[([^\]]*)\]/);
        if (cls) options = [...cls[1].split(',').map(o => o.trim()), ...options];
        const main = options.find(o => o.startsWith('main='))?.slice(5).trim();
        const known = options.filter(o => LANGS[o]);
        names.push(main ?? known.at(-1), ...known.reverse());
    }
    return [...new Set(names.map(n => LANGS[n]).filter(Boolean))];
}
export const languageOf = text => languagesOf(text)[0] ?? null;

const noCheck = Decoration.mark({ attributes: { spellcheck: 'false' } });
// (beyond this size, only the visible lines are read, and math or
// verbatim started above them is not known)
const WHOLE = 300000;

const latexProse = ViewPlugin.fromClass(class {
    constructor(view) { this.decorations = this.marks(view); }
    update(update) {
        if (update.docChanged || update.viewportChanged) this.decorations = this.marks(update.view);
    }
    marks(view) {
        const doc = view.state.doc, marks = [];
        const add = (offset, ranges, from, to) => {
            for (const [a, b] of ranges) {
                const s = Math.max(a + offset, from), e = Math.min(b + offset, to);
                if (s < e) marks.push(noCheck.range(s, e));
            }
        };
        if (doc.length <= WHOLE) {
            const ranges = skipRanges(doc.toString());
            for (const { from, to } of view.visibleRanges) add(0, ranges, from, to);
        } else {
            for (const { from, to } of view.visibleRanges) {
                const a = doc.lineAt(from).from, b = doc.lineAt(to).to;
                add(a, skipRanges(doc.sliceString(a, b)), from, to);
            }
        }
        return Decoration.set(marks, true);
    }
}, { decorations: v => v.decorations });

export function spellChecking(kind, lang) {
    const attributes = { spellcheck: 'true', autocorrect: 'off', autocapitalize: 'off', ...lang && { lang } };
    return [EditorView.contentAttributes.of(attributes), kind === 'latex' ? latexProse : []];
}

// -------------------------------------------------------------------
// TeXpresso's spell checker

const WORDS_KEY = 'texpresso.spell.words'; // the words added, in this browser

export class Speller {
    constructor(onChange) {
        this.worker = null;
        this.onChange = onChange;
        this.results = new Map(); // word → right
        this.pending = new Map(); // id → resolve
        this.id = 0;
        this.files = [];
        try {
            this.added = new Set(JSON.parse(localStorage.getItem(WORDS_KEY) ?? '[]'));
        } catch {
            this.added = new Set();
        }
    }
    request(message) {
        this.worker ??= Object.assign(new Worker(new URL('../spell-worker.js', import.meta.url), { type: 'module' }), {
            onmessage: ({ data }) => {
                this.pending.get(data.id)?.(data);
                this.pending.delete(data.id);
            },
        });
        const id = ++this.id;
        return new Promise(resolve => {
            this.pending.set(id, resolve);
            this.worker.postMessage({ ...message, id });
        });
    }
    // The dictionaries in use (file names in vendor/dictionaries): those
    // that could not be loaded
    async use(files) {
        if (files.join() === this.files.join()) return [];
        this.files = files;
        const { missing } = await this.request({ type: 'use', files });
        if (files !== this.files) return [];
        this.results.clear();
        this.onChange();
        return missing;
    }
    async check(words) {
        const files = this.files;
        const { bad } = await this.request({ type: 'check', words });
        if (files !== this.files) return;
        const wrong = new Set(bad);
        for (const w of words) this.results.set(w, !wrong.has(w));
    }
    known(word) { return this.results.has(word); }
    wrong(word) { return this.results.get(word) === false && !this.added.has(word); }
    async suggest(word) {
        return (await this.request({ type: 'suggest', word })).words;
    }
    addWord(word) {
        this.added.add(word);
        try {
            localStorage.setItem(WORDS_KEY, JSON.stringify([...this.added]));
        } catch {}
        this.onChange();
    }
}

export const recheck = StateEffect.define();
const redraw = StateEffect.define();
const misspelled = Decoration.mark({ class: 'cm-misspelled' });
const WORD = /[\p{L}\p{M}]+(?:['’][\p{L}\p{M}]+)*/gu;

// The words of the visible text to check: [{ from, to, word }]
function wordsOf(view, kind) {
    const doc = view.state.doc, words = [];
    const scan = (text, offset, from, to) => {
        for (const m of text.matchAll(WORD)) {
            const a = m.index + offset, b = a + m[0].length;
            if (b <= from || a >= to) continue;
            const w = m[0], before = text[m.index - 1] ?? '', after = text[m.index + w.length] ?? '';
            // (not: one letter, capitals, a part of a name with digits or _)
            if (w.length < 2 || w === w.toUpperCase() || /[\p{N}_]/u.test(before + after)) continue;
            words.push({ from: a, to: b, word: w });
        }
    };
    const prose = (text, offset, ranges, from, to) => {
        let pos = 0;
        for (const [a, b] of [...ranges, [text.length, text.length]]) {
            if (a > pos) scan(text.slice(pos, a), offset + pos, from, to);
            pos = Math.max(pos, b);
        }
    };
    const whole = doc.length <= WHOLE ? doc.toString() : null;
    const ranges = whole !== null && kind === 'latex' ? skipRanges(whole) : null;
    for (const { from, to } of view.visibleRanges) {
        const a = doc.lineAt(from).from, b = doc.lineAt(to).to;
        if (kind !== 'latex') scan(doc.sliceString(a, b), a, from, to);
        else if (ranges) prose(whole, 0, ranges.filter(([x, y]) => y > a && x < b), a, b);
        else {
            const text = doc.sliceString(a, b);
            prose(text, a, skipRanges(text), a, b);
        }
    }
    return words.filter(w => w.from >= 0);
}

const DELAY = 150; // ms after an edit or a scroll
const instances = new WeakMap(); // view → its plugin

export function customSpelling(speller, kind) {
    return ViewPlugin.fromClass(class {
        constructor(view) {
            this.view = view;
            instances.set(view, this);
            this.decorations = Decoration.none;
            this.timer = null;
            this.schedule(0);
        }
        update(update) {
            if (update.docChanged) this.decorations = this.decorations.map(update.changes);
            if (update.docChanged || update.viewportChanged
                || update.transactions.some(t => t.effects.some(e => e.is(recheck))))
                this.schedule(DELAY);
        }
        schedule(delay) {
            clearTimeout(this.timer);
            this.timer = setTimeout(() => this.run(), delay);
        }
        async run() {
            const view = this.view, doc = view.state.doc;
            const words = wordsOf(view, kind);
            const unknown = [...new Set(words.map(w => w.word))].filter(w => !speller.known(w));
            if (unknown.length) await speller.check(unknown);
            if (view.state.doc !== doc || this.destroyed) return; // (scheduled again)
            this.decorations = Decoration.set(words.filter(w => speller.wrong(w.word))
                .map(w => misspelled.range(w.from, w.to)), true);
            view.dispatch({ effects: redraw.of(null) });
        }
        destroy() {
            if (instances.get(this.view) === this) instances.delete(this.view);
            this.destroyed = true;
            clearTimeout(this.timer);
        }
    }, {
        decorations: v => v.decorations,
        provide: plugin => EditorView.baseTheme({
            '.cm-misspelled': { textDecoration: 'underline wavy #e5484d', textDecorationSkipInk: 'none',
                                textUnderlineOffset: '2px' },
        }),
    });
}

export function misspelledAt(view, pos) {
    let found = null;
    instances.get(view)?.decorations.between(pos, pos, (from, to) => {
        found = { from, to, word: view.state.doc.sliceString(from, to) };
    });
    return found;
}
