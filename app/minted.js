// ---------------------------------------------------------------
// minted.js – latexminted, the Python executable of minted 3, in the worker
// ---------------------------------------------------------------
//
// minted runs `latexminted COMMAND --timestamp TIME MD5` by \ShellEscape
// (restricted: latexminted is in shell_escape_commands). Everything goes
// through files: minted writes its request in _MD5.data.minted (a Python
// literal: a dict, or a list of them for `batch`), and inputs what
// latexminted writes:
// - config: _MD5.config.minted, the version and the cache path;
// - styledef: CACHE/STYLE.style.minted, the macros of a Pygments style;
// - highlight: CACHE/HASH.highlight.minted, the code formatted as Pygments'
//   LatexFormatter does (\PYG{k+kt}{int}...);
// - batch: the two, for a list of requests (and clean);
// - errors and warnings: _MD5.message.minted.
// The engine (lio_system, engine/src/lio.c) reads the data file, calls
// run() and writes the files returned, as outputs of TeX.
//
// The styles are those of Pygments (minted/styles.json, deploy/
// minted-data.py); the code is split into tokens by highlight.js
// (vendor/highlight, loaded when first needed), whose scopes are given the
// token types of Pygments. The result is cached by request.
//
// config also writes the index of the cache (_MD5.index.minted), which
// minted's default highlightmode (fastfirst) looks for: then each block is
// highlighted when it is met, instead of all of them in a batch at the end
// of the document, which would leave <MINTED> in their place until the next
// pass.

const VERSION = '0.6.0';  // that of the bundle's latexminted (minted.sty requires it)

// ----------------------------------------------------------------
// Python literals (latex2pydata: ast.literal_eval of dicts and lists of
// strings)

function parsePython(text) {
    let i = 0;
    const fail = what => { throw new Error(`${what} at offset ${i}`); };
    function space() {
        for (;;) {
            while (i < text.length && /\s/.test(text[i])) i++;
            if (text[i] !== '#') return;
            while (i < text.length && text[i] !== '\n') i++;
        }
    }
    function string() {
        const q = text[i];
        const triple = text.startsWith(q.repeat(3), i);
        const end = triple ? q.repeat(3) : q;
        i += end.length;
        let s = '';
        for (;;) {
            if (i >= text.length) fail('unterminated string');
            if (text.startsWith(end, i)) { i += end.length; return s; }
            const c = text[i++];
            if (c !== '\\') { if (c === '\n' && !triple) fail('newline in string'); s += c; continue; }
            const e = text[i++];
            const hex = n => { const h = text.substr(i, n); i += n; return String.fromCodePoint(parseInt(h, 16)); };
            switch (e) {
                case '\n': break;
                case 'n': s += '\n'; break;
                case 't': s += '\t'; break;
                case 'r': s += '\r'; break;
                case 'a': s += '\x07'; break;
                case 'b': s += '\b'; break;
                case 'f': s += '\f'; break;
                case 'v': s += '\v'; break;
                case 'x': s += hex(2); break;
                case 'u': s += hex(4); break;
                case 'U': s += hex(8); break;
                case '\\': case '\'': case '"': s += e; break;
                default:
                    if (/[0-7]/.test(e)) {
                        let o = e;
                        while (o.length < 3 && /[0-7]/.test(text[i])) o += text[i++];
                        s += String.fromCharCode(parseInt(o, 8));
                    } else s += '\\' + e;
            }
        }
    }
    function value() {
        space();
        const c = text[i];
        if (c === '"' || c === '\'') {
            let s = string();
            // adjacent literals are concatenated
            for (space(); text[i] === '"' || text[i] === '\''; space()) s += string();
            return s;
        }
        if (c === '[' || c === '{') {
            const close = c === '[' ? ']' : '}';
            const list = c === '[' ? [] : null, dict = c === '{' ? {} : null;
            i++;
            for (;;) {
                space();
                if (text[i] === close) { i++; return list || dict; }
                const v = value();
                if (dict) {
                    space();
                    if (text[i++] !== ':') fail('expected :');
                    dict[v] = value();
                } else list.push(v);
                space();
                if (text[i] === ',') i++;
                else if (text[i] !== close) fail(`expected , or ${close}`);
            }
        }
        fail('unexpected character');
    }
    const v = value();
    space();
    if (i < text.length) fail('trailing data');
    return v;
}

// The dicts with their key paths (pyopt.lexer) made dicts
function loadData(text) {
    const raw = parsePython(text);
    const expand = obj => {
        const d = {};
        for (const [k, v0] of Object.entries(obj)) {
            const v = k === 'cachefiles' ? parsePython(v0) : v0;
            const path = k.split('.');
            let loc = d;
            for (const p of path.slice(0, -1)) loc = loc[p] ??= {};
            loc[path[path.length - 1]] = v;
        }
        return d;
    };
    return Array.isArray(raw) ? raw.map(expand) : expand(raw);
}

// ----------------------------------------------------------------
// Pygments' token types, as the LatexFormatter names them: the short names
// of the type and its parents, from the root (Keyword.Type: k+kt; Text: '',
// written as it is; Text.Whitespace: +w)

const SHORT = {
    'Text': '', 'Whitespace': 'w', 'Escape': 'esc', 'Error': 'err', 'Other': 'x',
    'Keyword': 'k', 'Keyword.Constant': 'kc', 'Keyword.Declaration': 'kd', 'Keyword.Namespace': 'kn',
    'Keyword.Pseudo': 'kp', 'Keyword.Reserved': 'kr', 'Keyword.Type': 'kt',
    'Name': 'n', 'Name.Attribute': 'na', 'Name.Builtin': 'nb', 'Name.Builtin.Pseudo': 'bp', 'Name.Class': 'nc',
    'Name.Constant': 'no', 'Name.Decorator': 'nd', 'Name.Entity': 'ni', 'Name.Exception': 'ne',
    'Name.Function': 'nf', 'Name.Function.Magic': 'fm', 'Name.Property': 'py', 'Name.Label': 'nl',
    'Name.Namespace': 'nn', 'Name.Other': 'nx', 'Name.Tag': 'nt', 'Name.Variable': 'nv',
    'Name.Variable.Class': 'vc', 'Name.Variable.Global': 'vg', 'Name.Variable.Instance': 'vi',
    'Name.Variable.Magic': 'vm',
    'Literal': 'l', 'Literal.Date': 'ld', 'String': 's', 'String.Affix': 'sa', 'String.Backtick': 'sb',
    'String.Char': 'sc', 'String.Delimiter': 'dl', 'String.Doc': 'sd', 'String.Double': 's2',
    'String.Escape': 'se', 'String.Heredoc': 'sh', 'String.Interpol': 'si', 'String.Other': 'sx',
    'String.Regex': 'sr', 'String.Single': 's1', 'String.Symbol': 'ss',
    'Number': 'm', 'Number.Bin': 'mb', 'Number.Float': 'mf', 'Number.Hex': 'mh', 'Number.Integer': 'mi',
    'Number.Integer.Long': 'il', 'Number.Oct': 'mo',
    'Operator': 'o', 'Operator.Word': 'ow', 'Punctuation': 'p', 'Punctuation.Marker': 'pm',
    'Comment': 'c', 'Comment.Hashbang': 'ch', 'Comment.Multiline': 'cm', 'Comment.Preproc': 'cp',
    'Comment.PreprocFile': 'cpf', 'Comment.Single': 'c1', 'Comment.Special': 'cs',
    'Generic': 'g', 'Generic.Deleted': 'gd', 'Generic.Emph': 'ge', 'Generic.EmphStrong': 'ges',
    'Generic.Error': 'gr', 'Generic.Heading': 'gh', 'Generic.Inserted': 'gi', 'Generic.Output': 'go',
    'Generic.Prompt': 'gp', 'Generic.Strong': 'gs', 'Generic.Subheading': 'gu', 'Generic.Traceback': 'gt',
};
// The parents of a type: String and Number are Literal's, Whitespace Text's
const FULL = { 'String': 'Literal.String', 'Number': 'Literal.Number', 'Whitespace': 'Text.Whitespace' };

function styleName(type) {
    const [head, ...rest] = type.split('.');
    const full = (FULL[head] ?? head).split('.').concat(rest);
    const names = [];
    for (let n = 1; n <= full.length; n++) {
        let key = full.slice(0, n).join('.');
        if (key.startsWith('Literal.String') || key.startsWith('Literal.Number')) key = key.slice('Literal.'.length);
        if (key === 'Text.Whitespace') key = 'Whitespace';
        names.push(SHORT[key] ?? '');
    }
    return names.join('+');
}
const isComment = t => t === 'Comment' || t.startsWith('Comment.');
const isString = t => t === 'String' || t.startsWith('String.');
const isName = t => t === 'Name';
const isKeyword = t => t === 'Keyword' || t.startsWith('Keyword.');

// ----------------------------------------------------------------
// highlight.js scopes as Pygments types

const SCOPES = {
    'keyword': 'Keyword', 'built_in': 'Name.Builtin', 'type': 'Keyword.Type', 'literal': 'Keyword.Constant',
    'number': 'Number', 'operator': 'Operator', 'punctuation': 'Punctuation',
    'property': 'Name.Attribute', 'regexp': 'String.Regex', 'string': 'String', 'subst': 'String.Interpol',
    'char.escape': 'String.Escape', 'symbol': 'String.Symbol', 'class': 'Name.Class',
    'title.class': 'Name.Class', 'title.class.inherited': 'Name', 'title.function': 'Name.Function',
    'title.function.invoke': 'Name', 'title': 'Name.Function',
    'comment': 'Comment', 'doctag': 'Comment.Special', 'meta': 'Comment.Preproc',
    'meta keyword': 'Comment.Preproc', 'meta string': 'Comment.PreprocFile', 'section': 'Generic.Heading',
    'tag': 'Name.Tag', 'name': 'Name.Tag', 'attr': 'Name.Attribute', 'attribute': 'Name.Attribute',
    'variable': 'Name.Variable', 'variable.language': 'Name.Builtin.Pseudo', 'variable.constant': 'Name.Constant',
    'template-variable': 'Name.Variable', 'template-tag': 'Comment.Preproc', 'link': 'String',
    'bullet': 'Keyword', 'code': 'String.Backtick', 'emphasis': 'Generic.Emph', 'strong': 'Generic.Strong',
    'formula': 'String', 'quote': 'Generic.Emph', 'addition': 'Generic.Inserted', 'deletion': 'Generic.Deleted',
    'selector-tag': 'Name.Tag', 'selector-id': 'Name.Namespace', 'selector-class': 'Name.Class',
    'selector-attr': 'Name.Attribute', 'selector-pseudo': 'Name.Decorator',
};

// Scopes that only group others (their text outside them is split as plain)
const CONTAINERS = new Set(['params', 'function', 'class', 'title.function.invoke']);

// The languages whose plain text is text (Pygments' Text), not names
const PROSE = new Set(['xml', 'latex', 'markdown', 'bash', 'shell', 'dos', 'powershell', 'plaintext', 'asciidoc']);

function scopeType(scope, text, lang) {
    if (lang === 'rust' && scope === 'comment' && /^\/\/[\/!]/.test(text)) return 'String.Doc';
    if (scope === 'type' && /^\p{Lu}/u.test(text) && lang !== 'haskell') return lang === 'java' ? 'Name' : 'Name.Class';
    if (lang === 'json' && scope === 'attr') return 'Name.Tag';
    let t = SCOPES[scope];
    for (let s = scope; t === undefined && s.includes('.');) {
        s = s.slice(0, s.lastIndexOf('.'));
        t = SCOPES[s];
    }
    if (t === undefined) t = SCOPES[scope.split(' ')[0]] ?? 'Name';
    // finer types, as Pygments has them
    if (t === 'Number')
        return /^0[xX]/.test(text) ? 'Number.Hex' : /^0[bB]/.test(text) ? 'Number.Bin'
            : /^0[oO]/.test(text) ? 'Number.Oct' : /[.eE]/.test(text) && !/^0[xX]/.test(text) ? 'Number.Float'
            : 'Number.Integer';
    if (t === 'Comment')
        return /^(\/\/|#|--|%|;)/.test(text) ? 'Comment.Single' : /^\/\*|^\(\*|^\{-/.test(text) ? 'Comment.Multiline' : t;
    if (t === 'String' && /^("""|''')/.test(text)) return 'String.Doc';
    if (t === 'Comment.Preproc' && text.startsWith('@')) return 'Name.Decorator';
    return t;
}

// The text outside the scopes of highlight.js: names, numbers, operators
// and punctuation, as the lexers of Pygments split it
const PLAIN = /(\s+)|([\p{L}_][\p{L}\p{N}_]*)|(\d[\p{L}\p{N}_.]*)|([()[\]{},;:.])|([^\s\p{L}\p{N}_()[\]{},;:.]+)/gu;

function splitPlain(text, out) {
    for (const m of text.matchAll(PLAIN)) {
        const type = m[1] ? 'Text' : m[2] ? 'Name' : m[3] ? scopeType('number', m[3], null) : m[4] ? 'Punctuation' : 'Operator';
        out.push([type, m[0]]);
    }
}

// ----------------------------------------------------------------
// The sources: synchronous requests, which the worker allows (the engine
// waits for the answer in both backends)

function loadText(url) {
    const x = new XMLHttpRequest();
    x.open('GET', url, false);
    x.send();
    if (x.status !== 200 && x.status !== 0) throw new Error(`${url}: HTTP ${x.status}`);
    return x.responseText;
}

const base = new URL('./', import.meta.url);
let hljs = null, lexers = null, styles = null;
const loadedLanguages = new Set();

function getLexers() {
    return lexers ??= JSON.parse(loadText(new URL('minted/lexers.json', base)));
}

function getHljs() {
    if (!hljs) {
        // a classic script: its globals in the worker's
        (0, eval)(loadText(new URL('vendor/highlight/highlight.min.js', base)));
        hljs = self.hljs;
    }
    return hljs;
}

// The highlight.js language of a Pygments lexer name, loaded; null for
// plain text; undefined if unknown
function language(name) {
    const lex = getLexers();
    const candidates = lex.lexers[name.toLowerCase()] ?? [name.toLowerCase()];
    if (candidates[0] === 'plaintext') return null;
    const h = getHljs();
    const files = new Set(lex.languages);
    for (const c of candidates) {
        if (h.getLanguage(c)) return c;
        if (files.has(c) && !loadedLanguages.has(c)) {
            // (offline, a language never fetched is missing: plain text)
            try {
                (0, eval)(loadText(new URL(`vendor/highlight/languages/${c}.min.js`, base)));
                loadedLanguages.add(c);
            } catch (e) {
                console.warn('minted:', e);
                return undefined;
            }
            if (h.getLanguage(c)) return c;
        }
    }
    return undefined;
}

// [type, text] for the code, in order
function tokenize(code, lang) {
    const out = [];
    if (lang === null) {
        out.push(['Text', code]);
        return out;
    }
    const result = getHljs().highlight(code, { language: lang, ignoreIllegals: true });
    const text = n => typeof n === 'string' ? n : n.children.map(text).join('');
    // type: that of the enclosing scope, as a Pygments type (null: none),
    // from the whole text of the scope (numbers, comments); inside strings
    // and comments, the scopes keep it
    const walk = (node, type) => {
        for (const child of node.children) {
            if (typeof child === 'string') {
                if (type === 'Name.Tag') {
                    // the brackets of a tag: punctuation, as in Pygments
                    for (const m of child.matchAll(/[<>/?!]+|[^<>/?!]+/g))
                        out.push([/^[<>/?!]+$/.test(m[0]) ? 'Punctuation' : type, m[0]]);
                } else if (type) out.push([type, child]);
                else if (PROSE.has(lang)) out.push(['Text', child]);
                else splitPlain(child, out);
            } else if (type && (isComment(type) || isString(type)) || !child.scope) {
                walk(child, type);
            } else if (CONTAINERS.has(child.scope)) {
                walk(child, null);
            } else {
                walk(child, scopeType(child.scope, text(child), lang));
            }
        }
    };
    walk(result._emitter.rootNode, null);
    return out;
}

// ----------------------------------------------------------------
// The options of Pygments that minted passes (command_highlight.py)

function preprocess(code, o, messages) {
    const rangeStrings = ['rangestartstring', 'rangestartafterstring', 'rangestopstring', 'rangestopbeforestring'];
    if (o.rangeregex && rangeStrings.some(k => o[k]))
        return messages.error('Cannot use "rangeregex" at the same time as range string options');
    if (o.rangestartstring && o.rangestartafterstring)
        return messages.error('Cannot use "rangestartstring" and "rangestartafterstring" at the same time');
    if (o.rangestopstring && o.rangestopbeforestring)
        return messages.error('Cannot use "rangestopstring" and "rangestopbeforestring" at the same time');
    if (o.rangeregex) {
        let re;
        try {
            re = new RegExp(o.rangeregex, 'g' + (o.rangeregexdotall === 'true' ? 's' : '') + (o.rangeregexmultiline === 'true' ? 'm' : ''));
        } catch (e) {
            return messages.error('Failed to compile "rangeregex" regular expression');
        }
        const matches = [...code.matchAll(re)];
        const n = parseInt(o.rangeregexmatchnumber || '1', 10);
        if (!matches.length) return messages.error('Failed to find match with regular expression "rangeregex"');
        if (matches.length < n) return messages.error(`Failed to find match number ${n} with regular expression "rangeregex"`);
        code = matches[n - 1][0];
    }
    const find = (key, f) => {
        if (!o[key]) return true;
        const k = code.indexOf(o[key]);
        if (k === -1) { messages.error(`Failed to find string for "${key}"`); return false; }
        code = f(k, o[key].length);
        return true;
    };
    if (!find('rangestartstring', k => code.slice(k))) return null;
    if (!find('rangestartafterstring', (k, l) => code.slice(k + l))) return null;
    if (!find('rangestopstring', (k, l) => code.slice(0, k + l))) return null;
    if (!find('rangestopbeforestring', k => code.slice(0, k))) return null;
    const lines = () => code.match(/[^\n]*\n|[^\n]+$/g) ?? [];
    if (o.literatecomment) {
        const ls = lines();
        if (ls.every(l => l.startsWith(o.literatecomment)))
            code = ls.map(l => l.slice(o.literatecomment.length)).join('');
    }
    if (o.autogobble === 'true') code = dedent(code);
    const gobble = o.gobble === 'none' ? 0 : parseInt(o.gobble || '0', 10);
    if (gobble) code = lines().map(l => l.slice(gobble) || '\n').join('');
    if (!code.endsWith('\n')) code += '\n';
    return code;
}

// textwrap.dedent: the common leading whitespace of the lines that are not
// blank removed, and blank lines made empty
function dedent(code) {
    let margin = null;
    for (const l of code.split('\n')) {
        if (!l.trim()) continue;
        const indent = l.match(/^[ \t]*/)[0];
        if (margin === null || !indent.startsWith(margin)) {
            let k = 0;
            while (margin !== null && k < margin.length && k < indent.length && margin[k] === indent[k]) k++;
            margin = margin === null ? indent : margin.slice(0, k);
        }
    }
    return code.split('\n').map(l => !l.trim() ? '' : l.slice(margin?.length ?? 0)).join('\n');
}

const EXTRA = {
    extrakeywords: 'Keyword', extrakeywordsconstant: 'Keyword.Constant',
    extrakeywordsdeclaration: 'Keyword.Declaration', extrakeywordsnamespace: 'Keyword.Namespace',
    extrakeywordspseudo: 'Keyword.Pseudo', extrakeywordsreserved: 'Keyword.Reserved', extrakeywordstype: 'Keyword.Type',
};

function filters(tokens, o) {
    // the extra keywords of minted: names made keywords
    const extra = new Map();
    for (const [k, type] of Object.entries(EXTRA))
        for (const w of (o[k] || '').split(o[k]?.includes(',') ? ',' : ' ').map(s => s.trim()).filter(Boolean))
            extra.set(w, type);
    let out = tokens.map(([t, v]) => [isName(t) && extra.has(v) ? extra.get(v) : t, v]);
    if (o.keywordcase && o.keywordcase !== 'none') {
        const f = { lower: s => s.toLowerCase(), upper: s => s.toUpperCase(),
                    capitalize: s => s.charAt(0).toUpperCase() + s.slice(1).toLowerCase() }[o.keywordcase];
        if (f) out = out.map(([t, v]) => [t, isKeyword(t) ? f(v) : v]);
    }
    // codetagify (Pygments' CodeTagFilter): the tags in comments and
    // docstrings made Comment.Special
    if (o.codetagify) {
        const tags = o.codetagify.split(o.codetagify.includes(',') ? ',' : /\s+/).map(s => s.trim()).filter(Boolean)
            .map(s => s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'));
        const split = new RegExp(`\\b(${tags.join('|')})\\b`);
        out = out.flatMap(([t, v]) => {
            if (!(isComment(t) && t !== 'Comment.Preproc') && t !== 'String.Doc') return [[t, v]];
            // (split with a group: the tags at the odd indices)
            return v.split(split).map((p, i) => [i % 2 ? 'Comment.Special' : t, p]).filter(([, p]) => p);
        });
    }
    if (o.tokenmerge !== 'false') {
        const merged = [];
        for (const tok of out) {
            const last = merged[merged.length - 1];
            if (last && last[0] === tok[0]) last[1] += tok[1];
            else merged.push([...tok]);
        }
        out = merged;
    }
    return out;
}

// escapeinside: LatexEmbeddedLexer. The escapes are looked for outside the
// strings and comments; the rest is tokenized again without them, and they
// are put back as Escape tokens
function embedEscapes(code, lang, left, right) {
    const first = tokenize(code, lang);
    const kept = [];  // [protected, text]
    for (const [t, v] of first) {
        const prot = isComment(t) || isString(t);
        const last = kept[kept.length - 1];
        if (!prot && last && !last[0]) last[1] += v;
        else kept.push([prot, v]);
    }
    let buffered = '';
    const insertions = [];  // [offset in buffered, [type, text]]
    for (const [prot, v] of kept) {
        if (prot) { buffered += v; continue; }
        let text = v;
        while (text) {
            const a = text.indexOf(left);
            if (a === -1) { buffered += text; break; }
            buffered += text.slice(0, a);
            const rest = text.slice(a + left.length);
            const b = rest.indexOf(right);
            if (b === -1) {
                insertions.push([buffered.length, ['Error', left]]);
                text = rest;
            } else {
                insertions.push([buffered.length, ['Escape', rest.slice(0, b)]]);
                text = rest.slice(b + right.length);
            }
        }
    }
    const tokens = tokenize(buffered, lang);
    const out = [];
    let pos = 0, k = 0;
    for (const [t, v] of tokens) {
        let start = 0;
        while (k < insertions.length && insertions[k][0] <= pos + v.length) {
            const cut = insertions[k][0] - pos;
            if (cut > start) out.push([t, v.slice(start, cut)]);
            start = Math.max(start, cut);
            out.push(insertions[k][1]);
            k++;
        }
        if (start < v.length) out.push([t, v.slice(start)]);
        pos += v.length;
    }
    for (; k < insertions.length; k++) out.push(insertions[k][1]);
    return out;
}

// ----------------------------------------------------------------
// LatexFormatter

function escapeTex(text, cp) {
    return text.replace(/[\\{}^_&<>#%$\-'"~]/g, c => `\\${cp}Z${{
        '\\': 'bs', '{': 'ob', '}': 'cb', '^': 'ca', '_': 'us', '&': 'am', '<': 'lt', '>': 'gt',
        '#': 'sh', '%': 'pc', '$': 'dl', '-': 'hy', '\'': 'sq', '"': 'dq', '~': 'ti' }[c]}{}`);
}

function format(tokens, o) {
    const cp = o.commandprefix || 'PYG';
    const env = o.literalenvname || 'Verbatim';
    const mathescape = o.mathescape === 'true', texcomments = o.texcomments === 'true' || o.texcl === 'true';
    const escapeinside = o.escapeinside?.length === 2 ? o.escapeinside : '';
    let out = `\\begin{${env}}[commandchars=\\\\\\{\\}`;
    if (mathescape || texcomments || escapeinside)
        out += ',codes={\\catcode`\\$=3\\catcode`\\^=7\\catcode`\\_=8\\relax}';
    out += ']\n';
    for (let [type, value] of tokens) {
        if (isComment(type)) {
            if (texcomments) {
                let start = value.slice(0, 1);
                for (let i = 1; i < value.length && value[i] === start[0]; i++) start += value[i];
                value = escapeTex(start, cp) + value.slice(start.length);
            } else if (mathescape) {
                value = value.split('$').map((p, i) => i % 2 ? p : escapeTex(p, cp)).join('$');
            } else if (escapeinside) {
                let text = value;
                value = '';
                while (text) {
                    const a = text.indexOf(escapeinside[0]);
                    if (a === -1) { value += escapeTex(text, cp); break; }
                    const rest = text.slice(a + 1), b = rest.indexOf(escapeinside[1]);
                    if (b === -1) { value += escapeTex(text, cp); break; }
                    value += escapeTex(text.slice(0, a), cp) + rest.slice(0, b);
                    text = rest.slice(b + 1);
                }
            } else value = escapeTex(value, cp);
        } else if (type !== 'Escape') value = escapeTex(value, cp);
        const style = styleName(type);
        if (!style) { out += value; continue; }
        const lines = value.split('\n');
        lines.forEach((line, i) => {
            if (line) out += `\\${cp}{${style}}{${line}}`;
            if (i < lines.length - 1) out += '\n';
        });
    }
    return out + `\\end{${env}}\n`;
}

function highlightCode(d, readFile, messages) {
    const o = d.pyopt ?? {};
    let code = d.code;
    if (code === undefined) {
        code = readFile(d.inputfilepath);
        if (code === null) return messages.error(`Cannot locate file \\detokenize{"${d.inputfilepath}"}`);
    }
    code = preprocess(code, o, messages);
    if (code === null) return null;
    if (o.stripall === 'true') code = code.trim() + '\n';
    else if (o.stripnl === 'true') code = code.replace(/^\n+|\n+$/g, '') + '\n';
    let lang;
    try {
        lang = language(o.lexer || 'text');
    } catch (e) {
        console.warn('minted:', e);
        lang = undefined;
    }
    if (lang === undefined)
        messages.warning(`Pygments lexer \\detokenize{"${o.lexer}"} is not supported in the browser; the code is not highlighted`);
    const tokens = o.escapeinside?.length === 2
        ? embedEscapes(code, lang ?? null, o.escapeinside[0], o.escapeinside[1])
        : tokenize(code, lang ?? null);
    return format(filters(tokens, o), o);
}

function styleDef(d, messages) {
    styles ??= JSON.parse(loadText(new URL('minted/styles.json', base)));
    const s = styles[d.style];
    if (s === undefined) return messages.error(`Pygments style \\detokenize{"${d.style}"} was not found`);
    return d.commandprefix && d.commandprefix !== 'PYG' ? s.replaceAll('PYG', d.commandprefix) : s;
}

// ----------------------------------------------------------------
// The commands

class Messages {
    constructor() { this.warnings = []; this.errors = []; this.context = null; }
    at(d) { this.context = d; }
    _context(m) {
        const d = this.context;
        if (!d?.jobname) return m;
        let path = d.currentfilepath || './';
        if (!path.startsWith('/') && !path.startsWith('.')) path = './' + path;
        if (!path.endsWith('/')) path += '/';
        let name = d.currentfile || d.jobname.replace(/^(["'])(.*)\1$/, '$2');
        return `^^J => \\detokenize{${path}${name}:${d.inputlineno}:} ${m}`;
    }
    warning(m) { this.warnings.push(this._context(m)); return null; }
    error(m) { this.errors.push(this._context(m)); return null; }
    file() {
        const lines = [];
        if (this.warnings.length)
            lines.push('\\def\\minted@exec@warning{%', ...this.warnings.map(m => `  \\minted@warning{${m}}%`), '}%');
        if (this.errors.length)
            lines.push('\\def\\minted@exec@error{%', ...this.errors.map(m => `  \\minted@error{${m}}%`), '}%');
        return lines.join('\n');
    }
}

const cache = new Map();  // the request of a highlight (JSON) → the text, or null

function indexFile(md5, d, timestamp, files) {
    return JSON.stringify({ jobname: d.jobname, md5, timestamp, cachefiles: [...new Set(files)].sort() }, null, 2);
}

// The files latexminted removes cannot be removed in the engine: they are
// given a comment, which inputs as nothing (an empty file would be an empty
// line: \par)
const REMOVED = '%';

// args: the arguments of latexminted; data: the text of _MD5.data.minted
// (null if missing); readFile(name): a file of the user, or null. Returns
// { status, files: [[name, text]] }, the files to write.
export function run(args, data, readFile) {
    const md5 = args[args.length - 1];
    const command = args[0];
    const tsAt = args.indexOf('--timestamp');
    const timestamp = tsAt >= 0 ? args[tsAt + 1] : null;
    const files = [];
    const messages = new Messages();
    const done = status => {
        files.push([`_${md5}.message.minted`, messages.file() || REMOVED]);
        return { status, files };
    };
    if (!/^[0-9A-F]{32}$/i.test(md5)) return { status: 2, files };
    if (command === 'cleanconfig') return { status: 0, files: [[`_${md5}.config.minted`, REMOVED]] };
    if (command === 'cleantemp') return { status: 0, files: [[`_${md5}.data.minted`, REMOVED]] };
    let d = null;
    if (data === null) messages.error(`Failed to find file \\detokenize{"_${md5}.data.minted"}`);
    else {
        try {
            d = loadData(data);
        } catch (e) {
            messages.error(`Failed to load data from file \\detokenize{"_${md5}.data.minted"}`);
        }
    }
    if (d) {
        const first = Array.isArray(d) ? d[0] : d;
        if (Array.isArray(d) ? command !== 'batch' : command !== d.command)
            messages.error(`minted data file \\detokenize{"_${md5}.data.minted"} is for "${Array.isArray(d) ? 'batch' : d.command}", but expected "${command}"`);
        else if (first && first.timestamp !== timestamp)
            messages.error(`minted data file \\detokenize{"_${md5}.data.minted"} has incorrect timestamp`);
    }
    if (command === 'config') {
        const lines = [`\\xdef\\minted@executable@version{\\detokenize{${VERSION}}}%`,
                       `\\xdef\\minted@executable@timestamp{\\detokenize{${timestamp}}}%`];
        if (d && !messages.errors.length) {
            lines.push(`\\xdef\\minted@config@timestamp{\\detokenize{${d.timestamp}}}%`);
            let cachepath = d.cachedir ?? '';
            if (cachepath && !cachepath.endsWith('/')) cachepath += '/';
            lines.push(`\\xdef\\minted@config@cachepath{\\detokenize{${cachepath}}}%`);
            files.push([`${cachepath}_${md5}.index.minted`, indexFile(md5, d, timestamp, [])]);
        }
        files.unshift([`_${md5}.config.minted`, lines.join('\n')]);
        return done(messages.errors.length ? 1 : 0);
    }
    if (!d || messages.errors.length) return done(1);
    for (const r of Array.isArray(d) ? d : [d]) {
        messages.at(r);
        if (r.command === 'styledef') {
            const s = styleDef(r, messages);
            if (s !== null) files.push([r.cachepath + r.styledeffilename, s]);
        } else if (r.command === 'highlight') {
            const { jobname, timestamp: _t, currentfilepath, currentfile, inputlineno, ...request } = r;
            const key = JSON.stringify(request);
            let text = cache.get(key);
            if (text === undefined) {
                const before = messages.errors.length + messages.warnings.length;
                try {
                    text = highlightCode(r, readFile, messages);
                } catch (e) {
                    console.warn('minted:', e);
                    text = messages.error(`Failed due to unexpected error: \\detokenize{${String(e.message ?? e).replace(/[{}\\]/g, '')}}`);
                }
                // (not cached when it gave messages: they are given again)
                if (messages.errors.length + messages.warnings.length === before) cache.set(key, text);
            }
            if (text !== null) files.push([r.cachepath + r.highlightfilename, text]);
        } else if (r.command === 'clean') {
            files.push([`${r.cachepath}_${md5}.index.minted`,
                        indexFile(md5, r, timestamp, [...(r.cachefiles ?? []), ...files.map(f => f[0].slice(r.cachepath.length))])]);
        }
    }
    messages.at(null);
    return done(messages.errors.length ? 1 : 0);
}
