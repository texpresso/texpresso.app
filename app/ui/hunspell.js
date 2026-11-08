// A spell checker reading Hunspell dictionaries (.aff and .dic), as
// LibreOffice and Firefox have them. The words are looked up, not
// expanded: a word is in the dictionary, or a root of it is with the
// affixes (prefix, suffix, both, or two suffixes) that make it, or it is a
// compound of such words. Suggestions are the words one edit away (the
// replacements of the dictionary, keys, characters to try), and splits in
// two words.
//
//   const dict = new Hunspell(affText, dicText)
//   dict.check(word)     // true when the word is spelled right
//   dict.suggest(word)   // [word], best first
//
// What is left out: COMPOUNDRULE (en_US's ordinals: the words with digits
// are not checked), CHECKCOMPOUND* restrictions, morphology, n-gram
// suggestions.

const MAX_SUGGESTIONS = 8;
const NONE = [];

export class Hunspell {
    constructor(aff, dic) {
        this.flagType = 'char';
        this.aliases = null;       // AF: the flag sets by number
        this.prefixes = new Map(); // affix text → [rule]
        this.suffixes = new Map(); // affix text → [rule]
        this.maxPrefix = 0;
        this.maxSuffix = 0;
        this.rep = [];
        this.iconv = [];
        this.key = 'qwertyuiop|asdfghjkl|zxcvbnm';
        this.try = '';
        this.ignore = null;
        this.compoundMin = 3;
        this.flags = {};
        this.parseAff(aff);
        this.words = new Map(); // word → its Set of flags, or [Set] for homonyms (see entries)
        this.cache = new Map();  // find's results, while the words looked up repeat (suggestions)
        this.parseDic(dic);
    }

    // The flags of a string, as the dictionary writes them
    parseFlags(s) {
        if (!s) return [];
        if (this.aliases && /^\d+$/.test(s)) return this.aliases[+s - 1] ?? [];
        switch (this.flagType) {
        case 'long': return s.match(/../gs) ?? [];
        case 'num': return s.split(',').filter(Boolean);
        case 'UTF-8': return [...s];
        default: return [...s];
        }
    }

    parseAff(text) {
        const lines = text.split(/\r?\n/);
        const flag = name => this.flags[name];
        for (let i = 0; i < lines.length; i++) {
            const line = lines[i].replace(/^﻿/, '');
            if (!line || line[0] === '#') continue;
            const f = line.trim().split(/\s+/);
            const [cmd] = f;
            switch (cmd) {
            case 'FLAG': this.flagType = f[1]; break;
            case 'AF': {
                const n = +f[1];
                this.aliases = [];
                for (let k = 0; k < n && i + 1 < lines.length; k++)
                    this.aliases.push(this.parseFlags(lines[++i].trim().split(/\s+/)[1]));
                break;
            }
            case 'PFX': case 'SFX': {
                const [, name, cross, count] = f;
                const n = +count;
                for (let k = 0; k < n && i + 1 < lines.length; k++) {
                    const g = lines[++i].trim().split(/\s+/);
                    if (g[0] !== cmd) { i--; break; }
                    let [, , strip, add, cond = '.'] = g;
                    if (strip === '0') strip = '';
                    let cont = [];
                    const slash = add.indexOf('/');
                    if (slash >= 0) {
                        cont = this.parseFlags(add.slice(slash + 1));
                        add = add.slice(0, slash);
                    }
                    if (add === '0') add = '';
                    if (this.ignore) add = this.stripIgnored(add);
                    const rule = { flag: name, cross: cross === 'Y', strip, add, cont: new Set(cont),
                                   cond: condition(cond, cmd === 'PFX') };
                    const table = cmd === 'PFX' ? this.prefixes : this.suffixes;
                    if (!table.has(add)) table.set(add, []);
                    table.get(add).push(rule);
                    if (cmd === 'PFX') this.maxPrefix = Math.max(this.maxPrefix, add.length);
                    else this.maxSuffix = Math.max(this.maxSuffix, add.length);
                }
                break;
            }
            case 'REP': case 'ICONV': {
                const n = +f[1];
                // (the first line has the count; a table may be repeated)
                if (!Number.isInteger(n) || f.length > 2) break;
                const list = cmd === 'REP' ? this.rep : this.iconv;
                for (let k = 0; k < n && i + 1 < lines.length; k++) {
                    const g = lines[++i].trim().split(/\s+/);
                    if (g[0] !== cmd) { i--; break; }
                    list.push([g[1].replace(/_/g, ' '), (g[2] ?? '').replace(/_/g, ' ')]);
                }
                break;
            }
            case 'FULLSTRIP': this.fullStrip = true; break;
            case 'KEY': this.key = f[1] ?? this.key; break;
            case 'TRY': this.try = f[1] ?? ''; break;
            case 'IGNORE': this.ignore = new Set(f[1] ?? ''); break;
            case 'COMPOUNDMIN': this.compoundMin = Math.max(1, +f[1] || 3); break;
            case 'NEEDAFFIX': case 'PSEUDOROOT': case 'FORBIDDENWORD': case 'KEEPCASE': case 'ONLYINCOMPOUND':
            case 'COMPOUNDFLAG': case 'COMPOUNDBEGIN': case 'COMPOUNDMIDDLE': case 'COMPOUNDEND':
            case 'COMPOUNDPERMITFLAG': case 'NOSUGGEST': case 'CIRCUMFIX':
                this.flags[cmd === 'PSEUDOROOT' ? 'NEEDAFFIX' : cmd] = this.parseFlags(f[1])[0];
                break;
            }
        }
        this.needAffix = flag('NEEDAFFIX');
        this.forbidden = flag('FORBIDDENWORD');
        this.keepCase = flag('KEEPCASE');
        this.onlyInCompound = flag('ONLYINCOMPOUND');
        this.noSuggest = flag('NOSUGGEST');
        this.compound = {
            any: flag('COMPOUNDFLAG'), begin: flag('COMPOUNDBEGIN'),
            middle: flag('COMPOUNDMIDDLE'), end: flag('COMPOUNDEND'),
        };
        this.compounds = Object.values(this.compound).some(f => f !== undefined);
    }

    stripIgnored(s) {
        return [...s].filter(c => !this.ignore.has(c)).join('');
    }

    parseDic(text) {
        const lines = text.split(/\r?\n/), sets = new Map();
        for (let i = 1; i < lines.length; i++) {
            let line = lines[i];
            if (!line || line[0] === '\t') continue;
            // word/flags, then morphology after a space or a tab ('\/' is a
            // slash in the word)
            line = line.split('\t')[0];
            let word = '', flags = '', j = 0;
            for (; j < line.length; j++) {
                const c = line[j];
                if (c === '\\' && line[j + 1] === '/') { word += '/'; j++; }
                else if (c === '/' && j > 0) { flags = line.slice(j + 1).split(/\s/)[0]; break; }
                else if (c === ' ' && j > 0 && / [a-z][a-z]:/.test(line.slice(j, j + 4))) break;
                else word += c;
            }
            word = word.trim();
            if (!word) continue;
            if (this.ignore) word = this.stripIgnored(word);
            // (the same flags for many words: one set)
            let set = sets.get(flags);
            if (!set) sets.set(flags, set = new Set(this.parseFlags(flags)));
            const old = this.words.get(word);
            if (!old) this.words.set(word, set);
            else if (old instanceof Set) this.words.set(word, [old, set]);
            else old.push(set);
        }
    }

    // The flag sets of a word of the dictionary
    entries(word) {
        const v = this.words.get(word);
        return v === undefined ? NONE : v instanceof Set ? [v] : v;
    }

    // ---------------------------------------------------------------
    // Checking

    check(word) {
        word = this.convert(word);
        if (!word) return true;
        if (this.lookup(word)) return true;
        const lower = word.toLowerCase();
        const cap = word[0].toUpperCase() + word.slice(1).toLowerCase();
        // Capitalized (the start of a sentence), or in capitals
        if (word === cap && lower !== word) return this.lookup(lower, true);
        if (word === word.toUpperCase() && lower !== word)
            return this.lookup(lower, true) || this.lookup(cap, true);
        return false;
    }

    convert(word) {
        for (const [from, to] of this.iconv) word = word.split(from).join(to);
        if (this.ignore) word = this.stripIgnored(word);
        return word;
    }

    // recased: the word is another case of the one written (KEEPCASE
    // words are not)
    lookup(word, recased = false) {
        const ok = sets => sets.some(s => !(recased && s.has(this.keepCase)));
        if (this.forbiddenWord(word)) return false;
        const found = this.find(word);
        if (found && ok(found)) return true;
        if (this.compounds && this.compoundOf(word, 0)) return true;
        return false;
    }

    forbiddenWord(word) {
        return this.forbidden !== undefined && !!this.entries(word).some(s => s.has(this.forbidden));
    }

    // The flag sets that make the word (a root, or a root with affixes), or
    // null. mode: null for a word alone, or a compound flag its part needs.
    find(word, mode = null) {
        const key = mode ? word + '\0' + mode.join('\0') : word;
        if (this.cache.has(key)) return this.cache.get(key);
        if (this.cache.size > 50000) this.cache.clear();
        const found = this.findNew(word, mode);
        this.cache.set(key, found);
        return found;
    }
    findNew(word, mode) {
        const results = [];
        // (the flags of the affixes count too: a suffix of compounds)
        const has = (s, f, rules) => s.has(f) || rules.some(r => r.cont.has(f));
        const usable = (s, ...rules) => !s.has(this.forbidden)
            && (rules.length || !s.has(this.needAffix))
            && (mode !== null || !has(s, this.onlyInCompound, rules))
            && (mode === null || mode.some(f => has(s, f, rules)));
        // The word as it is
        for (const s of this.entries(word)) if (usable(s)) results.push(s);
        // Suffixes (one, two, or a prefix too)
        for (const [s, rule] of this.suffixRoots(word)) {
            for (const set of this.entries(s))
                if (set.has(rule.flag) && usable(set, rule) && !rule.cont.has(this.needAffix)) results.push(set);
            // Two suffixes: the inner one's continuation has this one's flag
            for (const [root, inner] of this.suffixRoots(s))
                if (inner.cont.has(rule.flag))
                    for (const set of this.entries(root))
                        if (set.has(inner.flag) && usable(set, rule, inner)) results.push(set);
            // A prefix and this suffix
            if (rule.cross)
                for (const [root, pre] of this.prefixRoots(s))
                    if (pre.cross)
                        for (const set of this.entries(root))
                            if ((set.has(pre.flag) || rule.cont.has(pre.flag)) && set.has(rule.flag) && usable(set, rule, pre))
                                results.push(set);
        }
        // Prefixes
        for (const [root, rule] of this.prefixRoots(word))
            for (const set of this.entries(root))
                if (set.has(rule.flag) && usable(set, rule) && !rule.cont.has(this.needAffix)) results.push(set);
        return results.length ? results : null;
    }

    // [root, rule] for the suffixes the word may end with
    *suffixRoots(word) {
        for (let k = 0; k <= Math.min(this.maxSuffix, word.length - (this.fullStrip ? 0 : 1)); k++) {
            const rules = this.suffixes.get(word.slice(word.length - k));
            if (!rules) continue;
            for (const rule of rules) {
                const root = word.slice(0, word.length - k) + rule.strip;
                if (root && rule.cond(root)) yield [root, rule];
            }
        }
    }

    *prefixRoots(word) {
        for (let k = 0; k <= Math.min(this.maxPrefix, word.length - (this.fullStrip ? 0 : 1)); k++) {
            const rules = this.prefixes.get(word.slice(0, k));
            if (!rules) continue;
            for (const rule of rules) {
                const root = rule.strip + word.slice(k);
                if (root && rule.cond(root)) yield [root, rule];
            }
        }
    }

    // The word made of words that compound (COMPOUNDFLAG, or BEGIN, MIDDLE
    // and END), from its part number index
    compoundOf(word, index, depth = 0) {
        if (depth > 6) return false;
        const { any, begin, middle, end } = this.compound;
        const min = this.compoundMin;
        for (let i = min; i <= word.length - min; i++) {
            const head = word.slice(0, i), rest = word.slice(i);
            const modes = [any, index === 0 ? begin : middle].filter(f => f !== undefined);
            if (!modes.length || !this.find(head, modes)) continue;
            const last = [any, end].filter(f => f !== undefined);
            if (last.length && this.find(rest, last)) return true;
            // (the rest capitalized in the dictionary: German nouns)
            const cap = rest[0].toUpperCase() + rest.slice(1);
            if (last.length && cap !== rest && this.find(cap, last)) return true;
            if (this.compoundOf(rest, index + 1, depth + 1)) return true;
            if (cap !== rest && this.compoundOf(cap, index + 1, depth + 1)) return true;
        }
        return false;
    }

    // ---------------------------------------------------------------
    // Suggestions

    suggest(word) {
        word = this.convert(word);
        const out = [], seen = new Set([word]);
        const lower = word.toLowerCase();
        const capitalized = word[0] === word[0].toUpperCase() && word.slice(1) === word.slice(1).toLowerCase()
            && lower !== word;
        const allCaps = word === word.toUpperCase() && lower !== word;
        const recase = w => allCaps ? w.toUpperCase() : capitalized ? w[0].toUpperCase() + w.slice(1) : w;
        const add = w => {
            if (out.length >= MAX_SUGGESTIONS * 3 || seen.has(w)) return;
            seen.add(w);
            if (this.good(w)) out.push(w);
        };
        const base = capitalized || allCaps ? lower : word;
        // The case
        add(lower);
        add(word[0].toUpperCase() + word.slice(1).toLowerCase());
        // REP: the replacements of the dictionary
        for (const [from, to] of this.rep) {
            for (let i = base.indexOf(from); i >= 0; i = base.indexOf(from, i + 1)) {
                const w = base.slice(0, i) + to + base.slice(i + from.length);
                if (w.includes(' ')) {
                    if (w.split(' ').every(p => this.good(p)) && !seen.has(w)) { seen.add(w); out.push(recase(w)); }
                } else add(recase(w));
            }
        }
        const chars = [...base];
        const at = (i, s) => recase([...chars.slice(0, i), s, ...chars.slice(i)].join(''));
        // Neighbouring keys, and the characters to try in place
        const rows = this.key.split('|');
        for (let i = 0; i < chars.length; i++) {
            for (const row of rows) {
                const k = row.indexOf(chars[i]);
                if (k < 0) continue;
                for (const c of [row[k - 1], row[k + 1]]) if (c) add(recase([...chars.slice(0, i), c, ...chars.slice(i + 1)].join('')));
            }
        }
        // Two characters swapped, one taken out, one in more, one changed
        for (let i = 0; i + 1 < chars.length; i++) {
            const c = [...chars];
            [c[i], c[i + 1]] = [c[i + 1], c[i]];
            add(recase(c.join('')));
        }
        for (let i = 0; i < chars.length; i++) add(recase([...chars.slice(0, i), ...chars.slice(i + 1)].join('')));
        const tries = [...new Set(this.try || 'esianrtolcdugmphbyfvkwzESIANRTOLCDUGMPHBYFVKWZ')];
        for (let i = 0; i <= chars.length; i++) for (const c of [...tries, "'", '-']) add(at(i, c));
        for (let i = 0; i < chars.length; i++)
            for (const c of tries) if (c !== chars[i]) add(recase([...chars.slice(0, i), c, ...chars.slice(i + 1)].join('')));
        // Two words
        for (let i = 1; i < chars.length; i++) {
            const a = chars.slice(0, i).join(''), b = chars.slice(i).join('');
            if (a.length > 1 && b.length > 1 && this.good(a) && this.good(b)) {
                const w = recase(a) + ' ' + b;
                if (!seen.has(w)) { seen.add(w); out.push(w); }
            }
        }
        // Closest first: same first letter, then the length
        const score = w => (w[0].toLowerCase() === word[0].toLowerCase() ? 0 : 2) + Math.abs(w.length - word.length) * 0.5
            + (w.includes(' ') ? 1.5 : 0);
        // (Trod with trod: the lowercase one)
        const lowers = new Set(out);
        return out.filter(w => !/^-|-$/.test(w) && !(w !== w.toLowerCase() && lowers.has(w.toLowerCase()) && !capitalized && !allCaps)).map((w, i) => [w, score(w) + i * 0.001]).sort((a, b) => a[1] - b[1])
            .slice(0, MAX_SUGGESTIONS).map(([w]) => w);
    }

    // A word to suggest
    good(word) {
        if (!this.check(word)) return false;
        return this.noSuggest === undefined || !this.entries(word).some(s => s.has(this.noSuggest));
    }
}

// The condition of an affix rule ([abc], [^abc], ., letters) as a test of
// the root: at its start for a prefix, at its end for a suffix
function condition(cond, prefix) {
    if (cond === '.') return () => true;
    const parts = [];
    for (let i = 0; i < cond.length; i++) {
        if (cond[i] === '[') {
            const j = cond.indexOf(']', i);
            if (j < 0) break;
            const body = cond.slice(i + 1, j);
            parts.push(body[0] === '^' ? { not: new Set(body.slice(1)) } : { any: new Set(body) });
            i = j;
        } else if (cond[i] === '.') parts.push(null);
        else parts.push({ any: new Set([cond[i]]) });
    }
    const n = parts.length;
    const test = (p, c) => !p || (p.any ? p.any.has(c) : !p.not.has(c));
    return prefix
        ? root => { if (root.length < n) return false; for (let k = 0; k < n; k++) if (!test(parts[k], root[k])) return false; return true; }
        : root => { const o = root.length - n; if (o < 0) return false; for (let k = 0; k < n; k++) if (!test(parts[k], root[o + k])) return false; return true; };
}
