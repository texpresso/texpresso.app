// The spell checker of the editor (ui/spell.js), away from the page: it
// loads the Hunspell dictionaries of vendor/dictionaries (ui/hunspell.js),
// and checks words against all those in use: a word is right when one of
// the languages has it.
//
// Messages: { id, type: 'use', files } → { id, missing: [file] }
//           { id, type: 'check', words } → { id, bad: [word] }
//           { id, type: 'suggest', word } → { id, words: [word] }

import { Hunspell } from './ui/hunspell.js';

const BASE = new URL('./vendor/dictionaries/', import.meta.url);
const loaded = new Map(); // file → Promise of a Hunspell, or null
let active = [];

// The encoding the .aff names (SET), as TextDecoder knows it
function encoding(bytes) {
    const head = new TextDecoder('latin1').decode(bytes.subarray(0, 4096));
    const set = head.match(/^SET\s+(\S+)/m)?.[1] ?? 'UTF-8';
    const iso = set.match(/^ISO-?8859-(\d+)$/i);
    if (iso) return `iso-8859-${iso[1]}`;
    return { 'microsoft-cp1251': 'windows-1251', 'TIS620-2533': 'tis-620' }[set] ?? set;
}
const decode = (bytes, enc) => {
    try {
        return new TextDecoder(enc).decode(bytes);
    } catch {
        return new TextDecoder().decode(bytes);
    }
};

function load(file) {
    if (!loaded.has(file)) loaded.set(file, (async () => {
        try {
            const [aff, dic] = await Promise.all(['aff', 'dic'].map(async ext => {
                const r = await fetch(new URL(`${file}.${ext}`, BASE));
                if (!r.ok) throw new Error(`${file}.${ext}: ${r.status}`);
                return new Uint8Array(await r.arrayBuffer());
            }));
            const enc = encoding(aff);
            return new Hunspell(decode(aff, enc), decode(dic, enc));
        } catch (err) {
            console.warn('spell checker:', err);
            loaded.delete(file); // (tried again next time)
            return null;
        }
    })());
    return loaded.get(file);
}

// Right in one of the languages; with an apostrophe, also as the word
// after an elision (l'homme, dell'anno) or before a possessive ('s)
function right(word) {
    const forms = [word];
    if (/['’]/.test(word)) {
        const straight = word.replace(/’/g, "'");
        forms.push(straight);
        const elided = straight.match(/^\p{L}{1,4}'(.+)$/u);
        if (elided) forms.push(elided[1]);
        const possessive = straight.match(/^(.+)'s$/);
        if (possessive) forms.push(possessive[1]);
    }
    return forms.some(w => active.some(d => d.check(w)));
}

function suggest(word) {
    const lists = active.map(d => d.suggest(word));
    const out = [];
    // a few of each language in turn
    for (let i = 0; out.length < 8 && lists.some(l => i < l.length); i++)
        for (const l of lists) if (l[i] && !out.includes(l[i])) out.push(l[i]);
    return out.slice(0, 8);
}

onmessage = async ({ data }) => {
    const { id, type } = data;
    if (type === 'use') {
        const dicts = await Promise.all(data.files.map(load));
        active = dicts.filter(Boolean);
        postMessage({ id, missing: data.files.filter((_, i) => !dicts[i]) });
    } else if (type === 'check') {
        postMessage({ id, bad: active.length ? data.words.filter(w => !right(w)) : [] });
    } else if (type === 'suggest') {
        postMessage({ id, words: active.length ? suggest(data.word) : [] });
    }
};
