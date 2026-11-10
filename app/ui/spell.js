// Spell checking in the editor: ocaml/src/spell.ml
import * as cm from '../vendor/codemirror/codemirror.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.codemirror(cm);
export const { spellChecking, skipRanges, languagesOf, languageOf, Speller, customSpelling, misspelledAt, recheck }
    = globalThis.texpresso_ocaml.spell;
