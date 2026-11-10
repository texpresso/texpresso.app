// The spell checker of the editor, away from the page (a module worker):
// ocaml/src/spell_worker.ml
import './ocaml.js';

globalThis.texpresso_ocaml.spellWorker();
