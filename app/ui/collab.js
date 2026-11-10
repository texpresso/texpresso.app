// Shared projects: ocaml/src/collab.ml
import * as cm from '../vendor/codemirror/codemirror.js';
import * as config from '../config.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.config(config);
globalThis.texpresso_ocaml.codemirror(cm);
export const { newShare, shareLink, forgetShare, parseJoin, getUser, setUser, Provider, Shared }
    = globalThis.texpresso_ocaml.collab;
