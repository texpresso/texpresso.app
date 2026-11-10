// The projects, kept in IndexedDB: ocaml/src/project.ml
import * as config from '../config.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.config(config);
export const { Project, isText, decodeText, normalizePath, extension, onReplaced, onBlocked, FIRST_BUNDLE, bundleName, engineName }
    = globalThis.texpresso_ocaml.project;
