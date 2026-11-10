// A project synced with a remote copy: ocaml/src/sync.ml
import * as config from '../config.js';
import '../ocaml.js';
globalThis.texpresso_ocaml.config(config);
export const { Sync, ignoredDir, syncedPaths } = globalThis.texpresso_ocaml.sync;
