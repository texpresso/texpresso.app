// The engine's worker (a module worker): ocaml/src/worker.ml, given the
// bundles of config.js (which a deployment replaces)
import { BUNDLES, DEFAULT_BUNDLE } from './config.js';
import './ocaml-worker.js';

globalThis.texpresso_ocaml.worker.main(BUNDLES, DEFAULT_BUNDLE);
