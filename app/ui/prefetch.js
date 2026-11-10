// Downloads of bundle files ahead of their use, shared by the engine worker
// and the page: in OCaml, ocaml/src/prefetch.ml (built into ../ocaml.js by
// make -C ocaml), whose exports these are.
import '../ocaml.js';

export const {
    Prefetcher, RETRY_DELAYS, STARTUP_DELAYS, retryable, unhash, forget, retryUrl, fetchRetrying,
    parseList, fileUrl, loadList, parseDeps, preambleFiles,
} = globalThis.texpresso_ocaml.prefetch;
