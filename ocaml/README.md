# The app in OCaml

The JavaScript of the app (`app/`) is being ported to OCaml with
js_of_ocaml and Brr, module by module; in the end, all of it is OCaml.

    make -C ocaml        # → app/ocaml.js (also made by `make serve`)

Requires js_of_ocaml and brr (`opam install js_of_ocaml brr`).

## How a module is ported

Each JavaScript module `app/X.js` becomes `ocaml/src/x.ml`:

- **A typed API first.** The module is written for OCaml callers: records
  and variants, `Jstr.t` for text, `Brr.Tarray.uint8` for bytes, options
  instead of null, optional arguments instead of defaults. The first port
  stays close to the JavaScript (same functions, same order, same comments)
  so that the two can be compared line by line; idioms come later.
- **Brr, or small helpers of `js.ml`, for the builtins** (regular
  expressions, TextDecoder, Infinity...), with the behaviour of JavaScript
  where it differs from Brr's (a non-fatal decoder, truthiness, `s[i]`).
  What OCaml cannot express (syntax: `import()`) is in `runtime.js`.
- **Asynchronous functions** return futures of results (`Fut.or_error`);
  their bridges give promises, rejected with the error of JavaScript.
- **A temporary bridge**: `exports`, at the end of the module, gives the
  JavaScript API of the original module, converting values both ways.
  `texpresso.ml` registers it in `globalThis.texpresso_ocaml`, and `app/X.js`
  becomes a shim:

      import '../ocaml.js';
      export const { a, b } = globalThis.texpresso_ocaml.x;

  A class is a constructor returning an object (it works with `new`); its
  OCaml value is in the `_ml` field, for the other OCaml modules given the
  JavaScript object (`Edits.of_js`).
- **When the callers of a module are OCaml, its bridge goes**, and so does
  its shim.

Integers are 32 bits: Infinity of JavaScript is `max_int` (`Edits.inf`),
converted by the bridges (`Js.of_int_inf`, `Js.to_int_inf`).

## Testing

Each port is compared with the original JavaScript (`git show
main:app/X.js`): in node, on recorded or random inputs, and in the app,
with a temporary shim calling both and reporting any difference, while the
browser tests run (`tests/cursor/run.sh`...).

## Order

1. The logic without the DOM: diagnostics, edits, tags, beamer, outline,
   sha256, zip, prefetch (done).
2. The renderer (pdfobj, color, xdv..., minted) and the worker.
3. The modules of the interface (CodeMirror).
4. The script of `index.html`.
