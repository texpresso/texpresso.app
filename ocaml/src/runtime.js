// What OCaml cannot say of JavaScript: syntax (import())

//Provides: texpresso_import
function texpresso_import(path) {
    // (relative to ocaml.js, at the root of the app)
    return import(new URL(path, import.meta.url).href);
}
