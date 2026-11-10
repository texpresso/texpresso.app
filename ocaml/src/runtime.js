// What OCaml cannot say of JavaScript: syntax (import())

//Provides: texpresso_import
function texpresso_import(path) {
    // (relative to ocaml.js, at the root of the app)
    return import(new URL(path, import.meta.url).href);
}

//Provides: texpresso_url
function texpresso_url(path) {
    // (an address relative to ocaml.js, at the root of the app)
    return new URL(path, import.meta.url).href;
}
