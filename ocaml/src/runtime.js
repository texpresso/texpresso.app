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

// Strings of JavaScript (Jstr.t), their operations as direct calls (Brr's
// go through the name of the method, converted at each call; Jstr.equal
// is OCaml's structural equality): see Js.Str

//Provides: texpresso_str_length
function texpresso_str_length(s) { return s.length; }
//Provides: texpresso_str_equal
function texpresso_str_equal(a, b) { return +(a === b); }
//Provides: texpresso_str_hash
function texpresso_str_hash(s) {
  var h = 0x811c9dc5 | 0;
  for (var i = 0; i < s.length; i++) h = Math.imul(h ^ s.charCodeAt(i), 0x01000193);
  return h & 0x3fffffff;
}
//Provides: texpresso_str_slice
function texpresso_str_slice(s, a, b) { return s.slice(a, b); }
//Provides: texpresso_str_slice_from
function texpresso_str_slice_from(s, a) { return s.slice(a); }
//Provides: texpresso_str_char_at
function texpresso_str_char_at(s, i) { return s.charAt(i); }
//Provides: texpresso_str_code_at
function texpresso_str_code_at(s, i) { var c = s.charCodeAt(i); return c === c ? c : -1; }
//Provides: texpresso_str_index_of
function texpresso_str_index_of(s, sub, from) { return s.indexOf(sub, from); }
//Provides: texpresso_str_lower
function texpresso_str_lower(s) { return s.toLowerCase(); }
//Provides: texpresso_str_upper
function texpresso_str_upper(s) { return s.toUpperCase(); }
//Provides: texpresso_str_append
function texpresso_str_append(a, b) { return a + b; }

//Provides: texpresso_int32
function texpresso_int32(x) { return x | 0; }

// a < b, as JavaScript compares any two values (see Js.less)
//Provides: texpresso_less
function texpresso_less(a, b) { return +(a < b); }
