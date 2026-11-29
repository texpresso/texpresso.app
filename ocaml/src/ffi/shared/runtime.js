// What OCaml cannot say of JavaScript: syntax (import())

//Provides: texpresso_url
function texpresso_url(path) {
    // (an address relative to ocaml.js, at the root of the app. In the VS
    // Code extension: relative to texpresso_base, its files, for its view;
    // in texpresso_urls, path → address, for its engine's worker, whose
    // files are blobs)
    var urls = globalThis.texpresso_urls;
    var name = path.replace(/^\.\//, '');
    if (urls && Object.prototype.hasOwnProperty.call(urls, name)) return urls[name];
    return new URL(path, globalThis.texpresso_base || import.meta.url).href;
}

//Provides: texpresso_import
//Requires: texpresso_url
function texpresso_import(path) {
    // (relative to ocaml.js, at the root of the app; see texpresso_url)
    return import(texpresso_url(path));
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
//Provides: texpresso_str_base
function texpresso_str_base(s) { return s.normalize('NFD').replace(/\p{M}/gu, ''); }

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

// The 2D context, for what the renderer does per glyph (Jv.call and
// Jv.set convert the name of the method at each call): see canvas.ml

//Provides: texpresso_ctx_set_transform
function texpresso_ctx_set_transform(c, a, b, cc, d, e, f) { c.setTransform(a, b, cc, d, e, f); return 0; }
//Provides: texpresso_ctx_transform
function texpresso_ctx_transform(c, m) { c.setTransform(m[1], m[2], m[3], m[4], m[5], m[6]); return 0; }
//Provides: texpresso_ctx_fill_path
function texpresso_ctx_fill_path(c, p) { c.fill(p); return 0; }
//Provides: texpresso_ctx_set_fill_style
function texpresso_ctx_set_fill_style(c, s) { c.fillStyle = s; return 0; }
//Provides: texpresso_ctx_set_global_alpha
function texpresso_ctx_set_global_alpha(c, a) { c.globalAlpha = a; return 0; }
//Provides: texpresso_ctx_set_composite
function texpresso_ctx_set_composite(c, op) { c.globalCompositeOperation = op; return 0; }

// JavaScript Maps keyed by strings: see Js.Tbl

//Provides: texpresso_map_create
function texpresso_map_create() { return new Map(); }
//Provides: texpresso_map_get
function texpresso_map_get(m, k) { return m.get(k); }
//Provides: texpresso_map_has
function texpresso_map_has(m, k) { return m.has(k) ? 1 : 0; }
//Provides: texpresso_map_set
function texpresso_map_set(m, k, v) { m.set(k, v); return 0; }
//Provides: texpresso_map_delete
function texpresso_map_delete(m, k) { m.delete(k); return 0; }
//Provides: texpresso_map_size
function texpresso_map_size(m) { return m.size; }
//Provides: texpresso_map_clear
function texpresso_map_clear(m) { m.clear(); return 0; }
//Provides: texpresso_dv_u16
function texpresso_dv_u16(v, i) { return v.getUint16(i); }
//Provides: texpresso_dv_s16
function texpresso_dv_s16(v, i) { return v.getInt16(i); }
//Provides: texpresso_dv_u32f
function texpresso_dv_u32f(v, i) { return v.getUint32(i); }
//Provides: texpresso_dv_s32
function texpresso_dv_s32(v, i) { return v.getInt32(i); }
//Provides: texpresso_u8_get
function texpresso_u8_get(a, i) { return a[i]; }
//Provides: texpresso_re_exec
function texpresso_re_exec(re, s) { return re.exec(s); }
//Provides: texpresso_re_test
function texpresso_re_test(re, s) { return re.test(s) ? 1 : 0; }
//Provides: texpresso_str_replace_re
function texpresso_str_replace_re(s, re, by) { return s.replace(re, by); }
