(* (see bench_api.mli) *)

type ('viewer, 'pages, 'speller) t = {
  viewer : (string -> Brr.Tarray.uint8 option Fut.t) -> 'viewer;
  update : 'viewer -> Brr.Tarray.uint8 -> unit;
  page_count : 'viewer -> int;
  layout : 'viewer -> int -> unit Fut.t;
  render_page : 'viewer -> int -> Brr_canvas.Canvas.t -> float -> unit Fut.t;
  glyph_pages : unit -> 'pages Fut.t;
  glyph_page_count : 'pages -> int;
  source_at : 'pages -> int -> float -> float -> unit;
  caret : 'pages -> int option -> Jstr.t -> int -> int -> unit;
  parse_log : Jstr.t -> unit;
  make_zip : (Jstr.t * Brr.Tarray.uint8) list -> Brr.Blob.t Fut.or_error;
  read_zip : Brr.Tarray.uint8 -> unit Fut.t;
  hunspell : Jstr.t -> Jstr.t -> 'speller;
  check : 'speller -> Jstr.t -> bool;
  check_all : 'speller -> Jstr.t array -> int -> int;
  suggest : 'speller -> Jstr.t -> unit;
  load : string -> Brr.Tarray.uint8 option Fut.t;
}

let promise f = Fut.to_promise ~ok:Fun.id (Fut.map (fun x -> Ok x) f)
let unit_promise f = promise (Fut.map (fun () -> Jv.undefined) f)
let bytes = Brr.Tarray.of_jv
let str = Jv.to_jstr
(* (the OCaml values JavaScript passes back) *)
let ml : Jv.t -> 'a = Obj.magic

let register b =
  Jv.set Jv.global "texpresso_bench" (Jv.obj [|
      "viewer", Jv.callback ~arity:1 (fun load ->
          Jv.repr (b.viewer (fun name ->
              Fut.map (function Ok x when Js.truthy x -> Some (bytes x) | _ -> None)
                (Js.await_js (Jv.apply load [| Jv.of_string name |])))));
      "update", Jv.callback ~arity:2 (fun v x -> b.update (ml v) (bytes x); Jv.undefined);
      "pageCount", Jv.callback ~arity:1 (fun v -> Jv.of_int (b.page_count (ml v)));
      "layout", Jv.callback ~arity:2 (fun v i -> unit_promise (b.layout (ml v) (Jv.to_int i)));
      "renderPage", Jv.callback ~arity:4 (fun v i canvas scale ->
          unit_promise (b.render_page (ml v) (Jv.to_int i) (Brr_canvas.Canvas.of_jv canvas) (Jv.to_float scale)));
      "glyphPages", Jv.callback ~arity:1 (fun _ -> promise (Fut.map Jv.repr (b.glyph_pages ())));
      "glyphPageCount", Jv.callback ~arity:1 (fun pages -> Jv.of_int (b.glyph_page_count (ml pages)));
      "sourceAt", Jv.callback ~arity:4 (fun pages k x y ->
          b.source_at (ml pages) (Jv.to_int k) (Jv.to_float x) (Jv.to_float y); Jv.undefined);
      "caret", Jv.callback ~arity:5 (fun pages n file line column ->
          b.caret (ml pages) (if Js.truthy n then Some (Jv.to_int n) else None) (str file) (Jv.to_int line) (Jv.to_int column);
          Jv.undefined);
      "parseLog", Jv.callback ~arity:1 (fun log -> b.parse_log (str log); Jv.undefined);
      "makeZip", Jv.callback ~arity:1 (fun entries ->
          promise (Fut.map (function Ok blob -> Brr.Blob.to_jv blob | Error e -> Jv.throw ~name:(Jstr.v "Error") (Jv.Error.message e))
                     (b.make_zip (Jv.to_list (fun e -> str (Jv.Jarray.get e 0), bytes (Jv.Jarray.get e 1)) entries))));
      "readZip", Jv.callback ~arity:1 (fun x -> unit_promise (b.read_zip (bytes x)));
      "hunspell", Jv.callback ~arity:2 (fun aff dic -> Jv.repr (b.hunspell (str aff) (str dic)));
      "check", Jv.callback ~arity:2 (fun h w -> Jv.of_bool (b.check (ml h) (str w)));
      "checkAll", Jv.callback ~arity:3 (fun h words rounds ->
          Jv.of_int (b.check_all (ml h) (Array.map str (Jv.to_jv_array words)) (Jv.to_int rounds)));
      "suggest", Jv.callback ~arity:2 (fun h w -> b.suggest (ml h) (str w); Jv.undefined);
      "load", Jv.callback ~arity:1 (fun name -> promise (Fut.map (Js.nullable Brr.Tarray.to_jv) (b.load (Jv.to_string name))));
    |])
