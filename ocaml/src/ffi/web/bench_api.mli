(** The functions the benchmarks call (globalThis.texpresso_bench, see
    bench.ml): OCaml functions, made functions of JavaScript here. The
    viewers, the glyphs of the pages and the spell checkers are OCaml
    values JavaScript only passes back. *)

type ('viewer, 'pages, 'speller) t = {
  viewer : (string -> Brr.Tarray.uint8 option Fut.t) -> 'viewer;
  (** viewer(load): a renderer whose files come from load(name) (a
      promise of bytes, or of a falsy value: none) *)
  update : 'viewer -> Brr.Tarray.uint8 -> unit;
  page_count : 'viewer -> int;
  layout : 'viewer -> int -> unit Fut.t;
  render_page : 'viewer -> int -> Brr_canvas.Canvas.t -> float -> unit Fut.t;
  (** renderPage(viewer, index, canvas, scale) *)
  glyph_pages : unit -> 'pages Fut.t;
  glyph_page_count : 'pages -> int;
  source_at : 'pages -> int -> float -> float -> unit;
  caret : 'pages -> int option -> Jstr.t -> int -> int -> unit;
  (** caret(pages, n, file, line, column): n, when truthy, the pages
      searched *)
  parse_log : Jstr.t -> unit;
  make_zip : (Jstr.t * Brr.Tarray.uint8) list -> Brr.Blob.t Fut.or_error;
  (** makeZip([[path, bytes]...]): a promise of the blob, rejected with
      an Error of the message *)
  read_zip : Brr.Tarray.uint8 -> unit Fut.t;
  hunspell : Jstr.t -> Jstr.t -> 'speller;
  check : 'speller -> Jstr.t -> bool;
  check_all : 'speller -> Jstr.t array -> int -> int;
  (** checkAll(speller, words, rounds): how many words were right *)
  suggest : 'speller -> Jstr.t -> unit;
  load : string -> Brr.Tarray.uint8 option Fut.t;
  (** load(name): a promise of bytes, or null *)
}

val register : ('viewer, 'pages, 'speller) t -> unit
(** [globalThis.texpresso_bench]: viewer, update, pageCount, layout,
    renderPage, glyphPages, glyphPageCount, sourceAt, caret, parseLog,
    makeZip, readZip, hunspell, check, checkAll, suggest, load. *)
