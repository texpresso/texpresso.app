(* The types the parts of the overlay share (see overlay.ml) *)

(* (its fields in scope) *)
type font = Fonts.text_font = {
  code : int -> int; char : int -> int; advance : int -> float; space : float;
  glue : float * float * float * float; kern : int -> int -> float;
}

(* A glyph of a page drawn, with its place in the text of the file (off: a
   byte offset, or -1), the character of its code (ch) and its rank (n) *)
type glyph = {
  tagged : Xdv.tagged;
  dfont : Fonts.def option;
  pos : int;
  dend : int;
  x0 : float; x1 : float; y0 : float; y1 : float; baseline : float;
  n : int;
  off : int;
  ch : int;
}

type record = { bytes : Brr.Tarray.uint8; rbase : int; rdoc : Xdv.doc; glyphs : glyph array; rpath : Jstr.t; version : int;
                offs : int array (* the offsets of the glyphs in the file (off >= 0), sorted *) }

(* A page drawn: its layout, the output and the view of the clock it was
   drawn from, the version of the texts; its record for a file, made when
   the overlay needs it (for the file open then, not when drawn) *)
type drawn_page = { dpage : Xdv.result; dsource : Xdv.doc; dtags : Tags.t; dversion : int;
                    mutable drec : record option }

(* A text (CodeMirror's Text), its UTF-8 bytes read by its tree (byte):
   not made whole, as a string or bytes (30 MB for a book, at each
   version) *)
type text = { doc : Cm.Text.t; ascii : bool; read : int -> int (* Cm.Text_chunks.byte_reader *) }
let byte (x : text) off = x.read off
let byte_length (x : text) = Cm.Text_chunks.utf8_length x.doc

type char_ = { space : bool; ccode : int; mutable cadvance : int; units : int }

(* A place changed: its range in the text before (a, b) and now (na, nb),
   its glyphs and the characters replacing them *)
type place = {
  a : int; mutable b : int;
  mutable na : int; mutable nb : int;
  mutable glyphs : glyph array;
  mutable chars : char_ array;
  mutable word : bool;
  mutable starts : int array; (* (not word) where the operations of each character start *)
  mutable nops : int;
  mutable glyph : int array; (* (word) the glyph of each character, or -1 *)
  mutable kept : int array; (* (not word) the glyph kept of each character (its pos), or -1 *)
  mutable ins : int; (* (not word) where the operations of the characters go *)
  mutable delta : int; (* how much wider the place is now, in DVI units *)
}
