(* (A port of a section of the script of index.html.) *)

open Brr
open App

(* The bytes of a file of the project as the engine read them (the text
   last sent, else the file): path → (text, bytes) *)
let sent_bytes : (Cm.Text.t * Tarray.uint8) Js.Tbl.t = Js.Tbl.create 16
let text_of (path : Jstr.t) : Tarray.uint8 option =
  match file path with
  | None -> None
  | Some data ->
    match Js.Tbl.find_opt sent_texts path with
    | None -> Js.Tbl.remove sent_bytes path; Some data
    | Some s ->
      match Js.Tbl.find_opt sent_bytes path with
      | Some (doc, bytes) when Cm.Text.equal doc s.doc -> Some bytes
      | _ ->
        let bytes = Js.encode (Cm.Text.to_string s.doc) in
        Js.Tbl.replace sent_bytes path (s.doc, bytes);
        Some bytes

(* The tags and the glyphs of the preview (page_index.ml) *)
let index = Page_index.create ~viewer ~text_of ~clock:clock_out ~files:files_out ~calls:calls_out ()
let tag_index () = Page_index.index index
let current_glyphs () = Page_index.current_glyphs index
let page_glyphs i = Page_index.page_glyphs index i
let drawn_glyphs i page = Page_index.drawn_glyphs index i page
let pages_showing path line0 line1 = Page_index.pages_showing index path line0 line1
let preview_at path line = Page_index.page_at index ~current:(preview ()).current path line
