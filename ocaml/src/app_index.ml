(* (A port of a section of the script of index.html.) *)

open Brr
open App

(* The bytes of a file of the project as the engine read them (the text
   last sent, else the file): path → (text, bytes); those of a text patched
   made from those before when asked (Uint8.splice: not the text encoded
   again, 30 MB for a book) *)
let sent_bytes : (Cm.Text.t * Tarray.uint8 Lazy.t) Js.Tbl.t = Js.Tbl.create 16
let text_of (path : Jstr.t) : Tarray.uint8 option =
  match file path with
  | None -> None
  | Some data ->
    match Js.Tbl.find_opt sent_texts path with
    | None -> Js.Tbl.remove sent_bytes path; Some data
    | Some s ->
      match Js.Tbl.find_opt sent_bytes path with
      | Some (doc, bytes) when Cm.Text.equal doc s.doc -> Some (Lazy.force bytes)
      | _ ->
        let bytes = Js.encode (Cm.Text.to_string s.doc) in
        Js.Tbl.replace sent_bytes path (s.doc, Lazy.from_val bytes);
        Some bytes

(* [patched path before now edits]: the text before of path sent as now, by
   the edits (from, to, bytes) of its bytes *)
let patched path before now edits =
  match Js.Tbl.find_opt sent_bytes path with
  | Some (doc, bytes) when Cm.Text.equal doc before ->
    Js.Tbl.replace sent_bytes path (now, lazy (
        let before = Lazy.force bytes in
        let now = Uint8.splice before edits in
        (match edits with (from, _, _) :: _ -> Tags.spliced before now from | [] -> ());
        now))
  | _ -> ()

(* The tags and the glyphs of the preview (page_index.ml) *)
let index = Page_index.create ~viewer ~text_of ~clock:clock_out ~files:files_out ~calls:calls_out ()
let tag_index () = Page_index.index index
let page_glyphs i = Page_index.page_glyphs index i
let drawn_glyphs i page = Page_index.drawn_glyphs index i page
let pages_showing path line0 line1 = Page_index.pages_showing index path line0 line1
let preview_at path line = Page_index.page_at index ~current:(Preview.current (preview ())) path line
