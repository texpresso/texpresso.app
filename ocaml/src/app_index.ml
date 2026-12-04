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
        (match edits with (from, _, _) :: _ -> Source_text.spliced before now from | [] -> ());
        now))
  | _ -> ()

(* The text of a file as the engine read it, read in pieces
   (Source_text): of the editor's text sent, by its tree (not made bytes:
   30 MB for a book, at each key); else the bytes of the file *)
let docs : (Cm.Text.t, Source_text.t) Weak_map.t = Weak_map.create ()
let of_doc doc =
  Weak_map.find_or_add docs doc (fun doc ->
      let units = Cm.Text_chunks.units_of_utf8 doc and length = Cm.Text_chunks.utf8_length doc in
      let lines = Cm.Text.lines doc in
      { Source_text.length; get = Cm.Text_chunks.byte_reader doc;
        sub = (fun a b ->
            let a = Int.max 0 a and b = Int.min length b in
            if b <= a then Tarray.create Tarray.Uint8 0
            else Js.encode (Cm.Text.slice_string doc (units a) (units b)));
        line_start = (fun line ->
            if line <= 1 then 0 else if line > lines then length
            else Cm.Text_chunks.utf8_offset doc (Cm.Text.line doc line).from);
        line_of = (fun b -> (Cm.Text.line_at doc (units (Int.max 0 (Int.min b length)))).number) })
let source (path : Jstr.t) : Source_text.t option =
  match file path with
  | None -> None
  | Some data ->
    match Js.Tbl.find_opt sent_texts path with
    | None -> Some (Source_text.of_bytes data)
    | Some s -> Some (of_doc s.doc)

(* The tags and the glyphs of the preview (page_index.ml) *)
let index = Page_index.create ~viewer ~text_of:source ~log:clock_log ~progress ()
let tag_index () = Page_index.index index
let page_glyphs i = Page_index.page_glyphs index i
let drawn_glyphs i page = Page_index.drawn_glyphs index i page
let tags_of i = Page_index.tags_of index i
let page i = Page_index.page index i
let pages_showing path line0 line1 = Page_index.pages_showing index path line0 line1
let pages_around path line0 line1 = Page_index.around index ~from:(Preview.current (preview ())) path line0 line1
let preview_at path line = Page_index.page_at index ~current:(Preview.current (preview ())) path line
