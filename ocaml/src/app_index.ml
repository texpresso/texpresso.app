(* (A port of a section of the script of index.html.) *)

open Brr
open App

let strict = Jv.strict_equal
let raf f = Jv.call Jv.global "requestAnimationFrame" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |]
let caf id = ignore (Jv.call Jv.global "cancelAnimationFrame" [| id |])
let num x = Jv.to_float x

(* The bytes of a file of the project as the engine read them (the text
   last sent): path → (source, bytes) *)
let sent_bytes : (Jv.t * Tarray.uint8) Js.Tbl.t = Js.Tbl.create 16
let text_of (path : Jstr.t) : Tarray.uint8 option =
  let key = Jv.of_jstr path in
  match file path with
  | None -> None
  | Some data ->
    let sent = Jv.call sent_texts "get" [| key |] in
    let doc = if Jv.is_none sent then Jv.undefined else Jv.get sent "doc" in
    let source = if Jv.is_none doc then Tarray.to_jv data else doc in
    match Js.Tbl.find_opt sent_bytes path with
    | Some (s, bytes) when strict s source -> Some bytes
    | _ ->
      let bytes =
        if Jv.instanceof source ~cons:(Jv.get Jv.global "Uint8Array") then Tarray.of_jv source
        else Js.encode (if Js.Str.equal (Jv.typeof source) (v "string") then Jv.to_jstr source
                        else Jv.to_jstr (Jv.call source "toString" [||])) in
      Js.Tbl.replace sent_bytes path (source, bytes);
      Some bytes

(* The tags and the glyphs of the preview (page_index.ml) *)
let index = Page_index.create ~viewer ~text_of ~clock:clock_out ~files:files_out ~calls:calls_out ()
let tag_index () = Page_index.index index
let current_glyphs () = Page_index.current_glyphs index
let page_glyphs i = Page_index.page_glyphs index i
let drawn_glyphs i page = Page_index.drawn_glyphs index i page
let pages_showing path line0 line1 = Page_index.pages_showing index path line0 line1
let preview_at path line = Page_index.page_at index ~current:(preview ()).current path line
