(* The tags of the output (tags.ml) and what they read: the texts as the
   engine read them, the tagged glyphs of the pages; the pages that show
   lines of a file. Shared by the sections of the preview, the outline,
   the slides, the problems.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let tags : Tags.t option ref = ref None
let tags_version = ref Jstr.empty
let strict = Jv.strict_equal
let raf f = Jv.call Jv.global "requestAnimationFrame" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |]
let caf id = ignore (Jv.call Jv.global "cancelAnimationFrame" [| id |])
let open_path () = get "openPath"
let num x = Jv.to_float x

(* The index, or None without the clock *)
let tag_index () =
  match !tags with
  | None -> None
  | Some t ->
    let version x = str (Jv.get (get x) "version") in
    let version = Jstr.concat ~sep:(v " ") [ version "clockOut"; version "filesOut"; version "callsOut" ] in
    if not (Jstr.equal version !tags_version) then begin
      tags_version := version;
      let data x = Tarray.of_jv (Jv.get (get x) "data") in
      Tags.update t (data "clockOut") (data "filesOut") (data "callsOut")
    end;
    if Tags.empty t then None else Some t

(* The bytes of a file of the project as the engine read them (the text
   last sent): path → (source, bytes) *)
let sent_bytes : (Jv.t * Tarray.uint8) Js.Tbl.t = Js.Tbl.create 16
let text_of (path : Jstr.t) : Tarray.uint8 option =
  let key = Jv.of_jstr path in
  if not (Jv.to_bool (Jv.call (files ()) "has" [| key |])) then None
  else
    let sent = Jv.call (get "sentTexts") "get" [| key |] in
    let doc = if Jv.is_none sent then Jv.undefined else Jv.get sent "doc" in
    let source = if Jv.is_none doc then Jv.call (files ()) "get" [| key |] else doc in
    match Js.Tbl.find_opt sent_bytes path with
    | Some (s, bytes) when strict s source -> Some bytes
    | _ ->
      let bytes =
        if Jv.instanceof source ~cons:(Jv.get Jv.global "Uint8Array") then Tarray.of_jv source
        else Js.encode (if Jv.typeof source = v "string" then Jv.to_jstr source
                        else Jv.to_jstr (Jv.call source "toString" [||])) in
      Js.Tbl.replace sent_bytes path (source, bytes);
      Some bytes

(* The glyphs of a page for the tags *)
let glyphs_of_layout (r : Xdv.result) : Tags.glyph array =
  Array.map (fun (g : Xdv.tagged) ->
      { Tags.x0 = g.tx0; x1 = g.tx1; y0 = g.ty0; y1 = g.ty1; baseline = g.baseline; tag = g.tag; context = g.context })
    r.ptagged

(* The tagged glyphs of a page (xdv.ml), for the pages drawn: page_glyphs
   lays the page out, glyphs_now has the pages laid out (or drawn,
   drawn_glyphs) for the output shown *)
let glyph_bytes : Tarray.uint8 option ref = ref None
let glyph_cache : (int, Tags.glyph array Fut.t) Hashtbl.t = Hashtbl.create 64
let glyphs_now : (int, Tags.glyph array) Hashtbl.t = Hashtbl.create 64
let current_glyphs () =
  let bytes = (viewer ()).bytes in
  if not (match !glyph_bytes with Some b -> b == bytes | None -> false) then begin
    glyph_bytes := Some bytes;
    Hashtbl.reset glyph_cache;
    Hashtbl.reset glyphs_now
  end
let page_glyphs index : Tags.glyph array Fut.t =
  current_glyphs ();
  match Hashtbl.find_opt glyph_cache index with
  | Some f -> f
  | None ->
    let bytes = !glyph_bytes in
    let f = Fut.map (fun r ->
        let glyphs = match r with Ok l -> glyphs_of_layout l | Error _ -> [||] in
        (match !glyph_bytes, bytes with Some a, Some b when a == b -> Hashtbl.replace glyphs_now index glyphs | _ -> ());
        glyphs)
        (Render.layout (viewer ()) index) in
    Hashtbl.replace glyph_cache index f;
    f
let drawn_glyphs index (page : Xdv.result) =
  current_glyphs ();
  let glyphs = glyphs_of_layout page in
  Hashtbl.replace glyphs_now index glyphs;
  Hashtbl.replace glyph_cache index (Fut.return glyphs)

(* The pages showing lines line0 to line1 of a file (by the tags) *)
let pages_showing (path : Jstr.t) line0 line1 =
  match tag_index () with
  | None -> []
  | Some tags ->
    let pages = Array.map (fun (p : Xdv.page) -> Some p.tags) (viewer ()).doc.pages in
    Tags.pages_of tags pages path line0 line1 text_of
(* The page of a line of a file nearest to the page shown, or None *)
let preview_at path line =
  match pages_showing path line line with
  | [] -> None
  | first :: rest ->
    let current = max 0 (preview ()).current in
    Some (List.fold_left (fun a b -> if abs (b - current) < abs (a - current) then b else a) first rest)

