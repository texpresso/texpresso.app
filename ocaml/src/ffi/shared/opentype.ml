type font = Jv.t
type glyph = Jv.t

let opentype = ref None
let opentype_module () : Jv.t Fut.or_error =
  match !opentype with
  | Some m -> m
  | None ->
    let m = Fut.map (Result.map (fun m -> Jv.get m "default")) (Js.await_js (Js.import "vendor/opentype.module.js")) in
    opentype := Some m;
    m

let parse buffer =
  Fut.map (function
      | Error e -> Error e
      | Ok ot -> try Ok (Jv.call ot "parse" [| Brr.Tarray.Buffer.to_jv buffer |]) with Jv.Error e -> Error e)
    (opentype_module ())

let num_glyphs font = Jv.to_int (Jv.get font "numGlyphs")
let kerning font l r =
  match Jv.to_float (Jv.call font "getKerningValue" [| Jv.of_int l; Jv.of_int r |]) with
  | k when Float.is_nan k -> 0.
  | k -> k
  | exception Jv.Error _ -> 0.
let units_per_em font = Jv.to_float (Jv.get font "unitsPerEm")
let glyph font id = Jv.call (Jv.get font "glyphs") "get" [| Jv.of_int id |]
let advance_width g = Jv.to_float (Jv.get g "advanceWidth")
let has_advance_width g = not (Jv.is_none (Jv.get g "advanceWidth"))

type command =
  | Move of float * float
  | Line of float * float
  | Curve of float * float * float * float * float * float
  | Quad of float * float * float * float
  | Close

let commands glyph =
  let fl c k = Jv.to_float (Jv.get c k) in
  Jv.to_array (fun c ->
      match Jv.to_string (Jv.get c "type") with
      | "C" -> Curve (fl c "x1", fl c "y1", fl c "x2", fl c "y2", fl c "x", fl c "y")
      | "Q" -> Quad (fl c "x1", fl c "y1", fl c "x", fl c "y")
      | "Z" -> Close
      | "M" -> Move (fl c "x", fl c "y")
      | _ -> Line (fl c "x", fl c "y"))
    (Jv.get (Jv.get glyph "path") "commands")

type cmap = Jv.t

let cmap font =
  let cm = Jv.get (Jv.get font "tables") "cmap" in
  if Jv.is_none cm || Jv.is_none (Jv.get cm "glyphIndexMap") then Jv.obj [||] else Jv.get cm "glyphIndexMap"

let cmap_entries map =
  Jv.to_array (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), Jv.to_int (Jv.Jarray.get e 1))
    (Jv.call (Jv.get Jv.global "Object") "entries" [| map |])

let cmap_glyph map c = let v = Jv.get map (string_of_int c) in if Jv.is_none v then 0 else Jv.to_int v
