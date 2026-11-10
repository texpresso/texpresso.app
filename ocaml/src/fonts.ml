(* Font loading for the XDV renderer.

   - TFM fonts (fnt_def): widths from <name>.tfm, outlines from the Type 1
     font given by pdftex.map (with optional re-encoding, slant and extend),
     or <name>.pfb when there is no map entry.
   - Native fonts (XeTeX): OpenType/TrueType files, parsed with opentype.js
     (vendor/, loaded when first needed).

   Files are obtained with load_file name, a future of the bytes or None.

   (A port of renderer/fonts.js.) *)

type bytes = Brr.Tarray.uint8

(* Font definitions of the XDV (xdv.ml): TFM fonts, and XeTeX's native
   fonts *)
type tfm_def = {
  id : int; checksum : int32; scale : int; design_size : int; name : string;
  opentype : bool;  (* LuaTeX's OpenType fonts, "[file]": their characters are glyph ids *)
}
type native_def = {
  id : int; size : int; flags : int; name : string; index : int;
  rgba : int32 option; extend : int; slant : int; embolden : int;
}
type def = Tfm of tfm_def | Native of native_def

let def_name = function Tfm d -> d.name | Native d -> d.name

(* pdftex.map: tfm name → { file, encoding, slant, extend } *)
type entry = { file : string option; encoding : string option; slant : float; extend : float }

let parse_font_map text =
  let map = Hashtbl.create 1024 in
  List.iter (fun line ->
      if line <> "" && not (String.contains "%#*;" line.[0]) then begin
        (* Fields: tfm name, PostScript name, "<instructions>", <files *)
        let fields = ref [] in
        let re = Js.re ~flags:"g" {|"[^"]*"|\S+|} in
        let jline = Jstr.v line in
        let rec loop () = match Js.exec re jline with
          | Some m -> fields := Jstr.to_string (Brr.Regexp.Result.match' m) :: !fields; loop ()
          | None -> () in
        loop ();
        match List.rev !fields with
        | [] -> ()
        | name :: rest ->
          let entry = List.fold_left (fun e f ->
              if f.[0] = '"' then
                let param re d = match Js.exec (Js.re re) (Jstr.v f) with
                  | Some m -> Js.number (Option.get (Js.group m 1)) | None -> d in
                { e with slant = param {|([-\d.]+)\s+SlantFont|} 0.; extend = param {|([-\d.]+)\s+ExtendFont|} 1. }
              else if f.[0] = '<' then
                let file = Jstr.to_string (Js.replace (Js.re {|^<[<\[]?|}) ~by:"" (Jstr.v f)) in
                if Js.test (Js.re ~flags:"i" {|\.enc$|}) (Jstr.v file) then { e with encoding = Some file }
                else { e with file = Some file }
              else e)
              { file = None; encoding = None; slant = 0.; extend = 1. } rest in
          if not (Hashtbl.mem map name) then Hashtbl.replace map name entry
      end)
    (String.split_on_char '\n' text);
  map

(* Encoding vector of a .enc file: /Name [ /glyph ... ] def *)
let parse_enc text =
  let body = Js.replace (Js.re ~flags:"gm" "%.*$") ~by:"" (Jstr.v text) in
  let open_ = Option.value (Jstr.find_sub ~sub:(Jstr.v "[") body) ~default:(-1) in
  let close = Option.value (Jstr.find_sub ~start:(max 0 open_) ~sub:(Jstr.v "]") body) ~default:(-1) in
  (* (slice(open + 1, close): close -1 counts from the end) *)
  let n = Jstr.length body in
  let stop = if close < 0 then n + close else close in
  let inner = if stop > open_ + 1 then Jstr.slice ~start:(open_ + 1) ~stop body else Jstr.empty in
  let re = Js.re ~flags:"g" {|\/([^\s/\[\]]+)|} in
  let out = ref [] in
  let rec loop () = match Js.exec re inner with
    | Some m -> out := Jstr.to_string (Option.get (Js.group m 1)) :: !out; loop () | None -> () in
  loop ();
  Array.of_list (List.rev !out)

let path_from_commands commands =
  let p = Canvas.path () in
  Array.iter (function
      | Type1.M (x, y) -> Canvas.path_move_to p x y
      | L (x, y) -> Canvas.path_line_to p x y
      | C (x1, y1, x2, y2, x, y) -> Canvas.path_bezier_curve_to p x1 y1 x2 y2 x y
      | Q (x1, y1, x, y) -> Canvas.path_quadratic_curve_to p x1 y1 x y
      | Z -> Canvas.path_close p)
    commands;
  p

(* The bounding box of the control points, [x0, y0, x1, y1], or None *)
let box_of_commands commands =
  let x0 = ref infinity and y0 = ref infinity and x1 = ref neg_infinity and y1 = ref neg_infinity in
  let point x y =
    x0 := Float.min !x0 x; x1 := Float.max !x1 x;
    y0 := Float.min !y0 y; y1 := Float.max !y1 y in
  Array.iter (function
      | Type1.M (x, y) | L (x, y) -> point x y
      | C (a, b, c, d, x, y) -> point a b; point c d; point x y
      | Q (a, b, x, y) -> point a b; point x y
      | Z -> ())
    commands;
  if !x0 <= !x1 then Some [| !x0; !y0; !x1; !y1 |] else None

(* The bounds of box [x0, y0, x1, y1] transformed by m *)
let transform_box (b : float array) (m : float array) =
  let xa = m.(0) *. b.(0) and xb = m.(0) *. b.(2) and ya = m.(1) *. b.(0) and yb = m.(1) *. b.(2) in
  let xc = m.(2) *. b.(1) and xd = m.(2) *. b.(3) and yc = m.(3) *. b.(1) and yd = m.(3) *. b.(3) in
  let min = Float.min and max = Float.max in
  [| min xa xb +. min xc xd +. m.(4); min ya yb +. min yc yd +. m.(5);
     max xa xb +. max xc xd +. m.(4); max ya yb +. max yc yd +. m.(5) |]

(* opentype.js *)
let opentype = ref None
let opentype_module () : Jv.t Fut.or_error =
  match !opentype with
  | Some m -> m
  | None ->
    let m = Fut.map (Result.map (fun m -> Jv.get m "default")) (Js.await_js (Js.import "vendor/opentype.module.js")) in
    opentype := Some m;
    m

let num_glyphs font = Jv.to_int (Jv.get font "numGlyphs")
let glyph_of font id = Jv.call (Jv.get font "glyphs") "get" [| Jv.of_int id |]
let units_per_em font = Jv.to_float (Jv.get font "unitsPerEm")

let open_type_commands glyph =
  let fl c k = Jv.to_float (Jv.get c k) in
  Jv.to_array (fun c ->
      match Jv.to_string (Jv.get c "type") with
      | "C" -> Type1.C (fl c "x1", fl c "y1", fl c "x2", fl c "y2", fl c "x", fl c "y")
      | "Q" -> Q (fl c "x1", fl c "y1", fl c "x", fl c "y")
      | "Z" -> Z
      | "M" -> M (fl c "x", fl c "y")
      | _ -> L (fl c "x", fl c "y"))
    (Jv.get (Jv.get glyph "path") "commands")

(* Native font names may be written as "[path/file.otf]", "file.otf" or
   "file" (extension omitted). *)
let native_file_names name =
  let file = Js.replace (Js.re ~flags:"g" {|^\[|\]$|}) ~by:"" (Jstr.v name)
             |> Js.replace (Js.re ~flags:"g" {|^"|"$|}) ~by:"" |> Jstr.to_string in
  let file = List.hd (List.rev (String.split_on_char '/' file)) in
  if Js.test (Js.re ~flags:"i" {|\.(otf|ttf)$|}) (Jstr.v file) then [file]
  else [file ^ ".otf"; file ^ ".ttf"; file]

type metrics = { width : int -> float -> float }

type outline = { path : Canvas.path; box : float array option }

type face = {
  units_per_em : float; size : float; extend : float; slant : float;
  color : string option;
  commands : int -> Type1.command array option;
  paths : (int, outline option) Hashtbl.t;
  boxes : (int, float array option) Hashtbl.t;
}

(* The characters and glyphs of a native font *)
type cmap = {
  cmap_units_per_em : float;
  glyph : int -> int;          (* of a code point, or 0 *)
  char : int -> int;           (* of a glyph id, or -1 *)
  advance : int -> float;      (* in font units *)
}

(* A file parsed once, by the parser of its kind *)
type 'a files = (string, 'a option Fut.t) Hashtbl.t

type t = {
  load_file : string -> bytes option Fut.t;
  tfms : Tfm.t files; type1s : Type1.t files; encodings : string array files;
  maps : (string, entry) Hashtbl.t files; open_type_files : Jv.t files;
  metrics_by_name : (string, metrics option) Hashtbl.t;  (* tfm name → metrics *)
  faces : (def, face option) Hashtbl.t;
  mutable font_map : (string, entry) Hashtbl.t Fut.t option;
  open_types : (string, Jv.t) Hashtbl.t;  (* native font name → OpenType font, once loaded *)
  cmaps : (string, cmap option) Hashtbl.t;
}

let create load_file =
  { load_file; tfms = Hashtbl.create 64; type1s = Hashtbl.create 64; encodings = Hashtbl.create 16;
    maps = Hashtbl.create 1; open_type_files = Hashtbl.create 16;
    metrics_by_name = Hashtbl.create 64; faces = Hashtbl.create 64; font_map = None;
    open_types = Hashtbl.create 16; cmaps = Hashtbl.create 16 }

let warn parts = Brr.Console.warn parts

(* The parse of a file: parse gives Error (a message, or the error of
   JavaScript) when it fails *)
let load ?(quiet = false) t (files : 'a files) name (parse : bytes -> ('a, Jv.t) result Fut.t) : 'a option Fut.t =
  match Hashtbl.find_opt files name with
  | Some f -> f
  | None ->
    let f = Fut.bind (t.load_file name) (function
        | None ->
          if not quiet then warn [Jstr.v ("renderer: missing font file " ^ name)];
          Fut.return None
        | Some bytes ->
          Fut.map (function
              | Ok v -> Some v
              | Error err -> warn [Jv.of_string ("renderer: cannot parse " ^ name ^ ":"); err]; None)
            (try parse bytes with Jv.Error e -> Fut.return (Error (Jv.repr e)))) in
    Hashtbl.replace files name f;
    f

let sync f bytes = Fut.return (match f bytes with
    | Ok v -> Ok v
    | Error msg -> Error (Jv.repr (Jv.Error.v (Jstr.v msg))))

let latin1 bytes = Jstr.to_string (Js.latin1 bytes)

let load_font_map t =
  match t.font_map with
  | Some m -> m
  | None ->
    let m = Fut.map (function Some m -> m | None -> Hashtbl.create 1)
        (load t t.maps "pdftex.map" (sync (fun b -> Ok (parse_font_map (latin1 b))))) in
    t.font_map <- Some m;
    m

(* The OpenType font of a native font name *)
let open_type t name =
  let parse bytes =
    Fut.map (function
        | Error e -> Error (Jv.repr e)
        | Ok ot ->
          let start = Brr.Tarray.byte_offset bytes in
          let buffer = Brr.Tarray.Buffer.slice ~start ~stop:(start + Brr.Tarray.byte_length bytes)
              (Brr.Tarray.buffer bytes) in
          try Ok (Jv.call ot "parse" [| Brr.Tarray.Buffer.to_jv buffer |]) with Jv.Error e -> Error (Jv.repr e))
      (opentype_module ()) in
  let rec try_files = function
    | [] -> warn [Jstr.v ("renderer: missing native font " ^ name)]; Fut.return None
    | file :: rest ->
      Fut.bind (load ~quiet:true t t.open_type_files file parse) (function
          | Some font -> Hashtbl.replace t.open_types name font; Fut.return (Some font)
          | None -> try_files rest) in
  try_files (native_file_names name)


let open_type_metrics t name =
  Fut.map (Option.map (fun font ->
      { width = (fun id scale ->
            if id < num_glyphs font then
              Jv.to_float (Jv.get (glyph_of font id) "advanceWidth") /. units_per_em font *. scale
            else 0.) }))
    (open_type t name)

(* Load what is needed to interpret pages: metrics of all TFM fonts (of
   LuaTeX's OpenType fonts, the advances of their glyphs). *)
let prepare_metrics t (defs : def list) =
  let todo = List.filter_map (function
      | Tfm d when not (Hashtbl.mem t.metrics_by_name d.name) -> Some d | _ -> None) defs in
  Fut.map ignore (Fut.of_list (List.map (fun (d : tfm_def) ->
      let m = if d.opentype then open_type_metrics t d.name
        else Fut.map (Option.map (fun (tfm : Tfm.t) -> { width = tfm.width }))
            (load t t.tfms (d.name ^ ".tfm") (sync Tfm.parse_tfm)) in
      Fut.map (fun m -> Hashtbl.replace t.metrics_by_name d.name m) m)
      todo))

let metrics t def = Option.join (Hashtbl.find_opt t.metrics_by_name (def_name def))

let type1_face t (d : tfm_def) =
  Fut.bind (load_font_map t) (fun map ->
      let entry = Hashtbl.find_opt map d.name in
      let file = match entry with Some { file = Some f; _ } -> f | _ -> d.name ^ ".pfb" in
      Fut.bind (load t t.type1s file (sync Type1.parse_type1)) (function
          | None -> Fut.return None
          | Some (font : Type1.t) ->
            let encoding = match entry with
              | Some { encoding = Some e; _ } -> load t t.encodings e (sync (fun b -> Ok (parse_enc (latin1 b))))
              | _ -> Fut.return None in
            Fut.map (fun encoding ->
                let names = Option.value encoding ~default:font.encoding in
                Some { units_per_em = font.units_per_em; size = float d.scale;
                       extend = (match entry with Some e -> e.extend | None -> 1.);
                       slant = (match entry with Some e -> e.slant | None -> 0.);
                       color = None;
                       commands = (fun code ->
                           font.outline (if code >= 0 && code < Array.length names then names.(code) else ".notdef"));
                       paths = Hashtbl.create 64; boxes = Hashtbl.create 64 })
              encoding))

(* An XDV native font, or a LuaTeX OpenType font (a TFM font definition,
   its size the scale) *)
let native_face t def =
  Fut.map (Option.map (fun font ->
      let size, extend, slant, rgba, index = match def with
        | Tfm d -> float d.scale, 1., 0., None, 0
        | Native d -> float d.size, float d.extend /. 65536., float d.slant /. 65536., d.rgba, d.index in
      if index <> 0 then warn [Jstr.v (Printf.sprintf "renderer: font collections are not supported (%s)" (def_name def))];
      { units_per_em = units_per_em font; size; extend; slant;
        color = Option.map (fun rgba ->
            let b k = Int32.to_int (Int32.logand (Int32.shift_right_logical rgba k) 255l) in
            Printf.sprintf "rgba(%d,%d,%d,%s)" (b 24) (b 16) (b 8) (Js.num_str (float (b 0) /. 255.)))
            rgba;
        commands = (fun id -> if id < num_glyphs font then Some (open_type_commands (glyph_of font id)) else None);
        paths = Hashtbl.create 64; boxes = Hashtbl.create 64 }))
    (open_type t (def_name def))

(* Load what is needed to draw the given fonts. *)
let prepare_faces t (defs : def list) =
  let todo = List.sort_uniq compare (List.filter (fun d -> not (Hashtbl.mem t.faces d)) defs) in
  Fut.map ignore (Fut.of_list (List.map (fun def ->
      let face = match def with
        | Tfm d when not d.opentype -> type1_face t d
        | _ -> native_face t def in
      Fut.map (fun face -> Hashtbl.replace t.faces def face) face)
      todo))

(* The characters and glyphs of a native font already loaded (by a page
   drawn), or None *)
let cmap t name =
  match Hashtbl.find_opt t.cmaps name with
  | Some c -> c
  | None ->
    match Hashtbl.find_opt t.open_types name with
    | None -> None
    | Some font ->
      let tables = Jv.get font "tables" in
      let cm = Jv.get tables "cmap" in
      let map = if Jv.is_none cm || Jv.is_none (Jv.get cm "glyphIndexMap") then Jv.obj [||] else Jv.get cm "glyphIndexMap" in
      let chars = Hashtbl.create 256 in
      Array.iter (fun e ->
          let c = Js.number (Jv.to_jstr (Jv.Jarray.get e 0)) and id = Jv.to_int (Jv.Jarray.get e 1) in
          match Hashtbl.find_opt chars id with
          | Some c' when not (c < c') -> ()
          | _ -> Hashtbl.replace chars id c)
        (Jv.to_array Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| map |]));
      let c = Some {
          cmap_units_per_em = units_per_em font;
          glyph = (fun c -> let v = Jv.get map (string_of_int c) in if Jv.is_none v then 0 else Jv.to_int v);
          char = (fun id -> match Hashtbl.find_opt chars id with Some c -> int_of_float c | None -> -1);
          advance = (fun id ->
              if id < num_glyphs font then
                let a = Jv.get (glyph_of font id) "advanceWidth" in if Jv.is_none a then 0. else Jv.to_float a
              else 0.) } in
      Hashtbl.replace t.cmaps name c;
      c

(* A glyph: its path in glyph units (y up), the bounds (None: empty), the
   matrix [a, b, c, d] to DVI units (y down), and the color *)
type glyph = { gpath : Canvas.path; gbox : float array option; matrix : float array; gcolor : string option }

let glyph t def glyph =
  match Hashtbl.find_opt t.faces def with
  | None | Some None -> None
  | Some (Some face) ->
    let outline = match Hashtbl.find_opt face.paths glyph with
      | Some o -> o
      | None ->
        let o = Option.map (fun commands -> { path = path_from_commands commands; box = box_of_commands commands })
            (face.commands glyph) in
        Hashtbl.replace face.paths glyph o;
        o in
    Option.map (fun o ->
        let s = face.size /. face.units_per_em in
        { gpath = o.path; gbox = o.box; matrix = [| s *. face.extend; 0.; s *. face.slant; -. s |]; gcolor = face.color })
      outline

(* The bounds of a glyph in DVI units (y down) [x0, y0, x1, y1]: None when
   its face is not loaded, Some None when it draws nothing *)
let glyph_box t def g =
  match Hashtbl.find_opt t.faces def with
  | None -> None
  | Some None -> Some None
  | Some (Some face) ->
    match Hashtbl.find_opt face.boxes g with
    | Some b -> Some b
    | None ->
      let box = match glyph t def g with
        | Some { gbox = Some b; matrix; _ } -> Some (transform_box b (Array.append matrix [| 0.; 0. |]))
        | _ -> None in
      Hashtbl.replace face.boxes g box;
      Some box

(* For the tests: definitions from JavaScript's (xdv.js), results as plain
   objects *)
let def_of_js v =
  let i k = Jv.to_int (Jv.get v k) and s k = Jv.to_string (Jv.get v k) in
  if Jv.to_string (Jv.get v "kind") = "tfm" then
    Tfm { id = i "id"; checksum = Int32.of_float (Jv.to_float (Jv.get v "checksum")); scale = i "scale";
          design_size = i "designSize"; name = s "name"; opentype = Jv.to_bool (Jv.get v "opentype") }
  else
    Native { id = i "id"; size = i "size"; flags = i "flags"; name = s "name"; index = i "index";
             rgba = (let r = Jv.get v "rgba" in if Jv.is_null r then None else Some (Int32.of_float (Jv.to_float r)));
             extend = i "extend"; slant = i "slant"; embolden = i "embolden" }

let testing =
  let floats = Jv.of_array Jv.of_float in
  Jv.obj [| "FontManager", Jv.callback ~arity:1 (fun load_file ->
      let t = create (fun name ->
          Fut.map (function Ok v when Js.truthy v -> Some (Brr.Tarray.of_jv v) | _ -> None)
            (Js.await_js (Jv.apply load_file [| Jv.of_string name |]))) in
      let defs v = List.map def_of_js (Jv.to_list Fun.id v) in
      let promise fut = Fut.to_promise' ~ok:(fun () -> Jv.undefined) ~error:Fun.id (Fut.map (fun x -> Ok x) fut) in
      Jv.obj [|
        "prepareMetrics", Jv.callback ~arity:1 (fun d -> promise (prepare_metrics t (defs d)));
        "prepareFaces", Jv.callback ~arity:1 (fun d -> promise (prepare_faces t (defs d)));
        "width", Jv.callback ~arity:3 (fun d code scale ->
            match metrics t (def_of_js d) with
            | Some m -> Jv.of_float (m.width (Jv.to_int code) (Jv.to_float scale)) | None -> Jv.null);
        "glyph", Jv.callback ~arity:2 (fun d g ->
            match glyph t (def_of_js d) (Jv.to_int g) with
            | None -> Jv.null
            | Some g -> Jv.obj [| "path", g.gpath; "box", Js.nullable floats g.gbox; "matrix", floats g.matrix;
                                  "color", Js.nullable Jv.of_string g.gcolor |]);
        "glyphBox", Jv.callback ~arity:2 (fun d g ->
            match glyph_box t (def_of_js d) (Jv.to_int g) with
            | None -> Jv.undefined | Some None -> Jv.null | Some (Some b) -> floats b);
        "cmap", Jv.callback ~arity:2 (fun name probe ->
            match cmap t (Jv.to_string name) with
            | None -> Jv.null
            | Some c -> Jv.of_list (fun x ->
                let x = Jv.to_int x in
                Jv.of_list Jv.of_float [float (c.glyph x); float (c.char x); c.advance x; c.cmap_units_per_em])
                (Jv.to_list Fun.id probe));
      |]) |]
