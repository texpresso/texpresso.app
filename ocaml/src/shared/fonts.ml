(* (A port of renderer/fonts.js.) *)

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

(* Definitions in the order of the polymorphic compare: by constructor,
   then fields *)
let compare_def a b = match a, b with
  | Tfm a, Tfm b ->
    let c = Int.compare a.id b.id in if c <> 0 then c else
    let c = Int32.compare a.checksum b.checksum in if c <> 0 then c else
    let c = Int.compare a.scale b.scale in if c <> 0 then c else
    let c = Int.compare a.design_size b.design_size in if c <> 0 then c else
    let c = String.compare a.name b.name in if c <> 0 then c else
    Bool.compare a.opentype b.opentype
  | Native a, Native b ->
    let c = Int.compare a.id b.id in if c <> 0 then c else
    let c = Int.compare a.size b.size in if c <> 0 then c else
    let c = Int.compare a.flags b.flags in if c <> 0 then c else
    let c = String.compare a.name b.name in if c <> 0 then c else
    let c = Int.compare a.index b.index in if c <> 0 then c else
    let c = Option.compare Int32.compare a.rgba b.rgba in if c <> 0 then c else
    let c = Int.compare a.extend b.extend in if c <> 0 then c else
    let c = Int.compare a.slant b.slant in if c <> 0 then c else
    Int.compare a.embolden b.embolden
  | Tfm _, Native _ -> -1
  | Native _, Tfm _ -> 1

(* Tables of fonts and of glyphs, hashed cheaply (a font is looked up for
   each glyph drawn): definitions by their id and size, equal when equal *)
let equal_def a b =
  a == b ||
  match a, b with
  | Tfm a, Tfm b ->
    a.id = b.id && Int32.equal a.checksum b.checksum && a.scale = b.scale && a.design_size = b.design_size
    && String.equal a.name b.name && Bool.equal a.opentype b.opentype
  | Native a, Native b ->
    a.id = b.id && a.size = b.size && a.flags = b.flags && String.equal a.name b.name && a.index = b.index
    && Option.equal Int32.equal a.rgba b.rgba && a.extend = b.extend && a.slant = b.slant && a.embolden = b.embolden
  | _ -> false

module Defs = Hashtbl.Make (struct
    type t = def
    let equal = equal_def
    let hash = function Tfm d -> d.id * 65599 + d.scale | Native d -> d.id * 65599 + d.size
  end)

(* pdftex.map: tfm name → { file, encoding, slant, extend } *)
type entry = { file : string option; encoding : string option; slant : float; extend : float }

let parse_font_map text =
  let map = Js.Strings.create 1024 in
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
          if not (Js.Strings.mem map name) then Js.Strings.replace map name entry
      end)
    (String.split_on_char '\n' text);
  map

(* Encoding vector of a .enc file: /Name [ /glyph ... ] def *)
let parse_enc text =
  let body = Js.replace (Js.re ~flags:"gm" "%.*$") ~by:"" (Jstr.v text) in
  let open_ = Option.value (Jstr.find_sub ~sub:(Jstr.v "[") body) ~default:(-1) in
  let close = Option.value (Jstr.find_sub ~start:(Int.max 0 open_) ~sub:(Jstr.v "]") body) ~default:(-1) in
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

(* The bounds of box [x0, y0, x1, y1] transformed by [| m.(0); m.(1);
   m.(2); m.(3); e; f |] *)
let transform_box (b : float array) (m : float array) e f =
  let xa = m.(0) *. b.(0) and xb = m.(0) *. b.(2) and ya = m.(1) *. b.(0) and yb = m.(1) *. b.(2) in
  let xc = m.(2) *. b.(1) and xd = m.(2) *. b.(3) and yc = m.(3) *. b.(1) and yd = m.(3) *. b.(3) in
  let min = Float.min and max = Float.max in
  [| min xa xb +. min xc xd +. e; min ya yb +. min yc yd +. f;
     max xa xb +. max xc xd +. e; max ya yb +. max yc yd +. f |]

(* opentype.js *)
let num_glyphs = Opentype.num_glyphs
let glyph_of = Opentype.glyph
let units_per_em = Opentype.units_per_em

let open_type_commands glyph =
  Array.map (function
      | Opentype.Curve (x1, y1, x2, y2, x, y) -> Type1.C (x1, y1, x2, y2, x, y)
      | Quad (x1, y1, x, y) -> Q (x1, y1, x, y)
      | Close -> Z
      | Move (x, y) -> M (x, y)
      | Line (x, y) -> L (x, y))
    (Opentype.commands glyph)

(* Native font names may be written as "[path/file.otf]", "file.otf" or
   "file" (extension omitted). *)
let native_file_names name =
  let file = Js.replace (Js.re ~flags:"g" {|^\[|\]$|}) ~by:"" (Jstr.v name)
             |> Js.replace (Js.re ~flags:"g" {|^"|"$|}) ~by:"" |> Jstr.to_string in
  let file = List.hd (List.rev (String.split_on_char '/' file)) in
  if Js.test (Js.re ~flags:"i" {|\.(otf|ttf)$|}) (Jstr.v file) then [file]
  else [file ^ ".otf"; file ^ ".ttf"; file]

type metrics = { width : int -> float -> float; glue : float -> float * float * float * float; kern : int -> int -> float -> float }

type glyph = { gpath : Canvas.path; gbox : float array option; matrix : float array; gcolor : string option }

type face = {
  units_per_em : float; size : float; extend : float; slant : float;
  color : string option;
  commands : int -> Type1.command array option;
  glyphs : glyph option Js.Ints.t;  (* (made once: drawn for each glyph) *)
  boxes : float array option Js.Ints.t;
}

(* The characters and glyphs of a native font *)
type cmap = {
  cmap_units_per_em : float;
  glyph : int -> int;          (* of a code point, or 0 *)
  char : int -> int;           (* of a glyph id, or -1 *)
  advance : int -> float;      (* in font units *)
  kern : int -> int -> float;  (* of a pair of glyphs, in font units *)
}

(* A file parsed once, by the parser of its kind *)
type 'a files = 'a option Fut.t Js.Strings.t

(* What setting text needs of a font, in DVI units (see fonts.mli) *)
type text_font = {
  code : int -> int;
  char : int -> int;
  advance : int -> float;
  space : float;
  glue : float * float * float * float;
  kern : int -> int -> float;
}

type t = {
  load_file : string -> bytes option Fut.t;
  tfms : Tfm.t files; type1s : Type1.t files; encodings : string array files;
  maps : entry Js.Strings.t files; open_type_files : Opentype.font files;
  metrics_by_name : metrics option Js.Strings.t;  (* tfm name → metrics *)
  faces : face option Defs.t;
  mutable last_face : (def * face option option) option; (* the face looked up last, found *)
  mutable font_map : entry Js.Strings.t Fut.t option;
  open_types : Opentype.font Js.Strings.t;  (* native font name → OpenType font, once loaded *)
  cmaps : cmap option Js.Strings.t;
  text_fonts : text_font Defs.t;  (* (those known: not those not loaded yet) *)
  vf_files : Vf.t files;
  vfs : Vf.t option Js.Strings.t;  (* tfm name → its virtual font, once looked for *)
  prepared : unit Fut.t Js.Strings.t;  (* tfm name → its metrics and virtual font loaded *)
}

let create load_file =
  { load_file; tfms = Js.Strings.create 64; type1s = Js.Strings.create 64; encodings = Js.Strings.create 16;
    maps = Js.Strings.create 1; open_type_files = Js.Strings.create 16;
    metrics_by_name = Js.Strings.create 64; faces = Defs.create 64; last_face = None; font_map = None;
    open_types = Js.Strings.create 16; cmaps = Js.Strings.create 16; text_fonts = Defs.create 16;
    vf_files = Js.Strings.create 16; vfs = Js.Strings.create 64; prepared = Js.Strings.create 64 }

let warn parts = Brr.Console.warn parts

(* The parse of a file: parse gives Error (an error of JavaScript, or made
   of a message) when it fails *)
let load ?(quiet = false) t (files : 'a files) name (parse : bytes -> 'a Fut.or_error) : 'a option Fut.t =
  match Js.Strings.find_opt files name with
  | Some f -> f
  | None ->
    let f = Fut.bind (t.load_file name) (function
        | None ->
          if not quiet then warn [Jstr.v ("renderer: missing font file " ^ name)];
          Fut.return None
        | Some bytes ->
          Fut.map (function
              | Ok v -> Some v
              | Error err -> warn [Jstr.v ("renderer: cannot parse " ^ name ^ ":"); err]; None)
            (match Js_error.catch (fun () -> parse bytes) with Ok f -> f | Error e -> Fut.return (Error e))) in
    Js.Strings.replace files name f;
    f

let sync f bytes = Fut.return (match f bytes with
    | Ok v -> Ok v
    | Error msg -> Error (Js_error.v (Jstr.v msg)))

let latin1 bytes = Jstr.to_string (Js.latin1 bytes)

let load_font_map t =
  match t.font_map with
  | Some m -> m
  | None ->
    let m = Fut.map (function Some m -> m | None -> Js.Strings.create 1)
        (load t t.maps "pdftex.map" (sync (fun b -> Ok (parse_font_map (latin1 b))))) in
    t.font_map <- Some m;
    m

(* The OpenType font of a native font name *)
let open_type t name =
  let parse bytes =
    let start = Brr.Tarray.byte_offset bytes in
    let buffer = Brr.Tarray.Buffer.slice ~start ~stop:(start + Brr.Tarray.byte_length bytes)
        (Brr.Tarray.buffer bytes) in
    Opentype.parse buffer in
  let rec try_files = function
    | [] -> warn [Jstr.v ("renderer: missing native font " ^ name)]; Fut.return None
    | file :: rest ->
      Fut.bind (load ~quiet:true t t.open_type_files file parse) (function
          | Some font -> Js.Strings.replace t.open_types name font; Fut.return (Some font)
          | None -> try_files rest) in
  try_files (native_file_names name)


let open_type_metrics t name =
  Fut.map (Option.map (fun font ->
      { width = (fun id scale ->
            if id < num_glyphs font then
              Opentype.advance_width (glyph_of font id) /. units_per_em font *. scale
            else 0.);
        glue = (fun _ -> 0., 0., 0., 0.); kern = (fun _ _ _ -> 0.) }))
    (open_type t name)

(* Load what is needed to interpret pages: metrics of all TFM fonts (of
   LuaTeX's OpenType fonts, the advances of their glyphs). *)
let prepare_metrics t (defs : def list) =
  (* A TFM font: its metrics, and its virtual font if it has one (quietly:
     most have none), with the fonts this one uses *)
  let rec prepare ~opentype name =
    match Js.Strings.find_opt t.prepared name with
    | Some f -> f
    | None ->
      let m = if opentype then open_type_metrics t name
        else Fut.map (Option.map (fun (tfm : Tfm.t) -> { width = tfm.width; glue = tfm.glue; kern = tfm.kern }))
            (load t t.tfms (name ^ ".tfm") (sync Tfm.parse_tfm)) in
      let v = if opentype then Fut.return None else load ~quiet:true t t.vf_files (name ^ ".vf") (sync Vf.parse_vf) in
      let f = Fut.bind (Fut.pair m v) (fun (m, v) ->
          Js.Strings.replace t.metrics_by_name name m;
          Js.Strings.replace t.vfs name v;
          match v with
          | None -> Fut.return ()
          | Some vf ->
            Fut.map ignore (Fut.of_list (List.filter_map (fun (l : Vf.local_font) ->
                if String.equal l.name name then None else Some (prepare ~opentype:false l.name))
                (Array.to_list vf.fonts)))) in
      Js.Strings.replace t.prepared name f;
      f in
  Fut.map ignore (Fut.of_list (List.filter_map (function
      | Tfm d -> Some (prepare ~opentype:d.opentype d.name) | Native _ -> None) defs))

let vf t name = Option.join (Js.Strings.find_opt t.vfs name)

let metrics t def = Option.join (Js.Strings.find_opt t.metrics_by_name (def_name def))

let type1_face t (d : tfm_def) =
  Fut.bind (load_font_map t) (fun map ->
      let entry = Js.Strings.find_opt map d.name in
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
                       glyphs = Js.Ints.create 64; boxes = Js.Ints.create 64 })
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
        glyphs = Js.Ints.create 64; boxes = Js.Ints.create 64 }))
    (open_type t (def_name def))

(* Load what is needed to draw the given fonts. *)
let prepare_faces t (defs : def list) =
  let todo = List.sort_uniq compare_def (List.filter (fun d -> not (Defs.mem t.faces d)) defs) in
  Fut.map ignore (Fut.of_list (List.map (fun def ->
      let face = match def with
        | Tfm d when not d.opentype -> type1_face t d
        | _ -> native_face t def in
      Fut.map (fun face -> Defs.replace t.faces def face) face)
      todo))

(* The characters and glyphs of a native font already loaded (by a page
   drawn), or None *)
let cmap t name =
  match Js.Strings.find_opt t.cmaps name with
  | Some c -> c
  | None ->
    match Js.Strings.find_opt t.open_types name with
    | None -> None
    | Some font ->
      let map = Opentype.cmap font in
      let chars = Js.Ints.create 256 in
      Array.iter (fun (key, id) ->
          let c = Js.number key in
          match Js.Ints.find_opt chars id with
          | Some c' when not (c < c') -> ()
          | _ -> Js.Ints.replace chars id c)
        (Opentype.cmap_entries map);
      let c = Some {
          cmap_units_per_em = units_per_em font;
          glyph = Opentype.cmap_glyph map;
          char = (fun id -> match Js.Ints.find_opt chars id with Some c -> int_of_float c | None -> -1);
          advance = (fun id ->
              if id < num_glyphs font then
                let g = glyph_of font id in if Opentype.has_advance_width g then Opentype.advance_width g else 0.
              else 0.);
          kern = (fun l r -> if l > 0 && r > 0 then Opentype.kerning font l r else 0.) } in
      Js.Strings.replace t.cmaps name c;
      c

(* A glyph: its path in glyph units (y up), the bounds (None: empty), the
   matrix [a, b, c, d] to DVI units (y down), and the color *)
let face t def =
  match t.last_face with
  | Some (d, found) when d == def -> found
  | _ ->
    let found = Defs.find_opt t.faces def in
    if Option.is_some found then t.last_face <- Some (def, found);
    found

let glyph t def glyph =
  match face t def with
  | None | Some None -> None
  | Some (Some face) ->
    match Js.Ints.find face.glyphs glyph with
    | g -> g
    | exception Not_found ->
      let g = Option.map (fun commands ->
          let s = face.size /. face.units_per_em in
          { gpath = path_from_commands commands; gbox = box_of_commands commands;
            matrix = [| s *. face.extend; 0.; s *. face.slant; -. s |]; gcolor = face.color })
          (face.commands glyph) in
      Js.Ints.replace face.glyphs glyph g;
      g

(* The bounds of a glyph in DVI units (y down) [x0, y0, x1, y1]: None when
   its face is not loaded, Some None when it draws nothing *)
let glyph_box t def g =
  match face t def with
  | None -> None
  | Some None -> Some None
  | Some (Some face) ->
    match Js.Ints.find_opt face.boxes g with
    | Some b -> Some b
    | None ->
      let box = match glyph t def g with
        | Some { gbox = Some b; matrix; _ } -> Some (transform_box b matrix 0. 0.)
        | _ -> None in
      Js.Ints.replace face.boxes g box;
      Some box

let text_font t (def : def) =
  match Defs.find_opt t.text_fonts def with
  | Some f -> Some f
  | None ->
    let info = match def with
      | Tfm d when not d.opentype ->
        (match metrics t def with
         | None -> None
         | Some m ->
           let scale = float d.scale in
           let width ch = if ch < 256 then m.width ch scale else 0. in
           let (space, _, _, _) as glue = m.glue scale in
           let glue, space = if space > 0. then glue, space else (0.3 *. scale, 0., 0., 0.), 0.3 *. scale in
           Some { code = (fun ch -> if ch >= 32 && ch < 127 && width ch > 0. then ch else 0); char = Fun.id;
                  advance = width; space; glue; kern = (fun l r -> m.kern l r scale) })
      | _ ->
        match cmap t (def_name def) with
        | None -> None
        | Some cmap ->
          let units = cmap.cmap_units_per_em in
          let extend, size = match def with
            | Tfm d -> 65536., float d.scale
            | Native n -> float n.extend, float n.size in
          let size = size *. extend /. 65536. /. units in
          let advance id = cmap.advance id *. size in
          let space = let s = advance (cmap.glyph 32) in if s <> 0. && not (Float.is_nan s) then s else 0.25 *. size *. units in
          (* (XeTeX's: half the space, a third, a third) *)
          Some { code = cmap.glyph; char = cmap.char; advance; space; glue = space, space /. 2., space /. 3., space /. 3.;
                 kern = (fun l r -> cmap.kern l r *. size) } in
    Option.iter (Defs.replace t.text_fonts def) info;
    info
