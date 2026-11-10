(* Graphic state and interpretation of PDF code (pdf:code, pdf:literal...,
   form XObjects, patterns), producing display list items. Port of
   dvi_gstate.c, dvi_pdfcode.c, dvi_paint.c and dvi_xobject.c of texpresso.

   Matrices are [|a; b; c; d; e; f|]: (x, y) → (a x + c y + e, b x + d y + f);
   compose m1 m2 applies m1 first (fz_concat). The ctm of the graphic state
   maps user space (bp, y up) to the page (bp, y down, origin at the
   top-left).

   (A port of renderer/pdfcode.js.) *)

open Pdfobj

type matrix = float array
type cmd = Type1.command
type rgb = float array

let identity = [| 1.; 0.; 0.; 1.; 0.; 0. |]

let compose (m1 : matrix) (m2 : matrix) =
  let a1 = m1.(0) and b1 = m1.(1) and c1 = m1.(2) and d1 = m1.(3) and e1 = m1.(4) and f1 = m1.(5) in
  let a2 = m2.(0) and b2 = m2.(1) and c2 = m2.(2) and d2 = m2.(3) and e2 = m2.(4) and f2 = m2.(5) in
  [| a2 *. a1 +. c2 *. b1; b2 *. a1 +. d2 *. b1;
     a2 *. c1 +. c2 *. d1; b2 *. c1 +. d2 *. d1;
     a2 *. e1 +. c2 *. f1 +. e2; b2 *. e1 +. d2 *. f1 +. f2 |]

let invert (m : matrix) =
  let a = m.(0) and b = m.(1) and c = m.(2) and d = m.(3) and e = m.(4) and f = m.(5) in
  let det = a *. d -. b *. c in
  if det = 0. || Float.is_nan det then None
  else Some [| d /. det; -. b /. det; -. c /. det; a /. det; (c *. f -. d *. e) /. det; (b *. e -. a *. f) /. det |]

let translate x y = [| 1.; 0.; 0.; 1.; x; y |]
let scale sx sy = [| sx; 0.; 0.; sy; 0.; 0. |]
let rotate deg =
  let t = deg *. Float.pi /. 180. in
  let cos = Float.cos t and sin = Float.sin t in
  [| cos; sin; -. sin; cos; 0.; 0. |] (* counterclockwise, y up *)
let pre_translate m x y = compose (translate x y) m

let warned = Hashtbl.create 16
let warn_once message =
  if not (Hashtbl.mem warned message) then begin
    Hashtbl.replace warned message ();
    Brr.Console.warn [Jstr.v ("renderer: " ^ message)]
  end

let device_rgb = Shading.device_space 3. and device_gray = Shading.device_space 1.
and device_cmyk = Shading.device_space 4.
(* (as JavaScript's DEVICE_*: their components given whole) *)
let device_rgb = { device_rgb with to_rgb = Color.components_to_rgb }
let device_gray = { device_gray with to_rgb = Color.components_to_rgb }
let device_cmyk = { device_cmyk with to_rgb = Color.components_to_rgb }

type gs = {
  mutable ctm : matrix;
  mutable line_width : float; mutable line_cap : float; mutable line_join : float;
  mutable miter_limit : float; mutable dash : float array; mutable dash_phase : float;
  mutable fill : rgb; mutable stroke : rgb;
  mutable fill_cs : Shading.cs; mutable stroke_cs : Shading.cs;
  mutable fill_pattern : dict option; mutable stroke_pattern : dict option;
  mutable fill_alpha : float; mutable stroke_alpha : float; mutable blend : string;
  mutable clip_depth : int; mutable color_locked : bool;
}

let new_graphic_state ctm = {
  ctm; line_width = 1.; line_cap = 0.; line_join = 0.; miter_limit = 10.; dash = [||]; dash_phase = 0.;
  fill = [| 0.; 0.; 0. |]; stroke = [| 0.; 0.; 0. |]; fill_cs = device_gray; stroke_cs = device_gray;
  fill_pattern = None; stroke_pattern = None; fill_alpha = 1.; stroke_alpha = 1.; blend = "source-over";
  clip_depth = 0; color_locked = false }

let copy_gs gs = { gs with ctm = gs.ctm }

(* Set the colors from the color stacks *)
let set_stack_color gs (color : Color.color option) =
  if not gs.color_locked then begin
    (match color with
     | Some c -> gs.fill <- c.fill; gs.stroke <- c.stroke
     | None -> gs.fill <- [| 0.; 0.; 0. |]; gs.stroke <- [| 0.; 0.; 0. |]);
    gs.fill_cs <- device_rgb; gs.stroke_cs <- device_rgb;
    gs.fill_pattern <- None; gs.stroke_pattern <- None
  end

type point = { h : float; v : float }

(* The interpretation state of a content (page, form or pattern cell):
   - gs, gs_stack: graphic state and its stack (q/Q, pdf:btrans/etrans...);
   - base: the default coordinate space, for patterns;
   - resources: the resource dictionary of the content (Null for pages);
   DVI contents have the registers, the font and the origin (see xdv.ml). *)
type state = {
  mutable gs : gs; mutable gs_stack : gs list; base : matrix; resources : value;
  mutable h : float; mutable v : float; mutable w : float; mutable x : float; mutable y : float; mutable z : float;
  mutable font : Fonts.def option;
  mutable origin : point;
  mutable origin_stack : point list;
  mutable reg_stack : (float * float * float * float * float * float) list;
}

let new_state ctm base resources =
  { gs = new_graphic_state ctm; gs_stack = []; base; resources;
    h = 0.; v = 0.; w = 0.; x = 0.; y = 0.; z = 0.; font = None;
    origin = { h = 0.; v = 0. }; origin_stack = []; reg_stack = [] }

(* A state for a sub-content (form XObject or pattern cell) *)
let enter_substate st ctm resources =
  let sub = new_state ctm ctm (match resources with Null -> st.resources | r -> r) in
  sub.gs <- { st.gs with ctm };
  sub

(* Items of the display list (paths in the coordinates their ctm maps).
   paint: a CSS color, and a pattern: tiling (items in pattern space) or
   shading. *)
type paint = { color : string; pattern : pattern option }
and pattern =
  | Tiling of { items : item Dynarray.t; bbox : float array; xstep : float; ystep : float; ptm : matrix }
  | Shading_pattern of { shading : value; ptm : matrix }
and item =
  | Fill of { path : cmd array; even_odd : bool; ctm : matrix; paint : paint; alpha : float; blend : string }
  | Stroke of { path : cmd array; ctm : matrix; paint : paint; alpha : float; blend : string;
                width : float; cap : float; join : float; miter : float; dash : float array; phase : float }
  | Glyph of { font : Fonts.def; glyph : int; ctm : matrix; color : rgb; alpha : float; blend : string }
  | Image of { ctm : matrix; file : string; xf : xform; alpha : float }
  | Shade of { shading : value; ctm : matrix; alpha : float; blend : string }
  | Clip of { path : cmd array; even_odd : bool; ctm : matrix }  (* pushes a clip *)
  | Group of { alpha : float; blend : string }                   (* pushes a transparency group *)
  | Mask of { items : item Dynarray.t; luminosity : bool; backdrop : rgb }  (* pushes a soft mask *)
  | Pop                                                          (* pops the last clip, group or mask *)

(* The context of interpretation, shared by a page and its sub-contents:
   - out: the display list being produced, None when nothing is drawn (the
     content of a form being recorded);
   - path, path_clip: the current path, and pending clipping (W / W* );
   - replay_depth: nesting of forms and patterns;
   - replay_dvi st form: interpret a form recorded from DVI. *)
type context = {
  store : store;
  mutable out : item Dynarray.t option;
  mutable path : cmd Dynarray.t;
  mutable path_clip : int;
  mutable replay_depth : int;
  mutable replay_dvi : state -> dvi -> unit;
  mutable patterns : (dict * (string, item Dynarray.t) Hashtbl.t) list;  (* pattern → color → cell *)
}

let new_context store replay_dvi =
  { store; out = Some (Dynarray.create ()); path = Dynarray.create (); path_clip = 0; replay_depth = 0;
    replay_dvi; patterns = [] }

let emit dc item = match dc.out with Some out -> Dynarray.add_last out item | None -> ()

let gs_push st =
  if List.length st.gs_stack >= 256 then (warn_once "graphic state stack overflow"; false)
  else (st.gs_stack <- copy_gs st.gs :: st.gs_stack; true)

let pop_clips dc from to_ = for _ = to_ to from - 1 do emit dc Pop done

let gs_pop dc st =
  match st.gs_stack with
  | [] -> warn_once "graphic state stack underflow"; false
  | gs :: rest ->
    let depth = st.gs.clip_depth in
    st.gs <- gs; st.gs_stack <- rest;
    pop_clips dc depth st.gs.clip_depth;
    true

let lookup_resource dc st category name =
  let store = dc.store in
  let local = if truthy st.resources then get_entry store (get_entry store st.resources category) name else Null in
  match local with
  | Null -> get_entry store (get_entry store (Dict store.page_resources) category) name
  | v -> v

let rect_path x0 y0 x1 y1 : cmd array = [| M (x0, y0); L (x1, y0); L (x1, y1); L (x0, y1); Z |]

(* Clip to a rectangle (not counted in the clip depth of the state) *)
let clip_rect dc (r : float array) ctm =
  let at i = if i < Array.length r then r.(i) else nan in
  emit dc (Clip { path = rect_path (at 0) (at 1) (at 2) (at 3); even_odd = false; ctm })

(* numbers(v, d): an array of numbers *)
let numbers v d =
  match v with
  | Array a when Dynarray.for_all (function Num _ -> true | _ -> false) a ->
    Some (Array.map (function Num f -> f | _ -> nan) (Dynarray.to_array a))
  | _ -> d

exception Error of string

(* Run f with dc.out set to items, the path saved; returns items *)
let with_output dc items f =
  let out = dc.out and path = dc.path and path_clip = dc.path_clip in
  dc.out <- items;
  dc.path <- Dynarray.create ();
  dc.path_clip <- 0;
  dc.replay_depth <- dc.replay_depth + 1;
  Fun.protect f ~finally:(fun () ->
      dc.out <- out; dc.path <- path; dc.path_clip <- path_clip;
      dc.replay_depth <- dc.replay_depth - 1);
  items

let rec paint_of dc st pattern color =
  let css = Color.css_color color in
  match pattern with
  | None -> Some { color = css; pattern = None }
  | Some pattern ->
    Option.map (fun p -> { color = css; pattern = Some p }) (load_pattern dc st pattern color)

(* The pattern of a fill or stroke: tiling cells are interpreted once per
   pattern and color. *)
and load_pattern dc st pat color =
  let store = dc.store in
  let get key = get_entry store (Dict pat) key in
  let ptm = compose (Option.value (numbers (get "Matrix") None) ~default:identity) st.base in
  if get "PatternType" = Num 2. then Some (Shading_pattern { shading = get "Shading"; ptm })
  else begin
    let bbox = numbers (get "BBox") None in
    let step k = Float.abs (match get k with Null -> 0. | v -> to_number v) in
    let xstep = step "XStep" and ystep = step "YStep" in
    let zero f = f = 0. || Float.is_nan f in
    match bbox with
    | Some bbox when not (zero xstep || zero ystep || dc.replay_depth >= 16) ->
      let uncolored = get "PaintType" = Num 2. in
      let key = if uncolored then String.concat "," (Array.to_list (Array.map Js.num_str color)) else "" in
      let cells = match List.assq_opt pat dc.patterns with
        | Some c -> c
        | None -> let c = Hashtbl.create 2 in dc.patterns <- (pat, c) :: dc.patterns; c in
      if not (Hashtbl.mem cells key) then begin
        let sub = new_state identity identity (match get "Resources" with Null -> st.resources | r -> r) in
        sub.gs.clip_depth <- 0;
        if uncolored then begin
          (* Uncolored pattern: the color is given when the pattern is selected *)
          sub.gs.fill <- color; sub.gs.stroke <- color;
          sub.gs.fill_cs <- device_rgb; sub.gs.stroke_cs <- device_rgb;
          sub.gs.color_locked <- true
        end;
        let items = Dynarray.create () in
        ignore (with_output dc (Some items) (fun () -> run_pdf_code dc sub (Option.value pat.stream ~default:"")));
        Hashtbl.replace cells key items
      end;
      Some (Tiling { items = Hashtbl.find cells key; bbox; xstep; ystep; ptm })
    | _ -> None
  end

and paint_fill = 1 and paint_stroke = 2 and paint_even_odd = 4 and paint_close = 8

(* Finish the current path: paint it, then apply pending clipping *)
and paint dc st op =
  let gs = st.gs in
  if op land paint_close <> 0 then Dynarray.add_last dc.path Type1.Z;
  let path = Dynarray.to_array dc.path in
  if dc.out <> None && Array.length path > 0 then begin
    if op land paint_fill <> 0 then
      (match paint_of dc st gs.fill_pattern gs.fill with
       | Some paint -> emit dc (Fill { path; even_odd = op land paint_even_odd <> 0; ctm = gs.ctm; paint;
                                       alpha = gs.fill_alpha; blend = gs.blend })
       | None -> ());
    if op land paint_stroke <> 0 then
      (match paint_of dc st gs.stroke_pattern gs.stroke with
       | Some paint -> emit dc (Stroke { path; ctm = gs.ctm; paint; alpha = gs.stroke_alpha; blend = gs.blend;
                                         width = gs.line_width; cap = gs.line_cap; join = gs.line_join;
                                         miter = gs.miter_limit; dash = gs.dash; phase = gs.dash_phase })
       | None -> ());
    if dc.path_clip <> 0 then begin
      emit dc (Clip { path; even_odd = dc.path_clip = 2; ctm = gs.ctm });
      gs.clip_depth <- gs.clip_depth + 1
    end
  end;
  dc.path <- Dynarray.create ();
  dc.path_clip <- 0

and blend_modes = [
  "Normal", "source-over"; "Compatible", "source-over"; "Multiply", "multiply"; "Screen", "screen";
  "Overlay", "overlay"; "Darken", "darken"; "Lighten", "lighten"; "ColorDodge", "color-dodge";
  "ColorBurn", "color-burn"; "HardLight", "hard-light"; "SoftLight", "soft-light";
  "Difference", "difference"; "Exclusion", "exclusion"; "Hue", "hue"; "Saturation", "saturation";
  "Color", "color"; "Luminosity", "luminosity" ]

and apply_soft_mask dc st smask =
  let store = dc.store in
  match resolve store (Some smask) with
  | Dict _ as smask when dc.out <> None ->
    (match get_entry store smask "G" with
     | Dict form ->
       let luminosity = get_entry store smask "S" <> Name "Alpha" in
       let bc = numbers (get_entry store smask "BC") None in
       let sub = { st with gs = { (new_graphic_state st.gs.ctm) with clip_depth = st.gs.clip_depth } } in
       let items = Dynarray.create () in
       ignore (with_output dc (Some items) (fun () -> draw_form ~mask:true dc sub form st.gs.ctm));
       emit dc (Mask { items; luminosity;
                       backdrop = (match bc with Some bc -> Color.components_to_rgb bc | None -> [| 0.; 0.; 0. |]) });
       (* The mask applies until the graphic state is restored *)
       st.gs.clip_depth <- st.gs.clip_depth + 1
     | _ -> ())
  | _ -> ()

(* The "gs" operator *)
and apply_ext_gstate dc st name =
  let store = dc.store in
  match lookup_resource dc st "ExtGState" name with
  | Dict dict ->
    let gs = st.gs in
    Pdfobj.iter (fun key raw ->
        let v = resolve store (Some raw) in
        let clamp x = Float.min 1. (Float.max 0. x) in
        match key with
        | "LW" -> gs.line_width <- to_number v
        | "LC" -> gs.line_cap <- to_number v
        | "LJ" -> gs.line_join <- to_number v
        | "ML" -> gs.miter_limit <- to_number v
        | "D" ->
          if is_array v then begin
            gs.dash <- Option.value (numbers (resolve store (nth v 0)) None) ~default:[||];
            gs.dash_phase <- (match nth v 1 with Some (Null) | None -> 0. | Some x -> to_number x)
          end
        | "CA" -> gs.stroke_alpha <- clamp (to_number v)
        | "ca" -> gs.fill_alpha <- clamp (to_number v)
        | "BM" ->
          let mode = if is_array v then resolve store (nth v 0) else v in
          gs.blend <- (match mode with Name n -> Option.value (List.assoc_opt n blend_modes) ~default:"source-over"
                                     | _ -> "source-over")
        | "SMask" -> apply_soft_mask dc st v
        | _ -> ())
      dict
  | _ -> warn_once ("unknown graphic state " ^ name)

and color_space dc st name : Shading.cs =
  match name with
  | "DeviceGray" | "G" -> device_gray
  | "DeviceRGB" | "RGB" -> device_rgb
  | "DeviceCMYK" | "CMYK" -> device_cmyk
  | _ ->
    let obj = lookup_resource dc st "ColorSpace" name in
    Shading.load_color_space dc.store (match obj with Null -> Name name | o -> o)

and initial_color (cs : Shading.cs) =
  if cs.pattern || cs.n = 0. then [| 0.; 0.; 0. |]
  else if not (Float.is_integer cs.n) || cs.n < 0. then
    Jv.throw ~name:(Jstr.v "RangeError") (Jstr.v "Invalid array length")
  else cs.to_rgb (Array.make (int_of_float cs.n) (if cs.subtractive then 1. else 0.))

(* Draw a form XObject, with its coordinate space mapped by ctm *)
and draw_form ?(mask = false) dc st (form : dict) ctm =
  let store = dc.store in
  if dc.out <> None && dc.replay_depth < 16 && (form.dvi <> None || form.stream <> None) then begin
    let get key = get_entry store (Dict form) key in
    let ctm = compose (Option.value (numbers (get "Matrix") None) ~default:identity) ctm in
    let bbox = numbers (get "BBox") None in
    let group = get "Group" in
    let sub = enter_substate st ctm (get "Resources") in
    let clipped = ref false and grouped = ref false in
    (match bbox with
     | Some b ->
       let at i = if i < Array.length b then b.(i) else nan in
       if at 2 > at 0 && at 3 > at 1 then (clip_rect dc b ctm; clipped := true)
     | None -> ());
    if mask then begin
      sub.gs.fill_alpha <- 1.; sub.gs.stroke_alpha <- 1.; sub.gs.blend <- "source-over"
    end else (match group with
        | Dict _ ->
          (* Transparency group: the current alpha and blend mode apply to
             the group as a whole *)
          emit dc (Group { alpha = st.gs.fill_alpha; blend = st.gs.blend });
          grouped := true;
          sub.gs.fill_alpha <- 1.; sub.gs.stroke_alpha <- 1.; sub.gs.blend <- "source-over"
        | _ -> ());
    let out = dc.out in
    ignore (with_output dc out (fun () ->
        (match form.dvi with
         | Some d -> dc.replay_dvi sub d
         | None -> run_pdf_code dc sub (Option.get form.stream));
        (* Including the clips left by unbalanced q/Q *)
        pop_clips dc sub.gs.clip_depth st.gs.clip_depth));
    if !grouped then emit dc Pop;
    if !clipped then emit dc Pop
  end

(* Draw a XObject of the store (form or named image); xf is the
   transformation of pdf:uxobj, if any *)
and draw_xobject ?xf dc st (xobj : dict) ctm =
  if dc.out <> None then
    match xobj.file with
    | Some file ->
      (* Image defined by pdf:image @name *)
      let spec = Option.get xobj.xf in
      let spec, ctm = match xf with
        | Some (xf : xform) ->
          { spec with width = (if Float.is_nan xf.width then spec.width else xf.width);
                      height = (if Float.is_nan xf.height then spec.height else xf.height) },
          compose xf.ctm ctm
        | None -> spec, ctm in
      emit dc (Image { ctm; file; xf = spec; alpha = st.gs.fill_alpha })
    | None ->
      if get_entry dc.store (Dict xobj) "Subtype" = Name "Image" then
        warn_once "image XObjects defined in PDF code are not supported"
      else
        draw_form dc st xobj (match xf with Some xf -> compose xf.ctm ctm | None -> ctm)

and run_pdf_code dc st code =
  let cp = ref [| 0.; 0. |] (* current point, for the v operator *) and start = ref [| 0.; 0. |] in
  let push c = Dynarray.add_last dc.path c in
  parse_content ~resolver:{ ref = ref_ dc.store } code
    ~on_error:(fun e -> warn_once ("pdf code: " ^ match e with
      | Error m -> m | Jv.Error e -> Jstr.to_string (Jv.Error.message e) | e -> Printexc.to_string e))
    (fun op args ->
       let gs = st.gs in
       let n k =
         if Array.length args <> k || Array.exists (function Num _ -> false | _ -> true) args then
           raise (Error (Printf.sprintf "%s: expecting %d numbers" op k));
         Array.map (function Num f -> f | _ -> nan) args in
       let name_arg () = match args with [||] -> None | a -> (match a.(0) with Name n -> Some n | _ -> None) in
       let fill_op = String.length op > 0 && op.[0] = 's' in
       match op with
       (* Graphic state *)
       | "q" -> ignore (gs_push st)
       | "Q" -> ignore (gs_pop dc st)
       | "cm" -> gs.ctm <- compose (n 6) gs.ctm
       | "w" -> gs.line_width <- (n 1).(0)
       | "j" -> gs.line_join <- (n 1).(0)
       | "J" -> gs.line_cap <- (n 1).(0)
       | "M" -> gs.miter_limit <- (n 1).(0)
       | "d" ->
         gs.dash <- Option.value (numbers (if Array.length args > 0 then args.(0) else Null) None) ~default:[||];
         gs.dash_phase <- (if Array.length args > 1 then (match args.(1) with Num f -> f | _ -> 0.) else 0.)
       | "gs" -> (match name_arg () with Some name -> apply_ext_gstate dc st name | None -> ())
       | "ri" | "i" -> ()
       (* Path construction *)
       | "m" -> let a = n 2 in push (M (a.(0), a.(1))); cp := a; start := a
       | "l" -> let a = n 2 in push (L (a.(0), a.(1))); cp := a
       | "c" -> let a = n 6 in push (C (a.(0), a.(1), a.(2), a.(3), a.(4), a.(5))); cp := [| a.(4); a.(5) |]
       | "v" -> let a = n 4 in push (C (!cp.(0), !cp.(1), a.(0), a.(1), a.(2), a.(3))); cp := [| a.(2); a.(3) |]
       | "y" -> let a = n 4 in push (C (a.(0), a.(1), a.(2), a.(3), a.(2), a.(3))); cp := [| a.(2); a.(3) |]
       | "h" -> push Z; cp := !start
       | "re" ->
         (* Not a canvas rect: the direction matters for the non-zero rule *)
         let a = n 4 in
         Array.iter push (rect_path a.(0) a.(1) (a.(0) +. a.(2)) (a.(1) +. a.(3)));
         cp := [| a.(0); a.(1) |]; start := !cp
       (* Path painting *)
       | "S" -> paint dc st paint_stroke
       | "s" -> paint dc st (paint_close lor paint_stroke)
       | "f" | "F" -> paint dc st paint_fill
       | "f*" -> paint dc st (paint_fill lor paint_even_odd)
       | "B" -> paint dc st (paint_fill lor paint_stroke)
       | "B*" -> paint dc st (paint_fill lor paint_even_odd lor paint_stroke)
       | "b" -> paint dc st (paint_close lor paint_fill lor paint_stroke)
       | "b*" -> paint dc st (paint_close lor paint_fill lor paint_even_odd lor paint_stroke)
       | "n" -> paint dc st 0
       (* Clipping, applied by the next painting operator *)
       | "W" -> dc.path_clip <- 1
       | "W*" -> dc.path_clip <- 2
       (* Colors *)
       | "g" | "G" | "rg" | "RG" | "k" | "K" ->
         if not gs.color_locked then begin
           let lower = String.lowercase_ascii op in
           let count = if lower = "g" then 1 else if lower = "rg" then 3 else 4 in
           let rgb = Color.components_to_rgb (n count) in
           let cs = if count = 1 then device_gray else if count = 3 then device_rgb else device_cmyk in
           if op = lower then (gs.fill <- rgb; gs.fill_cs <- cs; gs.fill_pattern <- None)
           else (gs.stroke <- rgb; gs.stroke_cs <- cs; gs.stroke_pattern <- None)
         end
       | "cs" | "CS" ->
         if not gs.color_locked then begin
           match name_arg () with
           | None -> raise (Error (op ^ ": expecting a name"))
           | Some name ->
             let cs = color_space dc st name in
             if op = "cs" then (gs.fill_cs <- cs; gs.fill <- initial_color cs; gs.fill_pattern <- None)
             else (gs.stroke_cs <- cs; gs.stroke <- initial_color cs; gs.stroke_pattern <- None)
         end
       | "sc" | "scn" | "SC" | "SCN" ->
         if not gs.color_locked then begin
           let cs = if fill_op then gs.fill_cs else gs.stroke_cs in
           let pattern = ref None and comps = ref args in
           let len = Array.length args in
           (match if len > 0 then args.(len - 1) else Null with
            | Name name ->
              (match lookup_resource dc st "Pattern" name with
               | Dict pat -> pattern := Some pat
               | _ -> warn_once ("unknown pattern " ^ name));
              comps := Array.sub args 0 (len - 1)
            | _ -> ());
           let comps = Array.of_list (List.filter_map (function Num f -> Some f | _ -> None) (Array.to_list !comps)) in
           let rgb = if float (Array.length comps) >= cs.n && cs.n > 0. then cs.to_rgb comps
             else if fill_op then gs.fill else gs.stroke in
           if fill_op then (gs.fill <- rgb; gs.fill_pattern <- !pattern)
           else (gs.stroke <- rgb; gs.stroke_pattern <- !pattern)
         end
       (* Shadings and XObjects *)
       | "sh" ->
         (match name_arg () with
          | None -> raise (Error "sh: expecting a name")
          | Some name ->
            if dc.out <> None then
              match lookup_resource dc st "Shading" name with
              | shading when not (truthy shading) -> warn_once ("unknown shading " ^ name)
              | shading -> emit dc (Shade { shading; ctm = gs.ctm; alpha = gs.fill_alpha; blend = gs.blend }))
       | "Do" ->
         (match name_arg () with
          | None -> raise (Error "Do: expecting a name")
          | Some name ->
            match lookup_resource dc st "XObject" name with
            | Dict xobj -> draw_xobject dc st xobj gs.ctm
            | _ -> warn_once ("unknown XObject " ^ name))
       (* Ignored: marked content, compatibility, type 3 fonts *)
       | "MP" | "DP" | "BMC" | "BDC" | "EMC" | "BX" | "EX" | "d0" | "d1" -> ()
       | _ ->
         (* Text operators are not supported *)
         warn_once ("unsupported PDF operator " ^ op))

(* Fill a path (rules), keeping the current path *)
let fill_path dc st path =
  let saved_path = dc.path and saved_clip = dc.path_clip in
  dc.path <- Dynarray.of_array path;
  dc.path_clip <- 0;
  paint dc st paint_fill;
  dc.path <- saved_path; dc.path_clip <- saved_clip

(* For the tests: the display list as arrays, [type, fields...] *)
let rec dump_item item =
  let open Jv in
  let fl = of_float and arr = of_array of_float and s = of_string in
  let path p = of_array (fun (c : cmd) -> match c with
      | M (x, y) -> of_list Fun.id [s "M"; fl x; fl y] | L (x, y) -> of_list Fun.id [s "L"; fl x; fl y]
      | C (a, b, c, d, e, f) -> of_list Fun.id (s "C" :: List.map fl [a; b; c; d; e; f])
      | Q (a, b, c, d) -> of_list Fun.id (s "Q" :: List.map fl [a; b; c; d]) | Z -> of_list Fun.id [s "Z"]) p in
  let items i = of_list dump_item (Dynarray.to_list i) in
  let paint p = of_list Fun.id (s p.color :: (match p.pattern with
      | None -> []
      | Some (Tiling t) -> [of_list Fun.id [s "tiling"; items t.items; arr t.bbox; fl t.xstep; fl t.ystep; arr t.ptm]]
      | Some (Shading_pattern p) -> [of_list Fun.id [s "shading"; Pdfobj.dump p.shading; arr p.ptm]])) in
  let l = of_list Fun.id in
  match item with
  | Fill f -> l [s "fill"; path f.path; of_bool f.even_odd; arr f.ctm; paint f.paint; fl f.alpha; s f.blend]
  | Stroke t -> l [s "stroke"; path t.path; arr t.ctm; paint t.paint; fl t.alpha; s t.blend; fl t.width; fl t.cap;
                   fl t.join; fl t.miter; arr t.dash; fl t.phase]
  | Glyph g -> l [s "glyph"; s (Fonts.def_name g.font); of_int g.glyph; arr g.ctm; arr g.color; fl g.alpha; s g.blend]
  | Image i -> l [s "image"; arr i.ctm; s i.file;
                  l [arr i.xf.ctm; fl i.xf.width; fl i.xf.height; fl i.xf.depth; Js.nullable arr i.xf.bbox];
                  fl i.alpha]
  | Shade sh -> l [s "shade"; Pdfobj.dump sh.shading; arr sh.ctm; fl sh.alpha; s sh.blend]
  | Clip c -> l [s "clip"; path c.path; of_bool c.even_odd; arr c.ctm]
  | Group g -> l [s "group"; fl g.alpha; s g.blend]
  | Mask m -> l [s "mask"; items m.items; of_bool m.luminosity; arr m.backdrop]
  | Pop -> l [s "pop"]

let dump_gs gs =
  let open Jv in
  of_list Fun.id [of_array of_float gs.ctm; of_float gs.line_width; of_float gs.line_cap; of_float gs.line_join;
                  of_float gs.miter_limit; of_array of_float gs.dash; of_float gs.dash_phase;
                  of_array of_float gs.fill; of_array of_float gs.stroke; of_float gs.fill_alpha;
                  of_float gs.stroke_alpha; of_string gs.blend; of_int gs.clip_depth; of_float gs.fill_cs.n]

let testing =
  Jv.obj [| "run", Jv.callback ~arity:2 (fun specials codes ->
      let s = Pdfobj.create () in
      let xf = { ctm = identity; width = nan; height = 20.; depth = nan; bbox = None; clip = 0.; hide = false;
                 page = 0.; pagebox = None } in
      Array.iteri (fun i sp ->
          let args = Js.to_bytes (Jv.to_jstr (Jv.Jarray.get sp 1)) in
          match Jv.to_string (Jv.Jarray.get sp 0) with
          | "obj" -> Pdfobj.obj s args | "put" -> Pdfobj.put s args | "stream" -> Pdfobj.stream s args
          | "bxobj" -> ignore (Pdfobj.begin_form s args (10 * i) 3 (fun _ -> xf))
          | "exobj" -> ignore (Pdfobj.end_form s args (10 * i))
          | "image" -> (match Pdfobj.parse_name s args with
              | Some (num, rest) -> Pdfobj.image s num xf (Jstr.to_string (Js.of_bytes rest)) | None -> ())
          | _ -> ())
        (Jv.to_array Fun.id specials);
      let log = ref [] in
      let dc = new_context s (fun _ (d : dvi) ->
          log := Jv.of_list Jv.of_int [d.start; d.end_; d.font] :: !log) in
      let base = [| 1.; 0.; 0.; -1.; 0.; 792. |] in
      let st = new_state (pre_translate base 72. 720.) base Null in
      let gss = ref [] in
      Array.iter (fun code ->
          run_pdf_code dc st (Js.to_bytes (Jv.to_jstr code));
          gss := dump_gs st.gs :: !gss)
        (Jv.to_array Fun.id codes);
      Jv.of_list Fun.id [Jv.of_list dump_item (Dynarray.to_list (Option.get dc.out));
                         Jv.of_list Fun.id (List.rev !gss); Jv.of_list Fun.id (List.rev !log)]) |]
