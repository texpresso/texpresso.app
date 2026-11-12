(* (A port of renderer/pdfcode.js.) *)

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

let warned = Js.Strings.create 16
let warn_once message =
  if not (Js.Strings.mem warned message) then begin
    Js.Strings.replace warned message ();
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

(* src copied into dst (the records of the stack are reused) *)
let blit_gs src dst =
  dst.ctm <- src.ctm; dst.line_width <- src.line_width; dst.line_cap <- src.line_cap;
  dst.line_join <- src.line_join; dst.miter_limit <- src.miter_limit; dst.dash <- src.dash;
  dst.dash_phase <- src.dash_phase; dst.fill <- src.fill; dst.stroke <- src.stroke;
  dst.fill_cs <- src.fill_cs; dst.stroke_cs <- src.stroke_cs; dst.fill_pattern <- src.fill_pattern;
  dst.stroke_pattern <- src.stroke_pattern; dst.fill_alpha <- src.fill_alpha;
  dst.stroke_alpha <- src.stroke_alpha; dst.blend <- src.blend; dst.clip_depth <- src.clip_depth;
  dst.color_locked <- src.color_locked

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
   - gs, gs_stack: graphic state and its stack (q/Q, pdf:btrans/etrans...),
     the records of the stack reused: those below gs_depth are saved;
   - base: the default coordinate space, for patterns;
   - resources: the resource dictionary of the content (Null for pages);
   DVI contents have the registers and their stack (as gs_stack), the
   font and the origin (see xdv.ml). *)
(* (floats only: unboxed, changed in place without allocating) *)
type registers = { mutable h : float; mutable v : float; mutable w : float; mutable x : float; mutable y : float; mutable z : float }
type state = {
  mutable gs : gs; gs_stack : gs Dynarray.t; mutable gs_depth : int; base : matrix; resources : value;
  regs : registers; reg_stack : registers Dynarray.t; mutable reg_depth : int;
  mutable font : Fonts.def option;
  mutable origin : point;
  mutable origin_stack : point list;
}

let new_state ctm base resources =
  { gs = new_graphic_state ctm; gs_stack = Dynarray.create (); gs_depth = 0; base; resources;
    regs = { h = 0.; v = 0.; w = 0.; x = 0.; y = 0.; z = 0. }; reg_stack = Dynarray.create (); reg_depth = 0;
    font = None; origin = { h = 0.; v = 0. }; origin_stack = [] }

(* DVI push and pop: the registers saved in the records of the stack,
   allocated once per depth *)
let push_registers st =
  let g = st.regs in
  if st.reg_depth = Dynarray.length st.reg_stack then Dynarray.add_last st.reg_stack { g with h = g.h }
  else begin
    let s = Dynarray.get st.reg_stack st.reg_depth in
    s.h <- g.h; s.v <- g.v; s.w <- g.w; s.x <- g.x; s.y <- g.y; s.z <- g.z
  end;
  st.reg_depth <- st.reg_depth + 1

let pop_registers st =
  if st.reg_depth > 0 then begin
    st.reg_depth <- st.reg_depth - 1;
    let g = st.regs and s = Dynarray.get st.reg_stack st.reg_depth in
    g.h <- s.h; g.v <- s.v; g.w <- s.w; g.x <- s.x; g.y <- s.y; g.z <- s.z
  end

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
  (* (its ctm: [| lin.(0); lin.(1); lin.(2); lin.(3); x; y |], lin shared by the
     glyphs of the same graphic state) *)
  | Glyph of { font : Fonts.def; glyph : int; lin : float array; x : float; y : float; color : rgb; alpha : float;
               blend : string }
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
(* Where the items drawn go: a display list, or nowhere (a layout: the
   glyphs' tags, the links...); glyph: a Glyph, its fields given (none
   made when going nowhere) *)
type sink = {
  emit : item -> unit;
  glyph : Fonts.def -> int -> float array -> float -> float -> rgb -> float -> string -> unit;
}

let into items =
  { emit = (fun item -> Dynarray.add_last items item);
    glyph = (fun font glyph lin x y color alpha blend ->
        Dynarray.add_last items (Glyph { font; glyph; lin; x; y; color; alpha; blend })) }

let nowhere = { emit = ignore; glyph = (fun _ _ _ _ _ _ _ _ -> ()) }

type context = {
  store : store;
  mutable out : sink option;  (* None: not drawing (a form being recorded) *)
  mutable path : cmd Dynarray.t;
  mutable path_clip : int;
  mutable replay_depth : int;
  mutable replay_dvi : state -> dvi -> unit;
  mutable patterns : (dict * item Dynarray.t Js.Strings.t) list;  (* pattern → color → cell *)
}

let new_context store replay_dvi =
  { store; out = Some nowhere; path = Dynarray.create (); path_clip = 0; replay_depth = 0;
    replay_dvi; patterns = [] }

let emit dc item = match dc.out with Some out -> out.emit item | None -> ()

let gs_push st =
  if st.gs_depth >= 256 then (warn_once "graphic state stack overflow"; false)
  else begin
    if st.gs_depth = Dynarray.length st.gs_stack then Dynarray.add_last st.gs_stack (copy_gs st.gs)
    else blit_gs st.gs (Dynarray.get st.gs_stack st.gs_depth);
    st.gs_depth <- st.gs_depth + 1;
    true
  end

let pop_clips dc from to_ = for _ = to_ to from - 1 do emit dc Pop done

(* (the state saved copied into the current one, in place) *)
let gs_pop dc st =
  if st.gs_depth = 0 then (warn_once "graphic state stack underflow"; false)
  else begin
    let depth = st.gs.clip_depth in
    st.gs_depth <- st.gs_depth - 1;
    blit_gs (Dynarray.get st.gs_stack st.gs_depth) st.gs;
    pop_clips dc depth st.gs.clip_depth;
    true
  end

(* The stack, copied (a form recorded may change it) *)
let save_gs_stack st = Array.init st.gs_depth (fun i -> copy_gs (Dynarray.get st.gs_stack i))

let restore_gs_stack st saved =
  Array.iteri (fun i gs ->
      if i = Dynarray.length st.gs_stack then Dynarray.add_last st.gs_stack (copy_gs gs)
      else blit_gs gs (Dynarray.get st.gs_stack i))
    saved;
  st.gs_depth <- Array.length saved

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
  if (match get "PatternType" with Num 2. -> true | _ -> false) then Some (Shading_pattern { shading = get "Shading"; ptm })
  else begin
    let bbox = numbers (get "BBox") None in
    let step k = Float.abs (match get k with Null -> 0. | v -> to_number v) in
    let xstep = step "XStep" and ystep = step "YStep" in
    let zero f = f = 0. || Float.is_nan f in
    match bbox with
    | Some bbox when not (zero xstep || zero ystep || dc.replay_depth >= 16) ->
      let uncolored = (match get "PaintType" with Num 2. -> true | _ -> false) in
      let key = if uncolored then String.concat "," (Array.to_list (Array.map Js.num_str color)) else "" in
      let cells = match List.assq_opt pat dc.patterns with
        | Some c -> c
        | None -> let c = Js.Strings.create 2 in dc.patterns <- (pat, c) :: dc.patterns; c in
      if not (Js.Strings.mem cells key) then begin
        let sub = new_state identity identity (match get "Resources" with Null -> st.resources | r -> r) in
        sub.gs.clip_depth <- 0;
        if uncolored then begin
          (* Uncolored pattern: the color is given when the pattern is selected *)
          sub.gs.fill <- color; sub.gs.stroke <- color;
          sub.gs.fill_cs <- device_rgb; sub.gs.stroke_cs <- device_rgb;
          sub.gs.color_locked <- true
        end;
        let items = Dynarray.create () in
        ignore (with_output dc (Some (into items)) (fun () -> run_pdf_code dc sub (Option.value pat.stream ~default:"")));
        Js.Strings.replace cells key items
      end;
      Some (Tiling { items = Js.Strings.find cells key; bbox; xstep; ystep; ptm })
    | _ -> None
  end

and paint_fill = 1 and paint_stroke = 2 and paint_even_odd = 4 and paint_close = 8

(* Finish the current path: paint it, then apply pending clipping *)
and paint dc st op =
  let gs = st.gs in
  if op land paint_close <> 0 then Dynarray.add_last dc.path Type1.Z;
  let path = Dynarray.to_array dc.path in
  if Option.is_some dc.out && Array.length path > 0 then begin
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
  | Dict _ as smask when Option.is_some dc.out ->
    (match get_entry store smask "G" with
     | Dict form ->
       let luminosity = (match get_entry store smask "S" with Name "Alpha" -> false | _ -> true) in
       let bc = numbers (get_entry store smask "BC") None in
       let sub = { st with gs = { (new_graphic_state st.gs.ctm) with clip_depth = st.gs.clip_depth }; regs = { st.regs with h = st.regs.h } } in
       let items = Dynarray.create () in
       ignore (with_output dc (Some (into items)) (fun () -> draw_form ~mask:true dc sub form st.gs.ctm));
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
          gs.blend <- (match mode with Name n -> Option.value (List.find_map (fun (k, m) -> if String.equal k n then Some m else None) blend_modes) ~default:"source-over"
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
    Js_error.throw ~name:(Jstr.v "RangeError") (Jstr.v "Invalid array length")
  else cs.to_rgb (Array.make (int_of_float cs.n) (if cs.subtractive then 1. else 0.))

(* Draw a form XObject, with its coordinate space mapped by ctm *)
and draw_form ?(mask = false) dc st (form : dict) ctm =
  let store = dc.store in
  if Option.is_some dc.out && dc.replay_depth < 16 && (Option.is_some form.dvi || Option.is_some form.stream) then begin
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
  if Option.is_some dc.out then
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
      if (match get_entry dc.store (Dict xobj) "Subtype" with Name "Image" -> true | _ -> false) then
        warn_once "image XObjects defined in PDF code are not supported"
      else
        draw_form dc st xobj (match xf with Some xf -> compose xf.ctm ctm | None -> ctm)

and run_pdf_code dc st code =
  let cp = ref [| 0.; 0. |] (* current point, for the v operator *) and start = ref [| 0.; 0. |] in
  let push c = Dynarray.add_last dc.path c in
  parse_content ~resolver:{ ref = ref_ dc.store } code
    ~on_error:(fun e -> warn_once ("pdf code: " ^ match e with
      | Error m -> m | e -> match Js_error.exn_message e with Some m -> m | None -> Printexc.to_string e))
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
            if Option.is_some dc.out then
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
