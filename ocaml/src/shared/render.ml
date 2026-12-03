(* (A port of renderer/render.js.) *)

open Pdfcode

let css_px_per_bp = 96. /. 72.
let caps = [| "butt"; "round"; "square" |]
let joins = [| "miter"; "round"; "bevel" |]

(* Visit the items of a display list, including masks and pattern cells *)
let rec visit items f =
  Dynarray.iter (fun item ->
      f item;
      match item with
      | Mask m -> visit m.items f
      | Fill { paint = { pattern = Some (Tiling t); _ }; _ } | Stroke { paint = { pattern = Some (Tiling t); _ }; _ } ->
        visit t.items f
      | _ -> ())
    items

(* Path2D of the paths of the items, once per path *)
let paths : (cmd array, Canvas.path) Weak_map.t Lazy.t = lazy (Weak_map.create ())
let make_path2d (path : cmd array) =
  let p = Canvas.path () in
  Array.iter (function
      | Type1.M (x, y) -> Canvas.path_move_to p x y
      | L (x, y) -> Canvas.path_line_to p x y
      | C (a, b, c, d, e, f) -> Canvas.path_bezier_curve_to p a b c d e f
      | Q _ | Z -> Canvas.path_close p)
    path;
  p
let path2d (path : cmd array) : Canvas.path = Weak_map.find_or_add (Lazy.force paths) path make_path2d

let det (m : matrix) = Float.abs (m.(0) *. m.(3) -. m.(1) *. m.(2))

(* Where a picture goes, following dvipdfmx (embed_pdf and embed_image in
   texpresso): the matrix from the image space to the user space of the
   image item, and a clip rectangle in image space (or None). *)
let place_image (xf : Pdfobj.xform) (box : Images.box) =
  let w = xf.width and h = xf.height and depth = xf.depth in
  match box.kind, xf.bbox with
  (* (a raster image with a bbox, as graphicx's trim, viewport and clip
     give: placed by it, as a PDF, in the bp of its natural size) *)
  | Raster, None ->
    (* Without dimensions, the natural size; otherwise keep the aspect ratio *)
    let ar = box.bwidth /. box.bheight in
    let sw, sh =
      if Float.is_nan w && Float.is_nan h then box.bwidth, box.bheight
      else if Float.is_nan w then h *. ar, h
      else if Float.is_nan h then w, w /. ar
      else w, h in
    compose (scale (sw /. box.bwidth) (sh /. box.bheight)) xf.ctm, None
  | _ ->
    (* PDF: scaled from the rotated page box, or the user bbox *)
    let r = match xf.bbox with Some b -> b | None -> [| box.bx; box.by; box.bx +. box.bwidth; box.by +. box.bheight |] in
    let nz x = if x = 0. || Float.is_nan x then 1. else x in
    let bw = nz (r.(2) -. r.(0)) and bh = nz (r.(3) -. r.(1)) in
    let d = if Float.is_nan depth then 0. else depth in
    let sx, sy, dp =
      if not (Float.is_nan w) && not (Float.is_nan h) then w /. bw, (h +. d) /. bh, d
      else if not (Float.is_nan w) then w /. bw, w /. bw, 0.
      else if not (Float.is_nan h) then (h +. d) /. bh, (h +. d) /. bh, d
      else 1., 1., 0. in
    let m = [| sx; 0.; 0.; sy; 0.; -. dp |] in
    let m = if Option.is_some xf.bbox then pre_translate m (-. r.(0)) (-. r.(1)) else m in
    compose m xf.ctm, (if xf.clip <> 0. && not (Float.is_nan xf.clip) then xf.bbox else None)

(* Damage tracking: when a canvas is drawn again at the same size, only the
   region where the items differ from those drawn last time is painted
   again (the items over it drawn on another canvas, then copied). *)

(* Structural equality, to a depth (beyond: different), NaN equal to NaN *)
let same_float a b = a = b || (Float.is_nan a && Float.is_nan b)
let same_floats a b = Array.length a = Array.length b && Array.for_all2 same_float a b
(* (as ( = ): NaN not equal to itself) *)
let equal_floats = Array.equal (fun (x : float) y -> x = y)
let equal_path = Array.equal Type1.equal_command
let rec same_value depth (a : Pdfobj.value) (b : Pdfobj.value) =
  a == b || (depth <= 8 &&
             match a, b with
             | Num x, Num y -> same_float x y
             | Array x, Array y ->
               Dynarray.length x = Dynarray.length y
               && (let ok = ref true in Dynarray.iteri (fun i v -> if !ok then ok := same_value (depth + 1) v (Dynarray.get y i)) x; !ok)
             | Dict x, Dict y ->
               let ex = Pdfobj.entries x and ey = Pdfobj.entries y in
               List.length ex = List.length ey
               && List.for_all2 (fun (k, v) (k', v') -> k = k' && same_value (depth + 1) v v') ex ey
               && Option.equal String.equal x.stream y.stream && Option.equal String.equal x.file y.file
               && Option.equal Pdfobj.equal_dvi x.dvi y.dvi
             | Bool x, Bool y -> Bool.equal x y
             | Name x, Name y | Str x, Str y | Op x, Op y -> String.equal x y
             | Ref x, Ref y -> Pdfobj.equal_ref_key x y
             | Null, Null | Dict_end, Dict_end | Array_end, Array_end -> true
             | _ -> false)
let rec same_items depth a b =
  Dynarray.length a = Dynarray.length b
  && (let ok = ref true in Dynarray.iteri (fun i x -> if !ok then ok := same_item ~depth:(depth + 1) x (Dynarray.get b i)) a; !ok)
and same_paint depth (a : paint) (b : paint) =
  a.color = b.color &&
  match a.pattern, b.pattern with
  | None, None -> true
  | Some (Tiling x), Some (Tiling y) ->
    depth <= 8 && same_items (depth + 1) x.items y.items && same_floats x.bbox y.bbox
    && same_float x.xstep y.xstep && same_float x.ystep y.ystep && same_floats x.ptm y.ptm
  | Some (Shading_pattern x), Some (Shading_pattern y) -> same_value (depth + 1) x.shading y.shading && same_floats x.ptm y.ptm
  | _ -> false
and same_item ?(depth = 0) a b =
  a == b ||
  match a, b with
  | Glyph g, Glyph h ->
    g.glyph = h.glyph && (g.lin == h.lin || same_floats g.lin h.lin) && same_float g.x h.x && same_float g.y h.y
    && same_float g.alpha h.alpha && g.blend = h.blend
    && Fonts.equal_def g.font h.font && same_floats g.color h.color
  | Fill f, Fill g ->
    equal_path f.path g.path && f.even_odd = g.even_odd && same_floats f.ctm g.ctm && same_paint (depth + 1) f.paint g.paint
    && same_float f.alpha g.alpha && f.blend = g.blend
  | Stroke f, Stroke g ->
    equal_path f.path g.path && same_floats f.ctm g.ctm && same_paint (depth + 1) f.paint g.paint && same_float f.alpha g.alpha
    && f.blend = g.blend && same_float f.width g.width && same_float f.cap g.cap && same_float f.join g.join
    && same_float f.miter g.miter && same_floats f.dash g.dash && same_float f.phase g.phase
  | Image i, Image j ->
    same_floats i.ctm j.ctm && i.file = j.file && same_float i.alpha j.alpha
    && same_floats i.xf.ctm j.xf.ctm && same_float i.xf.width j.xf.width && same_float i.xf.height j.xf.height
    && same_float i.xf.depth j.xf.depth && Option.equal equal_floats i.xf.bbox j.xf.bbox && i.xf.clip = j.xf.clip
    && i.xf.hide = j.xf.hide && i.xf.page = j.xf.page && Option.equal String.equal i.xf.pagebox j.xf.pagebox
  | Shade s, Shade t ->
    same_value (depth + 1) s.shading t.shading && same_floats s.ctm t.ctm && same_float s.alpha t.alpha && s.blend = t.blend
  | Clip c, Clip d -> equal_path c.path d.path && c.even_odd = d.even_odd && same_floats c.ctm d.ctm
  | Group g, Group h -> same_float g.alpha h.alpha && g.blend = h.blend
  | Mask m, Mask n -> m.luminosity = n.luminosity && same_floats m.backdrop n.backdrop && depth <= 8 && same_items depth m.items n.items
  | Pop, Pop -> true
  | _ -> false

(* The bounds of the points of a path through m, or None (draws nothing) *)
let path_box (path : cmd array) (m : matrix) =
  let x0 = ref infinity and y0 = ref infinity and x1 = ref neg_infinity and y1 = ref neg_infinity in
  let point px py =
    let x = m.(0) *. px +. m.(2) *. py +. m.(4) and y = m.(1) *. px +. m.(3) *. py +. m.(5) in
    x0 := Float.min !x0 x; x1 := Float.max !x1 x; y0 := Float.min !y0 y; y1 := Float.max !y1 y in
  Array.iter (function
      | Type1.M (x, y) | L (x, y) -> point x y
      | C (a, b, c, d, x, y) -> point a b; point c d; point x y
      | Q (a, b, x, y) -> point a b; point x y
      | Z -> ())
    path;
  if !x0 <= !x1 then Some [| !x0; !y0; !x1; !y1 |] else None

(* The bounds of an item on the page (in bp, y down): Known None when it
   draws nothing, Unknown when it may draw anywhere *)
type extent = Known of float array option | Unknown

let item_box item fonts =
  match item with
  | Glyph g ->
    (* (a face not loaded: unknown, it may have drawn before) *)
    (match Fonts.glyph_box fonts g.font g.glyph with
     | None -> Unknown
     | Some None -> Known None
     | Some (Some box) -> Known (Some (Fonts.transform_box box g.lin g.x g.y)))
  | Fill f -> Known (path_box f.path f.ctm)
  | Stroke s ->
    (match path_box s.path s.ctm with
     | None -> Known None
     | Some box ->
       let m = s.ctm in
       let k = Float.max (Float.hypot m.(0) m.(1)) (Float.hypot m.(2) m.(3)) in
       let w = s.width *. Float.max s.miter 1. *. k /. 2. in
       Known (Some [| box.(0) -. w; box.(1) -. w; box.(2) +. w; box.(3) +. w |]))
  | _ -> Unknown

(* The region where two lists of items differ: [x0, y0, x1, y1] in bp,
   Known None when they draw the same, or Unknown *)
let damage before after fonts =
  let lb = Dynarray.length before and la = Dynarray.length after in
  let n = Int.min lb la in
  let start = ref 0 and end_ = ref 0 in
  while !start < n && same_item (Dynarray.get before !start) (Dynarray.get after !start) do incr start done;
  while !end_ < n - !start && same_item (Dynarray.get before (lb - 1 - !end_)) (Dynarray.get after (la - 1 - !end_)) do incr end_ done;
  let box = ref None in
  try
    List.iter (fun (items, to_) ->
        for i = !start to to_ - 1 do
          match item_box (Dynarray.get items i) fonts with
          | Unknown -> raise Exit
          | Known None -> ()
          | Known (Some b) ->
            box := Some (match !box with
                | Some a -> [| Float.min a.(0) b.(0); Float.min a.(1) b.(1); Float.max a.(2) b.(2); Float.max a.(3) b.(3) |]
                | None -> b)
        done)
      [before, lb - !end_; after, la - !end_];
    Known !box
  with Exit -> Unknown

let meets (a : float array) (b : float array) = a.(0) < b.(2) && b.(0) < a.(2) && a.(1) < b.(3) && b.(1) < a.(3)

let create_canvas = Canvas.create_canvas
let context = Canvas.context
let canvas_width = Canvas.width and canvas_height = Canvas.height

(* An image placed: the drawable, its matrix and clip *)
type placed = { drawable : Images.drawable; matrix : matrix; clip : float array option }

type env = {
  fonts : Fonts.t; store : Pdfobj.store;
  images : (item, placed) Weak_map.t;   (* image item → placed *)
  recolor : (Jstr.t -> Jstr.t) option;  (* the colors of the dark pages (darkPalette), of all but the images *)
}

type layer_kind = Clip_layer | Group_layer | Mask_layer
type layer = { kind : layer_kind; lctx : Canvas.ctx; litem : item option; lalpha : float; lblend : string }

(* Draws display lists on a canvas. device maps the page (bp) to the pixels
   of the canvas. *)
type painter = {
  canvas : Canvas.canvas; mutable ctx : Canvas.ctx; device : matrix; env : env; mutable stack : layer list;
  (* The style of the glyph drawn last, and its colors (the glyphs of a
     run share them) *)
  mutable glyph_rgb : float array; mutable glyph_face_color : string option; mutable glyph_style : Canvas.style option;
}

let new_painter canvas device env =
  { canvas; ctx = context canvas; device; env; stack = [];
    glyph_rgb = [||]; glyph_face_color = None; glyph_style = None }

let recolor p css = match p.env.recolor with Some f -> f css | None -> css

let transform p ctm =
  let m = compose ctm p.device in
  Canvas.transform p.ctx m;
  m

(* The transform of [| a; b; c; d; 0; 0 |] in [| lin.(0); lin.(1); lin.(2);
   lin.(3); e2; f2 |], as transform p (compose ... ctm), allocating nothing
   (for each glyph) *)
let transform_linear p a b c d (lin : float array) e2 f2 =
  let a2 = lin.(0) and b2 = lin.(1) and c2 = lin.(2) and d2 = lin.(3) in
  let a1 = a2 *. a +. c2 *. b and b1 = b2 *. a +. d2 *. b
  and c1 = a2 *. c +. c2 *. d and d1 = b2 *. c +. d2 *. d in
  let m = p.device in
  let a3 = m.(0) and b3 = m.(1) and c3 = m.(2) and d3 = m.(3) and e3 = m.(4) and f3 = m.(5) in
  Canvas.set_transform p.ctx (a3 *. a1 +. c3 *. b1) (b3 *. a1 +. d3 *. b1) (a3 *. c1 +. c3 *. d1) (b3 *. c1 +. d3 *. d1)
    (a3 *. e2 +. c3 *. f2 +. e3) (b3 *. e2 +. d3 *. f2 +. f3)

let new_layer p =
  let canvas = create_canvas () in
  Canvas.set_width canvas (Canvas.width p.canvas);
  Canvas.set_height canvas (Canvas.height p.canvas);
  canvas

(* (the blend of the item drawn last, made a text of JavaScript once) *)
let last_blend = ref ("", Jstr.empty)
let composite p alpha blend =
  Canvas.set_global_alpha p.ctx alpha;
  let b, j = !last_blend in
  if b == blend then Canvas.set_composite' p.ctx j else begin
    let j = Jstr.v blend in
    last_blend := (blend, j);
    Canvas.set_composite' p.ctx j
  end

let rec draw p items =
  Dynarray.iter (fun item ->
      try draw_item p item with e ->
        let message = match Js_error.exn_message e with Some m -> m | None -> Printexc.to_string e in
        let kind = match item with
          | Fill _ -> "fill" | Stroke _ -> "stroke" | Glyph _ -> "glyph" | Image _ -> "image" | Shade _ -> "shade"
          | Clip _ -> "clip" | Group _ -> "group" | Mask _ -> "mask" | Pop -> "pop" in
        warn_once (Printf.sprintf "cannot draw %s: %s" kind message))
    items

(* Close the clips, groups and masks left open *)
and finish p = while not (List.is_empty p.stack) do pop p done

and pop p =
  match p.stack with
  | [] -> ()
  | top :: rest ->
    p.stack <- rest;
    if top.kind = Clip_layer then Canvas.restore top.lctx
    else begin
      let layer = Canvas.ctx_canvas p.ctx in
      p.ctx <- top.lctx;
      let ctx = p.ctx in
      (match top.kind, top.litem with
       | Mask_layer, Some (Mask m) ->
         let mask = render_mask p m.items m.luminosity m.backdrop in
         let lctx = context layer in
         Canvas.set_transform lctx 1. 0. 0. 1. 0. 0.;
         Canvas.set_global_alpha lctx 1.;
         Canvas.set_composite lctx "destination-in";
         Canvas.draw_image lctx (Canvas.image_of_canvas mask) 0. 0.
       | _ -> ());
      Canvas.save ctx;
      Canvas.set_transform ctx 1. 0. 0. 1. 0. 0.;
      Canvas.set_global_alpha ctx top.lalpha;
      Canvas.set_composite ctx top.lblend;
      Canvas.draw_image ctx (Canvas.image_of_canvas layer) 0. 0.;
      Canvas.restore ctx
    end

(* A soft mask, as the alpha channel of a canvas *)
and render_mask p items luminosity backdrop =
  let canvas = new_layer p in
  (* (the alpha from the colors as they are) *)
  let painter = new_painter canvas p.device { p.env with recolor = None } in
  let width = canvas_width canvas and height = canvas_height canvas in
  if luminosity then begin
    Canvas.set_fill_style painter.ctx (Canvas.color (Jstr.v (Color.css_color backdrop)));
    Canvas.fill_rect painter.ctx 0. 0. width height
  end;
  draw painter items;
  finish painter;
  if luminosity && width > 0. && height > 0. then begin
    let ctx = painter.ctx in
    Canvas.set_transform ctx 1. 0. 0. 1. 0. 0.;
    let image = Canvas.get_image_data ctx 0. 0. width height in
    let d = Canvas.image_data_pixels image in
    let n = Brr.Tarray.length d in
    let i = ref 0 in
    while !i < n do
      let c k = float (Js.byte d (!i + k)) in
      (* (a Uint8ClampedArray: rounded, clamped) *)
      Canvas.set_clamped d (!i + 3) (0.3 *. c 0 +. 0.59 *. c 1 +. 0.11 *. c 2);
      Uint8.set d !i 0; Uint8.set d (!i + 1) 0; Uint8.set d (!i + 2) 0;
      i := !i + 4
    done;
    Canvas.put_image_data ctx image 0. 0.
  end;
  canvas

(* The fill or stroke style; m is the transformation of the item *)
and style p (paint : paint) m =
  let pattern = match paint.pattern with Some pat -> pattern p pat m | None -> None in
  match pattern with Some pat -> Canvas.pattern_style pat | None -> Canvas.color (recolor p (Jstr.v paint.color))

(* A canvas pattern, mapped to the current transformation m *)
and pattern p pat m =
  match invert m with
  | None -> None
  | Some inv ->
    match pat with
    | Shading_pattern { shading; ptm } ->
      (* Shading pattern: drawn on the whole canvas, in device space *)
      let canvas = new_layer p in
      let ctx = context canvas in
      let t = compose ptm p.device in
      Canvas.set_transform ctx t.(0) t.(1) t.(2) t.(3) t.(4) t.(5);
      Shading.paint_shading ?recolor:p.env.recolor ctx p.env.store shading;
      let pattern = Canvas.create_pattern p.ctx canvas "no-repeat" in
      Canvas.set_pattern_matrix pattern inv;
      Some pattern
    | Tiling { items; bbox; xstep; ystep; ptm } ->
      (* Tiling pattern: one tile at device resolution *)
      let t = compose ptm p.device in
      let tw = Float.max 1. (Float.min 2048. (Float.ceil (xstep *. Float.hypot t.(0) t.(1)))) in
      let th = Float.max 1. (Float.min 2048. (Float.ceil (ystep *. Float.hypot t.(2) t.(3)))) in
      let tile = create_canvas () in
      Canvas.set_width tile tw;
      Canvas.set_height tile th;
      let tile_scale = scale (tw /. xstep) (th /. ystep) in
      (* Copies of the cell overlapping the tile *)
      let i0 = Float.floor (-. bbox.(2) /. xstep) and i1 = Float.ceil ((xstep -. bbox.(0)) /. xstep) in
      let j0 = Float.floor (-. bbox.(3) /. ystep) and j1 = Float.ceil ((ystep -. bbox.(1)) /. ystep) in
      let i = ref (Float.max i0 (-4.)) in
      while !i <= Float.min i1 4. do
        let j = ref (Float.max j0 (-4.)) in
        while !j <= Float.min j1 4. do
          let painter = new_painter tile (compose [| 1.; 0.; 0.; 1.; !i *. xstep; !j *. ystep |] tile_scale) p.env in
          Canvas.save painter.ctx;
          ignore (transform painter identity);
          Canvas.begin_path painter.ctx;
          Canvas.rect painter.ctx bbox.(0) bbox.(1) (bbox.(2) -. bbox.(0)) (bbox.(3) -. bbox.(1));
          Canvas.clip painter.ctx;
          draw painter items;
          finish painter;
          Canvas.restore painter.ctx;
          j := !j +. 1.
        done;
        i := !i +. 1.
      done;
      let pattern = Canvas.create_pattern p.ctx tile "repeat" in
      (* Tile pixels → pattern space → device → current user space *)
      Canvas.set_pattern_matrix pattern (compose (compose (scale (xstep /. tw) (ystep /. th)) t) inv);
      Some pattern

and draw_item p item =
  let ctx = p.ctx in
  match item with
  | Fill f ->
    let m = transform p f.ctm in
    composite p f.alpha f.blend;
    Canvas.set_fill_style ctx (style p f.paint m);
    Canvas.fill ~path:(path2d f.path) ~rule:(if f.even_odd then "evenodd" else "nonzero") ctx
  | Stroke s ->
    let m = transform p s.ctm in
    composite p s.alpha s.blend;
    Canvas.set_stroke_style ctx (style p s.paint m);
    (* A width of 0 is the thinnest line: one pixel *)
    Canvas.set_line_width ctx (if s.width > 0. then s.width else 1. /. Float.sqrt (let d = det m in if d = 0. || Float.is_nan d then 1. else d));
    let name names v = if Float.is_integer v && v >= 0. && v < float (Array.length names) then Some names.(int_of_float v) else None in
    Canvas.set_line_cap ctx (Option.value (name caps s.cap) ~default:"butt");
    Canvas.set_line_join ctx (Option.value (name joins s.join) ~default:"miter");
    Canvas.set_miter_limit ctx s.miter;
    Canvas.set_line_dash ctx (if Array.exists (fun d -> d > 0.) s.dash then s.dash else [||]);
    Canvas.set_line_dash_offset ctx s.phase;
    Canvas.stroke ~path:(path2d s.path) ctx
  | Glyph g ->
    (match Fonts.glyph p.env.fonts g.font g.glyph with
     | None -> ()
     | Some gl ->
       let mt = gl.matrix in
       transform_linear p mt.(0) mt.(1) mt.(2) mt.(3) g.lin g.x g.y;
       composite p g.alpha g.blend;
       let style = match p.glyph_style with
         | Some s when p.glyph_rgb == g.color && p.glyph_face_color == gl.gcolor -> s
         | _ ->
           let color = match gl.gcolor with Some c -> c | None -> Color.css_color g.color in
           let s = Canvas.color (recolor p (Jstr.v color)) in
           p.glyph_rgb <- g.color;
           p.glyph_face_color <- gl.gcolor;
           p.glyph_style <- Some s;
           s in
       Canvas.set_fill_style ctx style;
       Canvas.fill_path ctx gl.gpath)
  | Image i ->
    (match Weak_map.find_opt p.env.images item with
     | None -> ()
     | Some { drawable = d; matrix; clip } ->
      Canvas.save ctx;
      ignore (transform p (compose matrix i.ctm));
      composite p i.alpha "source-over";
      (match clip with
       | Some c ->
         Canvas.begin_path ctx;
         Canvas.rect ctx c.(0) c.(1) (c.(2) -. c.(0)) (c.(3) -. c.(1));
         Canvas.clip ctx
       | None -> ());
      Canvas.translate ctx d.x (d.y +. d.height);
      Canvas.scale ctx (d.width /. Canvas.image_width d.source) (-. d.height /. Canvas.image_height d.source);
      Canvas.draw_image ctx d.source 0. 0.;
      Canvas.restore ctx)
  | Shade s ->
    Canvas.save ctx;
    ignore (transform p s.ctm);
    composite p s.alpha s.blend;
    Shading.paint_shading ?recolor:p.env.recolor ctx p.env.store s.shading;
    Canvas.restore ctx
  | Clip c ->
    Canvas.save ctx;
    ignore (transform p c.ctm);
    Canvas.clip ~path:(path2d c.path) ~rule:(if c.even_odd then "evenodd" else "nonzero") ctx;
    p.stack <- { kind = Clip_layer; lctx = ctx; litem = None; lalpha = 1.; lblend = "source-over" } :: p.stack
  | Group _ | Mask _ ->
    let layer = new_layer p in
    let kind, alpha, blend = match item with
      | Group g -> Group_layer, g.alpha, g.blend
      | _ -> Mask_layer, 1., "source-over" in
    p.stack <- { kind; lctx = ctx; litem = Some item; lalpha = alpha; lblend = blend } :: p.stack;
    p.ctx <- context layer
  | Pop -> pop p

(* What a canvas was drawn with last *)
type drawn = { ditems : item Dynarray.t; dwidth : float; dheight : float; dmissing : unit Pdfobj.Refs.t;
               dcolors : string option }

type viewer = {
  fonts : Fonts.t; images : Images.t; scanner : Xdv.scanner;
  mutable bytes : Brr.Tarray.uint8; mutable doc : Xdv.doc;
  mutable partial_redraw : bool;
  drawn : (Canvas.canvas, drawn) Weak_map.t;  (* canvas → drawn *)
  mutable patch : Canvas.canvas option;
  mutable earlier : (Brr.Tarray.uint8 * Xdv.doc) list; (* newest first, each longer *)
}

let create load_file =
  let scanner = Xdv.create_scanner () in
  let bytes = Brr.Tarray.create Brr.Tarray.Uint8 0 in
  { fonts = Fonts.create load_file; images = Images.create load_file; scanner; bytes;
    doc = Xdv.update scanner bytes; partial_redraw = true;
    drawn = Weak_map.create (); patch = None; earlier = [] }

let set_earlier v l = v.earlier <- l

let earlier_source v index =
  if index < Array.length v.doc.pages then None
  else List.find_opt (fun (_, (d : Xdv.doc)) -> index < Array.length d.pages) v.earlier

(* changed_from: the offset of the first byte that may differ from the
   previous update (by default, found by comparing them) *)
let update ?changed_from ?from v bytes =
  v.bytes <- bytes;
  v.doc <- Xdv.update ?changed_from ?from v.scanner bytes

let page_count v = Array.length v.doc.pages

let all_defs (doc : Xdv.doc) = Js.Ints.fold (fun _ d acc -> d :: acc) doc.fonts []

let metrics v def = Fonts.metrics v.fonts def

(* The page interpreted, without drawing *)
let layout ?doc v index =
  let doc = Option.value doc ~default:v.doc in
  Fut.map (fun () -> try Ok (Xdv.interpret_page ~draw:false doc index (metrics v)) with e -> Stdlib.Error e)
    (Fonts.prepare_metrics v.fonts (all_defs doc))

(* The page of a destination (hyperref), or -1 *)
let dest_page v name =
  let rec find i = if i >= Array.length v.doc.pages then -1
    else if List.exists (Js.Str.equal name) v.doc.pages.(i).dests then i else find (i + 1) in
  find 0

type zoom = Zoom of float | Fit of (float -> float)

(* A page drawn: the page interpreted, damage (the region painted again,
   [x0, y0, x1, y1] in pixels, or None when all was), the objects missing
   when it was drawn *)
type rendered = { page : Xdv.result; damage : float array option; missing : Pdfobj.ref_key list }

(* The largest canvas the browsers draw (Safari: 16384 pixels a side, and
   16777216 in all); a page larger (a size gone wrong) is drawn at a lower
   resolution, at its size on screen. A size that is not one: 1 pixel. *)
let max_side = 16384. and max_area = 16777216.
let canvas_size w h =
  let sane x = if Float.is_finite x && x >= 1. then x else 1. in
  let w = sane w and h = sane h in
  let s = Float.min 1. (Float.min (Float.min (max_side /. w) (max_side /. h)) (Float.sqrt (max_area /. (w *. h)))) in
  if s >= 1. then w, h else Float.max 1. (Float.floor (w *. s)), Float.max 1. (Float.floor (h *. s))

(* source: (bytes, doc) to draw in place of the output (ui/overlay.js).
   recolor: the colors of dark pages (Color.dark_palette) with its key, None
   for those of the document. *)
let render_page ?(zoom = Zoom 1.) ?pixels ?source ?recolor v index canvas =
  let fonts = v.fonts and images = v.images in
  let doc = match source with Some (_, d) -> d | None -> v.doc in
  Fut.bind (Fonts.prepare_metrics fonts (all_defs doc)) (fun () ->
      let missing = Pdfobj.Refs.create 4 in
      doc.store.missing <- Some missing;
      match Xdv.interpret_page ~vf:(Fonts.vf fonts) doc index (Fonts.metrics fonts) with
      | exception e -> Fut.return (Stdlib.Error e)
      | page ->
      let zoom = match zoom with Zoom z -> z | Fit f -> f page.pwidth in
      (* Canvas pixels per bp *)
      let dpr = Dom_window.device_pixel_ratio Dom_window.global in
      let wanted_w, wanted_h = match pixels with
        | Some (w, h) -> w, h
        | None -> Float.ceil (page.pwidth *. css_px_per_bp *. zoom *. dpr), Float.ceil (page.pheight *. css_px_per_bp *. zoom *. dpr) in
      let width, height = canvas_size wanted_w wanted_h in
      let kx = width /. page.pwidth and ky = height /. page.pheight in
      let k = Float.max kx ky in
      let faces = ref [] and pictures = ref [] in
      visit page.items (fun item -> match item with
          | Glyph g -> faces := g.font :: !faces
          | Image _ -> pictures := item :: !pictures
          | _ -> ());
      let placed = Weak_map.create () in
      let place item = match item with
        | Image i ->
          (match i.xf.pagebox with
           | Some b when b <> "cropbox" -> warn_once (Printf.sprintf "pagebox %s is not supported, using the crop box" b)
           | _ -> ());
          let pg = if i.xf.page = 0. || Float.is_nan i.xf.page then 1 else int_of_float i.xf.page in
          Fut.bind (Images.box images i.file pg) (function
              | None -> Fut.return ()
              | Some box ->
                let matrix, clip = place_image i.xf box in
                let px_per_bp = k *. Float.sqrt (det (compose matrix i.ctm)) in
                Fut.map (function
                    | Some drawable -> Weak_map.replace placed item { drawable; matrix; clip }
                    | None -> ())
                  (Images.get images i.file pg px_per_bp))
        | _ -> Fut.return () in
      Fut.map (fun _ -> try
          (* The region to paint again, in pixels (None: all) *)
          let colors = Option.map snd recolor in
          let region = ref None in
          let last = Weak_map.find_opt v.drawn canvas in
          Weak_map.remove v.drawn canvas;
          (* (drawn with objects then missing: all again) *)
          (match last with
           | Some last when v.partial_redraw -> begin
            if Pdfobj.Refs.length last.dmissing = 0 && last.dwidth = width && last.dheight = height
               && Option.equal String.equal last.dcolors colors && canvas_width canvas = width && canvas_height canvas = height then
              match damage last.ditems page.items fonts with
              | Known None -> region := Some [| 0.; 0.; 0.; 0. |]
              | Known (Some box) ->
                (* (a margin for the antialiasing) *)
                let x0 = Float.max 0. (Float.floor (box.(0) *. kx) -. 2.) and y0 = Float.max 0. (Float.floor (box.(1) *. ky) -. 2.) in
                let x1 = Float.min width (Float.ceil (box.(2) *. kx) +. 2.) and y1 = Float.min height (Float.ceil (box.(3) *. ky) +. 2.) in
                if (x1 -. x0) *. (y1 -. y0) < width *. height /. 2. then
                  region := Some (if x0 < x1 && y0 < y1 then [| x0; y0; x1; y1 |] else [| 0.; 0.; 0.; 0. |])
              | Unknown -> ()
            end
           | _ -> ());
          let region = !region in
          if Option.is_none region then begin
            Canvas.set_width canvas width;
            Canvas.set_height canvas height;
            let el = Brr_canvas.Canvas.to_el canvas in
            (* (at the size wanted, whatever the pixels) *)
            let css wanted pixels = if Float.is_finite wanted && wanted >= pixels then wanted else pixels in
            Dom.style el "width" (Js.num_str (css wanted_w width /. dpr) ^ "px");
            Dom.style el "height" (Js.num_str (css wanted_h height /. dpr) ^ "px")
          end;
          let missing_list () = Pdfobj.Refs.fold (fun key () acc -> key :: acc) missing [] in
          let remember () =
            Weak_map.replace v.drawn canvas { ditems = page.items; dwidth = width; dheight = height;
                                              dmissing = missing; dcolors = colors } in
          match region with
          | Some r when r.(0) = r.(2) -> (* nothing changed *)
            remember ();
            Stdlib.Ok { page; damage = region; missing = missing_list () }
          | _ ->
            let env = { fonts; store = doc.store; images = placed; recolor = Option.map fst recolor } in
            let paper = match recolor with Some (f, _) -> Canvas.color (f (Jstr.v "rgb(255,255,255)")) | None -> Canvas.color (Jstr.v "white") in
            (match region with
             | None ->
               let ctx = context canvas in
               Canvas.set_transform ctx 1. 0. 0. 1. 0. 0.;
               Canvas.set_global_alpha ctx 1.;
               Canvas.set_composite ctx "source-over";
               Canvas.set_fill_style ctx paper;
               Canvas.fill_rect ctx 0. 0. (canvas_width canvas) (canvas_height canvas);
               let painter = new_painter canvas (scale kx ky) env in
               Canvas.save ctx;
               draw painter page.items;
               finish painter;
               Canvas.restore ctx
             | Some r ->
               (* The region drawn on another canvas, at the same place (drawn
                  elsewhere, the glyphs are not antialiased the same, nor cut
                  by a clip), then copied *)
               let x0 = r.(0) and y0 = r.(1) and x1 = r.(2) and y1 = r.(3) in
               let w = x1 -. x0 and h = y1 -. y0 in
               let patch = match v.patch with Some p -> p | None -> let p = create_canvas () in v.patch <- Some p; p in
               if canvas_width patch < width || canvas_height patch < height then begin
                 Canvas.set_width patch (Float.max (canvas_width patch) width);
                 Canvas.set_height patch (Float.max (canvas_height patch) height)
               end;
               let pctx = context patch in
               Canvas.set_transform pctx 1. 0. 0. 1. 0. 0.;
               Canvas.set_global_alpha pctx 1.;
               Canvas.set_composite pctx "source-over";
               Canvas.set_fill_style pctx paper;
               Canvas.fill_rect pctx x0 y0 w h;
               (* the items that draw nowhere near it left out *)
               let near = [| x0 /. kx; y0 /. ky; x1 /. kx; y1 /. ky |] in
               let items = Dynarray.create () in
               Dynarray.iter (fun item -> match item_box item fonts with
                   | Unknown -> Dynarray.add_last items item
                   | Known (Some b) when meets b near -> Dynarray.add_last items item
                   | Known _ -> ())
                 page.items;
               let painter = new_painter patch (scale kx ky) env in
               Canvas.save pctx;
               draw painter items;
               finish painter;
               Canvas.restore pctx;
               let ctx = context canvas in
               Canvas.set_transform ctx 1. 0. 0. 1. 0. 0.;
               Canvas.set_global_alpha ctx 1.;
               Canvas.set_composite ctx "source-over"; (* (opaque: a copy) *)
               Canvas.draw_image_part ctx (Canvas.image_of_canvas patch) x0 y0 w h x0 y0 w h);
            (match doc.store.missing with Some m when m == missing -> doc.store.missing <- None | _ -> ());
            remember ();
            Stdlib.Ok { page; damage = region; missing = missing_list () }
        (* (a canvas the browser refuses, a page that fails: this page only) *)
        with e -> Stdlib.Error e)
        (Fut.of_list (Fonts.prepare_faces fonts !faces :: List.map place (List.rev !pictures))))

(* An error of the renderer, for the console *)
let error_value e =
  match Js_error.of_exn e with
  | Some e -> e
  | None -> Js_error.v (Jstr.v (match Xdv.error_message e with Some m -> m | None -> Printexc.to_string e))
