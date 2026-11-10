(* Rendering XDV pages on a canvas.

     let viewer = Render.create load_file in
     Render.update viewer bytes                    (* possibly incomplete XDV *)
     Render.render_page viewer 0 canvas ~zoom:(Zoom 1.)   (* zoom 1 = 96 dpi *)

   zoom can also be a function of the page width (in bp), e.g. to fit a
   width. The canvas has devicePixelRatio pixels per CSS pixel, or the given
   size in pixels: the size it is displayed at, so that it is not resampled.

   (A port of renderer/render.js.) *)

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
let paths = lazy (Jv.new' (Jv.get Jv.global "WeakMap") [||])
let path2d (path : cmd array) : Canvas.path =
  let cache = Lazy.force paths in
  let p = Jv.call cache "get" [| Jv.repr path |] in
  if not (Jv.is_undefined p) then p
  else begin
    let p = Canvas.path () in
    Array.iter (function
        | Type1.M (x, y) -> Canvas.path_move_to p x y
        | L (x, y) -> Canvas.path_line_to p x y
        | C (a, b, c, d, e, f) -> Canvas.path_bezier_curve_to p a b c d e f
        | Q _ | Z -> Canvas.path_close p)
      path;
    ignore (Jv.call cache "set" [| Jv.repr path; p |]);
    p
  end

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
    let m = if xf.bbox <> None then pre_translate m (-. r.(0)) (-. r.(1)) else m in
    compose m xf.ctm, (if xf.clip <> 0. && not (Float.is_nan xf.clip) then xf.bbox else None)

(* Damage tracking: when a canvas is drawn again at the same size, only the
   region where the items differ from those drawn last time is painted
   again (the items over it drawn on another canvas, then copied). *)

(* Structural equality, to a depth (beyond: different), NaN equal to NaN *)
let same_float a b = a = b || (Float.is_nan a && Float.is_nan b)
let same_floats a b = Array.length a = Array.length b && Array.for_all2 same_float a b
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
               && x.stream = y.stream && x.file = y.file && x.dvi = y.dvi
             | (Dict _ | Array _ | Num _), _ -> false
             | _ -> a = b)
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
    g.glyph = h.glyph && same_floats g.ctm h.ctm && same_float g.alpha h.alpha && g.blend = h.blend
    && (g.font == h.font || g.font = h.font) && same_floats g.color h.color
  | Fill f, Fill g ->
    f.path = g.path && f.even_odd = g.even_odd && same_floats f.ctm g.ctm && same_paint (depth + 1) f.paint g.paint
    && same_float f.alpha g.alpha && f.blend = g.blend
  | Stroke f, Stroke g ->
    f.path = g.path && same_floats f.ctm g.ctm && same_paint (depth + 1) f.paint g.paint && same_float f.alpha g.alpha
    && f.blend = g.blend && same_float f.width g.width && same_float f.cap g.cap && same_float f.join g.join
    && same_float f.miter g.miter && same_floats f.dash g.dash && same_float f.phase g.phase
  | Image i, Image j ->
    same_floats i.ctm j.ctm && i.file = j.file && same_float i.alpha j.alpha
    && same_floats i.xf.ctm j.xf.ctm && same_float i.xf.width j.xf.width && same_float i.xf.height j.xf.height
    && same_float i.xf.depth j.xf.depth && i.xf.bbox = j.xf.bbox && i.xf.clip = j.xf.clip
    && i.xf.hide = j.xf.hide && i.xf.page = j.xf.page && i.xf.pagebox = j.xf.pagebox
  | Shade s, Shade t ->
    same_value (depth + 1) s.shading t.shading && same_floats s.ctm t.ctm && same_float s.alpha t.alpha && s.blend = t.blend
  | Clip c, Clip d -> c.path = d.path && c.even_odd = d.even_odd && same_floats c.ctm d.ctm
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
     | Some (Some box) -> Known (Some (Fonts.transform_box box g.ctm)))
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
  let n = min lb la in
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

let meets a b = a.(0) < b.(2) && b.(0) < a.(2) && a.(1) < b.(3) && b.(1) < a.(3)

let create_canvas () = Jv.call (Jv.get Jv.global "document") "createElement" [| Jv.of_string "canvas" |]
let context canvas : Canvas.ctx = Jv.call canvas "getContext" [| Jv.of_string "2d" |]
let canvas_width c = Jv.to_float (Jv.get c "width") and canvas_height c = Jv.to_float (Jv.get c "height")

(* An image placed: the drawable, its matrix and clip *)
type placed = { drawable : Images.drawable; matrix : matrix; clip : float array option }

type env = {
  fonts : Fonts.t; store : Pdfobj.store;
  images : Jv.t;   (* Map: image item → placed *)
  recolor : (Jstr.t -> Jstr.t) option;  (* the colors of the dark pages (darkPalette), of all but the images *)
}

type layer_kind = Clip_layer | Group_layer | Mask_layer
type layer = { kind : layer_kind; lctx : Canvas.ctx; litem : item option; lalpha : float; lblend : string }

(* Draws display lists on a canvas. device maps the page (bp) to the pixels
   of the canvas. *)
type painter = { canvas : Jv.t; mutable ctx : Canvas.ctx; device : matrix; env : env; mutable stack : layer list }

let new_painter canvas device env = { canvas; ctx = context canvas; device; env; stack = [] }

let recolor p css = match p.env.recolor with Some f -> f css | None -> css

let transform p ctm =
  let m = compose ctm p.device in
  Canvas.set_transform p.ctx m.(0) m.(1) m.(2) m.(3) m.(4) m.(5);
  m

let new_layer p =
  let canvas = create_canvas () in
  Jv.set canvas "width" (Jv.get p.canvas "width");
  Jv.set canvas "height" (Jv.get p.canvas "height");
  canvas

let composite p alpha blend = Canvas.set_global_alpha p.ctx alpha; Canvas.set_composite p.ctx blend

let rec draw p items =
  Dynarray.iter (fun item ->
      try draw_item p item with e ->
        let message = match e with Jv.Error e -> Jstr.to_string (Jv.Error.message e) | e -> Printexc.to_string e in
        let kind = match item with
          | Fill _ -> "fill" | Stroke _ -> "stroke" | Glyph _ -> "glyph" | Image _ -> "image" | Shade _ -> "shade"
          | Clip _ -> "clip" | Group _ -> "group" | Mask _ -> "mask" | Pop -> "pop" in
        warn_once (Printf.sprintf "cannot draw %s: %s" kind message))
    items

(* Close the clips, groups and masks left open *)
and finish p = while p.stack <> [] do pop p done

and pop p =
  match p.stack with
  | [] -> ()
  | top :: rest ->
    p.stack <- rest;
    if top.kind = Clip_layer then Canvas.restore top.lctx
    else begin
      let layer = Jv.get p.ctx "canvas" in
      p.ctx <- top.lctx;
      let ctx = p.ctx in
      (match top.kind, top.litem with
       | Mask_layer, Some (Mask m) ->
         let mask = render_mask p m.items m.luminosity m.backdrop in
         let lctx = context layer in
         Canvas.set_transform lctx 1. 0. 0. 1. 0. 0.;
         Canvas.set_global_alpha lctx 1.;
         Canvas.set_composite lctx "destination-in";
         ignore (Jv.call lctx "drawImage" [| mask; Jv.of_int 0; Jv.of_int 0 |])
       | _ -> ());
      Canvas.save ctx;
      Canvas.set_transform ctx 1. 0. 0. 1. 0. 0.;
      Canvas.set_global_alpha ctx top.lalpha;
      Canvas.set_composite ctx top.lblend;
      ignore (Jv.call ctx "drawImage" [| layer; Jv.of_int 0; Jv.of_int 0 |]);
      Canvas.restore ctx
    end

(* A soft mask, as the alpha channel of a canvas *)
and render_mask p items luminosity backdrop =
  let canvas = new_layer p in
  (* (the alpha from the colors as they are) *)
  let painter = new_painter canvas p.device { p.env with recolor = None } in
  let width = canvas_width canvas and height = canvas_height canvas in
  if luminosity then begin
    Canvas.set_fill_style painter.ctx (Jv.of_string (Color.css_color backdrop));
    Canvas.fill_rect painter.ctx 0. 0. width height
  end;
  draw painter items;
  finish painter;
  if luminosity && width > 0. && height > 0. then begin
    let ctx = painter.ctx in
    Canvas.set_transform ctx 1. 0. 0. 1. 0. 0.;
    let image = Jv.call ctx "getImageData" [| Jv.of_int 0; Jv.of_int 0; Jv.of_float width; Jv.of_float height |] in
    let d = Brr.Tarray.of_jv (Jv.get image "data") in
    let n = Brr.Tarray.length d in
    let dj = Brr.Tarray.to_jv d in
    let i = ref 0 in
    while !i < n do
      let c k = float (Js.byte d (!i + k)) in
      (* (a Uint8ClampedArray: rounded, clamped) *)
      Jv.Jarray.set dj (!i + 3) (Jv.of_float (0.3 *. c 0 +. 0.59 *. c 1 +. 0.11 *. c 2));
      Jv.Jarray.set dj !i (Jv.of_int 0); Jv.Jarray.set dj (!i + 1) (Jv.of_int 0); Jv.Jarray.set dj (!i + 2) (Jv.of_int 0);
      i := !i + 4
    done;
    ignore (Jv.call ctx "putImageData" [| image; Jv.of_int 0; Jv.of_int 0 |])
  end;
  canvas

(* Set the fill or stroke style; m is the transformation of the item *)
and style p (paint : paint) m key =
  let pattern = match paint.pattern with Some pat -> pattern p pat m | None -> None in
  Canvas.set p.ctx key (match pattern with Some pat -> pat | None -> Jv.of_jstr (recolor p (Jstr.v paint.color)))

and dom_matrix (m : matrix) = Jv.new' (Jv.get Jv.global "DOMMatrix") [| Jv.of_array Jv.of_float m |]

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
      let pattern = Jv.call p.ctx "createPattern" [| canvas; Jv.of_string "no-repeat" |] in
      ignore (Jv.call pattern "setTransform" [| dom_matrix inv |]);
      Some pattern
    | Tiling { items; bbox; xstep; ystep; ptm } ->
      (* Tiling pattern: one tile at device resolution *)
      let t = compose ptm p.device in
      let tw = Float.max 1. (Float.min 2048. (Float.ceil (xstep *. Float.hypot t.(0) t.(1)))) in
      let th = Float.max 1. (Float.min 2048. (Float.ceil (ystep *. Float.hypot t.(2) t.(3)))) in
      let tile = create_canvas () in
      Jv.set tile "width" (Jv.of_float tw);
      Jv.set tile "height" (Jv.of_float th);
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
      let pattern = Jv.call p.ctx "createPattern" [| tile; Jv.of_string "repeat" |] in
      (* Tile pixels → pattern space → device → current user space *)
      ignore (Jv.call pattern "setTransform" [| dom_matrix (compose (compose (scale (xstep /. tw) (ystep /. th)) t) inv) |]);
      Some pattern

and draw_item p item =
  let ctx = p.ctx in
  match item with
  | Fill f ->
    let m = transform p f.ctm in
    composite p f.alpha f.blend;
    style p f.paint m "fillStyle";
    Canvas.fill ~path:(path2d f.path) ~rule:(if f.even_odd then "evenodd" else "nonzero") ctx
  | Stroke s ->
    let m = transform p s.ctm in
    composite p s.alpha s.blend;
    style p s.paint m "strokeStyle";
    (* A width of 0 is the thinnest line: one pixel *)
    Canvas.set_line_width ctx (if s.width > 0. then s.width else 1. /. Float.sqrt (let d = det m in if d = 0. || Float.is_nan d then 1. else d));
    let name names v = if Float.is_integer v && v >= 0. && v < float (Array.length names) then Some names.(int_of_float v) else None in
    Canvas.set ctx "lineCap" (Jv.of_string (Option.value (name caps s.cap) ~default:"butt"));
    Canvas.set ctx "lineJoin" (Jv.of_string (Option.value (name joins s.join) ~default:"miter"));
    Canvas.set_miter_limit ctx s.miter;
    Canvas.set_line_dash ctx (if Array.exists (fun d -> d > 0.) s.dash then s.dash else [||]);
    Canvas.set_line_dash_offset ctx s.phase;
    Canvas.stroke ~path:(path2d s.path) ctx
  | Glyph g ->
    (match Fonts.glyph p.env.fonts g.font g.glyph with
     | None -> ()
     | Some gl ->
       let mt = gl.matrix in
       ignore (transform p (compose [| mt.(0); mt.(1); mt.(2); mt.(3); 0.; 0. |] g.ctm));
       composite p g.alpha g.blend;
       let color = match gl.gcolor with Some c -> c | None -> Color.css_color g.color in
       Canvas.set_fill_style ctx (Jv.of_jstr (recolor p (Jstr.v color)));
       Canvas.fill ~path:gl.gpath ctx)
  | Image i ->
    let placed = Jv.call p.env.images "get" [| Jv.repr item |] in
    if not (Jv.is_undefined placed) then begin
      let ({ drawable = d; matrix; clip } : placed) = Obj.magic placed in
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
      Canvas.scale ctx (d.width /. Jv.to_float (Jv.get d.source "width")) (-. d.height /. Jv.to_float (Jv.get d.source "height"));
      ignore (Jv.call ctx "drawImage" [| d.source; Jv.of_int 0; Jv.of_int 0 |]);
      Canvas.restore ctx
    end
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
type drawn = { ditems : item Dynarray.t; dwidth : float; dheight : float; dmissing : (Pdfobj.ref_key, unit) Hashtbl.t;
               dcolors : string option }

type viewer = {
  fonts : Fonts.t; images : Images.t; scanner : Xdv.scanner;
  mutable bytes : Brr.Tarray.uint8; mutable doc : Xdv.doc;
  mutable partial_redraw : bool;
  drawn : Jv.t;  (* WeakMap: canvas → drawn *)
  mutable patch : Jv.t option;
}

let create load_file =
  let scanner = Xdv.create_scanner () in
  let bytes = Brr.Tarray.create Brr.Tarray.Uint8 0 in
  { fonts = Fonts.create load_file; images = Images.create load_file; scanner; bytes;
    doc = Xdv.update scanner bytes; partial_redraw = true;
    drawn = Jv.new' (Jv.get Jv.global "WeakMap") [||]; patch = None }

(* changed_from: the offset of the first byte that may differ from the
   previous update (by default, found by comparing them) *)
let update ?changed_from v bytes =
  v.bytes <- bytes;
  v.doc <- Xdv.update ?changed_from v.scanner bytes

let page_count v = Array.length v.doc.pages

let all_defs (doc : Xdv.doc) = Hashtbl.fold (fun _ d acc -> d :: acc) doc.fonts []

let metrics v def = Fonts.metrics v.fonts def

(* The page interpreted, without drawing *)
let layout v index =
  Fut.map (fun () -> try Ok (Xdv.interpret_page v.bytes v.doc index (metrics v)) with e -> Stdlib.Error e)
    (Fonts.prepare_metrics v.fonts (all_defs v.doc))

(* The page of a destination (hyperref), or -1 *)
let dest_page v name =
  let rec find i = if i >= Array.length v.doc.pages then -1
    else if List.exists (Jstr.equal name) v.doc.pages.(i).dests then i else find (i + 1) in
  find 0

type zoom = Zoom of float | Fit of (float -> float)

(* A page drawn: the page interpreted, damage (the region painted again,
   [x0, y0, x1, y1] in pixels, or None when all was), the objects missing
   when it was drawn *)
type rendered = { page : Xdv.result; damage : float array option; missing : Pdfobj.ref_key list }

(* source: (bytes, doc) to draw in place of the output (ui/overlay.js).
   recolor: the colors of dark pages (Color.dark_palette) with its key, None
   for those of the document. *)
let render_page ?(zoom = Zoom 1.) ?pixels ?source ?recolor v index canvas =
  let fonts = v.fonts and images = v.images in
  let bytes, doc = match source with Some s -> s | None -> v.bytes, v.doc in
  Fut.bind (Fonts.prepare_metrics fonts (all_defs doc)) (fun () ->
      let missing = Hashtbl.create 4 in
      doc.store.missing <- Some missing;
      match Xdv.interpret_page bytes doc index (Fonts.metrics fonts) with
      | exception e -> Fut.return (Stdlib.Error e)
      | page ->
      let zoom = match zoom with Zoom z -> z | Fit f -> f page.pwidth in
      (* Canvas pixels per bp *)
      let dpr = let d = Jv.get Jv.global "devicePixelRatio" in if Jv.is_none d then 1. else Jv.to_float d in
      let width, height = match pixels with
        | Some (w, h) -> w, h
        | None -> Float.ceil (page.pwidth *. css_px_per_bp *. zoom *. dpr), Float.ceil (page.pheight *. css_px_per_bp *. zoom *. dpr) in
      let kx = width /. page.pwidth and ky = height /. page.pheight in
      let k = Float.max kx ky in
      let faces = ref [] and pictures = ref [] in
      visit page.items (fun item -> match item with
          | Glyph g -> faces := g.font :: !faces
          | Image _ -> pictures := item :: !pictures
          | _ -> ());
      let placed = Jv.new' (Jv.get Jv.global "Map") [||] in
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
                    | Some drawable -> ignore (Jv.call placed "set" [| Jv.repr item; Jv.repr { drawable; matrix; clip } |])
                    | None -> ())
                  (Images.get images i.file pg px_per_bp))
        | _ -> Fut.return () in
      Fut.map (fun _ ->
          (* The region to paint again, in pixels (None: all) *)
          let colors = Option.map snd recolor in
          let region = ref None in
          let last = Jv.call v.drawn "get" [| canvas |] in
          ignore (Jv.call v.drawn "delete" [| canvas |]);
          (* (drawn with objects then missing: all again) *)
          if v.partial_redraw && not (Jv.is_undefined last) then begin
            let (last : drawn) = Obj.magic last in
            if Hashtbl.length last.dmissing = 0 && last.dwidth = width && last.dheight = height
               && last.dcolors = colors && canvas_width canvas = width && canvas_height canvas = height then
              match damage last.ditems page.items fonts with
              | Known None -> region := Some [| 0.; 0.; 0.; 0. |]
              | Known (Some box) ->
                (* (a margin for the antialiasing) *)
                let x0 = Float.max 0. (Float.floor (box.(0) *. kx) -. 2.) and y0 = Float.max 0. (Float.floor (box.(1) *. ky) -. 2.) in
                let x1 = Float.min width (Float.ceil (box.(2) *. kx) +. 2.) and y1 = Float.min height (Float.ceil (box.(3) *. ky) +. 2.) in
                if (x1 -. x0) *. (y1 -. y0) < width *. height /. 2. then
                  region := Some (if x0 < x1 && y0 < y1 then [| x0; y0; x1; y1 |] else [| 0.; 0.; 0.; 0. |])
              | Unknown -> ()
          end;
          let region = !region in
          if region = None then begin
            Jv.set canvas "width" (Jv.of_float width);
            Jv.set canvas "height" (Jv.of_float height);
            let st = Jv.get canvas "style" in
            Jv.set st "width" (Jv.of_string (Js.num_str (canvas_width canvas /. dpr) ^ "px"));
            Jv.set st "height" (Jv.of_string (Js.num_str (canvas_height canvas /. dpr) ^ "px"))
          end;
          let missing_list () = Hashtbl.fold (fun key () acc -> key :: acc) missing [] in
          let remember () =
            Jv.call v.drawn "set" [| canvas; Jv.repr { ditems = page.items; dwidth = width; dheight = height;
                                                         dmissing = missing; dcolors = colors } |] |> ignore in
          match region with
          | Some r when r.(0) = r.(2) -> (* nothing changed *)
            remember ();
            Stdlib.Ok { page; damage = region; missing = missing_list () }
          | _ ->
            let env = { fonts; store = doc.store; images = placed; recolor = Option.map fst recolor } in
            let paper = match recolor with Some (f, _) -> Jv.of_jstr (f (Jstr.v "rgb(255,255,255)")) | None -> Jv.of_string "white" in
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
                 Jv.set patch "width" (Jv.of_float (Float.max (canvas_width patch) width));
                 Jv.set patch "height" (Jv.of_float (Float.max (canvas_height patch) height))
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
               ignore (Jv.call ctx "drawImage" (Array.map Jv.of_float [| x0; y0; w; h; x0; y0; w; h |] |> Array.append [| patch |])));
            (match doc.store.missing with Some m when m == missing -> doc.store.missing <- None | _ -> ());
            remember ();
            Stdlib.Ok { page; damage = region; missing = missing_list () })
        (Fut.of_list (Fonts.prepare_faces fonts !faces :: List.map place (List.rev !pictures))))

(* The JavaScript class of renderer/render.js, and what its callers see of
   documents and pages (ui/preview.js, ui/overlay.js, ui/tags.js, index.html) *)

(* One object per font definition: overlay.js compares them *)
let defs_js : (Fonts.def, Jv.t) Hashtbl.t = Hashtbl.create 64
let def_js (d : Fonts.def) =
  match Hashtbl.find_opt defs_js d with
  | Some o -> o
  | None ->
    let u32 x = let f = Int32.to_float x in if f < 0. then f +. 4294967296. else f in
    let o = match d with
      | Tfm t -> Jv.obj [| "_ml", Jv.repr d; "kind", Jv.of_string "tfm"; "id", Jv.of_int t.id; "checksum", Jv.of_float (u32 t.checksum);
                          "scale", Jv.of_int t.scale; "designSize", Jv.of_int t.design_size; "name", Jv.of_string t.name;
                          "opentype", Jv.of_bool t.opentype |]
      | Native n -> Jv.obj [| "_ml", Jv.repr d; "kind", Jv.of_string "native"; "id", Jv.of_int n.id; "size", Jv.of_int n.size;
                             "flags", Jv.of_int n.flags; "name", Jv.of_string n.name; "index", Jv.of_int n.index;
                             "rgba", Js.nullable (fun r -> Jv.of_float (u32 r)) n.rgba; "extend", Jv.of_int n.extend;
                             "slant", Jv.of_int n.slant; "embolden", Jv.of_int n.embolden |] in
    Hashtbl.replace defs_js d o;
    o
let def_of_js v : Fonts.def = Obj.magic (Jv.get v "_ml")

let page_js (p : Xdv.page) =
  Jv.obj [| "_ml", Jv.repr p; "start", Jv.of_int p.start; "end", Jv.of_int p.end_; "counts", Jv.of_array Jv.of_int p.counts;
            "size", Jv.obj [| "width", Jv.of_float p.size.width; "height", Jv.of_float p.size.height |];
            "dests", Jv.of_list Jv.of_jstr p.dests;
            "link", Js.nullable (fun l -> Jv.of_jstr (Js.of_bytes l)) p.link;
            "tags", Jv.obj [| "runs", Jv.of_array Jv.of_int p.tags.runs; "contexts", Jv.of_array Jv.of_int p.tags.contexts |] |]

let doc_js (d : Xdv.doc) =
  let fonts = Jv.new' (Jv.get Jv.global "Map") [||] in
  Hashtbl.iter (fun id def -> ignore (Jv.call fonts "set" [| Jv.of_int id; def_js def |])) d.fonts;
  let has num = match Hashtbl.find_opt d.store.objects (Some (Jv.to_int num)) with Some _ -> true | None -> false in
  Jv.obj [| "_ml", Jv.repr d; "version", Jv.of_int d.version; "num", Jv.of_float d.num; "den", Jv.of_float d.den;
            "mag", Jv.of_float d.mag; "complete", Jv.of_bool d.complete; "pages", Jv.of_array page_js d.pages;
            "fonts", fonts;
            "store", Jv.obj [| "objects", Jv.obj [| "has", Jv.callback ~arity:1 (fun n -> Jv.of_bool (has n)) |] |] |]

(* A document of JavaScript (doc_js, or a copy of one with other pages:
   ui/overlay.js) *)
let doc_of_js v : Xdv.doc =
  let base : Xdv.doc = Obj.magic (Jv.get v "_ml") in
  { base with pages = Jv.to_array (fun p ->
        let page : Xdv.page = Obj.magic (Jv.get p "_ml") in
        { page with start = Jv.to_int (Jv.get p "start"); end_ = Jv.to_int (Jv.get p "end") })
        (Jv.get v "pages") }

let result_js ?damage ?missing (r : Xdv.result) =
  let rect (b : Xdv.rect) = Jv.obj [| "x0", Jv.of_float b.x0; "y0", Jv.of_float b.y0; "x1", Jv.of_float b.x1; "y1", Jv.of_float b.y1 |] in
  let dests = Jv.new' (Jv.get Jv.global "Map") [||] in
  List.iter (fun (name, (d : Xdv.dest)) ->
      ignore (Jv.call dests "set" [| Jv.of_jstr name; Jv.obj [| "x", Jv.of_float d.dx; "y", Jv.of_float d.dy |] |]))
    r.pdests;
  let tagged (t : Xdv.tagged) =
    let dvi = t.dvi in
    Jv.obj (Array.of_list ([
        "tag", Jv.of_int t.tag; "context", Jv.of_int t.context; "word", Jv.of_int t.tword; "glyph", Jv.of_int t.tglyph;
        "character", Jv.of_int t.character; "x0", Jv.of_float t.tx0; "x1", Jv.of_float t.tx1; "y0", Jv.of_float t.ty0;
        "y1", Jv.of_float t.ty1; "baseline", Jv.of_float t.baseline;
        "dvi", Jv.obj (Array.of_list ([
            "pos", Jv.of_int dvi.pos; "end", Jv.of_int dvi.dend; "code", Jv.of_int dvi.code;
            "font", Js.nullable def_js dvi.dfont ]
            @ (match dvi.dwidth with Some w -> ["width", Jv.of_float w] | None -> [])
            @ (match dvi.index with Some i -> ["index", Jv.of_int i] | None -> [])
            @ (if dvi.word then ["word", Jv.true'] else [])))])) in
  Jv.obj (Array.of_list ([
      "width", Jv.of_float r.pwidth; "height", Jv.of_float r.pheight;
      "links", Jv.of_array (fun (l : Xdv.link) ->
          Jv.obj [| "action", (match l.action with
              | Some (Uri u) -> Jv.obj [| "uri", Jv.of_jstr u |]
              | Some (Dest d) -> Jv.obj [| "dest", Jv.of_jstr d |]
              | None -> Jv.null);
              "rects", Jv.of_list rect (Dynarray.to_list l.rects) |]) r.plinks;
      "dests", dests;
      "tagged", Jv.of_array tagged r.ptagged ]
      @ (match damage with Some d -> ["damage", Js.nullable (Jv.of_array Jv.of_float) d] | None -> [])
      @ (match missing with
          | Some m -> ["missing", Jv.of_list (function Pdfobj.Num_ref n -> Jv.of_int n | Text_ref t -> Jv.of_jstr (Js.of_bytes t)) m]
          | None -> [])))

let exports =
  let promise f fut =
    Fut.to_promise' ~ok:f ~error:(fun e ->
        Jv.repr (match e with
            | Jv.Error e -> e
            | e -> Jv.Error.v (Jstr.v (match Xdv.error_message e with Some m -> m | None -> Printexc.to_string e))))
      fut in
  let constructor = Jv.callback ~arity:1 (fun load_file ->
      let load name = Fut.map (function Ok b when Js.truthy b -> Some (Brr.Tarray.of_jv b) | _ -> None)
          (Js.await_js (Jv.apply load_file [| Jv.of_string name |])) in
      let v = create load in
      let doc = ref (v.doc, doc_js v.doc) in
      let current_doc () = (if fst !doc != v.doc then doc := (v.doc, doc_js v.doc)); snd !doc in
      let fonts = Jv.obj [|
          "metrics", Jv.callback ~arity:1 (fun d ->
              match Fonts.metrics v.fonts (def_of_js d) with
              | None -> Jv.null
              | Some m -> Jv.obj [| "width", Jv.callback ~arity:2 (fun c s -> Jv.of_float (m.width (Jv.to_int c) (Jv.to_float s))) |]);
          "cmap", Jv.callback ~arity:1 (fun name ->
              match Fonts.cmap v.fonts (Jv.to_string name) with
              | None -> Jv.null
              | Some c -> Jv.obj [| "unitsPerEm", Jv.of_float c.cmap_units_per_em;
                                    "glyph", Jv.callback ~arity:1 (fun x -> Jv.of_int (c.glyph (Jv.to_int x)));
                                    "char", Jv.callback ~arity:1 (fun x -> Jv.of_int (c.char (Jv.to_int x)));
                                    "advance", Jv.callback ~arity:1 (fun x -> Jv.of_float (c.advance (Jv.to_int x))) |]) |] in
      let images = Jv.obj [|
          "get", Jv.callback ~arity:3 (fun path page px ->
              Fut.to_promise' ~ok:(Js.nullable (fun (d : Images.drawable) ->
                  Jv.obj [| "source", d.source; "x", Jv.of_float d.x; "y", Jv.of_float d.y;
                            "width", Jv.of_float d.width; "height", Jv.of_float d.height |])) ~error:Fun.id
                (Fut.map (fun d -> Ok d) (Images.get v.images (Jv.to_string path) (Jv.to_int page) (Jv.to_float px))));
          "forget", Jv.callback ~arity:1 (fun path -> Images.forget v.images (Jv.to_string path); Jv.undefined) |] in
      let o = Jv.obj [|
          "_ml", Jv.repr v; "fonts", fonts; "images", images;
          "update", Jv.callback ~arity:2 (fun bytes changed ->
              let changed_from = if Jv.is_none changed then None else Some (Jv.to_int changed) in
              update ?changed_from v (Brr.Tarray.of_jv bytes); Jv.undefined);
          "layout", Jv.callback ~arity:1 (fun i -> promise (fun r -> result_js r) (layout v (Jv.to_int i)));
          "destPage", Jv.callback ~arity:1 (fun name -> Jv.of_int (dest_page v (Jv.to_jstr name)));
          "renderPage", Jv.callback ~arity:6 (fun index canvas zoom pixels source recolor ->
              let zoom = if Jv.is_undefined zoom then Zoom 1.
                else if Jstr.equal (Jv.typeof zoom) (Jstr.v "function")
                then Fit (fun w -> Jv.to_float (Jv.apply zoom [| Jv.of_float w |]))
                else Zoom (Jv.to_float zoom) in
              let pixels = if Js.truthy pixels then Some (Jv.to_float (Jv.get pixels "width"), Jv.to_float (Jv.get pixels "height")) else None in
              let source = if Js.truthy source then Some (Brr.Tarray.of_jv (Jv.get source "bytes"), doc_of_js (Jv.get source "doc")) else None in
              let recolor = if Js.truthy recolor then
                  Some ((fun css -> Jv.to_jstr (Jv.apply recolor [| Jv.of_jstr css |])), Jv.to_string (Jv.get recolor "key"))
                else None in
              promise (fun (r : rendered) -> result_js ~damage:r.damage ~missing:r.missing r.page)
                (try render_page ~zoom ?pixels ?source ?recolor v (Jv.to_int index) canvas
                 with e -> Fut.return (Stdlib.Error e)));
        |] in
      Js.getter o "doc" current_doc;
      Js.getter o "bytes" (fun () -> Brr.Tarray.to_jv v.bytes);
      Js.getter o "pageCount" (fun () -> Jv.of_int (page_count v));
      Js.property o "partialRedraw" ~get:(fun () -> Jv.of_bool v.partial_redraw)
        ~set:(fun b -> v.partial_redraw <- Js.truthy b; Jv.undefined);
      o) in
  Jv.obj [| "XdvViewer", constructor |]
