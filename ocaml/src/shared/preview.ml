(* Differences on malformed values: a mode other than a number, fit-width
   or fit-page is a scale (Number of it); the pinch zooms only once the
   fingers moved.

   (A port of ui/preview.js.) *)

open Brr

let css_px_per_bp = 96. /. 72.
let gap = 16. (* px between pages, and around them *)
let zoom_steps = [ 0.25; 0.33; 0.5; 0.67; 0.75; 0.9; 1.; 1.1; 1.25; 1.5; 1.75; 2.; 2.5; 3.; 4. ]

type pixels = { pw : float; ph : float }

let same_pixels a b = match a with Some a -> a.pw = b.pw && a.ph = b.ph | None -> false

let same_bytes (a : Tarray.uint8 option) (b : Tarray.uint8) =
  match a with
  | None -> false
  | Some a -> Uint8.equal a b

type drawn = { bytes : Tarray.uint8; drawn_pixels : pixels; missing : Pdfobj.ref_key list; colors : string option;
               layout : Xdv.result option;
               earlier : bool (* from the output before a rollback: drawn again from the output *) }

type page = {
  el : El.t;
  mutable canvas : El.t option;
  mutable size : (float * float) option; (* width, height in bp *)
  mutable pixels : pixels option;
  mutable drawn : drawn option;
  mutable links : Xdv.link array;
  mutable attached : bool; (* in the document (see mount) *)
  mutable underlines : El.t list; (* the boxes of the words underlined (see underline) *)
}

(* The colors of dark pages (Color.dark_palette): css → css, and its key *)
type recolor = (Jstr.t -> Jstr.t) * string

(* A page drawn from other bytes than the output's (the overlay of the
   edits), made on the bytes base of the page in the output: on_drawn
   layout after it is drawn. When the output has another version of the
   page, rebase index layout source gives the override on it, or None: the
   page of the output is shown. *)
type override = {
  index : int;
  odoc : Xdv.doc;
  page_bytes : Tarray.uint8;
  base : Tarray.uint8 option;
  mutable on_drawn : (Xdv.result -> unit) option;
  mutable rebase : (int -> Xdv.result -> Xdv.doc -> override option) option;
}

type mode = Fit_width | Fit_page | Scale of float

(* The column of pages (but slides, single): the pages near the viewport
   only are in the document (mount), placed there from their sizes, the
   extent of the column given by a spacer; the browser lays out a few pages,
   not thousands. The top of each page in the container (its padding box),
   its size, in px; the padding, which is the gap between pages too. *)
(* The places of the pages in the column, in CSS pixels at [gscale], for
   the first [n] pages (the arrays may be longer); maxw, maxh: the largest
   width, height of the pages up to each. Made again from the first page
   whose size changed (geo_from), not for all pages *)
type geo = { mutable tops : float array; mutable widths : float array; mutable heights : float array;
             mutable maxw : float array; mutable maxh : float array; mutable n : int;
             pad : float; gscale : float; mutable height : float; mutable width : float }

type t = {
  container : El.t;
  viewer : Render.viewer;
  on_page : int -> int -> unit;
  on_zoom : mode -> float -> unit;
  on_link : Xdv.action option -> unit;
  (* after a page is drawn: on_draw index layout, the layout drawn if it is
     still that of the output (else None), in the task that drew it: what
     on_draw shows comes with it, on the same frame *)
  on_draw : int -> Xdv.result option -> unit;
  (* a page drawn from an output before a rollback (Render.earlier): its
     layout, and the document *)
  on_draw_earlier : int -> Xdv.result -> Xdv.doc -> unit;
  mutable mode : mode;
  mutable scale : float; (* resolved zoom *)
  pages : page Dynarray.t;
  mutable bytes : Tarray.uint8;
  mutable visible : int list; (* in the order added, as a Set *)
  mutable current : int;
  mutable last : float; (* the last page in the viewport (infinity: the space after the pages too) *)
  mutable rendering : unit Fut.or_error option;
  mutable again : bool;
  mutable single : bool; (* only the current page is shown *)
  mutable pending : int option; (* (single) the page shown once drawn *)
  mutable recolor : recolor option; (* the colors of dark pages, None: as printed *)
  mutable wheel_time : float;
  (* While a zoom goes on (until zoom_until, ms), the pages drawn are
     stretched, drawn again at the new size once it pauses (settle) *)
  mutable zoom_until : float;
  mutable settle : G.timer_id option;
  mutable wheel_zoom : (float * (float * float)) option; (* the Ctrl + wheel of this frame: its zoom, its anchor *)
  mutable override : override option;
  mutable mark_index : int option; (* the page of the mark *)
  mutable hidden : bool;
  mutable scroll_place : (int * float) option; (* the page at the top, how far down *)
  mutable observer : Observers.t;
  mutable pixel_observer : Observers.t;
  mutable resize_observer : Observers.t;
  mutable observe : unit -> unit;
  spacer : El.t;
  mutable geo : geo option;
  mutable geo_from : int; (* the first page whose place in geo may be stale *)
  mutable canvased : int list; (* the pages with a canvas *)
  mutable mounted : int list; (* the pages in the document, in order (not single) *)
  mutable cursor_marks : El.t list; (* the boxes of the mark of the cursor *)
  mutable cursor_kind : string option;
}

let guard f = match Js_error.catch f with Ok r -> r | Error e -> Fut.return (Error e)
let ( let* ) f k = Fut.bind f (function Ok x -> guard (fun () -> k x) | Error e -> Fut.return (Error e))

(* The numbers of the elements *)
module P = struct
  let f k = El.Prop.float (Jstr.v k)
  let offset_top = f "offsetTop"
  let offset_height = f "offsetHeight"
  let scroll_top = f "scrollTop"
  let client_height = f "clientHeight"
  let client_width = f "clientWidth"
  let scroll_width = f "scrollWidth"
  let scroll_left = f "scrollLeft"
  let scroll_height = f "scrollHeight"
end
let num e p = El.prop p e
let set_num e p x = El.set_prop p x e
let set_hidden e h = El.set_prop El.Prop.hidden h e
let page t i = if i >= 0 && i < Dynarray.length t.pages then Some (Dynarray.get t.pages i) else None
let laid_out t i = Option.map (fun p -> Option.is_some p.size) (page t i)
let count t = Dynarray.length t.pages

let geometry t =
  let n = count t in
  match t.geo with
  | Some g when g.n = n && t.geo_from >= n && g.gscale = t.scale -> g
  | geo ->
    let g, from = match geo with
      | Some g when g.gscale = t.scale -> g, Int.min t.geo_from (Int.min g.n n)
      | _ ->
        let pad = Js_number.parse_float (El.computed_style (Jstr.v "padding-top") t.container) in
        let pad = if Float.is_nan pad then gap else pad in
        { tops = [||]; widths = [||]; heights = [||]; maxw = [||]; maxh = [||]; n = 0; pad; gscale = t.scale;
          height = 0.; width = 0. }, 0 in
    if Array.length g.tops < n then begin
      let grow a = let b = Array.make (Int.max n (2 * Array.length a)) 0. in Array.blit a 0 b 0 from; b in
      g.tops <- grow g.tops; g.widths <- grow g.widths; g.heights <- grow g.heights;
      g.maxw <- grow g.maxw; g.maxh <- grow g.maxh
    end;
    let px x = x *. css_px_per_bp *. t.scale and pad = g.pad in
    for i = from to n - 1 do
      let w, h = match (Dynarray.get t.pages i).size with Some (w, h) -> px w, px h | None -> 0., 0. in
      g.widths.(i) <- w; g.heights.(i) <- h;
      g.tops.(i) <- (if i = 0 then pad else g.tops.(i - 1) +. g.heights.(i - 1) +. pad);
      g.maxw.(i) <- (if i = 0 then w else Float.max w g.maxw.(i - 1));
      g.maxh.(i) <- (if i = 0 then h else Float.max h g.maxh.(i - 1))
    done;
    g.n <- n;
    let y = if n = 0 then pad else g.tops.(n - 1) +. g.heights.(n - 1) +. pad in
    g.height <- Float.max 0. (y -. 2. *. pad);
    g.width <- (if n = 0 then 0. else Float.max 0. g.maxw.(n - 1));
    t.geo <- Some g; t.geo_from <- n;
    g

(* The top of page i in the container, and its height *)
let top_of t i page = if t.single then num page.el P.offset_top else (geometry t).tops.(i)
let height_of t i page = if t.single then num page.el P.offset_height else (geometry t).heights.(i)

(* (styles set only when they change: each change is work for the browser) *)
let set_style el k x = if not (Jstr.equal (El.inline_style (Jstr.v k) el) (Jstr.v x)) then Dom.style el k x

let size_spacer t =
  let g = geometry t in
  set_style t.spacer "width" (Dom.px g.width);
  set_style t.spacer "height" (Dom.px g.height)

(* A page placed in the column: centered, or at its start when wider *)
let position t g i page =
  let cw = num t.container P.client_width in
  set_style page.el "top" (Dom.px g.tops.(i));
  set_style page.el "left" (Dom.px (g.pad +. Float.max 0. ((cw -. 2. *. g.pad -. g.widths.(i)) /. 2.)))

let attach t page =
  if not page.attached then begin
    page.attached <- true;
    El.append_children t.container [ page.el ];
    Observers.observe_device_pixels t.pixel_observer page.el (* Safari: estimated (see pixels_of) *)
  end
let detach t page =
  if page.attached then begin
    page.attached <- false;
    Observers.unobserve t.pixel_observer page.el;
    El.remove page.el
  end
let add_visible t i = if not (List.exists (Int.equal i) t.visible) then t.visible <- t.visible @ [ i ]
let remove_visible t i = t.visible <- List.filter (( <> ) i) t.visible
let key (recolor : recolor option) = Option.map snd recolor
let data_index = Jstr.v "data-index"
(* (clicks as pointer events: their pointerType) *)
let pointer_click : Ev.Pointer.t Ev.type' = Ev.Type.create (Jstr.v "click")
let client_pointer e = let m = Ev.Pointer.as_mouse (Ev.as_type e) in Ev.Mouse.client_x m, Ev.Mouse.client_y m
(* The window of the container: the page's, or a window of its own (the
   preview detached, see app_preview.ml) *)
let window_of = Dom_window.of_el
let device_pixel_ratio el = Dom_window.device_pixel_ratio (window_of el)
let request_frame el f = Dom_window.request_frame (window_of el) f
let cancel_frame el id = Dom_window.cancel_frame (window_of el) id

let set_mode t mode = t.mode <- mode

let mode_js = function
  | Fit_width -> Json_value.to_json (Json_value.of_jstr (Jstr.v "fit-width"))
  | Fit_page -> Json_value.to_json (Json_value.of_jstr (Jstr.v "fit-page"))
  | Scale s -> Json_value.to_json (Json_value.of_float s)

let mode_to_string = function
  | Fit_width -> Jstr.v "fit-width"
  | Fit_page -> Jstr.v "fit-page"
  | Scale s -> Jstr.v (Js.num_str s)

let mode_of_string s =
  match Jstr.to_string s with
  | "fit-width" -> Fit_width
  | "fit-page" -> Fit_page
  | _ -> Scale (Js.number s)

let mode_of v =
  if Json_value.is_number (Json_value.of_json v) then Scale (Json_value.number (Json_value.of_json v))
  else match Json_value.text (Json_value.of_json v) |> Jstr.to_string with
    | "fit-width" -> Fit_width
    | "fit-page" -> Fit_page
    | _ -> Scale (Json_value.number (Json_value.of_json v))

(* The output: the pages of the viewer's document, the bytes of a page *)
let page_bytes (p : Xdv.page) = Tarray.sub ~start:(p.start - p.base) ~stop:(p.end_ - p.base) p.data

let show_page t index =
  t.pending <- None;
  Dynarray.iteri (fun i page -> set_hidden page.el (i <> index)) t.pages;
  t.visible <- [ index ]

(* The page at the middle of the viewport *)
let track_page t =
  let n = count t in
  if t.single then begin
    t.current <- Int.min (Int.max 0 t.current) (n - 1);
    t.last <- float t.current;
    t.on_page t.current n
  end else begin
    let c = t.container in
    let scroll_top = num c P.scroll_top and client_height = num c P.client_height in
    let middle = scroll_top +. client_height /. 2. in
    (* Hidden, or just shown (see create): the place stays *)
    if client_height <> 0. && not t.hidden then begin
      let g = geometry t in
      (* (the first page whose top is past y, by bisection) *)
      let rec after y a b = if a >= b then a else let m = (a + b) / 2 in if g.tops.(m) <= y then after y (m + 1) b else after y a m in
      let current = if n > 0 then Int.max 0 (after middle 0 n - 1) else -1 in
      t.current <- current;
      let bottom = scroll_top +. client_height in
      let last = Int.max current (after (bottom -. 0.001) 0 n - 1) in
      t.last <- (if n > 0 && not (g.tops.(n - 1) +. g.heights.(n - 1) < bottom) then float last else Float.infinity);
      (* The page at the top, and how far down it: where to come back *)
      let rec ends a b = if a >= b then a else let m = (a + b) / 2 in if g.tops.(m) +. g.heights.(m) <= scroll_top then ends (m + 1) b else ends a m in
      let i = ends 0 n in
      if i < n then
        t.scroll_place <- Some (i, if g.heights.(i) <> 0. then (scroll_top -. g.tops.(i)) /. g.heights.(i) else 0.);
      t.on_page current n
    end
  end

(* (the largest page: from the geometry, in pixels at its scale) *)
let resolve_scale t =
  let g = geometry t in
  if g.n = 0 || g.maxw.(g.n - 1) <= 0. then t.scale
  else begin
    let width = g.maxw.(g.n - 1) /. g.gscale in
    let avail_w = num t.container P.client_width -. 2. *. gap in
    match t.mode with
    | Fit_width -> Float.max 0.1 (avail_w /. width)
    | Fit_page ->
      let height = g.maxh.(g.n - 1) /. g.gscale in
      let avail_h = num t.container P.client_height -. 2. *. gap in
      Float.max 0.1 (Float.min (avail_w /. width) (avail_h /. height))
    | Scale s -> s
  end

(* The size of a page in device pixels: as observed, unless it changed since
   (the observer comes after a new zoom), else estimated *)
let pixels_of page =
  let dpr = device_pixel_ratio page.el and r = Dom.rect page.el in
  (* (hidden, a slide drawn before it is shown: its size as laid out) *)
  let laid_out k =
    let x = Js_number.parse_float (El.inline_style k page.el) in
    if Float.is_nan x then 0. else x in
  let width = if r.width <> 0. then r.width else laid_out El.Style.width in
  let height = if r.height <> 0. then r.height else laid_out El.Style.height in
  let estimate = { pw = Float.max 1. (Js.round (width *. dpr)); ph = Float.max 1. (Js.round (height *. dpr)) } in
  match page.pixels with
  | Some p when Float.abs (p.pw -. estimate.pw) <= 1. && Float.abs (p.ph -. estimate.ph) <= 1. -> p
  | _ -> estimate

(* Draws are serialized; requests made during a draw are coalesced. *)
let rec schedule ?(resized = false) t : unit Fut.or_error =
  if resized then begin
    relayout t;
    Option.value t.rendering ~default:(Fut.return (Ok ()))
  end else match t.rendering with
    | Some r -> t.again <- true; r
    | None ->
      let fut, set = Fut.create () in
      t.rendering <- Some fut;
      let rec loop () =
        t.again <- false;
        Fut.await (guard (fun () -> draw_visible t)) (function
            | Ok () when t.again -> loop ()
            | result ->
              t.rendering <- None;
              set result) in
      loop ();
      fut

and draw_visible t : unit Fut.or_error =
  let bytes = t.bytes in
  let doc_now = t.viewer.doc in
  let n_doc = Xdv.page_count doc_now in
  (* Nearest pages first *)
  let over_index = Option.map (fun o -> o.index) t.override in
  let earlier i = Render.earlier_source t.viewer i in
  let order =
    List.filter (fun i -> i < n_doc || Option.is_some (earlier i) || (match over_index with Some j -> j = i | None -> false)) t.visible
    |> List.stable_sort (fun a b -> Int.compare (abs (a - t.current)) (abs (b - t.current))) in
  let rec go = function
    | [] -> finish (); Fut.return (Ok ())
    | i :: rest ->
      match page t i with
      | None -> go rest
      | Some page ->
        let o = match t.override with Some o when o.index = i -> Some o | _ -> None in
        let* o = match o with
          | Some o when i < n_doc && not (same_bytes o.base (page_bytes (Xdv.page doc_now i))) ->
            (* laid out without drawing: the overlay is made again on it *)
            let viewer = t.viewer in
            let source_bytes = viewer.bytes and source_doc = viewer.doc in
            let layout =
              if source_bytes == bytes then Fut.map (function Ok l -> Some l | Error _ -> None) (Render.layout viewer i)
              else Fut.return None in
            Fut.map (fun layout ->
                let next = match layout, o.rebase with
                  | Some layout, Some rebase when viewer.bytes == source_bytes -> rebase i layout source_doc
                  | _ -> None in
                (match t.override with Some current when current == o -> t.override <- next | _ -> ());
                Ok next)
              layout
          | o -> Fut.return (Ok o) in
        let source = match o with Some o -> Some o.odoc | None -> earlier i in
        let page_bytes = match o, source with
          | Some o, _ -> o.page_bytes
          | None, Some d -> page_bytes (Xdv.page d i)
          | None, None -> page_bytes (Xdv.page doc_now i) in
        let pixels = pixels_of page in
        (* (drawn again when objects it referred to are defined since: pgf's
           resources, at the end of a LuaTeX document) *)
        let store = t.viewer.doc.store in
        let defined = function Pdfobj.Num_ref n -> Pdfobj.defined store n | Text_ref _ -> false in
        (* (zooming: drawn at another size will do, stretched) *)
        let zooming = Performance.now_ms G.performance < t.zoom_until in
        let up_to_date = match page.drawn with
          | Some d ->
            d.earlier = Option.is_some (earlier i) && Option.is_none o
            && (zooming || same_pixels (Some d.drawn_pixels) pixels) && same_bytes (Some d.bytes) page_bytes
            && Option.equal String.equal d.colors (key t.recolor) && not (List.exists defined d.missing)
          | None -> false in
        if up_to_date then begin
          (* (an override of the bytes drawn, e.g. a space that takes no
             room: its caret is placed on the layout drawn) *)
          (match o, page.drawn with
           | Some { on_drawn = Some f; _ }, Some { layout = Some l; _ } -> f l
           | _ -> ());
          go rest
        end
        else begin
          let canvas = match page.canvas with
            | Some c -> c
            | None ->
              let c = El.canvas [] in
              page.canvas <- Some c;
              if not (List.mem i t.canvased) then t.canvased <- i :: t.canvased;
              El.append_children page.el [ c ];
              c in
          let render =
            try Render.render_page ~zoom:(Render.Zoom t.scale) ~pixels:(pixels.pw, pixels.ph)
                  ?source ?recolor:t.recolor t.viewer i (Brr_canvas.Canvas.of_el canvas)
            with e -> Fut.return (Error e) in
          Fut.bind render (fun result ->
              guard (fun () ->
                  let layout, missing = match result with
                    | Ok (r : Render.rendered) -> page.links <- r.page.plinks; Some r.page, r.missing
                    | Error e ->
                      page.links <- [||];
                      Console.error [ Jstr.v (Printf.sprintf "renderer: page %d:" (i + 1)); Render.error_value e ];
                      None, [] in
                  page.drawn <- Some { bytes = Tarray.slice page_bytes; drawn_pixels = pixels; missing; colors = key t.recolor; layout;
                                       earlier = Option.is_some (earlier i) && Option.is_none o };
                  if (match t.pending with Some p -> p = i | None -> false) then show_page t i;
                  match o with
                  | Some o ->
                    (match layout, o.on_drawn with Some l, Some f -> f l | _ -> ());
                    let still = match t.override with Some current -> current == o | None -> false in
                    if t.again && not still then Fut.return (Ok ()) else go rest
                  | None ->
                    (* the layout is that of the output now if the page did not change *)
                    let now = t.viewer.doc in
                    let current = i < Xdv.page_count now && same_bytes (Some page_bytes) (page_bytes_of (Xdv.page now i)) in
                    (match layout, source with
                     | Some l, Some d when not current -> t.on_draw_earlier i l d
                     | _ -> t.on_draw i (if current then layout else None));
                    if t.again && t.bytes != bytes
                    then Fut.return (Ok ()) (* newer output *)
                    else go rest))
        end
  and page_bytes_of p = page_bytes p
  and finish () =
    (* (a slide that could not be drawn: shown all the same) *)
    Option.iter (show_page t) t.pending;
    (* Release the canvases of pages far from the viewport *)
    t.canvased <- List.filter (fun i ->
        List.exists (Int.equal i) t.visible
        || (match page t i with
            | Some ({ canvas = Some c; _ } as page) -> El.remove c; page.canvas <- None; page.drawn <- None; false
            | _ -> false))
        t.canvased in
  go order

(* The pages within a screen of the viewport (not single): in the
   document, placed, and drawn (visible); the others out of it. Hidden (no
   height), as they were. *)
and mount t =
  if not t.single then begin
    let c = t.container in
    let ch = num c P.client_height in
    if ch > 0. then begin
      let g = geometry t in
      let st = num c P.scroll_top in
      let lo = st -. ch and hi = st +. 2. *. ch and n = g.n in
      let rec first a b = if a >= b then a else let m = (a + b) / 2 in if g.tops.(m) +. g.heights.(m) < lo then first (m + 1) b else first a m in
      let wanted = ref [] and i = ref (first 0 n) in
      while !i < n && g.tops.(!i) <= hi do wanted := !i :: !wanted; incr i done;
      let wanted = List.rev !wanted in
      List.iter (fun j -> if not (List.exists (Int.equal j) wanted) then Option.iter (detach t) (page t j)) t.mounted;
      List.iter (fun j -> Option.iter (fun p -> attach t p; position t g j p) (page t j)) wanted;
      t.mounted <- wanted;
      if not (List.equal Int.equal wanted t.visible) then begin
        t.visible <- wanted;
        ignore (schedule t)
      end
    end
  end

(* Set the sizes of the placeholders, keeping the point at the top of the
   viewport (or under the pointer: anchor, an event or { clientX, clientY })
   in place. *)
and relayout ?anchor t =
  let c = t.container in
  let client_x () = fst (Option.get anchor) and client_y () = snd (Option.get anchor) in
  let y = if Option.is_none anchor then 0. else client_y () -. (Dom.rect c).top in
  let rec find i =
    if i >= count t then None
    else
      let page = Dynarray.get t.pages i in
      let top = top_of t i page -. num c P.scroll_top and h = height_of t i page in
      if top +. h > y then Some (i, if h <> 0. then (y -. top) /. h else 0.) else find (i + 1) in
  let anchored = find 0 in
  let x =
    if Option.is_none anchor then None
    else
      let w = num c P.scroll_width in
      Some ((num c P.scroll_left +. client_x () -. (Dom.rect c).left) /. (if w = 0. then 1. else w)) in
  t.scale <- resolve_scale t;
  Dynarray.iter (fun page ->
      Option.iter (fun (w, h) ->
          set_style page.el "width" (Dom.px (w *. css_px_per_bp *. t.scale));
          set_style page.el "height" (Dom.px (h *. css_px_per_bp *. t.scale)))
        page.size)
    t.pages;
  t.geo <- None;
  if not t.single then size_spacer t;
  Option.iter (fun (i, fraction) ->
      let page = Dynarray.get t.pages i in
      set_num c P.scroll_top (top_of t i page +. fraction *. height_of t i page -. y))
    anchored;
  mount t;
  Option.iter (fun x ->
      set_num c P.scroll_left (x *. num c P.scroll_width -. (client_x () -. (Dom.rect c).left)))
    x;
  t.on_zoom t.mode t.scale;
  ignore (schedule t)

(* (pauses longer than a frame or two between the steps of a wheel or a
   pinch: the pages are drawn sharp at the end) *)
let zoom_pause = 200.

let set_zoom ?anchor t mode =
  t.mode <- (match mode with Scale s -> Scale (Float.min 8. (Float.max 0.1 s)) | m -> m);
  t.zoom_until <- Performance.now_ms G.performance +. zoom_pause;
  Option.iter G.stop_timer t.settle;
  t.settle <- Some (G.set_timeout ~ms:(int_of_float zoom_pause + 10) (fun () ->
      t.settle <- None;
      ignore (schedule t)));
  relayout ?anchor t

let zoom_step t direction =
  let s = t.scale in
  let next =
    if direction > 0. then
      Option.value (List.find_opt (fun z -> z > s *. 1.01) zoom_steps) ~default:(List.nth zoom_steps (List.length zoom_steps - 1))
    else Option.value (List.find_opt (fun z -> z < s /. 1.01) (List.rev zoom_steps)) ~default:(List.hd zoom_steps) in
  set_zoom t (Scale next)

let show_only t index =
  let shown = List.filter (fun p -> not (El.prop El.Prop.hidden p.el)) (Dynarray.to_list t.pages) in
  let page = page t index in
  (match t.pending with Some p when p <> index -> remove_visible t p | _ -> ());
  t.pending <- None;
  t.current <- index;
  t.last <- float index;
  (* From one slide to another: the one shown stays until the next one is
     drawn (hidden, its canvas was released), not a blank page *)
  (match shown, page with
   | [ s ], Some p when s != p && Option.is_none p.drawn ->
     t.pending <- Some index;
     add_visible t index
   | _ -> show_page t index);
  t.on_page index (count t);
  ignore (schedule t)

let goto t index =
  let index = Int.max 0 (Int.min index (count t - 1)) in
  match page t index with
  | None -> ()
  | Some page ->
    if t.single then begin
      show_only t index;
      set_num t.container P.scroll_top 0.
    end else begin
      set_num t.container P.scroll_top (top_of t index page -. gap);
      mount t
    end

(* One page at a time, or all of them *)
let set_single t single =
  if single <> t.single then begin
    t.single <- single;
    El.set_class (Jstr.v "single") single t.container;
    set_hidden t.spacer single;
    if single then begin
      (* (all the pages in the document, in order, one shown) *)
      Dynarray.iter (fun page -> detach t page) t.pages;
      Dynarray.iter (fun page ->
          List.iter (fun k -> El.set_inline_style (Jstr.v k) Jstr.empty page.el) [ "top"; "left" ];
          attach t page)
        t.pages;
      t.mounted <- [];
      show_only t (Int.max 0 t.current)
    end else begin
      Dynarray.iter (fun page -> set_hidden page.el false; detach t page) t.pages;
      t.visible <- [];
      t.geo <- None;
      size_spacer t;
      goto t t.current
    end
  end

(* The XDV changed: lay out the pages, then draw the visible ones.
   changed_from (None: unknown) is the first offset that changed since
   the last update. *)
let update ?changed_from t (bytes : Tarray.uint8) =
  t.bytes <- bytes;
  let before = t.viewer.doc in
  match Render.update ?changed_from t.viewer bytes with
  | exception err ->
    Console.error [ Jstr.v "renderer: invalid output:"; Render.error_value err ];
    schedule t
  | () ->
    let pages = Xdv.page_count in
    let n = Xdv.page_count t.viewer.doc in
    (* (a rerun that rolled back, a keystroke or a pass again from the
       start: the pages past the output now drawn from the outputs before,
       the last version of each, until the run reaches them again; the
       output before for its pages, those kept for the pages further. Not
       the longest output before: typing, the run does not reach its end,
       and the pages of the edit came back as they were many edits ago) *)
    let kept = t.viewer.earlier in
    let kept = if pages before > n then before :: List.filter (fun e -> pages e > pages before) kept else kept in
    Render.set_earlier t.viewer (List.filter (fun e -> pages e > n) kept);
    (* (the pages from the first scanned again: the others are the same
       records, and pages past the output keep theirs) *)
    let resized = ref false and added = ref max_int and shown = count t in
    let doc = t.viewer.doc in
    for i = Int.min (Xdv.kept_pages t.viewer.scanner) shown to Xdv.page_count doc - 1 do
        let doc_page = Xdv.page doc i in
        let page = match page t i with
          | Some page -> page
          | None ->
            let el = Dom.el ~cls:"page" "div" in
            El.set_at data_index (Some (Jstr.of_int i)) el;
            let page = { el; canvas = None; size = None; pixels = None; drawn = None; links = [||]; attached = false; underlines = [] } in
            Dynarray.add_last t.pages page;
            (* (in the document when near the viewport: see mount) *)
            if t.single then begin
              set_hidden el (i <> t.current);
              attach t page
            end;
            page in
        let size = doc_page.size.width, doc_page.size.height in
        match page.size with
        | Some (w, h) when w = fst size && h = snd size -> ()
        | Some _ -> page.size <- Some size; resized := true
        | None -> page.size <- Some size; added := Int.min !added i
    done;
    (* (new pages, at the end: placed, the others stay, unless the scale
       changes; a page of another size: all laid out again) *)
    if !added < max_int && not !resized then begin
      t.geo_from <- Int.min t.geo_from !added;
      if resolve_scale t <> t.scale then resized := true
      else begin
        let g = geometry t in
        for i = !added to count t - 1 do
          let page = Dynarray.get t.pages i in
          set_style page.el "width" (Dom.px g.widths.(i));
          set_style page.el "height" (Dom.px g.heights.(i))
        done;
        if not t.single then size_spacer t;
        mount t
      end
    end;
    let drawn = schedule ~resized:!resized t in
    (* (the count of the page bar: new pages do not scroll) *)
    if count t <> shown then track_page t;
    drawn

(* Pages the output no longer has (the document is complete) *)
let trim t =
  Render.set_earlier t.viewer [];
  let n = Xdv.page_count t.viewer.doc in
  while count t > n do
    let page = Dynarray.pop_last t.pages in
    detach t page;
    t.mounted <- List.filter (( <> ) (count t)) t.mounted;
    remove_visible t (count t)
  done;
  if t.single && t.current >= count t then goto t (count t - 1);
  if not t.single then size_spacer t;
  track_page t;
  mount t

(* The page under a client position, and the point there in bp *)
let point_at t client_x client_y =
  (* (among the pages in the document) *)
  let at index =
    let { el; size; attached; _ } = Dynarray.get t.pages index in
    if not attached then None
    else
      let r = Dom.rect el in
      match size with
      | Some (w, h) when not (client_y < r.top || client_y > r.bottom || client_x < r.left || client_x > r.right) ->
        Some (index, (client_x -. r.left) /. r.width *. w, (client_y -. r.top) /. r.height *. h)
      | _ -> None in
  List.find_map at (if t.single then List.init (count t) Fun.id else t.mounted)

(* The link under a client position, among those of drawn pages *)
let link_at t client_x client_y =
  match point_at t client_x client_y with
  | None -> None
  | Some (index, x, y) ->
    let page = Dynarray.get t.pages index in
    if Option.is_none page.drawn then None
    else
      Array.find_opt (fun (link : Xdv.link) ->
          Dynarray.exists (fun (r : Xdv.rect) ->
              x >= r.x0 -. 1. && x <= r.x1 +. 1. && y >= r.y0 -. 1. && y <= r.y1 +. 1.)
            link.rects)
        page.links

(* Scroll to a point of a page (a destination), near the top *)
let goto_point t index y =
  let index = Int.max 0 (Int.min index (count t - 1)) in
  match page t index with
  | None -> ()
  | Some page ->
    if t.single then goto t index
    else
      let k = match page.size with Some (_, h) -> height_of t index page /. h | None -> 0. in
      set_num t.container P.scroll_top (Float.max 0. (top_of t index page +. y *. k -. gap));
      mount t

(* Boxes over rectangles of a page (in bp), replacing those of this class *)
let place ?(pad_x = 1.5) t page rects class_name =
  List.iter El.remove (Dom.query_all t.container ("." ^ class_name));
  match page with
  | None -> []
  | Some page ->
    let width, height = Option.get page.size in
    let pct x = Js.num_str (x *. 100.) ^ "%" in
    List.map (fun (r : Xdv.rect) ->
        let div = Dom.el ~cls:class_name "div" in
        let pad = 1.5 in (* bp *)
        Dom.style div "left" (pct ((r.x0 -. pad_x) /. width));
        Dom.style div "top" (pct ((r.y0 -. pad) /. height));
        Dom.style div "width" (pct ((r.x1 -. r.x0 +. 2. *. pad_x) /. width));
        Dom.style div "height" (pct ((Float.max (r.y1 -. r.y0) 6. +. 2. *. pad) /. height));
        El.append_children page.el [ div ];
        div)
      rects

(* Scroll when rectangles of a page are less than margin inside the
   viewport: they come at a third of its height *)
let reveal t index page rects margin =
  if not (List.is_empty rects) then begin
    let c = t.container in
    let k = height_of t index page /. snd (Option.get page.size) and page_top = top_of t index page in
    let top = page_top +. List.fold_left (fun m (r : Xdv.rect) -> Float.min m r.y0) Float.infinity rects *. k in
    let bottom = page_top +. List.fold_left (fun m (r : Xdv.rect) -> Float.max m r.y1) Float.neg_infinity rects *. k in
    let scroll_top = num c P.scroll_top and client_height = num c P.client_height in
    if top < scroll_top +. margin || bottom > scroll_top +. client_height -. margin then begin
      set_num c P.scroll_top (Float.max 0. ((top +. bottom) /. 2. -. client_height /. 3.));
      mount t
    end
  end

(* Show rectangles of a page (in bp), scrolling them into view if needed.
   They fade out after a moment. *)
let highlight t index rects =
  match page t index with
  | Some ({ size = Some _; _ } as page) ->
    if t.single && index <> t.current then show_only t index;
    List.iter (fun div -> Dom.on' div (Ev.Type.void (Jstr.v "animationend")) (fun _ -> El.remove div))
      (place t (Some page) rects "highlight");
    (* Scroll when the rectangles are not well inside the viewport *)
    reveal t index page rects (num t.container P.client_height /. 6.)
  | _ -> ()

(* A lasting mark on rectangles of a page (the place of the cursor), or none
   (index None). With scroll, the preview scrolls if it is not on screen:
   focus, the rectangles to show (the caret of a selection), or rects. A
   caret is a rectangle of no width. *)
(* The boxes of the mark of the cursor: those there kept, and moved (made
   again at each output, they changed the overflow of the column, which the
   browser laid out again) *)
let place_marks t page rects kind =
  if not (Option.equal String.equal kind t.cursor_kind) then begin
    List.iter El.remove t.cursor_marks;
    t.cursor_marks <- [];
    t.cursor_kind <- kind
  end;
  let pad_x = match kind with Some "caret" -> 0. | _ -> 1.5 and pad = 1.5 in (* bp *)
  let rec go olds rects acc =
    match rects, page with
    | [], _ | _, None -> List.iter El.remove olds; List.rev acc
    | (r : Xdv.rect) :: rest, Some page ->
      let div, olds = match olds with
        | d :: ds -> d, ds
        | [] ->
          let d = Dom.el ~cls:"cursor-mark" "div" in
          Option.iter (fun k -> El.set_class (Jstr.v k) true d) kind;
          d, [] in
      if not (match El.parent div with Some p -> p == page.el | None -> false) then El.append_children page.el [ div ];
      let width, height = Option.get page.size in
      let pct x = Js.num_str (x *. 100.) ^ "%" in
      set_style div "left" (pct ((r.x0 -. pad_x) /. width));
      set_style div "top" (pct ((r.y0 -. pad) /. height));
      set_style div "width" (pct ((r.x1 -. r.x0 +. 2. *. pad_x) /. width));
      set_style div "height" (pct ((Float.max (r.y1 -. r.y0) 6. +. 2. *. pad) /. height));
      go olds rest (div :: acc) in
  t.cursor_marks <- go t.cursor_marks rects []

let mark ?(scroll = false) ?kind ?focus t index rects =
  match Option.bind index (page t) with
  | Some ({ size = Some _; _ } as page) ->
    t.mark_index <- index;
    place_marks t (Some page) rects kind;
    if scroll && not t.single then reveal t (Option.get index) page (Option.value focus ~default:rects) 0.
  | _ ->
    t.mark_index <- None;
    place_marks t None [] t.cursor_kind

(* Rectangles of a page underlined (misspelled words): its boxes kept, and
   moved, as those of the mark; in percents of the page, they follow the
   zoom *)
let underline t index rects =
  match page t index with
  | None -> ()
  | Some page ->
    let rec go olds (rects : Xdv.rect list) acc =
      match rects, page.size with
      | [], _ | _, None -> List.iter El.remove olds; List.rev acc
      | r :: rest, Some (width, height) ->
        let div, olds = match olds with d :: ds -> d, ds | [] -> Dom.el ~cls:"spell-mark" "div", [] in
        if not (match El.parent div with Some p -> p == page.el | None -> false) then El.append_children page.el [ div ];
        let pct x = Js.num_str (x *. 100.) ^ "%" in
        set_style div "left" (pct (r.x0 /. width));
        set_style div "top" (pct (r.y0 /. height));
        set_style div "width" (pct ((r.x1 -. r.x0) /. width));
        set_style div "height" (pct ((r.y1 -. r.y0) /. height));
        go olds rest (div :: acc) in
    page.underlines <- go page.underlines rects []

let underlined t index = match page t index with Some p -> List.length p.underlines | None -> 0

let set_override t override =
  if Option.is_none override && Option.is_none t.override then None
  else begin
    t.override <- override;
    Some (schedule t)
  end

(* The colors of the pages (see color.ml dark_palette), drawn again with them *)
let set_colors t recolor =
  if Option.equal String.equal (key recolor) (key t.recolor) then None
  else begin
    t.recolor <- recolor;
    El.set_class (Jstr.v "dark-pages") (Option.is_some recolor) t.container;
    Some (schedule t)
  end

(* Redraw everything (e.g. a user file used by the document changed) *)
let invalidate t =
  Dynarray.iter (fun page -> page.drawn <- None) t.pages;
  schedule t

type pinch = { spread : float; pinch_scale : float; mutable frame : bool;
               mutable zoom : float option; mutable center : float * float }

let create container viewer ~on_page ~on_zoom ~on_link ~on_draw ?(on_draw_earlier = fun _ _ _ -> ()) () =
  let t = {
    container; viewer; on_page; on_zoom; on_link; on_draw; on_draw_earlier; mode = Fit_width; scale = 1.;
    pages = Dynarray.create (); bytes = Tarray.create Tarray.Uint8 0; visible = []; current = -1; last = -1.;
    rendering = None; again = false; single = false; pending = None; recolor = None; wheel_time = 0.;
    zoom_until = 0.; settle = None; wheel_zoom = None;
    override = None; mark_index = None; hidden = false; scroll_place = None;
    observer = Observers.none; pixel_observer = Observers.none; resize_observer = Observers.none;
    observe = ignore;
    spacer = Dom.el ~cls:"pages-extent" "div"; geo = None; geo_from = 0; canvased = []; mounted = []; cursor_marks = []; cursor_kind = None;
  } in
  El.append_children container [ t.spacer ];
  let index_of target = match El.at data_index target with Some i -> Js.number i | None -> Float.nan in
  let page_of target = let i = index_of target in if Float.is_integer i then page t (int_of_float i) else None in
  let ignore_schedule () = ignore (schedule t) in

  (* The observers, made in the window of the container (again when it
     moves to another window: see moved) *)
  let observe () =
    let win = window_of container in
    (* (the pages within a screen of the viewport are drawn: see mount) *)

    (* The size of the pages in device pixels, as they are displayed: their
       canvas has this size, so that it is not resampled (which blurs it when
       devicePixelRatio is not an integer). Changes with the zoom of the
       browser or the scale of the screen too. *)
    t.pixel_observer <- Observers.resize win (fun entries ->
            let changed = ref false in
            List.iter (fun (target, box) ->
                match page_of target, box with
                | Some page, Some (pw, ph) ->
                  page.pixels <- Some { pw; ph };
                  (match page.drawn with
                   | Some d when not (same_pixels (Some d.drawn_pixels) (pixels_of page)) -> changed := true
                   | _ -> ())
                | _ -> ())
              entries;
            if !changed then ignore_schedule ());

    (* Without that observer (Safari), a new devicePixelRatio *)
    let rec watch_ratio () =
      Dom_window.on_media_change_once win ("(resolution: " ^ Js.num_str (device_pixel_ratio container) ^ "dppx)")
        (fun () -> if window_of container == win then (watch_ratio (); ignore_schedule ())) in
    watch_ratio ();

    (* The layout follows at the next frame: in the observer, pages made
       taller by fit-width bring a scrollbar, which narrows the container
       again in the same frame (a loop the browser complains about). Hidden
       (the editor only), the container loses its scroll position: shown
       again, the place kept by track_page is restored, once laid out (until
       then, pages have their former sizes: not tracked) *)
    let width = ref (num container P.client_width) and height = ref (num container P.client_height) in
    let frame = ref Dom_window.no_frame in
    t.resize_observer <- Observers.resize win (fun _ ->
            if num container P.client_height = 0. then t.hidden <- true;
            cancel_frame container !frame;
            frame := request_frame container (fun _ ->
                if not (num container P.client_width = !width && num container P.client_height = !height) then begin
                  width := num container P.client_width;
                  height := num container P.client_height;
                  if !height <> 0. then begin
                    (match t.mode with Fit_width | Fit_page -> relayout t | Scale _ -> ());
                    (* (the column placed again: its width, its padding in fullscreen) *)
                    if not t.single then begin
                      t.geo <- None;
                      size_spacer t
                    end;
                    if t.hidden then begin
                      t.hidden <- false;
                      Option.iter (fun (index, fraction) ->
                          Option.iter (fun page ->
                              set_num container P.scroll_top (top_of t index page +. fraction *. height_of t index page))
                            (page t index))
                        t.scroll_place;
                      track_page t
                    end;
                    Dynarray.iteri (fun i page -> if page.attached && not t.single then position t (geometry t) i page) t.pages;
                    mount t
                  end
                end));
    Observers.observe t.resize_observer container;
    Dynarray.iter (fun page -> if page.attached then Observers.observe_device_pixels t.pixel_observer page.el) t.pages in
  t.observe <- observe;
  observe ();

  Dom.on' ~opts:(Ev.listen_opts ~passive:true ()) container Ev.scroll (fun _ -> track_page t; mount t);

  let client e = let e = Ev.as_type e in Ev.Mouse.client_x e, Ev.Mouse.client_y e in
  (* Links: a pointer over them, followed on a double-click (a click puts
     the caret there, as in the text around), or on a tap (touch screens:
     taps do not move the caret) *)
  Dom.on' container Ev.mousemove (fun e ->
      let x, y = client e in
      let link = link_at t x y in
      Dom.style container "cursor" (if Option.is_none link then "" else "pointer");
      El.set_prop El.Prop.title (match link with
          | None -> Jstr.empty
          | Some { action = Some (Uri uri); _ } when not (Jstr.is_empty uri) ->
            Jstr.append uri (Jstr.v " (double-click to open)")
          | Some _ -> Jstr.v "Double-click to follow") container);
  Dom.on' container pointer_click (fun e ->
      if Js.Str.equal (Ev.Pointer.type' (Ev.as_type e)) (Jstr.v "touch") && Ui_events.detail e = 1 then
        let x, y = client_pointer e in
        Option.iter (fun (link : Xdv.link) -> t.on_link link.action) (link_at t x y));
  Dom.on' container Ev.dblclick (fun e ->
      let x, y = client e in
      Option.iter (fun (link : Xdv.link) -> t.on_link link.action) (link_at t x y));

  (* Ctrl + wheel (and pinch on touchpads) zooms. With a single page that
     fits, the wheel moves between pages. *)
  Dom.on' ~opts:(Ev.listen_opts ~passive:false ()) container Ev.wheel (fun e ->
      let w = Ev.as_type e in
      let delta_y = Ev.Wheel.delta_y w in
      if Ev.Mouse.ctrl_key (Ev.Wheel.as_mouse w) then begin
        Ev.prevent_default e;
        let m = Ev.Wheel.as_mouse w in
        (* (the events of a frame together: one layout per frame) *)
        let anchor = (Ev.Mouse.client_x m, Ev.Mouse.client_y m) in
        let base = match t.wheel_zoom with Some (z, _) -> z | None -> t.scale in
        let first = Option.is_none t.wheel_zoom in
        t.wheel_zoom <- Some (base *. Float.exp (-. delta_y /. 300.), anchor);
        if first then
          ignore (request_frame container (fun _ ->
              match t.wheel_zoom with
              | Some (zoom, anchor) -> t.wheel_zoom <- None; set_zoom ~anchor t (Scale zoom)
              | None -> ()))
      end
      else if t.single && not (num container P.scroll_height > num container P.client_height +. 1.)
              && delta_y <> 0. && not (Float.is_nan delta_y) then begin
        Ev.prevent_default e;
        let stamp = Ev.timestamp_ms e in
        if not (stamp -. t.wheel_time < 300.) then begin
          t.wheel_time <- stamp;
          goto t (t.current + if delta_y > 0. then 1 else -1)
        end
      end);

  (* Pinch zooms (the page itself does not, see touch-action). With one page
     at a time, a swipe moves between pages. *)
  let pinch = ref None and swipe = ref None in
  let cx (x, _) = x and cy (_, y) = y in
  let spread = function a :: b :: _ -> Float.hypot (cx a -. cx b) (cy a -. cy b) | _ -> Float.nan in
  let event name = Ev.Type.create (Jstr.v name) in
  Dom.on' ~opts:(Ev.listen_opts ~passive:true ()) container (event "touchstart") (fun e ->
      let ts = Ui_events.touches e in
      if List.length ts = 2 then
        pinch := Some { spread = spread ts; pinch_scale = t.scale; frame = false; zoom = None; center = (0., 0.) };
      swipe := (match ts with
          | [ p ] when t.single -> Some (cx p, cy p, num container P.scroll_left)
          | _ -> None));
  Dom.on' ~opts:(Ev.listen_opts ~passive:false ()) container (event "touchmove") (fun e ->
      match !pinch, Ui_events.touches e with
      | Some p, ([ a; b ] as ts) ->
        Ev.prevent_default e;
        p.zoom <- Some (p.pinch_scale *. spread ts /. p.spread);
        p.center <- ((cx a +. cx b) /. 2., (cy a +. cy b) /. 2.);
        if not p.frame then begin
          p.frame <- true;
          ignore (request_frame container (fun _ ->
              match !pinch with
              | None -> ()
              | Some p ->
                p.frame <- false;
                Option.iter (fun zoom -> set_zoom ~anchor:p.center t (Scale zoom)) p.zoom))
        end
      | _ -> ());
  let end_pinch e =
    if List.length (Ui_events.touches e) < 2 then pinch := None;
    (match !swipe, Ui_events.changed_touches e with
     | Some (x, y, scroll), p :: _
       when Js.Str.equal (Ev.Type.name (Ev.type' e)) (Jstr.v "touchend") && num container P.scroll_left = scroll ->
       let dx = cx p -. x and dy = cy p -. y in
       if Float.abs dx > 60. && Float.abs dx > 2. *. Float.abs dy then goto t (t.current - if dx > 0. then 1 else -1)
     | _ -> ());
    swipe := None in
  Dom.on' container (event "touchend") end_pinch;
  Dom.on' container (event "touchcancel") end_pinch;
  t

(* The container moved to another window (the preview detached or back):
   observers of that window, its devicePixelRatio *)
let moved t =
  List.iter Observers.disconnect [ t.observer; t.pixel_observer; t.resize_observer ];
  t.visible <- (if t.single then [ Int.max 0 t.current ] else []);
  Dynarray.iter (fun page -> page.pixels <- None) t.pages;
  t.observe ();
  ignore (schedule ~resized:true t)

let container t = t.container
let viewer t = t.viewer
let mode t = t.mode
let scale t = t.scale
let bytes t = t.bytes
let visible t = t.visible
let current t = t.current
let last t = t.last
let override t = t.override
let mark_index t = t.mark_index
let mark_count t = List.length t.cursor_marks
let rendered t = match t.rendering with Some f -> Fut.map ignore f | None -> Fut.return ()
