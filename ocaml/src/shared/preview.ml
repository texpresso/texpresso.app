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
  | Some a ->
    let n = Tarray.length a in
    n = Tarray.length b && (let rec go i = i = n || (Js.byte a i = Js.byte b i && go (i + 1)) in go 0)

type drawn = { bytes : Tarray.uint8; drawn_pixels : pixels; missing : Pdfobj.ref_key list; colors : string option }

type page = {
  el : El.t;
  mutable canvas : El.t option;
  mutable size : (float * float) option; (* width, height in bp *)
  mutable pixels : pixels option;
  mutable drawn : drawn option;
  mutable links : Xdv.link array;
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
  obytes : Tarray.uint8;
  odoc : Xdv.doc;
  page_bytes : Tarray.uint8;
  base : Tarray.uint8 option;
  mutable on_drawn : (Xdv.result -> unit) option;
  mutable rebase : (int -> Xdv.result -> Tarray.uint8 * Xdv.doc -> override option) option;
}

type mode = Fit_width | Fit_page | Scale of float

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
  mutable override : override option;
  mutable mark_index : int option; (* the page of the mark *)
  mutable hidden : bool;
  mutable scroll_place : (int * float) option; (* the page at the top, how far down *)
  mutable observer : Jv.t;
  mutable pixel_observer : Jv.t;
  mutable resize_observer : Jv.t;
  mutable observe : unit -> unit;
}

let guard f = try f () with Jv.Error e -> Fut.return (Error e)
let ( let* ) f k = Fut.bind f (function Ok x -> guard (fun () -> k x) | Error e -> Fut.return (Error e))

let jv = El.to_jv
let num e k = Jv.to_float (Jv.get (jv e) k)
let set_num e k x = Jv.set (jv e) k (Jv.of_float x)
let offset_top e = num e "offsetTop"
let offset_height e = num e "offsetHeight"
let set_hidden e h = Jv.set (jv e) "hidden" (Jv.of_bool h)
let page t i = if i >= 0 && i < Dynarray.length t.pages then Some (Dynarray.get t.pages i) else None
let count t = Dynarray.length t.pages
let add_visible t i = if not (List.exists (Int.equal i) t.visible) then t.visible <- t.visible @ [ i ]
let remove_visible t i = t.visible <- List.filter (( <> ) i) t.visible
let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k
let list v = if Jv.is_none v then [] else Jv.to_list Fun.id v
let key (recolor : recolor option) = Option.map snd recolor
(* The window of the container: the page's, or a window of its own (the
   preview detached, see app_preview.ml) *)
let window_of el =
  let w = Jv.get (Jv.get (El.to_jv el) "ownerDocument") "defaultView" in
  if Jv.is_none w then Jv.global else w
let device_pixel_ratio el = let d = Jv.get (window_of el) "devicePixelRatio" in if Jv.is_none d then 1. else Jv.to_float d
let request_frame el f =
  Jv.to_int (Jv.call (window_of el) "requestAnimationFrame" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |])
let cancel_frame el id = ignore (Jv.call (window_of el) "cancelAnimationFrame" [| Jv.of_int id |])

let set_mode t mode = t.mode <- mode

let mode_js = function
  | Fit_width -> Jv.of_string "fit-width"
  | Fit_page -> Jv.of_string "fit-page"
  | Scale s -> Jv.of_float s

let mode_of v =
  if Js.Str.equal (Jv.typeof v) (Jstr.v "number") then Scale (Jv.to_float v)
  else match Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| v |]) |> Jstr.to_string with
    | "fit-width" -> Fit_width
    | "fit-page" -> Fit_page
    | _ -> Scale (Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| v |]))

(* The output: the pages of the viewer's document, the bytes of a page *)
let doc_pages t = t.viewer.doc.pages
let page_bytes bytes (p : Xdv.page) = Tarray.sub ~start:p.start ~stop:p.end_ bytes

let show_page t index =
  t.pending <- None;
  Dynarray.iteri (fun i page -> set_hidden page.el (i <> index)) t.pages

(* The page at the middle of the viewport *)
let track_page t =
  let n = count t in
  if t.single then begin
    t.current <- Int.min (Int.max 0 t.current) (n - 1);
    t.last <- float t.current;
    t.on_page t.current n
  end else begin
    let c = t.container in
    let scroll_top = num c "scrollTop" and client_height = num c "clientHeight" in
    let middle = scroll_top +. client_height /. 2. in
    (* Hidden, or just shown (see create): the place stays *)
    if client_height <> 0. && not t.hidden then begin
      let current = ref (if n > 0 then 0 else -1) in
      Dynarray.iteri (fun i p -> if offset_top p.el <= middle then current := i) t.pages;
      t.current <- !current;
      let bottom = scroll_top +. client_height in
      let last = ref !current in
      while !last + 1 < n && offset_top (Dynarray.get t.pages (!last + 1)).el < bottom do incr last done;
      t.last <- (match page t (n - 1) with
          | Some e when not (offset_top e.el +. offset_height e.el < bottom) -> float !last
          | _ -> Float.infinity);
      (* The page at the top, and how far down it: where to come back *)
      let rec top i =
        if i < n then
          let el = (Dynarray.get t.pages i).el in
          if offset_top el +. offset_height el > scroll_top then
            t.scroll_place <- Some (i, if offset_height el <> 0. then (scroll_top -. offset_top el) /. offset_height el else 0.)
          else top (i + 1) in
      top 0;
      t.on_page !current n
    end
  end

let resolve_scale t =
  let sizes = List.filter_map (fun p -> p.size) (Dynarray.to_list t.pages) in
  if List.is_empty sizes then t.scale
  else begin
    let width = List.fold_left (fun m (w, _) -> Float.max m w) Float.neg_infinity sizes *. css_px_per_bp in
    let avail_w = num t.container "clientWidth" -. 2. *. gap in
    match t.mode with
    | Fit_width -> Float.max 0.1 (avail_w /. width)
    | Fit_page ->
      let height = List.fold_left (fun m (_, h) -> Float.max m h) Float.neg_infinity sizes *. css_px_per_bp in
      let avail_h = num t.container "clientHeight" -. 2. *. gap in
      Float.max 0.1 (Float.min (avail_w /. width) (avail_h /. height))
    | Scale s -> s
  end

(* The size of a page in device pixels: as observed, unless it changed since
   (the observer comes after a new zoom), else estimated *)
let pixels_of page =
  let dpr = device_pixel_ratio page.el and r = Dom.rect page.el in
  (* (hidden, a slide drawn before it is shown: its size as laid out) *)
  let laid_out k =
    let x = Jv.to_float (Jv.apply (Jv.get Jv.global "parseFloat") [| Jv.get (Jv.get (jv page.el) "style") k |]) in
    if Float.is_nan x then 0. else x in
  let width = if r.width <> 0. then r.width else laid_out "width" in
  let height = if r.height <> 0. then r.height else laid_out "height" in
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
  let doc_pages = doc_pages t in
  let n_doc = Array.length doc_pages in
  (* Nearest pages first *)
  let over_index = Option.map (fun o -> o.index) t.override in
  let order =
    List.filter (fun i -> i < n_doc || (match over_index with Some j -> j = i | None -> false)) t.visible
    |> List.stable_sort (fun a b -> Int.compare (abs (a - t.current)) (abs (b - t.current))) in
  let rec go = function
    | [] -> finish (); Fut.return (Ok ())
    | i :: rest ->
      match page t i with
      | None -> go rest
      | Some page ->
        let o = match t.override with Some o when o.index = i -> Some o | _ -> None in
        let* o = match o with
          | Some o when i < n_doc && not (same_bytes o.base (page_bytes bytes doc_pages.(i))) ->
            (* laid out without drawing: the overlay is made again on it *)
            let viewer = t.viewer in
            let source_bytes = viewer.bytes and source_doc = viewer.doc in
            let layout =
              if source_bytes == bytes then Fut.map (function Ok l -> Some l | Error _ -> None) (Render.layout viewer i)
              else Fut.return None in
            Fut.map (fun layout ->
                let next = match layout, o.rebase with
                  | Some layout, Some rebase when viewer.bytes == source_bytes -> rebase i layout (source_bytes, source_doc)
                  | _ -> None in
                (match t.override with Some current when current == o -> t.override <- next | _ -> ());
                Ok next)
              layout
          | o -> Fut.return (Ok o) in
        let page_bytes = match o with None -> page_bytes bytes doc_pages.(i) | Some o -> o.page_bytes in
        let pixels = pixels_of page in
        (* (drawn again when objects it referred to are defined since: pgf's
           resources, at the end of a LuaTeX document) *)
        let objects = t.viewer.doc.store.objects in
        let defined = function Pdfobj.Num_ref n -> Pdfobj.Objects.mem objects (Some n) | Text_ref _ -> false in
        let up_to_date = match page.drawn with
          | Some d ->
            same_pixels (Some d.drawn_pixels) pixels && same_bytes (Some d.bytes) page_bytes
            && Option.equal String.equal d.colors (key t.recolor) && not (List.exists defined d.missing)
          | None -> false in
        if up_to_date then go rest
        else begin
          let canvas = match page.canvas with
            | Some c -> c
            | None ->
              let c = El.canvas [] in
              page.canvas <- Some c;
              El.append_children page.el [ c ];
              c in
          let render =
            try Render.render_page ~zoom:(Render.Zoom t.scale) ~pixels:(pixels.pw, pixels.ph)
                  ?source:(Option.map (fun o -> o.obytes, o.odoc) o) ?recolor:t.recolor t.viewer i (jv canvas)
            with e -> Fut.return (Error e) in
          Fut.bind render (fun result ->
              guard (fun () ->
                  let layout, missing = match result with
                    | Ok (r : Render.rendered) -> page.links <- r.page.plinks; Some r.page, r.missing
                    | Error e ->
                      page.links <- [||];
                      Console.error [ Jstr.v (Printf.sprintf "renderer: page %d:" (i + 1)); Render.error_value e ];
                      None, [] in
                  page.drawn <- Some { bytes = Tarray.slice page_bytes; drawn_pixels = pixels; missing; colors = key t.recolor };
                  if (match t.pending with Some p -> p = i | None -> false) then show_page t i;
                  match o with
                  | Some o ->
                    (match layout, o.on_drawn with Some l, Some f -> f l | _ -> ());
                    let still = match t.override with Some current -> current == o | None -> false in
                    if t.again && not still then Fut.return (Ok ()) else go rest
                  | None ->
                    (* the layout is that of the output now if the page did not change *)
                    let now = t.viewer.doc.pages in
                    let current = i < Array.length now && same_bytes (Some page_bytes) (page_bytes_of t.viewer.bytes now.(i)) in
                    t.on_draw i (if current then layout else None);
                    if t.again && t.bytes != bytes
                    then Fut.return (Ok ()) (* newer output *)
                    else go rest))
        end
  and page_bytes_of b p = page_bytes b p
  and finish () =
    (* (a slide that could not be drawn: shown all the same) *)
    Option.iter (show_page t) t.pending;
    (* Release the canvases of pages far from the viewport *)
    Dynarray.iteri (fun i page ->
        match page.canvas with
        | Some c when not (List.exists (Int.equal i) t.visible) ->
          El.remove c;
          page.canvas <- None;
          page.drawn <- None
        | _ -> ())
      t.pages in
  go order

(* Set the sizes of the placeholders, keeping the point at the top of the
   viewport (or under the pointer: anchor, an event or { clientX, clientY })
   in place. *)
and relayout ?anchor t =
  let c = t.container in
  let client k = Jv.to_float (Jv.get (Option.get anchor) k) in
  let y = if Option.is_none anchor then 0. else client "clientY" -. (Dom.rect c).top in
  let rec find = function
    | [] -> None
    | page :: rest ->
      let top = offset_top page.el -. num c "scrollTop" and h = offset_height page.el in
      if top +. h > y then Some (page, if h <> 0. then (y -. top) /. h else 0.) else find rest in
  let anchored = find (Dynarray.to_list t.pages) in
  let x =
    if Option.is_none anchor then None
    else
      let w = num c "scrollWidth" in
      Some ((num c "scrollLeft" +. client "clientX" -. (Dom.rect c).left) /. (if w = 0. then 1. else w)) in
  t.scale <- resolve_scale t;
  Dynarray.iter (fun page ->
      Option.iter (fun (w, h) ->
          Dom.style page.el "width" (Dom.px (w *. css_px_per_bp *. t.scale));
          Dom.style page.el "height" (Dom.px (h *. css_px_per_bp *. t.scale)))
        page.size)
    t.pages;
  Option.iter (fun (page, fraction) ->
      set_num c "scrollTop" (offset_top page.el +. fraction *. offset_height page.el -. y))
    anchored;
  Option.iter (fun x ->
      set_num c "scrollLeft" (x *. num c "scrollWidth" -. (client "clientX" -. (Dom.rect c).left)))
    x;
  t.on_zoom t.mode t.scale;
  ignore (schedule t)

let set_zoom ?anchor t mode =
  t.mode <- (match mode with Scale s -> Scale (Float.min 8. (Float.max 0.1 s)) | m -> m);
  relayout ?anchor t

let zoom_step t direction =
  let s = t.scale in
  let next =
    if direction > 0. then
      Option.value (List.find_opt (fun z -> z > s *. 1.01) zoom_steps) ~default:(List.nth zoom_steps (List.length zoom_steps - 1))
    else Option.value (List.find_opt (fun z -> z < s /. 1.01) (List.rev zoom_steps)) ~default:(List.hd zoom_steps) in
  set_zoom t (Scale next)

let show_only t index =
  let shown = List.filter (fun p -> not (Js.truthy (Jv.get (jv p.el) "hidden"))) (Dynarray.to_list t.pages) in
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
      set_num t.container "scrollTop" 0.
    end else set_num t.container "scrollTop" (offset_top page.el -. gap)

(* One page at a time, or all of them *)
let set_single t single =
  if single <> t.single then begin
    t.single <- single;
    El.set_class (Jstr.v "single") single t.container;
    if single then show_only t (Int.max 0 t.current)
    else begin
      Dynarray.iter (fun page -> set_hidden page.el false) t.pages;
      goto t t.current
    end
  end

(* The XDV changed: lay out the pages, then draw the visible ones.
   changed_from (None: unknown) is the first offset that changed since
   the last update. *)
let update ?changed_from t (bytes : Tarray.uint8) =
  t.bytes <- bytes;
  match Render.update ?changed_from t.viewer bytes with
  | exception err ->
    Console.error [ Jstr.v "renderer: invalid output:"; Render.error_value err ];
    schedule t
  | () ->
    let resized = ref false in
    Array.iteri (fun i (doc_page : Xdv.page) ->
        let page = match page t i with
          | Some page -> page
          | None ->
            let el = Dom.el ~cls:"page" "div" in
            Jv.set (Jv.get (jv el) "dataset") "index" (Jv.of_int i);
            set_hidden el (t.single && i <> t.current);
            El.append_children t.container [ el ];
            ignore (Jv.call t.observer "observe" [| jv el |]);
            (try ignore (Jv.call t.pixel_observer "observe"
                           [| jv el; Jv.obj [| "box", Jv.of_string "device-pixel-content-box" |] |])
             with Jv.Error _ -> ()); (* Safari: estimated (see pixels_of) *)
            let page = { el; canvas = None; size = None; pixels = None; drawn = None; links = [||] } in
            Dynarray.add_last t.pages page;
            page in
        let size = doc_page.size.width, doc_page.size.height in
        if not (match page.size with Some (w, h) -> w = fst size && h = snd size | None -> false) then begin
          page.size <- Some size;
          resized := true
        end)
      (doc_pages t);
    schedule ~resized:!resized t

(* Pages the output no longer has (the document is complete) *)
let trim t =
  let n = Array.length (doc_pages t) in
  while count t > n do
    let page = Dynarray.pop_last t.pages in
    ignore (Jv.call t.observer "unobserve" [| jv page.el |]);
    ignore (Jv.call t.pixel_observer "unobserve" [| jv page.el |]);
    El.remove page.el;
    remove_visible t (count t)
  done;
  if t.single && t.current >= count t then goto t (count t - 1);
  track_page t

(* The page under a client position, and the point there in bp *)
let point_at t client_x client_y =
  let rec go index =
    if index >= count t then None
    else
      let { el; size; _ } = Dynarray.get t.pages index in
      let r = Dom.rect el in
      match size with
      | Some (w, h) when not (client_y < r.top || client_y > r.bottom || client_x < r.left || client_x > r.right) ->
        Some (index, (client_x -. r.left) /. r.width *. w, (client_y -. r.top) /. r.height *. h)
      | _ -> go (index + 1) in
  go 0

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
      let k = match page.size with Some (_, h) -> offset_height page.el /. h | None -> 0. in
      set_num t.container "scrollTop" (Float.max 0. (offset_top page.el +. y *. k -. gap))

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
let reveal t page rects margin =
  if not (List.is_empty rects) then begin
    let c = t.container in
    let k = offset_height page.el /. snd (Option.get page.size) in
    let top = offset_top page.el +. List.fold_left (fun m (r : Xdv.rect) -> Float.min m r.y0) Float.infinity rects *. k in
    let bottom = offset_top page.el +. List.fold_left (fun m (r : Xdv.rect) -> Float.max m r.y1) Float.neg_infinity rects *. k in
    let scroll_top = num c "scrollTop" and client_height = num c "clientHeight" in
    if top < scroll_top +. margin || bottom > scroll_top +. client_height -. margin then
      set_num c "scrollTop" (Float.max 0. ((top +. bottom) /. 2. -. client_height /. 3.))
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
    reveal t page rects (num t.container "clientHeight" /. 6.)
  | _ -> ()

(* A lasting mark on rectangles of a page (the place of the cursor), or none
   (index None). With scroll, the preview scrolls if it is not on screen:
   focus, the rectangles to show (the caret of a selection), or rects. A
   caret is a rectangle of no width. *)
let mark ?(scroll = false) ?kind ?focus t index rects =
  match Option.bind index (page t) with
  | Some ({ size = Some _; _ } as page) ->
    t.mark_index <- index;
    List.iter (fun div -> Option.iter (fun k -> El.set_class (Jstr.v k) true div) kind)
      (place ~pad_x:(match kind with Some "caret" -> 0. | _ -> 1.5) t (Some page) rects "cursor-mark");
    if scroll && not t.single then reveal t page (Option.value focus ~default:rects) 0.
  | _ ->
    t.mark_index <- None;
    ignore (place t None [] "cursor-mark")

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
               mutable zoom : float option; mutable center : Jv.t }

let create container viewer ~on_page ~on_zoom ~on_link ~on_draw =
  let t = {
    container; viewer; on_page; on_zoom; on_link; on_draw; mode = Fit_width; scale = 1.;
    pages = Dynarray.create (); bytes = Tarray.create Tarray.Uint8 0; visible = []; current = -1; last = -1.;
    rendering = None; again = false; single = false; pending = None; recolor = None; wheel_time = 0.;
    override = None; mark_index = None; hidden = false; scroll_place = None;
    observer = Jv.null; pixel_observer = Jv.null; resize_observer = Jv.null;
    observe = ignore;
  } in
  let index_of target = Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| opt (Jv.get target "dataset") "index" |]) in
  let page_of target = let i = index_of target in if Float.is_integer i then page t (int_of_float i) else None in
  let ignore_schedule () = ignore (schedule t) in

  (* The observers, made in the window of the container (again when it
     moves to another window: see moved) *)
  let observe () =
    let win = window_of container in
    (* Pages within a screen of the viewport are drawn *)
    t.observer <- Jv.new' (Jv.get win "IntersectionObserver") [|
        Jv.callback ~arity:1 (fun entries ->
            List.iter (fun e ->
                let i = int_of_float (index_of (Jv.get e "target")) in
                if Js.truthy (Jv.get e "isIntersecting") then add_visible t i else remove_visible t i)
              (list entries);
            ignore_schedule ());
        Jv.obj [| "root", jv container; "rootMargin", Jv.of_string "100% 0px" |] |];

    (* The size of the pages in device pixels, as they are displayed: their
       canvas has this size, so that it is not resampled (which blurs it when
       devicePixelRatio is not an integer). Changes with the zoom of the
       browser or the scale of the screen too. *)
    t.pixel_observer <- Jv.new' (Jv.get win "ResizeObserver") [|
        Jv.callback ~arity:1 (fun entries ->
            let changed = ref false in
            List.iter (fun e ->
                let boxes = Jv.get e "devicePixelContentBoxSize" in
                let box = if Jv.is_none boxes then Jv.undefined else Jv.Jarray.get boxes 0 in
                match page_of (Jv.get e "target") with
                | Some page when not (Jv.is_none box) ->
                  page.pixels <- Some { pw = Jv.to_float (Jv.get box "inlineSize"); ph = Jv.to_float (Jv.get box "blockSize") };
                  (match page.drawn with
                   | Some d when not (same_pixels (Some d.drawn_pixels) (pixels_of page)) -> changed := true
                   | _ -> ())
                | _ -> ())
              (list entries);
            if !changed then ignore_schedule ()) |];

    (* Without that observer (Safari), a new devicePixelRatio *)
    let rec watch_ratio () =
      let media = Jv.call win "matchMedia"
          [| Jv.of_string ("(resolution: " ^ Js.num_str (device_pixel_ratio container) ^ "dppx)") |] in
      ignore (Jv.call media "addEventListener"
                [| Jv.of_string "change";
                   Jv.callback ~arity:1 (fun _ -> if window_of container == win then (watch_ratio (); ignore_schedule ()));
                   Jv.obj [| "once", Jv.true' |] |]) in
    watch_ratio ();

    (* The layout follows at the next frame: in the observer, pages made
       taller by fit-width bring a scrollbar, which narrows the container
       again in the same frame (a loop the browser complains about). Hidden
       (the editor only), the container loses its scroll position: shown
       again, the place kept by track_page is restored, once laid out (until
       then, pages have their former sizes: not tracked) *)
    let width = ref (num container "clientWidth") and height = ref (num container "clientHeight") in
    let frame = ref 0 in
    t.resize_observer <- Jv.new' (Jv.get win "ResizeObserver") [|
        Jv.callback ~arity:1 (fun _ ->
            if num container "clientHeight" = 0. then t.hidden <- true;
            cancel_frame container !frame;
            frame := request_frame container (fun _ ->
                if not (num container "clientWidth" = !width && num container "clientHeight" = !height) then begin
                  width := num container "clientWidth";
                  height := num container "clientHeight";
                  if !height <> 0. then begin
                    (match t.mode with Fit_width | Fit_page -> relayout t | Scale _ -> ());
                    if t.hidden then begin
                      t.hidden <- false;
                      Option.iter (fun (index, fraction) ->
                          Option.iter (fun page ->
                              set_num container "scrollTop" (offset_top page.el +. fraction *. offset_height page.el))
                            (page t index))
                        t.scroll_place;
                      track_page t
                    end
                  end
                end)) |];
    ignore (Jv.call t.resize_observer "observe" [| jv container |]);
    Dynarray.iter (fun page ->
        ignore (Jv.call t.observer "observe" [| jv page.el |]);
        try ignore (Jv.call t.pixel_observer "observe" [| jv page.el; Jv.obj [| "box", Jv.of_string "device-pixel-content-box" |] |])
        with Jv.Error _ -> ())
      t.pages in
  t.observe <- observe;
  observe ();

  Dom.on' ~opts:(Ev.listen_opts ~passive:true ()) container Ev.scroll (fun _ -> track_page t);

  let client e = let e = Ev.to_jv e in Jv.to_float (Jv.get e "clientX"), Jv.to_float (Jv.get e "clientY") in
  (* Links: a pointer over them, followed on a double-click (a click puts
     the caret there, as in the text around), or on a tap (touch screens:
     taps do not move the caret) *)
  Dom.on' container Ev.mousemove (fun e ->
      let x, y = client e in
      let link = link_at t x y in
      Dom.style container "cursor" (if Option.is_none link then "" else "pointer");
      Jv.set (jv container) "title" (match link with
          | None -> Jv.of_string ""
          | Some { action = Some (Uri uri); _ } when not (Jstr.is_empty uri) ->
            Jv.of_jstr (Jstr.append uri (Jstr.v " (double-click to open)"))
          | Some _ -> Jv.of_string "Double-click to follow"));
  Dom.on' container Ev.click (fun e ->
      let ev = Ev.to_jv e in
      if Jv.strict_equal (Jv.get ev "pointerType") (Jv.of_string "touch")
      && Jv.strict_equal (Jv.get ev "detail") (Jv.of_int 1) then
        let x, y = client e in
        Option.iter (fun (link : Xdv.link) -> t.on_link link.action) (link_at t x y));
  Dom.on' container Ev.dblclick (fun e ->
      let x, y = client e in
      Option.iter (fun (link : Xdv.link) -> t.on_link link.action) (link_at t x y));

  (* Ctrl + wheel (and pinch on touchpads) zooms. With a single page that
     fits, the wheel moves between pages. *)
  Dom.on' ~opts:(Ev.listen_opts ~passive:false ()) container Ev.wheel (fun e ->
      let ev = Ev.to_jv e in
      let delta_y = Jv.to_float (Jv.get ev "deltaY") in
      if Js.truthy (Jv.get ev "ctrlKey") then begin
        Ev.prevent_default e;
        set_zoom ~anchor:ev t (Scale (t.scale *. Float.exp (-. delta_y /. 300.)))
      end
      else if t.single && not (num container "scrollHeight" > num container "clientHeight" +. 1.)
              && delta_y <> 0. && not (Float.is_nan delta_y) then begin
        Ev.prevent_default e;
        let stamp = Jv.to_float (Jv.get ev "timeStamp") in
        if not (stamp -. t.wheel_time < 300.) then begin
          t.wheel_time <- stamp;
          goto t (t.current + if delta_y > 0. then 1 else -1)
        end
      end);

  (* Pinch zooms (the page itself does not, see touch-action). With one page
     at a time, a swipe moves between pages. *)
  let pinch = ref None and swipe = ref None in
  let touches e k = list (Jv.get (Ev.to_jv e) k) in
  let cx p = Jv.to_float (Jv.get p "clientX") and cy p = Jv.to_float (Jv.get p "clientY") in
  let spread = function a :: b :: _ -> Float.hypot (cx a -. cx b) (cy a -. cy b) | _ -> Float.nan in
  let event name = Ev.Type.create (Jstr.v name) in
  Dom.on' ~opts:(Ev.listen_opts ~passive:true ()) container (event "touchstart") (fun e ->
      let ts = touches e "touches" in
      if List.length ts = 2 then
        pinch := Some { spread = spread ts; pinch_scale = t.scale; frame = false; zoom = None; center = Jv.null };
      swipe := (match ts with
          | [ p ] when t.single -> Some (cx p, cy p, num container "scrollLeft")
          | _ -> None));
  Dom.on' ~opts:(Ev.listen_opts ~passive:false ()) container (event "touchmove") (fun e ->
      match !pinch, touches e "touches" with
      | Some p, ([ a; b ] as ts) ->
        Ev.prevent_default e;
        p.zoom <- Some (p.pinch_scale *. spread ts /. p.spread);
        p.center <- Jv.obj [| "clientX", Jv.of_float ((cx a +. cx b) /. 2.);
                              "clientY", Jv.of_float ((cy a +. cy b) /. 2.) |];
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
    if List.length (touches e "touches") < 2 then pinch := None;
    (match !swipe, touches e "changedTouches" with
     | Some (x, y, scroll), p :: _
       when Jv.strict_equal (Jv.get (Ev.to_jv e) "type") (Jv.of_string "touchend") && num container "scrollLeft" = scroll ->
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
  List.iter (fun o -> if not (Jv.is_none o) then ignore (Jv.call o "disconnect" [||]))
    [ t.observer; t.pixel_observer; t.resize_observer ];
  t.visible <- [];
  Dynarray.iter (fun page -> page.pixels <- None) t.pages;
  t.observe ();
  ignore (schedule ~resized:true t)
