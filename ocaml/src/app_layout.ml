(* (A port of a section of the script of index.html.) *)

open Brr
open App

let layout_key = "texpresso.layout"

(* (filesHidden: the files folded away in the wide layout) *)
let defaults () =
  Json_value.(obj [ "sidebar", null; "split", of_float 0.5; "splitRows", of_float 0.5; "bottom", null;
                    "view", null; "panes", of_string "both"; "filesHidden", of_bool false ])

(* (JSON as it is kept: the keys of the defaults, then any other, in their
   order) *)
let layout = lazy (
  let layout = defaults () in
  (match Option.bind (Local_storage.get_item layout_key) Json_value.parse with
   | Some stored -> Json_value.assign_into layout [ stored ]
   | None -> ());
  let is_ k s = Json_value.equal_jstr (Json_value.get layout k) (v s) in
  (* (saved before: the preview hidden or not) *)
  if Json_value.equal (Json_value.get layout "preview") (Json_value.of_bool false) && is_ "panes" "both" then
    Json_value.set layout "panes" (Json_value.of_string "edit");
  Json_value.delete layout (v "preview");
  if not (List.exists (is_ "panes") [ "edit"; "both"; "pdf" ]) then
    Json_value.set layout "panes" (Json_value.of_string "both");
  layout)
let l () = Lazy.force layout
let lget k = Json_value.get (l ()) k
let lset k x = Json_value.set (l ()) k x
let lfloat k = Json_value.as_float (lget k)
let is x s = Json_value.equal_jstr x (v s)

let panes () = Jstr.to_string (Json_value.as_jstr (lget "panes"))
let files_hidden () = Json_value.truthy (lget "filesHidden")
let set_side side = lset "side" (Json_value.of_jstr side)
let side_is s = is (lget "side") s

let body () = Document.body G.document
let main_el () = Option.get (El.find_first_by_selector (v "main"))
let header () = Option.get (El.find_first_by_selector (v "header"))
let offset_w e = float (El.offset_w e)
let offset_h e = float (El.offset_h e)
let clamp x lo hi = Float.min (Float.max x lo) (Float.max lo hi)

let limit_sidebar w = clamp w 120. (El.inner_w (main_el ()) *. 0.4)
let limit_split f = clamp f 0.15 0.85
let limit_bottom h = clamp h 60. (El.inner_h (el "editor") -. 120.)

let mode = ref "wide"
let orient = ref "cols"
let view : string option ref = ref None (* files, edit, both or pdf *)
(* o = Some s *)
let some_is s o = match o with Some x -> String.equal x s | None -> false
let view_is s = some_is s !view

let swap () = Settings.get (settings ()) Settings.swap
(* f is the editor's: the preview comes first when swapped *)
let fraction f =
  let f = if swap () then 1. -. f else f in
  Printf.sprintf "minmax(0, %sfr) minmax(0, %sfr)" (Js.num_str f) (Js.num_str (1. -. f))

let save_layout () = Local_storage.set_item layout_key (Json_value.stringify (l ()))

(* (the data attributes of the body: dataset.k) *)
let set_data k x = El.set_at (v ("data-" ^ k)) (Some (v x)) (body ())
let delete_data k = El.set_at (v ("data-" ^ k)) None (body ())
let has_class c e = El.class' (v c) e
let pressed b on = El.set_at (v "aria-pressed") (Some (v (if on then "true" else "false"))) b
let str_opt x = if Json_value.is_none x then None else Some (Jstr.to_string (Json_value.as_jstr x))

(* The button of the files: at the left of the pane at the left (the
   editor, or the preview when alone or swapped), in the header on the
   smallest screens (where the files are a view of their own) *)
let drawer_home = lazy (Option.get (El.next_sibling (el "drawer")))
let place_drawer both panes =
  let bar =
    if !mode = "single" then None
    else Some (if (if both then swap () else panes = "pdf") then el "preview-bar" else el "editor-bar") in
  match bar with
  | None -> El.insert_siblings `Before (Lazy.force drawer_home) [ el "drawer" ]
  | Some bar ->
    if not (match El.children ~only_els:true bar with first :: _ -> first == el "drawer" | [] -> false) then
      El.prepend_children bar [ el "drawer" ]

let apply_layout () =
  let body = body () in
  let w = Dom.inner_width () and h = Dom.inner_height () in
  mode := (if w >= 1100. then "wide" else if w >= 700. then "compact" else "single");
  orient := (if !mode = "wide" || (!mode = "compact" && w > h) then "cols" else "rows");
  set_data "layout" !mode;
  (* (the preview detached: the editor only) *)
  let panes = if !preview_detached then "edit" else panes () in
  El.set_class (v "preview-detached") !preview_detached body;
  if !mode = "wide" then begin
    delete_data "orient";
    delete_data "view";
    set_data "panes" panes;
    El.set_class (v "drawer") false body
  end else begin
    delete_data "panes";
    set_data "orient" !orient;
    (* Files is a pane of its own only on the smallest screens *)
    if Option.is_none !view || (view_is "both" && !mode = "single") || (view_is "files" && !mode = "compact") then
      view := Some (if !mode = "single" then (if is (lget "view") "pdf" then "pdf" else "edit")
                    else Option.value ~default:"both" (str_opt (lget "view")));
    let current = Option.get !view in
    let current = if !preview_detached && current <> "files" then "edit" else current in
    set_data "view" current;
    List.iter (fun b ->
        let bv = Option.map Jstr.to_string (Dom.data b "view") in
        let shown = if !preview_detached && current = "edit" then "window" else current in
        pressed b (some_is shown bv || (some_is "files" bv && has_class "drawer" body)))
      (Dom.query_all body "#views button")
  end;
  El.set_inline_style (v "--header") (v (Js.num_str (float (El.offset_h (header ()))) ^ "px")) (Document.root G.document);
  let sidebar = if Json_value.equal (lget "sidebar") Json_value.null then "13rem" else Dom.px (limit_sidebar (lfloat "sidebar")) in
  let both = if !mode = "wide" then panes = "both" else view_is "both" && not !preview_detached in
  List.iter (fun b -> pressed b (some_is (if !preview_detached then "window" else panes) (Option.map Jstr.to_string (Dom.data b "panes"))))
    (Dom.query_all body "#panes button");
  let files = !mode = "wide" && not (files_hidden ()) in
  El.set_class (v "files-hidden") (not files) body;
  place_drawer both (if !mode = "wide" then panes else Option.value ~default:"" !view);
  El.set_at (v "aria-expanded")
    (Some (v (if (if !mode = "wide" then files else if !mode = "compact" then has_class "drawer" body else view_is "files")
              then "true" else "false"))) (el "drawer");
  let split k = limit_split (lfloat k) in
  let main = main_el () in
  Dom.style main "gridTemplateColumns"
    (if !mode = "wide" then (if files then sidebar ^ " " else "") ^ (if both then fraction (split "split") else "minmax(0, 1fr)")
     else if both && !orient = "cols" then fraction (split "split") else "minmax(0, 1fr)");
  Dom.style main "gridTemplateRows" (if both && !orient = "rows" then fraction (split "splitRows") else "");
  Dom.style (el "bottom") "height"
    (if Json_value.equal (lget "bottom") Json_value.null then "" else Dom.px (limit_bottom (lfloat "bottom")))

let request_measure () =
  ignore (G.request_animation_frame (fun _ -> Cm.request_measure (editor ())))

let toggle_drawer ?openning () =
  let body = body () in
  let open_ = match openning with Some o -> o | None -> not (has_class "drawer" body) in
  El.set_class (v "drawer") (open_ && !mode = "compact") body;
  apply_layout ()

let set_view v' =
  (* (the preview in a window: as Window of the wide layout, see set_panes) *)
  if v' = "window" then (if not !preview_detached then !detach_preview true)
  else if v' = "files" && !mode = "compact" then toggle_drawer ()
  else begin
    view := Some v';
    if v' <> "files" then begin
      lset "view" (Json_value.of_string v');
      save_layout ()
    end;
    if !preview_detached && v' <> "files" then !detach_preview false;
    toggle_drawer ~openning:false ();
    if v' = "edit" || v' = "both" then request_measure ()
  end

(* The panes of the wide layout: 'edit', 'both' or 'pdf'; or 'window', the
   preview in a window of its own (not kept: opening a window needs a
   click), the editor here *)
let set_panes panes =
  if panes = "window" then (if not !preview_detached then !detach_preview true)
  else begin
  lset "panes" (Json_value.of_string panes);
  save_layout ();
  if !preview_detached then !detach_preview false else apply_layout ();
  if panes <> "pdf" then request_measure ();
  if panes = "edit" then Cm.View.focus (editor ())
  end

(* Show the editor or the preview, if hidden *)
let reveal pane =
  toggle_drawer ~openning:false ();
  if !preview_detached && pane <> "edit" then !focus_preview_window ()
  else if !mode = "wide" then begin
    let panes = panes () in
    if panes <> "both" && panes <> pane then set_panes "both"
  end else if not (view_is "both" || view_is pane) then
    set_view (if !mode = "compact" then "both" else pane)

(* The files: folded away or back (wide), the drawer, or their view *)
let toggle_files ?show () =
  if !mode = "wide" then begin
    lset "filesHidden" (Json_value.of_bool (not (match show with Some s -> s | None -> files_hidden ())));
    save_layout ();
    apply_layout ();
    request_measure ()
  end else if !mode = "compact" then toggle_drawer ?openning:show ()
  else
    set_view (if (match show with Some s -> s | None -> not (view_is "files")) then "files"
              else Option.value ~default:"edit" (str_opt (lget "view")))

(* A handle sets a size from the pointer position (or the arrow keys) *)
let splitter el' axis_of size set =
  let start = ref None and axis = ref "" in
  let ev ty f = Dom.on' el' ty f in
  let m e = let e = Ev.Pointer.as_mouse (Ev.as_type e) in if !axis = "cols" then Ev.Mouse.client_x e else Ev.Mouse.client_y e in
  ev Ev.pointerdown (fun e ->
      if Ev.Mouse.button (Ev.Pointer.as_mouse (Ev.as_type e)) = 0 then begin
        Ev.prevent_default e;
        ignore (Js_error.catch (fun () -> Dom_more.set_pointer_capture el' (Ev.Pointer.id (Ev.as_type e))));
        axis := axis_of ();
        start := Some (m e, size ());
        El.set_class (v "dragging") true el';
        El.set_class (v "resizing") true (body ());
        El.set_class (v !axis) true (body ())
      end);
  ev Ev.pointermove (fun e ->
      match !start with
      | None -> ()
      | Some (pos, size) ->
        set (size +. m e -. pos);
        apply_layout ());
  let end_ _ =
    if Option.is_some !start then begin
      start := None;
      El.set_class (v "dragging") false el';
      El.set_class (v "resizing") false (body ());
      El.set_class (v !axis) false (body ());
      save_layout ()
    end in
  ev Ev.pointerup end_;
  ev Ev.pointercancel end_;
  Dom.on' el' Ev.keydown (fun e ->
      let step = match Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) with
        | "ArrowLeft" | "ArrowUp" -> Some (-16.) | "ArrowRight" | "ArrowDown" -> Some 16. | _ -> None in
      Option.iter (fun step ->
          Ev.prevent_default e;
          set (size () +. step);
          apply_layout ();
          save_layout ()) step)

(* On-screen keyboards: the page is laid out above them, with a bar of the
   keys TeX needs, which they hide (\ { } $...). Nothing changes with a
   hardware keyboard. *)
let set_keyboard height =
  let height = Float.max 0. (Js.round height) in
  El.set_inline_style (v "--keyboard") (v (Dom.px height)) (Document.root G.document);
  El.set_class (v "keyboard") (height > 80.) (body ());
  if height <> 0. then Dom_views.scroll_to 0. 0.;
  apply_layout ()

(* Pairs go around the selection *)
let type_key key =
  let chars = Js.chars key in
  let open_, close = if Jstr.length key = 2 then chars.(0), chars.(1) else key, Jstr.empty in
  let n = Jstr.length open_ in
  Cm.change_by_range ~user_event:"input.type" ~scroll_into_view:true (editor ()) (fun range ->
      let module S = Cm.Selection in
      [ { Cm.from = S.from range; to_ = None; insert = open_ }; { from = S.to_ range; to_ = None; insert = close } ],
      S.range (S.anchor range + n) (S.head range + n))

(* The deployment, by the first name of its host: edit (the release), test,
   preprod, or another (locally) *)
let host_first () =
  let host = Jstr.to_string (Uri.host (Window.location G.window)) in
  match String.index_opt host '.' with Some i -> String.sub host 0 i | None -> host

let is_release () = String.equal (host_first ()) "edit"

let setup () =
  ignore (l ());
  ignore (Lazy.force drawer_home);
  (* The label of the deployment *)
  (let channel = match host_first () with
     | "edit" -> Some ("beta", "TeXpresso is in beta: keep a copy of your projects (sync with a folder, Dropbox or GitHub, or download them)")
     | "test" -> Some ("test", "A test version of TeXpresso, where changes are tried before they reach edit.texpresso.app: its projects are not those of edit.texpresso.app")
     | "preprod" -> Some ("preprod", "The version of TeXpresso about to be released")
     | _ -> None in
   Option.iter (fun (label, title) ->
       let c = el "channel" in
       Dom.set_text c (v label);
       El.set_at (v "title") (Some (v title)) c;
       El.set_prop El.Prop.hidden false c) channel);
  let body = body () in
  List.iter (fun b -> Dom.on' b Ev.click (fun _ -> set_panes (Jstr.to_string (Option.get (Dom.data b "panes")))))
    (Dom.query_all body "#panes button");
  List.iter (fun b -> Dom.on' b Ev.click (fun _ -> set_view (Jstr.to_string (Option.get (Dom.data b "view")))))
    (Dom.query_all body "#views button");
  Dom.on' (el "drawer") Ev.click (fun _ -> toggle_files ());
  (* Taps outside the drawer close it *)
  Dom.on' (main_el ()) (Ev.Type.void (v "pointerdown")) (fun e ->
      if has_class "drawer" body
      && not (match Dom.target e with Some t -> Dom_more.contains (el "sidebar") t | None -> false) then
        toggle_drawer ~openning:false ());
  Dom.on' (el "more") Ev.click (fun _ ->
      let header = header () in
      let open_ = not (El.class' (v "more") header) in
      El.set_class (v "more") open_ header;
      El.set_at (v "aria-expanded") (Some (v (if open_ then "true" else "false"))) (el "more");
      apply_layout ());
  (* The details of the status, without a pointer to hover it *)
  let status = el "status" in
  Dom.on' status Ev.click (fun _ ->
      notify ~is_error:(has_class "error" status) (El.prop El.Prop.title status));
  let sidebar = el "sidebar" and editor_el = el "editor" and bottom = el "bottom" in
  splitter (el "split-sidebar") (fun () -> "cols") (fun () -> offset_w sidebar)
    (fun w -> lset "sidebar" (Json_value.of_float (limit_sidebar w)));
  (* The editor's width (or height), as a fraction of the editor and the
     preview (on the other side of the editor when swapped: moves the
     other way) *)
  let swap_sign () = if swap () then -1. else 1. in
  splitter (el "split-editor") (fun () -> !orient)
    (fun () -> swap_sign () *. (if !orient = "cols" then offset_w editor_el else offset_h editor_el))
    (fun w ->
       let w = w *. swap_sign () in
       if !orient = "cols" then lset "split" (Json_value.of_float (limit_split (w /. (offset_w editor_el +. offset_w (el "preview")))))
       else lset "splitRows" (Json_value.of_float (limit_split (w /. (offset_h editor_el +. offset_h (el "preview"))))));
  (* The bottom pane grows upwards *)
  splitter (el "split-bottom") (fun () -> "rows") (fun () -> -. offset_h bottom)
    (fun h -> lset "bottom" (Json_value.of_float (limit_bottom (-. h))));
  List.iter (fun (id, key) ->
      Dom.on' (el id) Ev.dblclick (fun _ ->
          let k = if key = "split" && !orient = "rows" then "splitRows" else key in
          lset k (Json_value.get (defaults ()) k);
          apply_layout ();
          save_layout ()))
    [ "split-sidebar", "sidebar"; "split-editor", "split"; "split-bottom", "bottom" ];
  apply_layout ();
  ignore (Ev.listen Ev.resize (fun _ -> apply_layout ()) (Window.as_target G.window));
  (* Safari zooms the page with pinch gestures despite user-scalable=no
     (touch-action stops them in recent versions) *)
  List.iter (fun ty ->
      ignore (Ev.listen ~opts:(Ev.listen_opts ~passive:false ()) (Ev.Type.void (v ty)) Ev.prevent_default
                (Document.as_target G.document)))
    [ "gesturestart"; "gesturechange" ];
  if not (Viewport.virtual_keyboard set_keyboard) then begin
    match Viewport.Visual.get () with
    | Some vv when Window.matches_media G.window (v "(pointer: coarse)") ->
      (* Safari: the keyboard shrinks the visual viewport only *)
      Viewport.Visual.on_resize vv (fun () ->
          set_keyboard (Dom.inner_height () -. Viewport.Visual.height vv -. Viewport.Visual.offset_top vv))
    | _ -> ()
  end;
  Dom.on' (el "source") (Ev.Type.void (v "focusin")) (fun _ -> El.set_class (v "editing") true body);
  Dom.on' (el "source") (Ev.Type.void (v "focusout")) (fun _ -> El.set_class (v "editing") false body);
  let keys = List.map (fun k -> k, k, (fun () -> type_key (v k))) [ "\\"; "{}"; "[]"; "$"; "^"; "_"; "&"; "%"; "~"; "#" ]
             @ [ "⇥", "Show this line in the preview", (fun () -> ignore (hooks.show_in_preview ())) ] in
  List.iter (fun (key, title, f) ->
      let b = Dom.el "button" in
      Dom.set_text b (v key);
      El.set_prop El.Prop.title (v title) b;
      El.set_prop (El.Prop.int (v "tabIndex")) (-1) b;
      Dom.on' b (Ev.Type.void (v "pointerdown")) (fun e -> Ev.prevent_default e); (* keeps the focus, and the keyboard *)
      Dom.on' b Ev.click (fun _ -> f ());
      El.append_children (el "keys") [ b ])
    keys
