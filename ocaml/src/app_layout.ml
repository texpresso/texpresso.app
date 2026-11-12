(* (A port of a section of the script of index.html.) *)

open Brr
open App
open App_jv

let layout_key = "texpresso.layout"

(* (filesHidden: the files folded away in the wide layout) *)
let defaults () =
  Jv.obj [| "sidebar", Jv.null; "split", Jv.of_float 0.5; "splitRows", Jv.of_float 0.5; "bottom", Jv.null;
            "view", Jv.null; "panes", Jv.of_string "both"; "filesHidden", Jv.false' |]

let layout = lazy (
  let layout = defaults () in
  (try
     let stored = match Local_storage.get_item layout_key with
       | Some s -> Jv.call Dom.json "parse" [| Jv.of_jstr s |] | None -> Jv.null in
     ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| layout; if Jv.is_none stored then Jv.obj [||] else stored |])
   with Jv.Error _ -> ());
  (* (saved before: the preview hidden or not) *)
  if Jv.strict_equal (Jv.get layout "preview") Jv.false' && Jv.strict_equal (Jv.get layout "panes") (Jv.of_string "both") then
    Jv.set layout "panes" (Jv.of_string "edit");
  ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| layout; Jv.of_string "preview" |]);
  if not (List.exists (fun p -> Jv.strict_equal (Jv.get layout "panes") (Jv.of_string p)) [ "edit"; "both"; "pdf" ]) then
    Jv.set layout "panes" (Jv.of_string "both");
  layout)
let l () = Lazy.force layout
let lget k = Jv.get (l ()) k
let lset k x = Jv.set (l ()) k x
let is x s = Jv.strict_equal x (Jv.of_string s)

let document () = Jv.get Jv.global "document"
let body () = Document.body G.document
let main_el () = El.of_jv (Jv.call (document ()) "querySelector" [| Jv.of_string "main" |])
let num e k = Jv.to_float (Dom.get_prop e k)
let clamp x lo hi = Float.min (Float.max x lo) (Float.max lo hi)

let limit_sidebar w = clamp w 120. (num (main_el ()) "clientWidth" *. 0.4)
let limit_split f = clamp f 0.15 0.85
let limit_bottom h = clamp h 60. (num (el "editor") "clientHeight" -. 120.)

let mode = ref "wide"
let orient = ref "cols"
let view : string option ref = ref None (* files, edit, both or pdf *)
(* o = Some s *)
let some_is s o = match o with Some x -> String.equal x s | None -> false
let view_is s = some_is s !view

let swap () = Option.value ~default:false (settings ()).swap
(* f is the editor's: the preview comes first when swapped *)
let fraction f =
  let f = if swap () then 1. -. f else f in
  Printf.sprintf "minmax(0, %sfr) minmax(0, %sfr)" (Js.num_str f) (Js.num_str (1. -. f))

let save_layout () = try Local_storage.set_item layout_key (Jv.to_jstr (Jv.call Dom.json "stringify" [| l () |])) with Jv.Error _ -> ()

let dataset () = Dom.get_prop (body ()) "dataset"
let set_data k x = Jv.set (dataset ()) k (Jv.of_string x)
let delete_data k = ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| dataset (); Jv.of_string k |])
let has_class c e = El.class' (v c) e
let pressed b on = El.set_at (v "aria-pressed") (Some (v (if on then "true" else "false"))) b
let str_opt x = if Jv.is_none x then None else Some (Jv.to_string x)

(* The button of the files: at the left of the pane at the left (the
   editor, or the preview when alone or swapped), in the header on the
   smallest screens (where the files are a view of their own) *)
let drawer_home = lazy (El.of_jv (Dom.get_prop (el "drawer") "nextElementSibling"))
let place_drawer both panes =
  let bar =
    if !mode = "single" then None
    else Some (if (if both then swap () else panes = "pdf") then el "preview-bar" else el "editor-bar") in
  match bar with
  | None -> El.insert_siblings `Before (Lazy.force drawer_home) [ el "drawer" ]
  | Some bar ->
    if not (Jv.strict_equal (Dom.get_prop bar "firstElementChild") (El.to_jv (el "drawer"))) then
      El.prepend_children bar [ el "drawer" ]

let apply_layout () =
  let body = body () in
  let w = Dom.inner_width () and h = Dom.inner_height () in
  mode := (if w >= 1100. then "wide" else if w >= 700. then "compact" else "single");
  orient := (if !mode = "wide" || (!mode = "compact" && w > h) then "cols" else "rows");
  set_data "layout" !mode;
  (* (the preview detached: the editor only) *)
  let panes = if !preview_detached then "edit" else Jv.to_string (lget "panes") in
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
  let header = Jv.call (document ()) "querySelector" [| Jv.of_string "header" |] in
  ignore (Jv.call (Jv.get (Jv.get (document ()) "documentElement") "style") "setProperty"
            [| Jv.of_string "--header"; Jv.of_string (Js.num_str (Jv.to_float (Jv.get header "offsetHeight")) ^ "px") |]);
  let sidebar = if Jv.is_null (lget "sidebar") then "13rem" else Dom.px (limit_sidebar (Jv.to_float (lget "sidebar"))) in
  let both = if !mode = "wide" then panes = "both" else view_is "both" && not !preview_detached in
  List.iter (fun b -> pressed b (some_is (if !preview_detached then "window" else panes) (Option.map Jstr.to_string (Dom.data b "panes"))))
    (Dom.query_all body "#panes button");
  let files = !mode = "wide" && not (Js.truthy (lget "filesHidden")) in
  El.set_class (v "files-hidden") (not files) body;
  place_drawer both (if !mode = "wide" then panes else Option.value ~default:"" !view);
  El.set_at (v "aria-expanded")
    (Some (v (if (if !mode = "wide" then files else if !mode = "compact" then has_class "drawer" body else view_is "files")
              then "true" else "false"))) (el "drawer");
  let split k = limit_split (Jv.to_float (lget k)) in
  let main = main_el () in
  Dom.style main "gridTemplateColumns"
    (if !mode = "wide" then (if files then sidebar ^ " " else "") ^ (if both then fraction (split "split") else "minmax(0, 1fr)")
     else if both && !orient = "cols" then fraction (split "split") else "minmax(0, 1fr)");
  Dom.style main "gridTemplateRows" (if both && !orient = "rows" then fraction (split "splitRows") else "");
  Dom.style (el "bottom") "height"
    (if Jv.is_null (lget "bottom") then "" else Dom.px (limit_bottom (Jv.to_float (lget "bottom"))))

let request_measure () =
  ignore (G.request_animation_frame (fun _ -> ignore (Jv.call (editor ()) "requestMeasure" [||])))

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
      lset "view" (Jv.of_string v');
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
  lset "panes" (Jv.of_string panes);
  save_layout ();
  if !preview_detached then !detach_preview false else apply_layout ();
  if panes <> "pdf" then request_measure ();
  if panes = "edit" then ignore (Jv.call (editor ()) "focus" [||])
  end

(* Show the editor or the preview, if hidden *)
let reveal pane =
  toggle_drawer ~openning:false ();
  if !preview_detached && pane <> "edit" then !focus_preview_window ()
  else if !mode = "wide" then begin
    let panes = Jv.to_string (lget "panes") in
    if panes <> "both" && panes <> pane then set_panes "both"
  end else if not (view_is "both" || view_is pane) then
    set_view (if !mode = "compact" then "both" else pane)

(* The files: folded away or back (wide), the drawer, or their view *)
let toggle_files ?show () =
  if !mode = "wide" then begin
    lset "filesHidden" (Jv.of_bool (not (match show with Some s -> s | None -> Js.truthy (lget "filesHidden"))));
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
  let ev name f = Dom.on' el' (Ev.Type.void (v name)) f in
  let m e k = Jv.to_float (Jv.get (Ev.to_jv e) k) in
  ev "pointerdown" (fun e ->
      if Jv.to_int (Jv.get (Ev.to_jv e) "button") = 0 then begin
        Ev.prevent_default e;
        (try ignore (Jv.call (El.to_jv el') "setPointerCapture" [| Jv.get (Ev.to_jv e) "pointerId" |]) with Jv.Error _ -> ());
        axis := axis_of ();
        start := Some ((if !axis = "cols" then m e "clientX" else m e "clientY"), size ());
        El.set_class (v "dragging") true el';
        El.set_class (v "resizing") true (body ());
        El.set_class (v !axis) true (body ())
      end);
  ev "pointermove" (fun e ->
      match !start with
      | None -> ()
      | Some (pos, size) ->
        set (size +. (if !axis = "cols" then m e "clientX" else m e "clientY") -. pos);
        apply_layout ());
  let end_ _ =
    if Option.is_some !start then begin
      start := None;
      El.set_class (v "dragging") false el';
      El.set_class (v "resizing") false (body ());
      El.set_class (v !axis) false (body ());
      save_layout ()
    end in
  ev "pointerup" end_;
  ev "pointercancel" end_;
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
  let height = Float.max 0. (Jv.to_float (Jv.call (Jv.get Jv.global "Math") "round" [| Jv.of_float height |])) in
  ignore (Jv.call (Jv.get (Jv.get (document ()) "documentElement") "style") "setProperty"
            [| Jv.of_string "--keyboard"; Jv.of_string (Dom.px height) |]);
  El.set_class (v "keyboard") (height > 80.) (body ());
  if height <> 0. then ignore (Jv.call Jv.global "scrollTo" [| Jv.of_int 0; Jv.of_int 0 |]);
  apply_layout ()

(* Pairs go around the selection *)
let type_key key =
  let chars = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.of_jstr key |]) in
  let open_, close = if Jstr.length key = 2 then List.nth chars 0, List.nth chars 1 else key, Jstr.empty in
  let editor = editor () in
  let n = Jstr.length open_ in
  let selection = Cm_jv.get "EditorSelection" in
  let spec = Jv.call (Jv.get editor "state") "changeByRange" [| Jv.callback ~arity:1 (fun range ->
      let i k = Jv.to_int (Jv.get range k) in
      Jv.obj [| "changes", Jv.of_list Fun.id [ Jv.obj [| "from", Jv.of_int (i "from"); "insert", Jv.of_jstr open_ |];
                                               Jv.obj [| "from", Jv.of_int (i "to"); "insert", Jv.of_jstr close |] ];
                "range", Jv.call selection "range" [| Jv.of_int (i "anchor" + n); Jv.of_int (i "head" + n) |] |]) |] in
  ignore (Jv.call editor "dispatch" [| Js.merge spec (Jv.obj [| "userEvent", Jv.of_string "input.type";
                                                               "scrollIntoView", Jv.true' |]) |])

let setup () =
  ignore (l ());
  ignore (Lazy.force drawer_home);
  (* The label of the deployment, by the first name of its host *)
  (let host = Jstr.to_string (Jv.to_jstr (Jv.get (Jv.get Jv.global "location") "hostname")) in
   let first = match String.index_opt host '.' with Some i -> String.sub host 0 i | None -> host in
   let channel = match first with
     | "edit" -> Some ("beta", "TeXpresso is in beta: keep a copy of your projects (sync with a folder, Dropbox or GitHub, or download them)")
     | "test" -> Some ("test", "A test version of TeXpresso, where changes are tried before they reach edit.texpresso.app: its projects are not those of edit.texpresso.app")
     | "preprod" -> Some ("preprod", "The version of TeXpresso about to be released")
     | _ -> None in
   Option.iter (fun (label, title) ->
       let c = el "channel" in
       Dom.set_text c (v label);
       El.set_at (v "title") (Some (v title)) c;
       Dom.set_prop c "hidden" Jv.false') channel);
  let body = body () in
  List.iter (fun b -> Dom.on' b Ev.click (fun _ -> set_panes (Jstr.to_string (Option.get (Dom.data b "panes")))))
    (Dom.query_all body "#panes button");
  List.iter (fun b -> Dom.on' b Ev.click (fun _ -> set_view (Jstr.to_string (Option.get (Dom.data b "view")))))
    (Dom.query_all body "#views button");
  Dom.on' (el "drawer") Ev.click (fun _ -> toggle_files ());
  (* Taps outside the drawer close it *)
  Dom.on' (main_el ()) (Ev.Type.void (v "pointerdown")) (fun e ->
      if has_class "drawer" body
      && not (Jv.to_bool (Jv.call (El.to_jv (el "sidebar")) "contains" [| Jv.repr (Ev.target e) |])) then
        toggle_drawer ~openning:false ());
  Dom.on' (el "more") Ev.click (fun _ ->
      let header = Jv.call (document ()) "querySelector" [| Jv.of_string "header" |] in
      let open_ = Jv.to_bool (Jv.call (Jv.get header "classList") "toggle" [| Jv.of_string "more" |]) in
      El.set_at (v "aria-expanded") (Some (v (if open_ then "true" else "false"))) (el "more");
      apply_layout ());
  (* The details of the status, without a pointer to hover it *)
  let status = el "status" in
  Dom.on' status Ev.click (fun _ ->
      notify ~is_error:(has_class "error" status) (Jv.to_jstr (Dom.get_prop status "title")));
  let sidebar = el "sidebar" and editor_el = el "editor" and bottom = el "bottom" in
  splitter (el "split-sidebar") (fun () -> "cols") (fun () -> num sidebar "offsetWidth")
    (fun w -> lset "sidebar" (Jv.of_float (limit_sidebar w)));
  (* The editor's width (or height), as a fraction of the editor and the
     preview (on the other side of the editor when swapped: moves the
     other way) *)
  let swap_sign () = if swap () then -1. else 1. in
  splitter (el "split-editor") (fun () -> !orient)
    (fun () -> swap_sign () *. (if !orient = "cols" then num editor_el "offsetWidth" else num editor_el "offsetHeight"))
    (fun w ->
       let w = w *. swap_sign () in
       if !orient = "cols" then lset "split" (Jv.of_float (limit_split (w /. (num editor_el "offsetWidth" +. num (el "preview") "offsetWidth"))))
       else lset "splitRows" (Jv.of_float (limit_split (w /. (num editor_el "offsetHeight" +. num (el "preview") "offsetHeight")))));
  (* The bottom pane grows upwards *)
  splitter (el "split-bottom") (fun () -> "rows") (fun () -> -. num bottom "offsetHeight")
    (fun h -> lset "bottom" (Jv.of_float (limit_bottom (-. h))));
  List.iter (fun (id, key) ->
      Dom.on' (el id) Ev.dblclick (fun _ ->
          let k = if key = "split" && !orient = "rows" then "splitRows" else key in
          lset k (Jv.get (defaults ()) k);
          apply_layout ();
          save_layout ()))
    [ "split-sidebar", "sidebar"; "split-editor", "split"; "split-bottom", "bottom" ];
  apply_layout ();
  ignore (Ev.listen Ev.resize (fun _ -> apply_layout ()) (Window.as_target G.window));
  (* Safari zooms the page with pinch gestures despite user-scalable=no
     (touch-action stops them in recent versions) *)
  List.iter (fun ty ->
      ignore (Jv.call (document ()) "addEventListener"
                [| Jv.of_string ty; Jv.callback ~arity:1 (fun e -> ignore (Jv.call e "preventDefault" [||]); Jv.undefined);
                   Jv.obj [| "passive", Jv.false' |] |]))
    [ "gesturestart"; "gesturechange" ];
  let navigator = Jv.get Jv.global "navigator" in
  let keyboard = Jv.get navigator "virtualKeyboard" in
  if Js.truthy keyboard then begin
    Jv.set keyboard "overlaysContent" Jv.true';
    ignore (Jv.call keyboard "addEventListener" [| Jv.of_string "geometrychange"; Jv.callback ~arity:1 (fun _ ->
        set_keyboard (Jv.to_float (Jv.get (Jv.get keyboard "boundingRect") "height")); Jv.undefined) |])
  end else begin
    let vv = Jv.get Jv.global "visualViewport" in
    if Js.truthy vv && Jv.to_bool (Jv.get (Jv.call Jv.global "matchMedia" [| Jv.of_string "(pointer: coarse)" |]) "matches") then
      (* Safari: the keyboard shrinks the visual viewport only *)
      ignore (Jv.call vv "addEventListener" [| Jv.of_string "resize"; Jv.callback ~arity:1 (fun _ ->
          set_keyboard (Dom.inner_height () -. Jv.to_float (Jv.get vv "height") -. Jv.to_float (Jv.get vv "offsetTop"));
          Jv.undefined) |])
  end;
  Dom.on' (el "source") (Ev.Type.void (v "focusin")) (fun _ -> El.set_class (v "editing") true body);
  Dom.on' (el "source") (Ev.Type.void (v "focusout")) (fun _ -> El.set_class (v "editing") false body);
  let keys = List.map (fun k -> k, k, (fun () -> type_key (v k))) [ "\\"; "{}"; "[]"; "$"; "^"; "_"; "&"; "%"; "~"; "#" ]
             @ [ "⇥", "Show this line in the preview", (fun () -> ignore (hooks.show_in_preview ())) ] in
  List.iter (fun (key, title, f) ->
      let b = Dom.el "button" in
      Dom.set_text b (v key);
      Dom.set_prop b "title" (Jv.of_string title);
      Dom.set_prop b "tabIndex" (Jv.of_int (-1));
      Dom.on' b (Ev.Type.void (v "pointerdown")) (fun e -> Ev.prevent_default e); (* keeps the focus, and the keyboard *)
      Dom.on' b Ev.click (fun _ -> f ());
      El.append_children (el "keys") [ b ])
    keys;
  l ()
