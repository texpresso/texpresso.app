(* (A port of a section of the script of index.html.) *)

open Brr
open App

let kept_by_default = [ "aux"; "toc"; "lof"; "lot"; "out"; "nav"; "snm"; "bbl" ]

let output path = Js_map.find_opt (outputs ()) path
let has_output path = Js_map.mem (outputs ()) path
let output_paths () = Js_map.keys (outputs ())
let jstr_prop k = El.Prop.jstr (v k)
let bool_prop k = El.Prop.bool (v k)
let set_title e t = El.set_prop (jstr_prop "title") t e

let keeps path =
  has_file path
  || (match Js_map.find_opt (kept ()).keep path with
      | None -> List.exists (String.equal (Jstr.to_string (Project.extension path))) kept_by_default
      | Some k -> k)

let kept_timer = ref 0
let save_kept () =
  G.stop_timer !kept_timer;
  kept_timer := G.set_timeout ~ms:500 (fun () ->
      ignore (Project.set_kept (project ()).id (kept ())))

let same_bytes a b =
  match a, b with
  | Some a, Some b ->
    let n = Tarray.length a in
    n = Tarray.length b
    && (let rec from i = i >= n || (Js.byte a i = Js.byte b i && from (i + 1)) in from 0)
  | _ -> false

(* TeX's version of a file of the project differs from it (the file list
   asks, from the start) *)
let rewritten path = has_file path && has_output path && not (same_bytes (output path) (file path))

(* For the next run *)
let output_seeds () =
  let k = kept () in
  List.filter (fun (path, _) ->
      keeps path && (not (has_file path) || same_bytes (file path) (Js_map.find_opt k.over path)))
    (Js_map.bindings k.files)

let kib size = Jstr.append (Js_number.to_fixed (float size /. 1024.) 1) (v " KiB")
let size_text size = if size < 1024 then v (string_of_int size ^ " B") else kib size

let render_written () =
  (* (a file of the project with the same contents: nothing to show) *)
  let paths = List.filter (fun path -> not (has_file path) || rewritten path) (output_paths ()) in
  let paths = List.sort Github.js_compare paths in
  El.set_prop (bool_prop "hidden") (List.is_empty paths) (el "outputs-box");
  El.set_children (el "outputs") (List.map (fun path ->
      let li = Dom.el "li" in
      El.set_at (v "data-path") (Some path) li;
      set_title li (Jstr.append path (v ": click to show, right-click for more, drag onto the files to add it"));
      El.set_prop (bool_prop "draggable") true li;
      El.set_prop (jstr_prop "innerHTML") (v "<span class=\"name\"></span><span class=\"size\"></span><button class=\"icon keep\">⚑</button>") li;
      let q sel = Option.get (Dom.query li sel) in
      Dom.set_text (q ".name") path;
      if has_file path then begin
        El.set_class (v "rewritten") true li;
        set_title li (Jstr.append path (v ": TeX wrote a version that differs from the project's \
                                           (it reads its own). Click to show it, right-click to \
                                           update the project's file."))
      end;
      Dom.set_text (q ".size") (size_text (match output path with Some d -> Tarray.length d | None -> 0));
      let keep = q ".keep" in
      El.set_at (v "aria-pressed") (Some (v (if keeps path then "true" else "false"))) keep;
      set_title keep (v (if keeps path then "Kept for the next visit: click to stop keeping it"
                         else "Keep it for the next visit"));
      if has_file path then begin
        El.set_prop (bool_prop "disabled") true keep;
        set_title keep (v "Kept for the next visit, until the project's file is edited")
      end;
      li) paths)

let got_outputs ~all ~put ~remove =
  let o = outputs () and k = kept () in
  if all then Js_map.clear o;
  List.iter (fun path -> ignore (Js_map.remove o path)) remove;
  List.iter (fun (path, data) ->
      Js_map.replace o path data;
      if keeps path then Js_map.replace k.files path data)
    put;
  (* TeX's versions are newer than the project's files as they are *)
  save_edits ();
  List.iter (fun path ->
      match file path with
      | Some data when has_output path -> Js_map.replace k.over path data
      | _ -> ignore (Js_map.remove k.over path))
    (Js_map.keys k.files);
  save_kept ();
  render_written ();
  render_files ()

let put_project path data = Project.put_file (project ()) path data

(* Takes TeX's version of a file of the project *)
let update_from_tex path =
  match output path with
  | Some data ->
    put_project path data;
    notify (Jstr.append path (v ": the project has TeX's version now."))
  | None -> ()

let keep_output path keep =
  let k = kept () in
  Js_map.replace k.keep path keep;
  (match output path with
   | Some data when keep -> Js_map.replace k.files path data
   | _ -> ignore (Js_map.remove k.files path));
  save_kept ();
  render_written ()

let add_output path =
  if has_file path then update_from_tex path
  else begin
    match output path with
    | Some data ->
      put_project path data;
      notify (Jstr.append path (v " is now a file of the project too."))
    | None -> ()
  end

(* The run starts again without them *)
let clean_outputs paths =
  List.iter (fun path ->
      ignore (Js_map.remove (outputs ()) path);
      ignore (Js_map.remove (kept ()).files path)) paths;
  save_kept ();
  render_written ();
  need_restart := true;
  compile ()

let download_output path =
  let a = Dom.el "a" in
  let href = jstr_prop "href" in
  El.set_prop href (Blob_url.create (Uint8.to_blob (Option.to_list (output path)))) a;
  let parts = Jstr.cuts ~sep:(v "/") path in
  El.set_prop (jstr_prop "download") (List.nth parts (List.length parts - 1)) a;
  El.click a;
  ignore (G.set_timeout ~ms:60000 (fun () -> Blob_url.revoke (El.prop href a)))

let show_output path =
  match output path with
  | None -> ()
  | Some data ->
    let dialog = el "output-dialog" in
    Dom.set_text (Option.get (Dom.query dialog ".dlg-title")) path;
    Dom.set_text (Option.get (Dom.query dialog "button[value=add]"))
      (v (if has_file path then "Update the project's file" else "Add to the project"));
    Dom.set_text (el "output-text")
      (if Project.is_text path (Some data) then Project.decode_text data
       else Jstr.append (kib (Tarray.length data)) (v ", not text."));
    let return_value = jstr_prop "returnValue" in
    El.set_prop return_value Jstr.empty dialog;
    Dom_more.show_modal dialog;
    ignore (Ev.listen ~opts:(Ev.listen_opts ~once:true ()) Ev.close (fun _ ->
        if Js.Str.equal (El.prop return_value dialog) (v "add") then add_output path)
        (El.as_target dialog))

let menu_path : Jstr.t option ref = ref None

let open_menu menu path x y =
  menu_path := Some path;
  let keep = Option.get (Dom.query menu "[data-act=keep]") in
  El.set_at (v "role") (Some (v "menuitemcheckbox")) keep;
  El.set_at (v "aria-checked") (Some (v (if keeps path then "true" else "false"))) keep;
  El.set_prop (bool_prop "disabled") (has_file path) keep;
  Dom.set_text (Option.get (Dom.query menu "[data-act=add]"))
    (v (if has_file path then "Update the project's file" else "Add to the project"));
  El.set_prop (bool_prop "hidden") false menu;
  let r = Dom.rect menu in
  Dom.style menu "left" (Dom.px (Float.max 0. (Float.min x (Dom.inner_width () -. r.width))));
  Dom.style menu "top" (Dom.px (Float.max 0. (Float.min y (Dom.inner_height () -. r.height))));
  El.set_has_focus true (Option.get (Dom.query menu "button"))

let output_type = "application/x-texpresso-output"
let drags_output e =
  match Ev.Drag.data_transfer (Ev.as_type e) with
  | Some dt -> Data_transfer.has_type dt (v output_type)
  | None -> false

let setup () =
  Project.on_change (project ()) (fun _ -> render_written ());
  let menu = el "output-menu" in
  let close_menu () = El.set_prop (bool_prop "hidden") true menu; menu_path := None in
  Dom.on' menu Ev.click (fun e ->
      let act = Option.bind (Option.bind (Dom.target e) (fun t -> Dom.closest t "button")) (fun b -> Dom.data b "act") in
      let path = !menu_path in
      close_menu ();
      let path () = Option.value ~default:Jstr.empty path in
      match Option.map Jstr.to_string act with
      | Some "show" -> show_output (path ())
      | Some "add" -> add_output (path ())
      | Some "keep" -> keep_output (path ()) (not (keeps (path ())))
      | Some "download" -> download_output (path ())
      | Some "clean" -> clean_outputs [ path () ]
      | Some "clean-all" -> clean_outputs (output_paths ())
      | _ -> ());
  Dom.on' menu Ev.keydown (fun e ->
      let items = Dom.query_all menu "button" in
      let active = Document.active_el G.document in
      let n = List.length items in
      let rec index i = function [] -> -1 | x :: r -> if (match active with Some a -> a == x | None -> false) then i else index (i + 1) r in
      let i = index 0 items in
      let key = Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) in
      let focus j = El.set_has_focus true (List.nth items j) in
      let handled = match key with
        | "Escape" -> close_menu (); true
        | "ArrowDown" -> focus ((i + 1) mod n); true
        | "ArrowUp" -> focus ((i - 1 + n) mod n); true
        | _ -> false in
      if handled then Ev.prevent_default e);
  let inside_menu e = match Option.bind (Dom.target e) (fun t -> Dom.closest t "#output-menu") with
    | Some m -> m == menu | None -> false in
  ignore (Ev.listen (Ev.Type.void (v "pointerdown")) (fun e ->
      if not (El.prop (bool_prop "hidden") menu) && not (inside_menu e) then close_menu ())
      (Document.as_target G.document));
  ignore (Ev.listen Ev.blur (fun _ -> close_menu ()) (Window.as_target G.window));
  let outputs_el = el "outputs" in
  let row e = Option.bind (Dom.target e) (fun t -> Dom.closest t "#outputs li") in
  let path_of li = Option.value ~default:Jstr.empty (Dom.data li "path") in
  Dom.on' outputs_el Ev.click (fun e ->
      match row e with
      | None -> ()
      | Some li ->
        match Option.bind (Dom.target e) (fun t -> Dom.closest t ".keep") with
        | Some keep ->
          if not (El.prop (bool_prop "disabled") keep) then keep_output (path_of li) (not (keeps (path_of li)))
        | None -> show_output (path_of li));
  Dom.on' outputs_el (Ev.Type.create (v "contextmenu") : Ev.Mouse.t Ev.type') (fun e ->
      match row e with
      | None -> ()
      | Some li ->
        Ev.prevent_default e;
        let m = Ev.as_type e in
        open_menu menu (path_of li) (Ev.Mouse.client_x m) (Ev.Mouse.client_y m));
  (* Dragged onto the files: added to the project *)
  Dom.on' outputs_el Ev.dragstart (fun e ->
      match row e, Ev.Drag.data_transfer (Ev.as_type e) with
      | Some li, Some dt ->
        Data_transfer.set_data dt (v output_type) (path_of li);
        Ev.Data_transfer.set_effect_allowed dt Ev.Data_transfer.Effect.copy
      | _ -> ());
  let files = el "files" in
  Dom.on' files Ev.dragover (fun e ->
      if drags_output e then begin
        Ev.prevent_default e;
        Option.iter (fun dt -> Ev.Data_transfer.set_drop_effect dt Ev.Data_transfer.Effect.copy)
          (Ev.Drag.data_transfer (Ev.as_type e));
        El.set_class (v "drop-output") true files
      end);
  Dom.on' files Ev.dragleave (fun _ -> El.set_class (v "drop-output") false files);
  Dom.on' files Ev.drop (fun e ->
      El.set_class (v "drop-output") false files;
      if drags_output e then begin
        Ev.prevent_default e;
        Option.iter (fun dt -> add_output (Data_transfer.get_data dt (v output_type))) (Ev.Drag.data_transfer (Ev.as_type e))
      end)
