(* Files written by TeX (.aux, .toc, .out...), listed under the files. As
   on disk, what TeX writes replaces the file, a file of the project too:
   TeX reads its version from then on, until the project's is edited. A
   file of the project TeX rewrote is marked in the files, with a button to
   take TeX's version.

   Kept files are saved with the project and given to the next session as
   if written by a previous pass: references and contents are right from
   the first pass. By default, those LaTeX reads back, and those of the
   project TeX rewrote (unless the project's was edited since: kept.over
   has the version TeX's replaced). Cleaning one runs again without it.

   The outputs (a Map) and what is kept (JSON) are JavaScript values.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let kept_by_default = [ "aux"; "toc"; "lof"; "lot"; "out"; "nav"; "snm"; "bbl" ]

let obj_get o path = Jv.get' o path
let obj_delete o path = ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| o; Jv.of_jstr path |])
let entries o = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| o |])
let output path = Jv.call (outputs ()) "get" [| Jv.of_jstr path |]
let has_output path = Jv.to_bool (Jv.call (outputs ()) "has" [| Jv.of_jstr path |])
let output_paths () = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call (outputs ()) "keys" [||] |])

let keeps path =
  has_file path
  || (let k = obj_get (Jv.get (kept ()) "keep") path in
      if Jv.is_none k then List.mem (Jstr.to_string (Project.extension path)) kept_by_default else Js.truthy k)

let kept_timer = ref 0
let save_kept () =
  G.stop_timer !kept_timer;
  kept_timer := G.set_timeout ~ms:500 (fun () ->
      ignore (Project.set_outputs (project ()).id (kept ())))

let same_bytes a b =
  Js.truthy a && Js.truthy b
  && (let n = Jv.to_int (Jv.get a "length") in
      n = Jv.to_int (Jv.get b "length")
      && (let rec from i = i >= n || (Jv.strict_equal (Jv.Jarray.get a i) (Jv.Jarray.get b i) && from (i + 1)) in from 0))

(* TeX's version of a file of the project differs from it (the file list
   asks, from the start) *)
let file_jv path = match file path with Some d -> Tarray.to_jv d | None -> Jv.undefined
let rewritten path = has_file path && has_output path && not (same_bytes (output path) (file_jv path))

(* For the next run *)
let output_seeds () =
  let k = kept () in
  let over = Jv.get k "over" in
  Jv.call (Jv.get Jv.global "Object") "fromEntries" [| Jv.of_list Fun.id (List.filter (fun e ->
      let path = Jv.to_jstr (Jv.Jarray.get e 0) in
      keeps path && (not (has_file path) || same_bytes (file_jv path) (obj_get over path)))
      (entries (Jv.get k "files"))) |]

let size_text size =
  if size < 1024 then v (string_of_int size ^ " B")
  else Jstr.append (Jv.to_jstr (Jv.call (Jv.of_float (float size /. 1024.)) "toFixed" [| Jv.of_int 1 |])) (v " KiB")

let render_written () =
  (* (a file of the project with the same contents: nothing to show) *)
  let paths = List.filter (fun path -> not (has_file path) || rewritten path) (output_paths ()) in
  let paths = List.sort Github.js_compare paths in
  Dom.set_prop (el "outputs-box") "hidden" (Jv.of_bool (paths = []));
  El.set_children (el "outputs") (List.map (fun path ->
      let li = Dom.el "li" in
      Jv.set (Dom.get_prop li "dataset") "path" (Jv.of_jstr path);
      Dom.set_prop li "title" (Jv.of_jstr (Jstr.append path (v ": click to show, right-click for more, drag onto the files to add it")));
      Dom.set_prop li "draggable" Jv.true';
      Dom.set_prop li "innerHTML" (Jv.of_string "<span class=\"name\"></span><span class=\"size\"></span><button class=\"icon keep\">⚑</button>");
      let q sel = Option.get (Dom.query li sel) in
      Dom.set_text (q ".name") path;
      if has_file path then begin
        El.set_class (v "rewritten") true li;
        Dom.set_prop li "title" (Jv.of_jstr (Jstr.append path (v ": TeX wrote a version that differs from the project's \
                                                                 (it reads its own). Click to show it, right-click to \
                                                                 update the project's file.")))
      end;
      Dom.set_text (q ".size") (size_text (Jv.to_int (Jv.get (output path) "length")));
      let keep = q ".keep" in
      El.set_at (v "aria-pressed") (Some (v (if keeps path then "true" else "false"))) keep;
      Dom.set_prop keep "title" (Jv.of_string (if keeps path then "Kept for the next visit: click to stop keeping it"
                                              else "Keep it for the next visit"));
      if has_file path then begin
        Dom.set_prop keep "disabled" Jv.true';
        Dom.set_prop keep "title" (Jv.of_string "Kept for the next visit, until the project's file is edited")
      end;
      li) paths)

let got_outputs change =
  let o = outputs () and k = kept () in
  if Js.truthy (Jv.get change "all") then ignore (Jv.call o "clear" [||]);
  List.iter (fun path -> ignore (Jv.call o "delete" [| path |])) (Jv.to_list Fun.id (Jv.get change "remove"));
  List.iter (fun e ->
      let path = Jv.Jarray.get e 0 and data = Jv.Jarray.get e 1 in
      ignore (Jv.call o "set" [| path; data |]);
      if keeps (Jv.to_jstr path) then Jv.set' (Jv.get k "files") (Jv.to_jstr path) data)
    (entries (Jv.get change "put"));
  (* TeX's versions are newer than the project's files as they are *)
  save_edits ();
  List.iter (fun path ->
      let path = Jv.to_jstr path in
      match file path with
      | Some data when has_output path -> Jv.set' (Jv.get k "over") path (Tarray.to_jv data)
      | _ -> obj_delete (Jv.get k "over") path)
    (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "keys" [| Jv.get k "files" |]));
  save_kept ();
  render_written ();
  render_files ()

let put_project path data = Project.put_file (project ()) path (Tarray.of_jv data)

(* Takes TeX's version of a file of the project *)
let update_from_tex path =
  let data = output path in
  if Js.truthy data then begin
    put_project path data;
    notify (Jstr.append path (v ": the project has TeX's version now."))
  end

let keep_output path keep =
  let k = kept () in
  Jv.set' (Jv.get k "keep") path (Jv.of_bool keep);
  if keep && has_output path then Jv.set' (Jv.get k "files") path (output path)
  else obj_delete (Jv.get k "files") path;
  save_kept ();
  render_written ()

let add_output path =
  if has_file path then update_from_tex path
  else begin
    let data = output path in
    if Js.truthy data then begin
      put_project path data;
      notify (Jstr.append path (v " is now a file of the project too."))
    end
  end

(* The run starts again without them *)
let clean_outputs paths =
  List.iter (fun path ->
      ignore (Jv.call (outputs ()) "delete" [| Jv.of_jstr path |]);
      obj_delete (Jv.get (kept ()) "files") path) paths;
  save_kept ();
  render_written ();
  set_need_restart true;
  compile ()

let download_output path =
  let a = Dom.el "a" in
  let url = Jv.get Jv.global "URL" in
  let href = Jv.call url "createObjectURL" [| Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Fun.id [ output path ] |] |] in
  Dom.set_prop a "href" href;
  Dom.set_prop a "download" (Jv.call (Jv.call (Jv.of_jstr path) "split" [| Jv.of_string "/" |]) "pop" [||]);
  El.click a;
  ignore (G.set_timeout ~ms:60000 (fun () -> ignore (Jv.call url "revokeObjectURL" [| Dom.get_prop a "href" |])))

let show_output path =
  let data = output path in
  if Js.truthy data then begin
    let dialog = el "output-dialog" in
    Dom.set_text (Option.get (Dom.query dialog ".dlg-title")) path;
    Dom.set_text (Option.get (Dom.query dialog "button[value=add]"))
      (v (if has_file path then "Update the project's file" else "Add to the project"));
    Dom.set_text (el "output-text")
      (if Project.is_text path (Some (Tarray.of_jv data)) then Project.decode_text (Tarray.of_jv data)
       else Jstr.append (Jv.to_jstr (Jv.call (Jv.of_float (Jv.to_float (Jv.get data "length") /. 1024.)) "toFixed" [| Jv.of_int 1 |]))
           (v " KiB, not text."));
    Dom.set_prop dialog "returnValue" (Jv.of_string "");
    ignore (Jv.call (El.to_jv dialog) "showModal" [||]);
    ignore (Jv.call (El.to_jv dialog) "addEventListener" [| Jv.of_string "close"; Jv.callback ~arity:1 (fun _ ->
        if Jv.strict_equal (Dom.get_prop dialog "returnValue") (Jv.of_string "add") then add_output path;
        Jv.undefined); Jv.obj [| "once", Jv.true' |] |])
  end

let menu_path : Jstr.t option ref = ref None

let open_menu menu path x y =
  menu_path := Some path;
  let keep = Option.get (Dom.query menu "[data-act=keep]") in
  El.set_at (v "role") (Some (v "menuitemcheckbox")) keep;
  El.set_at (v "aria-checked") (Some (v (if keeps path then "true" else "false"))) keep;
  Dom.set_prop keep "disabled" (Jv.of_bool (has_file path));
  Dom.set_text (Option.get (Dom.query menu "[data-act=add]"))
    (v (if has_file path then "Update the project's file" else "Add to the project"));
  Dom.set_prop menu "hidden" Jv.false';
  let r = Dom.rect menu in
  Dom.style menu "left" (Dom.px (Float.max 0. (Float.min x (Dom.inner_width () -. r.width))));
  Dom.style menu "top" (Dom.px (Float.max 0. (Float.min y (Dom.inner_height () -. r.height))));
  El.set_has_focus true (Option.get (Dom.query menu "button"))

let output_type = "application/x-texpresso-output"
let drags_output e =
  let dt = Jv.get (Ev.to_jv e) "dataTransfer" in
  not (Jv.is_none dt) && Jv.to_bool (Jv.call (Jv.get dt "types") "includes" [| Jv.of_string output_type |])

let setup () =
  Project.on_change (project ()) (fun _ -> render_written ());
  let menu = el "output-menu" in
  let close_menu () = Dom.set_prop menu "hidden" Jv.true'; menu_path := None in
  Dom.on' menu Ev.click (fun e ->
      let act = Option.bind (Option.bind (Dom.target e) (fun t -> Dom.closest t "button")) (fun b -> Dom.data b "act") in
      let path = !menu_path in
      close_menu ();
      let path () = Option.value ~default:(Jv.to_jstr Jv.null) path in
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
      let active = Jv.get (Jv.get Jv.global "document") "activeElement" in
      let n = List.length items in
      let rec index i = function [] -> -1 | x :: r -> if Jv.strict_equal (El.to_jv x) active then i else index (i + 1) r in
      let i = index 0 items in
      let key = Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) in
      let focus j = El.set_has_focus true (List.nth items j) in
      let handled = match key with
        | "Escape" -> close_menu (); true
        | "ArrowDown" -> focus ((i + 1) mod n); true
        | "ArrowUp" -> focus ((i - 1 + n) mod n); true
        | _ -> false in
      if handled then Ev.prevent_default e);
  ignore (Ev.listen (Ev.Type.void (v "pointerdown")) (fun e ->
      if not (Js.truthy (Dom.get_prop menu "hidden"))
      && not (Jv.to_bool (Jv.call (El.to_jv menu) "contains" [| Jv.repr (Ev.target e) |])) then close_menu ())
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
          if not (Js.truthy (Dom.get_prop keep "disabled")) then keep_output (path_of li) (not (keeps (path_of li)))
        | None -> show_output (path_of li));
  Dom.on' outputs_el (Ev.Type.void (v "contextmenu")) (fun e ->
      match row e with
      | None -> ()
      | Some li ->
        Ev.prevent_default e;
        let m = Ev.to_jv e in
        open_menu menu (path_of li) (Jv.to_float (Jv.get m "clientX")) (Jv.to_float (Jv.get m "clientY")));
  (* Dragged onto the files: added to the project *)
  Dom.on' outputs_el (Ev.Type.void (v "dragstart")) (fun e ->
      match row e with
      | None -> ()
      | Some li ->
        let dt = Jv.get (Ev.to_jv e) "dataTransfer" in
        ignore (Jv.call dt "setData" [| Jv.of_string output_type; Jv.of_jstr (path_of li) |]);
        Jv.set dt "effectAllowed" (Jv.of_string "copy"));
  let files = el "files" in
  Dom.on' files (Ev.Type.void (v "dragover")) (fun e ->
      if drags_output e then begin
        Ev.prevent_default e;
        Jv.set (Jv.get (Ev.to_jv e) "dataTransfer") "dropEffect" (Jv.of_string "copy");
        El.set_class (v "drop-output") true files
      end);
  Dom.on' files (Ev.Type.void (v "dragleave")) (fun _ -> El.set_class (v "drop-output") false files);
  Dom.on' files (Ev.Type.void (v "drop")) (fun e ->
      El.set_class (v "drop-output") false files;
      if drags_output e then begin
        Ev.prevent_default e;
        add_output (Jv.to_jstr (Jv.call (Jv.get (Ev.to_jv e) "dataTransfer") "getData" [| Jv.of_string output_type |]))
      end)

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "keeps", Jv.callback ~arity:1 (fun p -> Jv.of_bool (keeps (Jv.to_jstr p)));
    "rewritten", Jv.callback ~arity:1 (fun p -> Jv.of_bool (rewritten (Jv.to_jstr p)));
    "outputSeeds", Jv.callback ~arity:1 (fun _ -> output_seeds ());
    "gotOutputs", Jv.callback ~arity:1 (fun c -> got_outputs c; Jv.undefined);
    "updateFromTex", Jv.callback ~arity:1 (fun p -> update_from_tex (Jv.to_jstr p); Jv.undefined);
  |]
