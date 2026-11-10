(* The files pane: the files and folders of the project (folders closed per
   project, in this browser), the hidden ones, the menu of a right-click,
   drag and drop, uploads (archives: where their files go), the project as
   a zip.

   The changes of the project made outside of the editor (project.onChange)
   stay in the script, with the state of the runs they change.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let p () = project ()
let meta () = Jv.get (p ()) "meta"
let paths () = Jv.to_list Jv.to_jstr (Jv.call (p ()) "paths" [||])
let main () = let m = Jv.get (p ()) "main" in if Jv.is_none m then None else Some (Jv.to_jstr m)
let is_main path = match main () with Some m -> Jstr.equal m path | None -> false
let has path = Jv.to_bool (Jv.call (files ()) "has" [| Jv.of_jstr path |])
let data_of path = Jv.call (files ()) "get" [| Jv.of_jstr path |]
let open_path () = let o = get "openPath" in if Jv.is_none o then None else Some (Jv.to_jstr o)
let is_open path = match open_path () with Some o -> Jstr.equal o path | None -> false
let folders () = Jv.to_list Jv.to_jstr (Jv.call (p ()) "folders" [||])
let set_folders l = ignore (Jv.call (p ()) "setFolders" [| Jv.of_list Jv.of_jstr l |])
let flush_edits () = ignore (call "flushEdits" [||])
let open_ path = ignore (call "openFile" [| Jv.of_jstr path |])
let open_nullable = function Some p -> open_ p | None -> ignore (call "openFile" [| Jv.null |])
let confirm text = Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_jstr text |])
let alert text = ignore (Jv.call Jv.global "alert" [| Jv.of_jstr text |])
let notify_error text = ignore (call "notify" [| Jv.of_jstr text; Jv.true' |])
let set_text e t = Dom.set_text e t
let local_storage () = Jv.get Jv.global "localStorage"
let starts_with ~prefix s = Jstr.starts_with ~prefix s
let split path = Jstr.cuts ~sep:(v "/") path
let join parts = Jstr.concat ~sep:(v "/") parts
let rec take n = function x :: r when n > 0 -> x :: take (n - 1) r | _ -> []
let locale_sort l = List.stable_sort (fun a b -> Jv.to_int (Jv.call (Jv.of_jstr a) "localeCompare" [| Jv.of_jstr b |])) l

let render_main_select () =
  let select = el "main" in
  let main = main () in
  ignore (Jv.call (El.to_jv select) "replaceChildren" (Array.of_list (List.map (fun path ->
      Jv.new' (Jv.get Jv.global "Option") [| path; path; Jv.false'; Jv.of_bool (Jv.strict_equal path (Js.nullable Jv.of_jstr main)) |])
      (Jv.to_list Fun.id (Jv.call (p ()) "texFiles" [||])))));
  if main = None then
    ignore (Jv.call (El.to_jv select) "append" [| Jv.new' (Jv.get Jv.global "Option") [| Jv.of_string "(none)"; Jv.of_string ""; Jv.true'; Jv.true' |] |])

(* Folders closed in the files pane, per project, in this browser *)
let closed_key = v "texpresso.closed:"
let closed_dirs = ref (Jv.new' (Jv.get Jv.global "Set") [||])
let closed_of = ref Jv.null
let id () = Jv.get (p ()) "id"
let new_set l = Jv.new' (Jv.get Jv.global "Set") [| l |]
let closed () =
  if not (Jv.strict_equal !closed_of (id ())) then begin
    closed_of := id ();
    closed_dirs := (try
                      let s = Jv.call (Jv.get Jv.global "JSON") "parse" [| Jv.call (local_storage ()) "getItem" [| Jv.of_jstr (Jstr.append closed_key (str (id ()))) |] |] in
                      new_set (if Jv.is_none s then Jv.of_list Fun.id [] else s)
                    with Jv.Error _ -> new_set Jv.undefined)
  end;
  !closed_dirs
let set_has s dir = Jv.to_bool (Jv.call s "has" [| Jv.of_jstr dir |])
let set_size s = Jv.to_int (Jv.get s "size")
let save_closed () =
  try
    let key = Jv.of_jstr (Jstr.append closed_key (str (id ()))) in
    if set_size !closed_dirs > 0 then
      ignore (Jv.call (local_storage ()) "setItem" [| key; Jv.call (Jv.get Jv.global "JSON") "stringify"
                                                        [| Jv.call (Jv.get Jv.global "Array") "from" [| !closed_dirs |] |] |])
    else ignore (Jv.call (local_storage ()) "removeItem" [| key |])
  with Jv.Error _ -> ()

(* (render_files, defined below) *)
let render_files_ref = ref (fun () -> ())
let render_files () = !render_files_ref ()

let set_closed dir value =
  let set = closed () in
  if value <> set_has set dir then begin
    ignore (Jv.call set (if value then "add" else "delete") [| Jv.of_jstr dir |]);
    save_closed ();
    render_files ()
  end

(* The folders of path opened (it is shown) *)
let open_dirs_of path =
  let set = closed () and parts = let l = split path in take (List.length l - 1) l in
  let changed = ref false in
  for i = 1 to List.length parts do
    changed := Jv.to_bool (Jv.call set "delete" [| Jv.of_jstr (join (take i parts)) |]) || !changed
  done;
  if !changed then begin save_closed (); render_files () end

let folder_icon is_open =
  if is_open then {|<path d="M1.5 13.5v-10h4.25l1.5 1.5h6v2"/><path d="M1.5 13.5l2-6h11.25l-2 6z"/>|}
  else {|<path d="M1.5 3.5h4.25l1.5 1.5h7.25v8.5h-13z"/>|}

(* Files of the project hidden from the list: the auxiliary ones (unless
   meta.hideAux is false), and those chosen (meta.hidden: path → hidden) *)
let aux_extensions = [ "aux"; "log"; "toc"; "lof"; "lot"; "loa"; "lol"; "out"; "nav"; "snm"; "vrb";
                       "bbl"; "blg"; "bcf"; "run.xml"; "fls"; "fdb_latexmk"; "synctex"; "synctex.gz"; "synctex(busy)"; "idx"; "ilg";
                       "ind"; "glo"; "gls"; "glg"; "ist"; "acn"; "acr"; "alg"; "thm"; "xdv"; "dvi"; "auxlock"; "ptc"; "maf"; "brf";
                       "upa"; "upb"; "xref"; "tdo"; "pyg"; "mw" ]
let minted_name = Js.re {|^_minted|\.minted$|}
let tex_ext = Js.re {|\.tex$|}
let is_aux path =
  let parts = split path in
  let name = List.nth parts (List.length parts - 1) in
  if List.exists (fun s -> Jstr.equal s (v "_minted")) parts || Js.test minted_name name then true
  else
    let dot = Js.index_of name (v ".") in
    if dot <= 0 then false
    else
      let rec from i =
        i >= 0 && (List.mem (Jstr.to_string (Js.Str.lower (Jstr.slice ~start:(i + 1) name))) aux_extensions
                   || from (Js.index_of ~from:(i + 1) name (v "."))) in
      from dot
      (* the PDF of the main file *)
      || (match main () with Some m -> Jstr.equal path (Jstr.append (Js.replace tex_ext ~by:"" m) (v ".pdf")) | None -> false)
let hide_aux () = not (Jv.strict_equal (Jv.get (meta ()) "hideAux") Jv.false')
let hidden_map () = let h = Jv.get (meta ()) "hidden" in if Jv.is_none h then Jv.obj [||] else h
let is_hidden path =
  let h = Jv.get (meta ()) "hidden" in
  let x = if Jv.is_none h then Jv.undefined else Jv.get' h path in
  if Jv.is_none x then hide_aux () && is_aux path else Js.truthy x
let entries o = Jv.to_list (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), Jv.Jarray.get e 1)
    (Jv.call (Jv.get Jv.global "Object") "entries" [| o |])
let set_hidden paths hide =
  let hidden = Jv.obj [||] in
  List.iter (fun (p, h) -> if has p then Jv.set' hidden p h) (entries (hidden_map ()));
  List.iter (fun path ->
      if hide_aux () && is_aux path = hide then Jv.delete' hidden path
      else Jv.set' hidden path (Jv.of_bool hide)) paths;
  ignore (Jv.call (p ()) "setMeta" [| Jv.obj [| "hidden", hidden |] |]);
  render_files ()

let render_hidden () =
  let all = paths () in
  let hidden = locale_sort (List.filter is_hidden all) in
  Dom.set_prop (el "hide-aux") "checked" (Jv.of_bool (hide_aux ()));
  Dom.set_prop (el "hidden-box") "hidden" (Jv.of_bool (hidden = [] && not (List.exists is_aux all)));
  set_text (Option.get (Dom.query (el "hidden-box") "summary"))
    (if hidden <> [] then v (Printf.sprintf "Hidden files (%d)" (List.length hidden)) else v "Hidden files");
  El.set_children (el "hidden") (List.map (fun path ->
      let li = Dom.el "li" in
      Jv.set (Dom.get_prop li "dataset") "path" (Jv.of_jstr path);
      Dom.set_prop li "className" (Jv.of_string (if is_open path then "active" else ""));
      Dom.set_prop li "title" (Jv.of_jstr (Jstr.append path (v ": click to open, right-click for more")));
      Dom.set_prop li "innerHTML" (Jv.of_string {|<span class="name"></span><button class="icon unhide" title="Show it in the list">⊕</button>|});
      set_text (Option.get (Dom.query li ".name")) path;
      li) hidden)

let ask_path message initial =
  let answer = Jv.call Jv.global "prompt" [| Jv.of_jstr message; Jv.of_jstr initial |] in
  if Jv.is_null answer then None
  else
    let path = Project.normalize_path (Jstr.trim (Jv.to_jstr answer)) in
    if path = None then alert (Jstr.append (v "Invalid file name: ") (Jv.to_jstr answer));
    path

let new_file () =
  match ask_path (v "Name of the new file:") (v "chapter.tex") with
  | None -> ()
  | Some path ->
    if not (has path) then ignore (Jv.call (p ()) "put" [| Jv.of_jstr path; Jv.of_string "" |]);
    open_ path

let rename_file path =
  flush_edits ();
  match ask_path (Jstr.concat [ v "Rename "; path; v " to:" ]) path with
  | Some to_ when not (Jstr.equal to_ path) ->
    if not (has to_) || confirm (Jstr.append to_ (v " exists, replace it?")) then begin
      ignore (Jv.call (p ()) "rename" [| Jv.of_jstr path; Jv.of_jstr to_ |]);
      if not (is_open to_) then open_ to_
    end
  | _ -> ()

(* Folders: 'a/b' for the files under 'a/b/' *)
let in_dir dir path = Jstr.is_empty dir || starts_with ~prefix:(Jstr.append dir (v "/")) path
let dir_of path = let i = Js.last_index_of path (v "/") in if i >= 0 then Jstr.slice ~stop:i path else Jstr.empty
let base_name path = Jstr.slice ~start:(Js.last_index_of path (v "/") + 1) path
let in_folder dir name = if Jstr.is_empty dir then name else Jstr.concat [ dir; v "/"; name ]

let new_file_in dir =
  match ask_path (v "Name of the new file:") (in_folder dir (v "chapter.tex")) with
  | None -> ()
  | Some path ->
    if not (has path) then ignore (Jv.call (p ()) "put" [| Jv.of_jstr path; Jv.of_string "" |]);
    open_ path;
    reveal "edit"

let new_folder_in dir =
  match ask_path (v "Name of the new folder:") (in_folder dir (v "figures")) with
  | None -> ()
  | Some path ->
    if not (List.exists (in_dir path) (paths ())) then set_folders (folders () @ [ path ]);
    render_files ()

(* The folder of a file (or folder) moved or deleted stays, even emptied *)
let keep_dir path =
  let dir = dir_of path in
  if not (Jstr.is_empty dir) && not (List.exists (Jstr.equal dir) (folders ())) then set_folders (folders () @ [ dir ])

(* Files and empty folders from one folder to another: false if
   cancelled *)
let move_dir from to_ =
  if Jstr.equal from to_ then true
  else if in_dir from to_ then (alert (Jstr.concat [ v "Cannot move "; from; v " into itself" ]); false)
  else begin
    flush_edits ();
    let n = Jstr.length from in
    let moved p = Jstr.append to_ (Jstr.slice ~start:n p) in
    let pairs = List.filter_map (fun p -> if in_dir from p then Some (p, moved p) else None) (paths ()) in
    let clashes = List.filter (fun (_, p) -> has p && not (in_dir from p)) pairs in
    if clashes <> [] && not (confirm (Jstr.append (Jstr.concat ~sep:(v ", ") (List.map snd clashes)) (v " exist(s), replace?"))) then false
    else begin
      keep_dir from;
      set_folders (List.map (fun d -> if Jstr.equal d from || in_dir from d then moved d else d) (folders ()));
      let opened = List.find_opt (fun (p, _) -> is_open p) pairs in
      ignore (Jv.call (p ()) "renameAll" [| Jv.of_list (fun (a, b) -> Jv.of_list Jv.of_jstr [ a; b ]) pairs |]);
      Option.iter (fun (_, o) -> open_ o) opened;
      render_files ();
      true
    end
  end

let rename_dir dir =
  match ask_path (Jstr.concat [ v "Rename the folder "; dir; v " to:" ]) dir with
  | Some to_ -> ignore (move_dir dir to_)
  | None -> ()

let delete_dir dir =
  let ps = List.filter (in_dir dir) (paths ()) in
  if ps = [] || confirm (Jstr.concat [ v "Delete "; dir; v (Printf.sprintf "/ and its %d file(s)?" (List.length ps)) ]) then begin
    keep_dir dir;
    set_folders (List.filter (fun d -> not (Jstr.equal d dir) && not (in_dir dir d)) (folders ()));
    ignore (Jv.call (p ()) "removeAll" [| Jv.of_list Jv.of_jstr ps |]);
    render_files ()
  end

let move_file path dir =
  let to_ = in_folder dir (base_name path) in
  if not (Jstr.equal to_ path) then begin
    flush_edits ();
    if not (has to_) || confirm (Jstr.append to_ (v " exists, replace it?")) then begin
      let was_open = is_open path in
      keep_dir path;
      ignore (Jv.call (p ()) "rename" [| Jv.of_jstr path; Jv.of_jstr to_ |]);
      if was_open then open_ to_
    end
  end

let delete_file path =
  if confirm (Jstr.concat [ v "Delete "; path; v "?" ]) then begin
    keep_dir path;
    ignore (Jv.call (p ()) "remove" [| Jv.of_jstr path |])
  end

let blob_url data = Jv.call (Jv.get Jv.global "URL") "createObjectURL" [| Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Fun.id [ data ] |] |]
let revoke_later url =
  ignore (Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ ->
      ignore (Jv.call (Jv.get Jv.global "URL") "revokeObjectURL" [| url |]); Jv.undefined); Jv.of_int 60000 |])
let download url name =
  let a = Dom.el "a" in
  Dom.set_prop a "href" url;
  Dom.set_prop a "download" (Jv.of_jstr name);
  ignore (Jv.call (El.to_jv a) "click" [||]);
  revoke_later (Dom.get_prop a "href")

let download_file path =
  flush_edits ();
  download (blob_url (data_of path)) (base_name path)

(* Right-click in the files pane: on a file, a folder, or below them *)
let file_menu () = el "file-menu"
let file_menu_actions = ref [||]
let open_file_menu (items : (string * (unit -> unit)) option list) x y =
  let menu = file_menu () in
  let actions = ref [] in
  El.set_children menu (List.map (function
      | None -> Dom.el "hr"
      | Some (label, f) ->
        let b = Dom.el "button" in
        El.set_at (v "role") (Some (v "menuitem")) b;
        Dom.set_prop b "textContent" (Jv.of_string label);
        Jv.set (Dom.get_prop b "dataset") "i" (Jv.of_int (List.length !actions));
        actions := f :: !actions;
        b) items);
  file_menu_actions := Array.of_list (List.rev !actions);
  Dom.set_prop menu "hidden" Jv.false';
  let r = Jv.call (El.to_jv menu) "getBoundingClientRect" [||] in
  let size k = Jv.to_float (Jv.get r k) and win k = Jv.to_float (Jv.get Jv.global k) in
  let px f = Jv.of_jstr (Jstr.append (str (Jv.of_float f)) (v "px")) in
  let style = Jv.get (El.to_jv menu) "style" in
  Jv.set style "left" (px (Float.max 0. (Float.min x (win "innerWidth" -. size "width"))));
  Jv.set style "top" (px (Float.max 0. (Float.min y (win "innerHeight" -. size "height"))));
  ignore (Jv.call (El.to_jv (Option.get (Dom.query menu "button"))) "focus" [||])
(* (the menus of other places too: see the script) *)
let open_file_menu_js items x y =
  open_file_menu (Jv.to_list (fun i -> if Jv.is_none i then None
                               else Some (Jv.to_string (Jv.Jarray.get i 0), let f = Jv.Jarray.get i 1 in fun () -> ignore (Jv.apply f [||])))
                    items) (Jv.to_float x) (Jv.to_float y)
let close_file_menu () = Dom.set_prop (file_menu ()) "hidden" Jv.true'

let open_in_editor path = open_ path; reveal "edit"
let archive_kind path data = Zip.archive_kind path (Tarray.of_jv data) <> None

(* Archives (zip, tar, gzip: see zip.ml) *)
let is_document (path, data) =
  Js.test (Js.re {|^[^/]+\.tex$|}) path && Js.test (Js.re {|\\documentclass|}) (Project.decode_text (Tarray.of_jv data))

(* A single folder holding a document (a .tex file with \documentclass at
   its top) is a project: its contents go to the root. Other folders keep
   their name (figures/...). *)
let project_root entries =
  let tops = List.sort_uniq Jstr.compare (List.map (fun (path, _) -> List.hd (split path)) entries) in
  if List.length tops <> 1 || not (List.for_all (fun (path, _) -> Js.index_of path (v "/") >= 0) entries) then entries
  else
    let prefix = Jstr.length (List.hd tops) + 1 in
    let inner = List.map (fun (path, data) -> Jstr.slice ~start:prefix path, data) entries in
    if List.exists is_document inner then inner else entries

(* Files of an archive, without those of the system (macOS metadata...) *)
let system_file = Js.re {|(^|\/)(__MACOSX\/|\.DS_Store$|Thumbs\.db$)|}
let zip_files name data : (Jstr.t * Jv.t) list Fut.or_error =
  let* files = Zip.read_archive name (Tarray.of_jv data) in
  ok (List.filter_map (fun (path, d) -> if Js.test system_file path then None else Some (path, Tarray.to_jv d)) files)

(* Where the files of an archive go: Some (choice, folder) or None
   (cancel). choice is "project" (a new project), "root", "folder" or
   "keep". *)
let ask_zip ?folder_name name files choices : (Jv.t * Jv.t) option Fut.t =
  let folder_name = match folder_name with Some f -> f | None -> Zip.archive_base name in
  let dialog = el "zip-dialog" in
  let form = Option.get (Dom.query dialog "form") in
  let has_document = List.exists is_document (project_root files) in
  let choices = if has_document then choices else List.filter (fun c -> c <> "project") choices in
  set_text (Option.get (Dom.query dialog ".dlg-title")) name;
  set_text (Option.get (Dom.query dialog ".dlg-note"))
    (v (Printf.sprintf "An archive of %d file(s)%s." (List.length files) (if has_document then ", with a document" else "")));
  List.iter (fun label ->
      let c = Option.value ~default:Jstr.empty (Dom.data label "choice") in
      Dom.set_prop label "hidden" (Jv.of_bool (not (List.mem (Jstr.to_string c) choices))))
    (Dom.query_all dialog "label[data-choice]");
  let elements = Dom.get_prop form "elements" in
  let folder = Jv.get elements "folder" in
  Jv.set folder "value" (Jv.of_jstr folder_name);
  let initial = if has_document && List.mem "project" choices then "project" else "folder" in
  Jv.set (Jv.get elements "choice") "value" (Jv.of_string initial);
  Jv.set folder "onfocus" (Jv.callback ~arity:1 (fun _ -> Jv.set (Jv.get elements "choice") "value" (Jv.of_string "folder"); Jv.undefined));
  Dom.set_prop dialog "returnValue" (Jv.of_string "");
  ignore (Jv.call (El.to_jv dialog) "showModal" [||]);
  if initial = "folder" then ignore (Jv.call folder "select" [||]);
  let fut, set = Fut.create () in
  ignore (Jv.call (El.to_jv dialog) "addEventListener" [| Jv.of_string "close"; Jv.callback ~arity:1 (fun _ ->
      set (if not (Jv.strict_equal (Dom.get_prop dialog "returnValue") (Jv.of_string "ok")) then None
           else Some (Jv.get (Jv.get elements "choice") "value", Jv.get folder "value"));
      Jv.undefined); Jv.obj [| "once", Jv.true' |] |]);
  fut

(* The entries of an archive placed as chosen, or None if the destination
   is invalid *)
let slashes = Js.re ~flags:"g" {|^\/+|\/+$|}
let place_zip files (choice, folder) =
  if not (Jv.strict_equal choice (Jv.of_string "folder")) then Some (project_root files)
  else
    let folder = Js.replace slashes ~by:"" (Jstr.trim (Jv.to_jstr folder)) in
    if Jstr.is_empty folder || Jstr.equal folder (v ".") then Some files
    else match Project.normalize_path folder with
      | None -> alert (Jstr.append (v "Invalid folder name: ") folder); None
      | Some dir ->
        (* An archive of the folder itself (icons.zip holding icons/...) *)
        let base = let l = split dir in List.nth l (List.length l - 1) in
        let prefix = Jstr.append base (v "/") in
        let files =
          if List.for_all (fun (path, _) -> starts_with ~prefix path) files
          then List.map (fun (path, d) -> Jstr.slice ~start:(Jstr.length prefix) path, d) files else files in
        Some (List.map (fun (path, d) -> Jstr.concat [ dir; v "/"; path ], d) files)

(* Files that would be replaced: true to go on *)
let normalized path = Project.normalize_path path
let confirm_replace entries =
  let existing = List.filter (fun (path, _) -> match normalized path with Some p -> has p | None -> false) entries in
  existing = [] ||
  let n = List.length existing in
  let names = Jstr.concat ~sep:(v ", ") (List.map (fun (path, _) -> Option.get (normalized path)) (take 5 existing)) in
  confirm (Jstr.concat [ v (Printf.sprintf "Replace %d existing file(s)? " n); names; (if n > 5 then v "…" else Jstr.empty) ])

let normalize_entries entries =
  List.filter_map (fun (path, d) -> Option.map (fun p -> p, d) (normalized path)) entries
let entries_js l = Jv.of_list (fun (p, d) -> Jv.of_list Fun.id [ Jv.of_jstr p; d ]) l

(* Uploads, from the file input or drag and drop (with folders). For an
   archive at the top (zip, tar, gzip), the user chooses where its files
   go. into: the folder they go to ("" for the top) *)
let replace_example = ref false (* see the welcome *)
let tex_file = Js.re ~flags:"i" {|\.tex$|}
let documentclass = Js.re {|\\documentclass|}
let add_files ?(into = Jstr.empty) entries : unit Fut.or_error =
  let rec go plain expanded = function
    | [] -> ok (Some (List.rev plain, expanded))
    | (path, data) :: rest when Js.index_of path (v "/") >= 0 || not (archive_kind path data) ->
      go ((path, data) :: plain) expanded rest
    | (path, data) :: rest ->
      Fut.bind (zip_files path data) (function
          | Error err ->
            notify_error (Jstr.concat [ v "Cannot open "; path; v ": "; str (Jv.get (Jv.repr err) "message") ]);
            go plain expanded rest
          | Ok files ->
            Fut.bind (ask_zip path files [ "project"; "root"; "folder"; "keep" ]) (function
                | None -> go plain expanded rest
                | Some ((choice, _) as answer) ->
                  if Jv.strict_equal choice (Jv.of_string "keep") then go ((path, data) :: plain) expanded rest
                  else match place_zip files answer with
                    | None -> go plain expanded rest
                    | Some placed when Jv.strict_equal choice (Jv.of_string "project") ->
                      let files = normalize_entries placed in
                      (* (with the engine its main file asks for) *)
                      let asked = List.find_map (fun (p, d) ->
                          if not (Js.test tex_file p) then None
                          else let t = App_engine.text_of_data d in
                            if Js.test documentclass t then App_engine.magic_engine t else None) files in
                      let usable = match asked with
                        | Some e when Jstr.equal e (v "luatex") ->
                          let b = Jv.call (Config.get "BUNDLES") "get" [| Config.get "DEFAULT_BUNDLE" |] in
                          not (Jv.is_none b) && Js.truthy (Jv.get b "luatexFormat")
                        | Some _ -> true | None -> false in
                      let* id = Project.create ?engine:(if usable then Option.map Jv.of_jstr asked else None)
                          (Jv.of_jstr (Zip.archive_base path)) files in
                      App_projects.open_project id;
                      ok None
                    | Some placed -> go plain (expanded @ placed) rest)) in
  let* r = go [] [] entries in
  match r with
  | None -> ok ()
  | Some (plain, expanded) ->
    let entries = normalize_entries (List.map (fun (path, d) -> in_folder into path, d) (project_root plain @ expanded)) in
    if entries = [] || not (confirm_replace entries) then ok ()
    else begin
      (* (the files of the welcome's "Open my files" replace the example,
         when untouched) *)
      let example = App_sharing.(!example) in
      let replacing = !replace_example && not (Jv.is_null example)
                      && Jstr.equal (Jstr.concat ~sep:(v ",") (paths ())) (v "manual.tex")
                      && Jv.strict_equal (Jv.of_jstr (Project.decode_text (Tarray.of_jv (data_of (v "manual.tex"))))) example in
      replace_example := false;
      if replacing then ignore (Jv.call (p ()) "remove" [| Jv.of_string "manual.tex" |]);
      ignore (Jv.call (p ()) "putAll" [| entries_js entries |]);
      let first = fst (List.hd entries) in
      if replacing then begin
        ignore (Jv.call (p ()) "setMain" [| Jv.call (p ()) "guessMain" [||] |]);
        open_ (Option.value (main ()) ~default:first)
      end;
      if open_path () = None then open_ (Option.value (main ()) ~default:first);
      notify (v (Printf.sprintf "Added %d file(s)" (List.length entries)));
      ok ()
    end

(* Expand an archive of the project *)
let extract_zip path : unit Fut.t =
  Fut.bind (zip_files path (data_of path)) (function
      | Error err ->
        notify_error (Jstr.concat [ v "Cannot open "; path; v ": "; str (Jv.get (Jv.repr err) "message") ]);
        Fut.return ()
      | Ok files ->
        Fut.map (function
            | None -> ()
            | Some answer ->
              match place_zip files answer with
              | None -> ()
              | Some entries ->
                let entries = normalize_entries entries in
                if entries <> [] && confirm_replace entries then begin
                  ignore (Jv.call (p ()) "putAll" [| entries_js entries |]);
                  notify (Jstr.concat [ v (Printf.sprintf "Extracted %d file(s) from " (List.length entries)); path ])
                end)
          (ask_zip path files [ "root"; "folder" ]))

let render_files_now () =
  render_hidden ();
  let rows = ref [] and dirs = ref [] in
  let shut = closed () in
  (* Under a closed folder: of path's parts up to depth *)
  let hidden_at parts depth =
    let rec check i = i <= depth && (set_has shut (join (take i parts)) || check (i + 1)) in check 1 in
  (* Empty folders, as 'dir/' among the files (forgotten once a file is
     in) *)
  let all = paths () in
  let folders = folders () in
  let empty = List.filter (fun dir -> not (List.exists (starts_with ~prefix:(Jstr.append dir (v "/"))) all)) folders in
  if List.length empty <> List.length folders then set_folders empty;
  let shown = List.filter (fun path -> not (is_hidden path)) all in
  let count dir = List.length (List.filter (starts_with ~prefix:(Jstr.append dir (v "/"))) shown) in
  let main = main () in
  List.iter (fun path ->
      let parts = split path in
      let name = List.nth parts (List.length parts - 1) in
      let parts = take (List.length parts - 1) parts in
      (* Headers for the directories not shared with the previous file *)
      let rec common i a b = match a, b with x :: a, y :: b when Jstr.equal x y -> common (i + 1) a b | _ -> i in
      let c = common 0 parts !dirs in
      List.iteri (fun d part ->
          if d >= c && not (hidden_at parts d) then begin
            let dir = join (take (d + 1) parts) in
            let is_open = not (set_has shut dir) in
            let li = Dom.el "li" in
            Dom.set_prop li "className" (Jv.of_string (if is_open then "dir" else "dir closed"));
            Jv.set (Jv.get (El.to_jv li) "style") "paddingLeft" (Jv.of_jstr (Jstr.append (str (Jv.of_float (0.4 +. float d))) (v "rem")));
            (* (the folder open or closed: no arrow) *)
            Dom.set_prop li "innerHTML" (Jv.of_string (Printf.sprintf {|<span class="kind"><svg class="folder" viewBox="0 0 16 16" fill="none" stroke="currentColor"
                    stroke-width="1.2" stroke-linejoin="round" aria-hidden="true">%s</svg></span><span class="name"></span>|} (folder_icon is_open)));
            let name_el = Option.get (Dom.query li ".name") in
            set_text name_el part;
            if not is_open then begin
              let n = count dir in
              let s = Dom.el "span" in
              Dom.set_prop s "className" (Jv.of_string "count");
              Dom.set_prop s "textContent" (Jv.of_string (if n > 0 then string_of_int n else ""));
              ignore (Jv.call (El.to_jv name_el) "after" [| El.to_jv s |])
            end;
            Jv.set (Dom.get_prop li "dataset") "dir" (Jv.of_jstr dir);
            El.set_at (v "aria-expanded") (Some (v (string_of_bool is_open))) li;
            Dom.set_prop li "title" (Jv.of_string ((if is_open then "Click to close" else "Click to open")
                                                   ^ "; right-click for more; drag files here to move them in"));
            Dom.set_prop li "draggable" Jv.true';
            Dom.on' li Ev.click (fun _ -> set_closed dir is_open);
            rows := li :: !rows
          end) parts;
      dirs := parts;
      if not (Jstr.is_empty name) && not (hidden_at parts (List.length parts)) then begin
        let li = Dom.el "li" in
        Dom.set_prop li "draggable" Jv.true';
        Dom.set_prop li "className" (Jv.of_string (if is_open path then "file active" else "file"));
        Jv.set (Jv.get (El.to_jv li) "style") "paddingLeft"
          (Jv.of_jstr (Jstr.append (str (Jv.of_float (0.4 +. float (List.length parts)))) (v "rem")));
        Dom.set_prop li "title" (Jv.of_jstr path);
        Jv.set (Dom.get_prop li "dataset") "path" (Jv.of_jstr path);
        let ext = Project.extension path in
        Dom.set_prop li "innerHTML" (Jv.of_string {|<span class="kind"></span><span class="name"></span><span class="actions"></span>|});
        set_text (Option.get (Dom.query li ".kind")) (Jstr.slice ~stop:4 ext);
        let name_el = Option.get (Dom.query li ".name") in
        set_text name_el name;
        let is_main = match main with Some m -> Jstr.equal m path | None -> false in
        if is_main then begin
          let star = Dom.el "span" in
          Dom.set_prop star "className" (Jv.of_string "main-mark");
          Dom.set_prop star "textContent" (Jv.of_string "★");
          Dom.set_prop star "title" (Jv.of_string "Main file");
          ignore (Jv.call (El.to_jv name_el) "after" [| El.to_jv star |])
        end;
        if App_outputs.rewritten path then begin
          El.set_class (v "rewritten") true li;
          let update = Dom.el "button" in
          Dom.set_prop update "className" (Jv.of_string "icon update");
          Dom.set_prop update "textContent" (Jv.of_string "⟳");
          Dom.set_prop update "title" (Jv.of_string "TeX rewrote this file (it reads its own version): click to update the project's");
          ignore (Jv.call (El.to_jv update) "addEventListener" [| Jv.of_string "click"; Jv.callback ~arity:1 (fun e ->
              ignore (Jv.call e "stopPropagation" [||]); App_outputs.update_from_tex path; Jv.undefined) |]);
          ignore (Jv.call (El.to_jv name_el) "after" [| El.to_jv update |])
        end;
        let actions = Option.get (Dom.query li ".actions") in
        let action label title f =
          let b = Dom.el "button" in
          Dom.set_prop b "className" (Jv.of_string "icon");
          Dom.set_prop b "textContent" (Jv.of_string label);
          Dom.set_prop b "title" (Jv.of_string title);
          ignore (Jv.call (El.to_jv b) "addEventListener" [| Jv.of_string "click"; Jv.callback ~arity:1 (fun e ->
              ignore (Jv.call e "stopPropagation" [||]); f (); Jv.undefined) |]);
          El.append_children actions [ b ] in
        if Jstr.equal ext (v "tex") && not is_main then
          action "★" "Make it the main file" (fun () -> ignore (Jv.call (p ()) "setMain" [| Jv.of_jstr path |]));
        if archive_kind path (data_of path) then action "⇲" "Extract…" (fun () -> ignore (extract_zip path));
        action "✎" "Rename" (fun () -> rename_file path);
        action "✕" "Delete" (fun () -> delete_file path);
        Dom.on' li Ev.click (fun _ -> open_in_editor path);
        rows := li :: !rows
      end)
    (locale_sort (shown @ List.map (fun dir -> Jstr.append dir (v "/")) empty));
  El.set_children (el "files") (List.rev !rows)

let () = render_files_ref := render_files_now

let read_file file = Fut.map (function
    | Ok b -> Ok (Jv.new' (Jv.get Jv.global "Uint8Array") [| b |])
    | Error e -> Error e) (Sync.await_js (Jv.call file "arrayBuffer" [||]))

(* Files of a dropped entry *)
let rec read_entry ?(prefix = Jstr.empty) entry : (Jstr.t * Jv.t) list Fut.t =
  if Js.truthy (Jv.get entry "isFile") then begin
    let fut, set = Fut.create () in
    ignore (Jv.call entry "file" [|
        Jv.callback ~arity:1 (fun f ->
            ignore (Fut.map (function
                | Ok d -> set [ Jstr.append prefix (str (Jv.get f "name")), d ]
                | Error _ -> ()) (read_file f));
            Jv.undefined);
        Jv.callback ~arity:1 (fun _ -> set []; Jv.undefined) |]);
    fut
  end
  else if not (Js.truthy (Jv.get entry "isDirectory")) then Fut.return []
  else begin
    let reader = Jv.call entry "createReader" [||] and children = ref [] in
    let fut, set = Fut.create () in
    (* readEntries returns the children in batches, then an empty one *)
    let rec next () =
      ignore (Jv.call reader "readEntries" [|
          Jv.callback ~arity:1 (fun batch ->
              let batch = Jv.to_list Fun.id batch in
              if batch <> [] then (children := !children @ batch; next ())
              else
                ignore (Fut.map (fun nested -> set (List.concat nested))
                          (Fut.of_list (List.map (fun e -> read_entry ~prefix:(Jstr.concat [ prefix; str (Jv.get entry "name"); v "/" ]) e) !children)));
              Jv.undefined);
          Jv.callback ~arity:1 (fun _ -> set []; Jv.undefined) |]) in
    next ();
    fut
  end

(* The project as a zip, with the latest edits *)
let project_zip () : Blob.t Fut.or_error =
  save_edits ();
  (* Edits not sent yet are taken from the editor *)
  let edited = get "edited" in
  let text path =
    if Jv.to_bool (Jv.call edited "has" [| Jv.of_jstr path |]) then
      let st = call "editorState" [| Jv.of_jstr path |] in
      if Jv.is_none st then None else Some (Jv.to_jstr (Jv.call (Jv.get st "doc") "toString" [||]))
    else None in
  Zip.make_zip (List.map (fun path ->
      path, match text path with Some t -> Js.encode t | None -> Tarray.of_jv (data_of path)) (paths ()))

let file_name_chars = Js.re ~flags:"g" {|[\\/:*?"<>|]+|}
let download_project () : unit Fut.or_error =
  if Jv.to_int (Jv.get (files ()) "size") = 0 then (notify (v "No files to download"); ok ())
  else
    let* blob = project_zip () in
    let main = Option.map (fun m -> let l = split m in Js.replace tex_ext ~by:"" (List.nth l (List.length l - 1))) (main ()) in
    let name = Jstr.trim (Js.replace file_name_chars ~by:"-" (str (Jv.get (p ()) "name"))) in
    let name = if not (Jstr.is_empty name) then name
      else match main with Some m when not (Jstr.is_empty m) -> m | _ -> v "project" in
    download (Jv.call (Jv.get Jv.global "URL") "createObjectURL" [| Blob.to_jv blob |]) (Jstr.append name (v ".zip"));
    ok ()

let move_type = Jv.of_string "application/x-texpresso-move"
let types e = let dt = Jv.get e "dataTransfer" in if Jv.is_none dt then None else Some (Jv.get dt "types")
let drags t e = match types e with Some ts -> Jv.to_bool (Jv.call ts "includes" [| t |]) | None -> false
let drags_move = drags move_type
let drags_files = drags (Jv.of_string "Files")
let closest e sel = let t = Jv.get e "target" in Jv.call t "closest" [| Jv.of_string sel |]
let dataset li k = let x = Jv.get (Jv.get li "dataset") k in if Jv.is_undefined x then None else Some (Jv.to_jstr x)

(* The folder a drop at e goes to: that of the row under it, "" below
   them *)
let drop_dir e =
  let li = closest e "#files li" in
  if Jv.is_none li then Jstr.empty
  else match dataset li "dir" with Some d -> d | None -> dir_of (Option.get (dataset li "path"))
let clear_drop_target () =
  El.set_class (v "drop-root") false (el "files");
  List.iter (fun li -> El.set_class (v "drop-into") false li) (Dom.query_all (el "files") ".drop-into")
let show_drop_target dir =
  clear_drop_target ();
  if Jstr.is_empty dir then El.set_class (v "drop-root") true (el "files")
  else
    let escaped = Jv.to_jstr (Jv.call (Jv.get Jv.global "CSS") "escape" [| Jv.of_jstr dir |]) in
    Option.iter (fun li -> El.set_class (v "drop-into") true li)
      (Dom.query (el "files") (Jstr.to_string (Jstr.concat [ v "li.dir[data-dir=\""; escaped; v "\"]" ])))

let listen target name f = ignore (Jv.call target "addEventListener" [| Jv.of_string name; Jv.callback ~arity:1 (fun e -> f e; Jv.undefined) |])

type dragged = Path of Jstr.t | Dir of Jstr.t

let setup () =
  listen (El.to_jv (el "hide-aux")) "change" (fun e ->
      (* (the choices made for auxiliary files are for the other setting) *)
      let hidden = Jv.obj [||] in
      List.iter (fun (p, h) -> if has p && not (is_aux p) then Jv.set' hidden p h) (entries (hidden_map ()));
      ignore (Jv.call (p ()) "setMeta" [| Jv.obj [| "hideAux", Jv.get (Jv.get e "target") "checked"; "hidden", hidden |] |]);
      render_files ());
  listen (El.to_jv (el "hidden")) "click" (fun e ->
      let li = closest e "#hidden li" in
      match if Jv.is_none li then None else dataset li "path" with
      | None -> ()
      | Some path ->
        if Js.truthy (closest e ".unhide") then set_hidden [ path ] false
        else open_in_editor path);
  listen (El.to_jv (el "hidden")) "contextmenu" (fun e ->
      let li = closest e "#hidden li" in
      match if Jv.is_none li then None else dataset li "path" with
      | None -> ()
      | Some path ->
        ignore (Jv.call e "preventDefault" [||]);
        open_file_menu [
          Some ("Open", fun () -> open_in_editor path);
          Some ("Show in the list", fun () -> set_hidden [ path ] false);
          Some ("Download", fun () -> download_file path);
          Some ("Delete…", fun () -> delete_file path) ]
          (Jv.to_float (Jv.get e "clientX")) (Jv.to_float (Jv.get e "clientY")));
  let menu = El.to_jv (file_menu ()) in
  listen menu "click" (fun e ->
      let b = closest e "button" in
      let f = if Jv.is_none b then None
        else match dataset b "i" with
          | Some i -> (match int_of_string_opt (Jstr.to_string i) with
              | Some i when i >= 0 && i < Array.length !file_menu_actions -> Some !file_menu_actions.(i) | _ -> None)
          | None -> None in
      close_file_menu ();
      Option.iter (fun f -> f ()) f);
  listen menu "keydown" (fun e ->
      let items = Dom.query_all (file_menu ()) "button" in
      let n = List.length items in
      let active = Jv.get (Jv.get Jv.global "document") "activeElement" in
      let rec index i = function [] -> -1 | x :: r -> if Jv.strict_equal (El.to_jv x) active then i else index (i + 1) r in
      let i = index 0 items in
      let focus k = ignore (Jv.call (El.to_jv (List.nth items k)) "focus" [||]) in
      let key = Jv.to_string (Jv.get e "key") in
      let handled = match key with
        | "Escape" -> close_file_menu (); true
        | "ArrowDown" -> focus ((i + 1) mod n); true
        | "ArrowUp" -> focus ((i - 1 + n) mod n); true
        | _ -> false in
      if handled then ignore (Jv.call e "preventDefault" [||]));
  listen (Jv.get Jv.global "document") "pointerdown" (fun e ->
      if not (Js.truthy (Jv.get menu "hidden")) && not (Jv.to_bool (Jv.call menu "contains" [| Jv.get e "target" |])) then close_file_menu ());
  listen Jv.global "blur" (fun _ -> close_file_menu ());
  let files_el = El.to_jv (el "files") in
  listen files_el "contextmenu" (fun e ->
      let lock = Jv.call (Jv.get Jv.global "document") "getElementById" [| Jv.of_string "lock" |] in
      if Jv.is_none lock || Js.truthy (Jv.get lock "hidden") then begin
        let li = closest e "#files li" in
        ignore (Jv.call e "preventDefault" [||]);
        let items = match if Jv.is_none li then None, None else dataset li "path", dataset li "dir" with
          | Some path, _ when not (Jstr.is_empty path) ->
            let dir = dir_of path in
            [ Some ("Open", fun () -> open_in_editor path) ]
            @ (if Jstr.equal (Project.extension path) (v "tex") && not (is_main path)
               then [ Some ("Make it the main file", fun () -> ignore (Jv.call (p ()) "setMain" [| Jv.of_jstr path |])) ] else [])
            @ (if archive_kind path (data_of path) then [ Some ("Extract…", fun () -> ignore (extract_zip path)) ] else [])
            @ [ Some ("Rename…", fun () -> rename_file path);
                Some ("Download", fun () -> download_file path);
                Some ("Hide", fun () -> set_hidden [ path ] true);
                Some ("Delete…", fun () -> delete_file path);
                None;
                Some ((if Jstr.is_empty dir then "New file…" else Printf.sprintf "New file in %s/…" (Jstr.to_string dir)), fun () -> new_file_in dir);
                Some ((if Jstr.is_empty dir then "New folder…" else Printf.sprintf "New folder in %s/…" (Jstr.to_string dir)), fun () -> new_folder_in dir) ]
          | _, Some dir when not (Jstr.is_empty dir) ->
            [ Some ("New file in it…", fun () -> new_file_in dir);
              Some ("New folder in it…", fun () -> new_folder_in dir);
              None;
              Some ("Rename…", fun () -> rename_dir dir);
              Some ("Hide its files", fun () ->
                  set_hidden (List.filter (starts_with ~prefix:(Jstr.append dir (v "/"))) (paths ())) true);
              Some ("Delete…", fun () -> delete_dir dir) ]
          | _ -> [ Some ("New file…", fun () -> new_file_in Jstr.empty); Some ("New folder…", fun () -> new_folder_in Jstr.empty) ] in
        open_file_menu items (Jv.to_float (Jv.get e "clientX")) (Jv.to_float (Jv.get e "clientY"))
      end);
  (* Drag and drop in the files pane: a file or folder onto a folder (or
     below the files: to the top) moves it there. A file dragged out of the
     window is saved there (Chrome and Edge: DownloadURL). *)
  let dragged = ref None in
  let drag_over_dir = ref None and drag_over_timer = ref (Jv.of_int 0) in
  let stop_drag_over () = ignore (Jv.call Jv.global "clearTimeout" [| !drag_over_timer |]); drag_over_dir := None in
  listen files_el "dragstart" (fun e ->
      let li = closest e "#files li" in
      if not (Jv.is_none li) then begin
        let d = match dataset li "path" with Some p -> Path p | None -> Dir (Option.value (dataset li "dir") ~default:Jstr.empty) in
        dragged := Some d;
        let dt = Jv.get e "dataTransfer" in
        ignore (Jv.call dt "setData" [| move_type; Jv.of_jstr (match d with Path p | Dir p -> p) |]);
        Jv.set dt "effectAllowed" (Jv.of_string "copyMove");
        match d with
        | Path path ->
          flush_edits ();
          let url = blob_url (data_of path) in
          ignore (Jv.call dt "setData" [| Jv.of_string "DownloadURL";
                                          Jv.of_jstr (Jstr.concat [ v "application/octet-stream:"; base_name path; v ":"; str url ]) |]);
          revoke_later url
        | Dir _ -> ()
      end);
  listen files_el "dragend" (fun _ -> dragged := None; clear_drop_target (); stop_drag_over ());
  listen files_el "dragover" (fun e ->
      if drags_move e || drags_files e then begin
        ignore (Jv.call e "preventDefault" [||]);
        let dir = drop_dir e in
        if drags_move e then Jv.set (Jv.get e "dataTransfer") "dropEffect" (Jv.of_string "move");
        show_drop_target dir;
        (* Held over a closed folder: opened *)
        let over = let li = closest e "#files li.dir.closed" in if Jv.is_none li then None else dataset li "dir" in
        if not (Option.equal Jstr.equal over !drag_over_dir) then begin
          ignore (Jv.call Jv.global "clearTimeout" [| !drag_over_timer |]);
          drag_over_dir := over;
          Option.iter (fun over ->
              drag_over_timer := Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ ->
                  drag_over_dir := None; set_closed over false; show_drop_target over; Jv.undefined); Jv.of_int 700 |]) over
        end
      end);
  listen files_el "dragleave" (fun e ->
      if not (Jv.to_bool (Jv.call files_el "contains" [| Jv.get e "relatedTarget" |])) then begin
        clear_drop_target (); stop_drag_over ()
      end);
  listen files_el "drop" (fun e ->
      clear_drop_target ();
      stop_drag_over ();
      match !dragged with
      | Some d when drags_move e ->
        ignore (Jv.call e "preventDefault" [||]);
        ignore (Jv.call e "stopPropagation" [||]);
        let dir = drop_dir e in
        (match d with
         | Path path -> move_file path dir
         | Dir from ->
           if not (Jstr.equal (dir_of from) dir) && not (Jstr.equal dir from) && not (in_dir from dir) then
             ignore (move_dir from (in_folder dir (base_name from))));
        dragged := None
      | _ -> ());
  Dom.on' (el "new-file") Ev.click (fun _ -> new_file ());
  Dom.on' (el "upload") Ev.click (fun _ -> ignore (Jv.call (El.to_jv (el "upload-input")) "click" [||]));
  Dom.on' (el "upload-folder") Ev.click (fun _ -> ignore (Jv.call (El.to_jv (el "upload-folder-input")) "click" [||]));
  (* Files of a folder have a relative path starting with its name *)
  let uploaded e =
    let target = Jv.get e "target" in
    let fs = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.get target "files" |]) in
    Jv.set target "value" (Jv.of_string "");
    ignore (Fut.map (fun entries -> ignore (add_files (List.filter_map Fun.id entries)))
              (Fut.of_list (List.map (fun f ->
                   let rel = Jv.get f "webkitRelativePath" in
                   let name = if Js.truthy rel then str rel else str (Jv.get f "name") in
                   Fut.map (function Ok d -> Some (name, d) | Error _ -> None) (read_file f)) fs))) in
  listen (El.to_jv (el "upload-input")) "change" uploaded;
  listen (El.to_jv (el "upload-folder-input")) "change" uploaded;
  Dom.on' (el "download") Ev.click (fun _ -> ignore (download_project ()));
  let drag_depth = ref 0 in
  let body () = Document.body G.document in
  listen Jv.global "dragenter" (fun e ->
      if drags_files e then begin incr drag_depth; El.set_class (v "dragging") true (body ()) end);
  listen Jv.global "dragleave" (fun e ->
      if drags_files e then begin
        decr drag_depth;
        if !drag_depth <= 0 then begin drag_depth := 0; El.set_class (v "dragging") false (body ()) end
      end);
  listen Jv.global "dragover" (fun e -> if drags_files e then ignore (Jv.call e "preventDefault" [||]));
  listen Jv.global "drop" (fun e ->
      if drags_files e then begin
        ignore (Jv.call e "preventDefault" [||]);
        drag_depth := 0;
        El.set_class (v "dragging") false (body ());
        let dt = Jv.get e "dataTransfer" in
        let items = List.filter Js.truthy (List.map (fun item ->
            if Jv.is_none (Jv.get item "webkitGetAsEntry") then Jv.undefined else Jv.call item "webkitGetAsEntry" [||])
            (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.get dt "items" |]))) in
        let fs = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.get dt "files" |]) in
        let into = if Jv.to_bool (Jv.call files_el "contains" [| Jv.get e "target" |]) then drop_dir e else Jstr.empty in
        clear_drop_target ();
        ignore (Fut.map (fun entries -> ignore (add_files ~into entries))
                  (if items <> [] then Fut.map List.concat (Fut.of_list (List.map (fun entry -> read_entry entry) items))
                   else Fut.map (List.filter_map Fun.id) (Fut.of_list (List.map (fun f ->
                       Fut.map (function Ok d -> Some (str (Jv.get f "name"), d) | Error _ -> None) (read_file f)) fs))))
      end);
  Dom.on' (el "reset") Ev.click (fun _ ->
      if confirm (v "Remove all the files of the project, and start again from the example?") then
        ignore (let* () = Project.clear (project_ml ()) in App_sharing.seed ()))

let exports =
  let promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) f in
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "renderFiles", Jv.callback ~arity:1 (fun _ -> render_files (); Jv.undefined);
    "renderMainSelect", Jv.callback ~arity:1 (fun _ -> render_main_select (); Jv.undefined);
    "openDirsOf", Jv.callback ~arity:1 (fun path -> open_dirs_of (Jv.to_jstr path); Jv.undefined);
    "openFileMenu", Jv.callback ~arity:3 (fun items x y -> open_file_menu_js items x y; Jv.undefined);
    "extractZip", Jv.callback ~arity:1 (fun path -> promise (Fut.map (fun () -> Ok ()) (extract_zip (Jv.to_jstr path))));
    "addFiles", Jv.callback ~arity:2 (fun entries o ->
        let into = if Jv.is_none o then Jstr.empty else let i = Jv.get o "into" in if Jv.is_none i then Jstr.empty else Jv.to_jstr i in
        promise (Sync.guard (fun () ->
            add_files ~into (Jv.to_list (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), Jv.Jarray.get e 1) entries))));
    "projectZip", Jv.callback ~arity:1 (fun _ -> Fut.to_promise ~ok:Blob.to_jv (project_zip ()));
    "setReplaceExample", Jv.callback ~arity:1 (fun b -> replace_example := Js.truthy b; Jv.undefined);
  |]
