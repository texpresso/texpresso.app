(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let p () = project ()
let meta () = (p ()).meta
let paths () = Project.paths (p ())
let is_main path = match main () with Some m -> Js.Str.equal m path | None -> false
let has path = has_file path
let is_open path = match open_path () with Some o -> Js.Str.equal o path | None -> false
let folders () = Project.folders (p ())
let set_folders l = Project.set_folders (p ()) l
let open_ path = open_file path
let confirm = Dom_more.confirm
let alert = Dom_more.alert
let notify_error text = notify ~is_error:true text
let set_text e t = Dom.set_text e t
let starts_with ~prefix s = Jstr.starts_with ~prefix s
let split path = Jstr.cuts ~sep:(v "/") path
let join parts = Jstr.concat ~sep:(v "/") parts
let rec take n = function x :: r when n > 0 -> x :: take (n - 1) r | _ -> []
let locale_sort l = List.stable_sort Js_string.locale_compare l
let hidden = El.Prop.hidden
let class_name = El.Prop.jstr (v "className")
let inner_html = El.Prop.jstr (v "innerHTML")
let draggable = El.Prop.bool (v "draggable")
let set_data e k x = El.set_at (Jstr.append (v "data-") (v k)) (Some x) e
(* The message of an error ([String(err.message)]) *)
let message err = Option.value (Js_error.message_opt err) ~default:(v "undefined")

let render_main_select () =
  let select = el "main" in
  let main = main () in
  (* (new Option(text, value, defaultSelected, selected)) *)
  let option ?(default = false) text value selected =
    let o = El.option ~at:(At.value value :: (if default then [ At.selected ] else []))
        (if Jstr.is_empty text then [] else [ El.txt text ]) in
    El.set_prop (El.Prop.bool (v "selected")) selected o;
    o in
  El.set_children select (List.map (fun path ->
      let selected = match main with Some m -> Js.Str.equal m path | None -> false in
      option path path selected)
      (Project.tex_files (p ())));
  if Option.is_none main then
    El.append_children select [ option ~default:true (v "(none)") Jstr.empty true ]

(* Folders closed in the files pane, per project, in this browser *)
let closed_key = v "texpresso.closed:"
let closed_dirs = ref (Js_set.create ())
let closed_of = ref None
let id () = (p ()).id
let closed_key_of id = Jstr.to_string (Jstr.append closed_key id)
(* (the JSON of an array of folders) *)
let closed () =
  if not (Option.equal Js.Str.equal !closed_of (Some (id ()))) then begin
    closed_of := Some (id ());
    let set = Js_set.create () in
    (match Option.bind (Local_storage.get_item (closed_key_of (id ()))) Json_value.parse with
     | Some dirs when Json_value.is_array dirs ->
       List.iter (fun d -> Option.iter (Js_set.add set) (Json_value.string d)) (Json_value.to_list dirs)
     | _ -> ());
    closed_dirs := set
  end;
  !closed_dirs
let set_has = Js_set.mem
let save_closed () =
  let key = closed_key_of (id ()) in
  if Js_set.length !closed_dirs > 0 then
    Local_storage.set_item key (Json_value.stringify (Json_value.array (List.map Json_value.of_jstr (Js_set.elements !closed_dirs))))
  else Local_storage.remove_item key

(* (render_files, defined below) *)
let render_files_ref = ref (fun () -> ())
let render_files () = !render_files_ref ()

let set_closed dir value =
  let set = closed () in
  if value <> set_has set dir then begin
    (if value then Js_set.add set dir else Js_set.remove set dir);
    save_closed ();
    render_files ()
  end

(* The folders of path opened (it is shown) *)
let open_dirs_of path =
  let set = closed () and parts = let l = split path in take (List.length l - 1) l in
  let changed = ref false in
  for i = 1 to List.length parts do
    let dir = join (take i parts) in
    let had = Js_set.mem set dir in
    if had then Js_set.remove set dir;
    changed := had || !changed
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
  if List.exists (fun s -> Js.Str.equal s (v "_minted")) parts || Js.test minted_name name then true
  else
    let dot = Js.index_of name (v ".") in
    if dot <= 0 then false
    else
      let rec from i =
        i >= 0 && (List.exists (String.equal (Jstr.to_string (Js.Str.lower (Jstr.slice ~start:(i + 1) name)))) aux_extensions
                   || from (Js.index_of ~from:(i + 1) name (v "."))) in
      from dot
      (* the PDF of the main file *)
      || (match main () with Some m -> Js.Str.equal path (Jstr.append (Js.replace tex_ext ~by:"" m) (v ".pdf")) | None -> false)
let hide_aux () = match (meta ()).hide_aux with Some false -> false | _ -> true
let hidden_list () = Option.value ~default:[] (meta ()).hidden
let is_hidden path =
  match List.find_map (fun (p, h) -> if Js.Str.equal p path then Some h else None) (hidden_list ()) with
  | None -> hide_aux () && is_aux path
  | Some h -> h
let set_hidden paths hide =
  let hidden = List.fold_left (fun hidden path ->
      if hide_aux () && is_aux path = hide then List.filter (fun (p, _) -> not (Js.Str.equal p path)) hidden
      else if List.exists (fun (p, _) -> Js.Str.equal p path) hidden
      then List.map (fun (p, h) -> p, if Js.Str.equal p path then hide else h) hidden
      else hidden @ [ path, hide ])
      (List.filter (fun (p, _) -> has p) (hidden_list ())) paths in
  Project.set_meta (p ()) [ Hidden hidden ];
  render_files ()

let render_hidden () =
  let all = paths () in
  let hidden = locale_sort (List.filter is_hidden all) in
  El.set_prop El.Prop.checked (hide_aux ()) (el "hide-aux");
  El.set_prop El.Prop.hidden (List.is_empty hidden && not (List.exists is_aux all)) (el "hidden-box");
  set_text (Option.get (Dom.query (el "hidden-box") "summary"))
    (if not (List.is_empty hidden) then v (Printf.sprintf "Hidden files (%d)" (List.length hidden)) else v "Hidden files");
  El.set_children (el "hidden") (List.map (fun path ->
      let li = Dom.el "li" in
      set_data li "path" path;
      El.set_prop class_name (v (if is_open path then "active" else "")) li;
      El.set_prop El.Prop.title (Jstr.append path (v ": click to open, right-click for more")) li;
      El.set_prop inner_html (v {|<span class="name"></span><button class="icon unhide" title="Show it in the list">⊕</button>|}) li;
      set_text (Option.get (Dom.query li ".name")) path;
      li) hidden)

let ask_path message initial =
  match Dom_more.prompt message initial with
  | None -> None
  | Some answer ->
    let path = Project.normalize_path (Jstr.trim answer) in
    if Option.is_none path then alert (Jstr.append (v "Invalid file name: ") answer);
    path

let new_file () =
  match ask_path (v "Name of the new file:") (v "chapter.tex") with
  | None -> ()
  | Some path ->
    if not (has path) then Project.put_text (p ()) path Jstr.empty;
    open_ path

let rename_file path =
  flush_edits ();
  match ask_path (Jstr.concat [ v "Rename "; path; v " to:" ]) path with
  | Some to_ when not (Js.Str.equal to_ path) ->
    if not (has to_) || confirm (Jstr.append to_ (v " exists, replace it?")) then begin
      Project.rename (p ()) path to_;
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
    if not (has path) then Project.put_text (p ()) path Jstr.empty;
    open_ path;
    App_layout.reveal "edit"

let new_folder_in dir =
  match ask_path (v "Name of the new folder:") (in_folder dir (v "figures")) with
  | None -> ()
  | Some path ->
    if not (List.exists (in_dir path) (paths ())) then set_folders (folders () @ [ path ]);
    render_files ()
let new_folder () = new_folder_in Jstr.empty

(* The folder of a file (or folder) moved or deleted stays, even emptied *)
let keep_dir path =
  let dir = dir_of path in
  if not (Jstr.is_empty dir) && not (List.exists (Js.Str.equal dir) (folders ())) then set_folders (folders () @ [ dir ])

(* Files and empty folders from one folder to another: false if
   cancelled *)
let move_dir from to_ =
  if Js.Str.equal from to_ then true
  else if in_dir from to_ then (alert (Jstr.concat [ v "Cannot move "; from; v " into itself" ]); false)
  else begin
    flush_edits ();
    let n = Jstr.length from in
    let moved p = Jstr.append to_ (Jstr.slice ~start:n p) in
    let pairs = List.filter_map (fun p -> if in_dir from p then Some (p, moved p) else None) (paths ()) in
    let clashes = List.filter (fun (_, p) -> has p && not (in_dir from p)) pairs in
    if not (List.is_empty clashes) && not (confirm (Jstr.append (Jstr.concat ~sep:(v ", ") (List.map snd clashes)) (v " exist(s), replace?"))) then false
    else begin
      keep_dir from;
      set_folders (List.map (fun d -> if Js.Str.equal d from || in_dir from d then moved d else d) (folders ()));
      let opened = List.find_opt (fun (p, _) -> is_open p) pairs in
      Project.rename_all (p ()) pairs;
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
  if List.is_empty ps || confirm (Jstr.concat [ v "Delete "; dir; v (Printf.sprintf "/ and its %d file(s)?" (List.length ps)) ]) then begin
    keep_dir dir;
    set_folders (List.filter (fun d -> not (Js.Str.equal d dir) && not (in_dir dir d)) (folders ()));
    Project.remove_all (p ()) ps;
    render_files ()
  end

let move_file path dir =
  let to_ = in_folder dir (base_name path) in
  if not (Js.Str.equal to_ path) then begin
    flush_edits ();
    if not (has to_) || confirm (Jstr.append to_ (v " exists, replace it?")) then begin
      let was_open = is_open path in
      keep_dir path;
      Project.rename (p ()) path to_;
      if was_open then open_ to_
    end
  end

let delete_file path =
  if confirm (Jstr.concat [ v "Delete "; path; v "?" ]) then begin
    keep_dir path;
    Project.remove (p ()) path
  end

let revoke_later url = ignore (G.set_timeout ~ms:60000 (fun () -> Blob_url.revoke url))
let href = El.Prop.jstr (v "href")
let download url name =
  let a = Dom.el "a" in
  El.set_prop href url a;
  El.set_prop (El.Prop.jstr (v "download")) name a;
  El.click a;
  revoke_later (El.prop href a)

let download_file path =
  flush_edits ();
  Option.iter (fun data -> download (Blob_url.create (Uint8.to_blob [ data ])) (base_name path)) (file path)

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
        Dom.set_text b (v label);
        set_data b "i" (Jstr.of_int (List.length !actions));
        actions := f :: !actions;
        b) items);
  file_menu_actions := Array.of_list (List.rev !actions);
  El.set_prop hidden false menu;
  let r = Dom.rect menu in
  Dom.style menu "left" (Dom.px (Float.max 0. (Float.min x (Dom.inner_width () -. r.width))));
  Dom.style menu "top" (Dom.px (Float.max 0. (Float.min y (Dom.inner_height () -. r.height))));
  El.set_has_focus true (Option.get (Dom.query menu "button"))
let close_file_menu () = El.set_prop hidden true (file_menu ())

let open_in_editor path = open_ path; App_layout.reveal "edit"
let archive_kind path data = Option.is_some (Zip.archive_kind path data)
let is_archive path = match file path with Some data -> archive_kind path data | None -> false

(* Archives (zip, tar, gzip: see zip.ml) *)
let is_document (path, data) =
  Js.test (Js.re {|^[^/]+\.tex$|}) path && Js.test (Js.re {|\\documentclass|}) (Project.decode_text data)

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
let zip_files name data : (Jstr.t * Tarray.uint8) list Fut.or_error =
  let* files = Zip.read_archive name data in
  ok (List.filter (fun (path, _) -> not (Js.test system_file path)) files)

(* Where the files of an archive go: Some (choice, folder) or None
   (cancel). choice is "project" (a new project), "root", "folder" or
   "keep". *)
let ask_zip ?folder_name name files choices : (string * Jstr.t) option Fut.t =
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
      El.set_prop hidden (not (List.exists (String.equal (Jstr.to_string c)) choices)) label)
    (Dom.query_all dialog "label[data-choice]");
  let folder = Dom_more.form_element form "folder" in
  El.set_prop El.Prop.value folder_name folder;
  let initial = if has_document && List.exists (String.equal "project") choices then "project" else "folder" in
  Dom_more.set_form_value form "choice" (v initial);
  Dom_more.set_handler folder "focus" (fun () -> Dom_more.set_form_value form "choice" (v "folder"));
  Dom_more.set_return_value dialog Jstr.empty;
  Dom_more.show_modal dialog;
  if initial = "folder" then El.select_text folder;
  let fut, set = Fut.create () in
  Dom.on' ~opts:(Ev.listen_opts ~once:true ()) dialog Ev.close (fun _ ->
      set (if not (Js.Str.equal (Dom_more.return_value dialog) (v "ok")) then None
           else Some (Jstr.to_string (Dom_more.form_value form "choice"), El.prop El.Prop.value folder)));
  fut

(* The entries of an archive placed as chosen, or None if the destination
   is invalid *)
let slashes = Js.re ~flags:"g" {|^\/+|\/+$|}
let place_zip files (choice, folder) =
  if not (String.equal choice "folder") then Some (project_root files)
  else
    let folder = Js.replace slashes ~by:"" (Jstr.trim folder) in
    if Jstr.is_empty folder || Js.Str.equal folder (v ".") then Some files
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
  List.is_empty existing ||
  let n = List.length existing in
  let names = Jstr.concat ~sep:(v ", ") (List.map (fun (path, _) -> Option.get (normalized path)) (take 5 existing)) in
  confirm (Jstr.concat [ v (Printf.sprintf "Replace %d existing file(s)? " n); names; (if n > 5 then v "…" else Jstr.empty) ])

let normalize_entries entries =
  List.filter_map (fun (path, d) -> Option.map (fun p -> p, d) (normalized path)) entries
let put_all l = Project.put_all (p ()) l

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
            notify_error (Jstr.concat [ v "Cannot open "; path; v ": "; message err ]);
            go plain expanded rest
          | Ok files ->
            Fut.bind (ask_zip path files [ "project"; "root"; "folder"; "keep" ]) (function
                | None -> go plain expanded rest
                | Some ((choice, _) as answer) ->
                  if String.equal choice "keep" then go ((path, data) :: plain) expanded rest
                  else match place_zip files answer with
                    | None -> go plain expanded rest
                    | Some placed when String.equal choice "project" ->
                      let files = normalize_entries placed in
                      (* (with the engine its main file asks for) *)
                      let asked = List.find_map (fun (p, d) ->
                          if not (Js.test tex_file p) then None
                          else let t = decode d in
                            if Js.test documentclass t then App_engine.magic_engine t else None) files in
                      let usable = match asked with
                        | Some e when Js.Str.equal e (v "luatex") ->
                          (match Config.bundle (Config.default_bundle ()) with
                           | Some b -> (match b.luatex_format with Some f -> f <> "" | None -> false)
                           | None -> false)
                        | Some _ -> true | None -> false in
                      let* id = Project.create ?engine:(if usable then asked else None)
                          (Zip.archive_base path) (List.map (fun (p, d) -> p, Idb.Value.of_bytes d) files) in
                      App_projects.open_project id;
                      ok None
                    | Some placed -> go plain (expanded @ placed) rest)) in
  let* r = go [] [] entries in
  match r with
  | None -> ok ()
  | Some (plain, expanded) ->
    let entries = normalize_entries (List.map (fun (path, d) -> in_folder into path, d) (project_root plain @ expanded)) in
    if List.is_empty entries || not (confirm_replace entries) then ok ()
    else begin
      (* (the files of the welcome's "Open my files" replace the example,
         when untouched) *)
      let replacing = match App_sharing.(!example) with
        | Some example ->
          !replace_example
          && Js.Str.equal (Jstr.concat ~sep:(v ",") (paths ())) (v "manual.tex")
          && (match file (v "manual.tex") with Some d -> Js.Str.equal (Project.decode_text d) example | None -> false)
        | None -> false in
      replace_example := false;
      if replacing then Project.remove (p ()) (v "manual.tex");
      put_all entries;
      let first = fst (List.hd entries) in
      if replacing then begin
        Project.set_main (p ()) (Project.guess_main (p ()));
        open_ (Option.value (main ()) ~default:first)
      end;
      if Option.is_none (open_path ()) then open_ (Option.value (main ()) ~default:first);
      notify (v (Printf.sprintf "Added %d file(s)" (List.length entries)));
      ok ()
    end

(* Expand an archive of the project *)
let extract_zip path : unit Fut.t =
  match file path with
  | None -> Fut.return ()
  | Some data ->
    Fut.bind (zip_files path data) (function
        | Error err ->
          notify_error (Jstr.concat [ v "Cannot open "; path; v ": "; message err ]);
          Fut.return ()
        | Ok files ->
          Fut.map (function
              | None -> ()
              | Some answer ->
                match place_zip files answer with
                | None -> ()
                | Some entries ->
                  let entries = normalize_entries entries in
                  if not (List.is_empty entries) && confirm_replace entries then begin
                    put_all entries;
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
      let rec common i a b = match a, b with x :: a, y :: b when Js.Str.equal x y -> common (i + 1) a b | _ -> i in
      let c = common 0 parts !dirs in
      List.iteri (fun d part ->
          if d >= c && not (hidden_at parts d) then begin
            let dir = join (take (d + 1) parts) in
            let is_open = not (set_has shut dir) in
            let li = Dom.el "li" in
            El.set_prop class_name (v (if is_open then "dir" else "dir closed")) li;
            Dom.style li "paddingLeft" (Js.num_str (0.4 +. float d) ^ "rem");
            (* (the folder open or closed: no arrow) *)
            El.set_prop inner_html (v (Printf.sprintf {|<span class="kind"><svg class="folder" viewBox="0 0 16 16" fill="none" stroke="currentColor"
                    stroke-width="1.2" stroke-linejoin="round" aria-hidden="true">%s</svg></span><span class="name"></span>|} (folder_icon is_open))) li;
            let name_el = Option.get (Dom.query li ".name") in
            set_text name_el part;
            if not is_open then begin
              let n = count dir in
              let s = Dom.el "span" in
              El.set_prop class_name (v "count") s;
              Dom.set_text s (v (if n > 0 then string_of_int n else ""));
              El.insert_siblings `After name_el [ s ]
            end;
            set_data li "dir" dir;
            El.set_at (v "aria-expanded") (Some (v (string_of_bool is_open))) li;
            El.set_prop El.Prop.title (v ((if is_open then "Click to close" else "Click to open")
                                          ^ "; right-click for more; drag files here to move them in")) li;
            El.set_prop draggable true li;
            Dom.on' li Ev.click (fun _ -> set_closed dir is_open);
            rows := li :: !rows
          end) parts;
      dirs := parts;
      if not (Jstr.is_empty name) && not (hidden_at parts (List.length parts)) then begin
        let li = Dom.el "li" in
        El.set_prop draggable true li;
        El.set_prop class_name (v (if is_open path then "file active" else "file")) li;
        Dom.style li "paddingLeft" (Js.num_str (0.4 +. float (List.length parts)) ^ "rem");
        El.set_prop El.Prop.title path li;
        set_data li "path" path;
        let ext = Project.extension path in
        El.set_prop inner_html (v {|<span class="kind"></span><span class="name"></span><span class="actions"></span>|}) li;
        set_text (Option.get (Dom.query li ".kind")) (Jstr.slice ~stop:4 ext);
        let name_el = Option.get (Dom.query li ".name") in
        set_text name_el name;
        let is_main = match main with Some m -> Js.Str.equal m path | None -> false in
        if is_main then begin
          let star = Dom.el "span" in
          El.set_prop class_name (v "main-mark") star;
          Dom.set_text star (v "★");
          El.set_prop El.Prop.title (v "Main file") star;
          El.insert_siblings `After name_el [ star ]
        end;
        if App_outputs.rewritten path then begin
          El.set_class (v "rewritten") true li;
          let update = Dom.el "button" in
          El.set_prop class_name (v "icon update") update;
          Dom.set_text update (v "⟳");
          El.set_prop El.Prop.title (v "TeX rewrote this file (it reads its own version): click to update the project's") update;
          Dom.on' update Ev.click (fun e -> Ev.stop_propagation e; App_outputs.update_from_tex path);
          El.insert_siblings `After name_el [ update ]
        end;
        let actions = Option.get (Dom.query li ".actions") in
        let action label title f =
          let b = Dom.el "button" in
          El.set_prop class_name (v "icon") b;
          Dom.set_text b (v label);
          El.set_prop El.Prop.title (v title) b;
          Dom.on' b Ev.click (fun e -> Ev.stop_propagation e; f ());
          El.append_children actions [ b ] in
        if Js.Str.equal ext (v "tex") && not is_main then
          action "★" "Make it the main file" (fun () -> Project.set_main (p ()) (Some path));
        if is_archive path then action "⇲" "Extract…" (fun () -> ignore (extract_zip path));
        action "✎" "Rename" (fun () -> rename_file path);
        action "✕" "Delete" (fun () -> delete_file path);
        Dom.on' li Ev.click (fun _ -> open_in_editor path);
        rows := li :: !rows
      end)
    (locale_sort (shown @ List.map (fun dir -> Jstr.append dir (v "/")) empty));
  El.set_children (el "files") (List.rev !rows)

let () = render_files_ref := render_files_now

let read_file file = Fut.map (Result.map (Tarray.of_buffer Tarray.Uint8)) (Blob.array_buffer (File.as_blob file))

(* Files of a dropped entry (a file that cannot be read: left out, said) *)
let rec read_entry ?(prefix = Jstr.empty) entry : (Jstr.t * Tarray.uint8) list Fut.t =
  let module Entry = Data_transfer.Entry in
  if Entry.is_file entry then
    Fut.bind (Entry.file entry) (function
        | None -> Fut.return []
        | Some f ->
          Fut.bind (read_file f) (function
              | Ok d -> Fut.return [ Jstr.append prefix (File.name f), d ]
              | Error err ->
                let name = Jstr.append prefix (File.name f) in
                notify_error (Jstr.concat [ v "Could not read "; name; v ": "; message err ]);
                Fut.return []))
  else if not (Entry.is_directory entry) then Fut.return []
  else
    Fut.bind (Entry.children entry) (function
        | None -> Fut.return []
        | Some children ->
          Fut.map List.concat
            (Fut.of_list (List.map (fun e -> read_entry ~prefix:(Jstr.concat [ prefix; Entry.name entry; v "/" ]) e) children)))

(* The project as a zip, with the latest edits *)
let project_zip () : Blob.t Fut.or_error =
  save_edits ();
  (* Edits not sent yet are taken from the editor *)
  let text path =
    if Js_set.mem edited path then Option.map (fun st -> Cm.Text.to_string (Cm.State.doc st)) (editor_state path)
    else None in
  Zip.make_zip (List.map (fun path ->
      path, match text path, file path with
      | Some t, _ -> Js.encode t
      | None, Some d -> d
      | None, None -> Tarray.create Tarray.Uint8 0) (paths ()))

let file_name_chars = Js.re ~flags:"g" {|[\\/:*?"<>|]+|}
let download_project () : unit Fut.or_error =
  if Project.size (p ()) = 0 then (notify (v "No files to download"); ok ())
  else
    let* blob = project_zip () in
    let main = Option.map (fun m -> let l = split m in Js.replace tex_ext ~by:"" (List.nth l (List.length l - 1))) (main ()) in
    let name = Jstr.trim (Js.replace file_name_chars ~by:"-" (p ()).name) in
    let name = if not (Jstr.is_empty name) then name
      else match main with Some m when not (Jstr.is_empty m) -> m | _ -> v "project" in
    download (Blob_url.create blob) (Jstr.append name (v ".zip"));
    ok ()

let move_type = v "application/x-texpresso-move"
let data_transfer (e : Ev.Drag.t Ev.t) = Ev.Drag.data_transfer (Ev.as_type e)
let drags t e = match data_transfer e with Some dt -> Data_transfer.has_type dt t | None -> false
let drags_move = drags move_type
let drags_files = drags (v "Files")
let closest e sel = Option.bind (Dom.target e) (fun t -> Dom.closest t sel)
let dataset = Dom.data

(* The folder a drop at e goes to: that of the row under it, "" below
   them *)
let drop_dir e =
  match closest e "#files li" with
  | None -> Jstr.empty
  | Some li -> match dataset li "dir" with Some d -> d | None -> dir_of (Option.get (dataset li "path"))
let clear_drop_target () =
  El.set_class (v "drop-root") false (el "files");
  List.iter (fun li -> El.set_class (v "drop-into") false li) (Dom.query_all (el "files") ".drop-into")
let show_drop_target dir =
  clear_drop_target ();
  if Jstr.is_empty dir then El.set_class (v "drop-root") true (el "files")
  else
    let escaped = Dom_more.css_escape dir in
    Option.iter (fun li -> El.set_class (v "drop-into") true li)
      (Dom.query (el "files") (Jstr.to_string (Jstr.concat [ v "li.dir[data-dir=\""; escaped; v "\"]" ])))

let window () = Window.as_target G.window
let listen typ f target = ignore (Ev.listen typ f target)
let contextmenu : Ev.Mouse.t Ev.type' = Ev.Type.create (v "contextmenu")
let client e = let m = Ev.as_type e in Ev.Mouse.client_x m, Ev.Mouse.client_y m

type dragged = Path of Jstr.t | Dir of Jstr.t

let setup () =
  Dom.on' (el "hide-aux") Ev.change (fun e ->
      (* (the choices made for auxiliary files are for the other setting) *)
      let hidden = List.filter (fun (p, _) -> has p && not (is_aux p)) (hidden_list ()) in
      let checked = match Dom.target e with Some t -> El.prop El.Prop.checked t | None -> false in
      Project.set_meta (p ()) [ Hide_aux checked; Hidden hidden ];
      render_files ());
  Dom.on' (el "hidden") Ev.click (fun e ->
      match Option.bind (closest e "#hidden li") (fun li -> dataset li "path") with
      | None -> ()
      | Some path ->
        if Option.is_some (closest e ".unhide") then set_hidden [ path ] false
        else open_in_editor path);
  Dom.on' (el "hidden") contextmenu (fun e ->
      match Option.bind (closest e "#hidden li") (fun li -> dataset li "path") with
      | None -> ()
      | Some path ->
        Ev.prevent_default e;
        let x, y = client e in
        open_file_menu [
          Some ("Open", fun () -> open_in_editor path);
          Some ("Show in the list", fun () -> set_hidden [ path ] false);
          Some ("Download", fun () -> download_file path);
          Some ("Delete…", fun () -> delete_file path) ]
          x y);
  let menu = file_menu () in
  Dom.on' menu Ev.click (fun e ->
      let f = match Option.bind (closest e "button") (fun b -> dataset b "i") with
        | Some i -> (match int_of_string_opt (Jstr.to_string i) with
            | Some i when i >= 0 && i < Array.length !file_menu_actions -> Some !file_menu_actions.(i) | _ -> None)
        | None -> None in
      close_file_menu ();
      Option.iter (fun f -> f ()) f);
  Dom.on' menu Ev.keydown (fun e ->
      let items = Dom.query_all (file_menu ()) "button" in
      let n = List.length items in
      let active = Document.active_el G.document in
      let rec index i = function
        | [] -> -1
        | x :: r -> if (match active with Some a -> x == a | None -> false) then i else index (i + 1) r in
      let i = index 0 items in
      let focus k = El.set_has_focus true (List.nth items k) in
      let handled = match Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) with
        | "Escape" -> close_file_menu (); true
        | "ArrowDown" -> focus ((i + 1) mod n); true
        | "ArrowUp" -> focus ((i - 1 + n) mod n); true
        | _ -> false in
      if handled then Ev.prevent_default e);
  listen Ev.pointerdown (fun e ->
      if not (El.prop hidden menu) && not (Dom_more.contains_target menu (Some (Ev.target e))) then close_file_menu ())
    (Document.as_target G.document);
  listen Ev.blur (fun _ -> close_file_menu ()) (window ());
  let files_el = el "files" in
  Dom.on' files_el contextmenu (fun e ->
      if (match Document.find_el_by_id G.document (v "lock") with None -> true | Some lock -> El.prop hidden lock) then begin
        let li = closest e "#files li" in
        Ev.prevent_default e;
        let items = match match li with None -> None, None | Some li -> dataset li "path", dataset li "dir" with
          | Some path, _ when not (Jstr.is_empty path) ->
            let dir = dir_of path in
            [ Some ("Open", fun () -> open_in_editor path) ]
            @ (if Js.Str.equal (Project.extension path) (v "tex") && not (is_main path)
               then [ Some ("Make it the main file", fun () -> Project.set_main (p ()) (Some path)) ] else [])
            @ (if is_archive path then [ Some ("Extract…", fun () -> ignore (extract_zip path)) ] else [])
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
        let x, y = client e in
        open_file_menu items x y
      end);
  (* Drag and drop in the files pane: a file or folder onto a folder (or
     below the files: to the top) moves it there. A file dragged out of the
     window is saved there (Chrome and Edge: DownloadURL). *)
  let dragged = ref None in
  let drag_over_dir = ref None and drag_over_timer = ref None in
  let clear_timer () = Option.iter G.stop_timer !drag_over_timer in
  let stop_drag_over () = clear_timer (); drag_over_dir := None in
  Dom.on' files_el Ev.dragstart (fun e ->
      match closest e "#files li" with
      | None -> ()
      | Some li ->
        let d = match dataset li "path" with Some p -> Path p | None -> Dir (Option.value (dataset li "dir") ~default:Jstr.empty) in
        dragged := Some d;
        Option.iter (fun dt ->
            Data_transfer.set_data dt move_type (match d with Path p | Dir p -> p);
            Ev.Data_transfer.set_effect_allowed dt Ev.Data_transfer.Effect.copy_move;
            match d with
            | Path path ->
              flush_edits ();
              Option.iter (fun data ->
                  let url = Blob_url.create (Uint8.to_blob [ data ]) in
                  Data_transfer.set_data dt (v "DownloadURL")
                    (Jstr.concat [ v "application/octet-stream:"; base_name path; v ":"; url ]);
                  revoke_later url) (file path)
            | Dir _ -> ())
          (data_transfer e));
  Dom.on' files_el Ev.dragend (fun _ -> dragged := None; clear_drop_target (); stop_drag_over ());
  Dom.on' files_el Ev.dragover (fun e ->
      if drags_move e || drags_files e then begin
        Ev.prevent_default e;
        let dir = drop_dir e in
        if drags_move e then
          Option.iter (fun dt -> Ev.Data_transfer.set_drop_effect dt Ev.Data_transfer.Effect.move) (data_transfer e);
        show_drop_target dir;
        (* Held over a closed folder: opened *)
        let over = Option.bind (closest e "#files li.dir.closed") (fun li -> dataset li "dir") in
        if not (Option.equal Js.Str.equal over !drag_over_dir) then begin
          clear_timer ();
          drag_over_dir := over;
          Option.iter (fun over ->
              drag_over_timer := Some (G.set_timeout ~ms:700 (fun () ->
                  drag_over_dir := None; set_closed over false; show_drop_target over))) over
        end
      end);
  Dom.on' files_el Ev.dragleave (fun e ->
      if not (Dom_more.contains_target files_el (Ev.Mouse.related_target (Ev.Drag.as_mouse (Ev.as_type e)))) then begin
        clear_drop_target (); stop_drag_over ()
      end);
  Dom.on' files_el Ev.drop (fun e ->
      clear_drop_target ();
      stop_drag_over ();
      match !dragged with
      | Some d when drags_move e ->
        Ev.prevent_default e;
        Ev.stop_propagation e;
        let dir = drop_dir e in
        (match d with
         | Path path -> move_file path dir
         | Dir from ->
           if not (Js.Str.equal (dir_of from) dir) && not (Js.Str.equal dir from) && not (in_dir from dir) then
             ignore (move_dir from (in_folder dir (base_name from))));
        dragged := None
      | _ -> ());
  Dom.on' (el "new-file") Ev.click (fun _ -> new_file ());
  Dom.on' (el "upload") Ev.click (fun _ -> El.click (el "upload-input"));
  Dom.on' (el "upload-folder") Ev.click (fun _ -> El.click (el "upload-folder-input"));
  (* Files of a folder have a relative path starting with its name *)
  let uploaded e =
    match Dom.target e with
    | None -> ()
    | Some target ->
      let fs = El.Input.files target in
      El.set_prop El.Prop.value Jstr.empty target;
      ignore (Fut.map (fun entries -> ignore (add_files (List.filter_map Fun.id entries)))
                (Fut.of_list (List.map (fun f ->
                     let rel = File.relative_path f in
                     let name = if not (Jstr.is_empty rel) then rel else File.name f in
                     Fut.map (function Ok d -> Some (name, d) | Error _ -> None) (read_file f)) fs))) in
  Dom.on' (el "upload-input") Ev.change uploaded;
  Dom.on' (el "upload-folder-input") Ev.change uploaded;
  Dom.on' (el "download") Ev.click (fun _ -> ignore (download_project ()));
  let drag_depth = ref 0 in
  let body () = Document.body G.document in
  listen Ev.dragenter (fun e ->
      if drags_files e then begin incr drag_depth; El.set_class (v "dragging") true (body ()) end) (window ());
  listen Ev.dragleave (fun e ->
      if drags_files e then begin
        decr drag_depth;
        if !drag_depth <= 0 then begin drag_depth := 0; El.set_class (v "dragging") false (body ()) end
      end) (window ());
  listen Ev.dragover (fun e -> if drags_files e then Ev.prevent_default e) (window ());
  listen Ev.drop (fun e ->
      if drags_files e then begin
        Ev.prevent_default e;
        drag_depth := 0;
        El.set_class (v "dragging") false (body ());
        match data_transfer e with
        | None -> ()
        | Some dt ->
          let items = List.filter_map Data_transfer.Entry.of_item (Ev.Data_transfer.Item_list.items (Ev.Data_transfer.items dt)) in
          let fs = Data_transfer.files dt in
          let into = if Dom_more.contains_target files_el (Some (Ev.target e)) then drop_dir e else Jstr.empty in
          clear_drop_target ();
          ignore (Fut.map (fun entries -> ignore (add_files ~into entries))
                    (if not (List.is_empty items) then Fut.map List.concat (Fut.of_list (List.map (fun entry -> read_entry entry) items))
                     else Fut.map (List.filter_map Fun.id) (Fut.of_list (List.map (fun f ->
                         Fut.map (function Ok d -> Some (File.name f, d) | Error _ -> None) (read_file f)) fs))))
      end) (window ());
  Dom.on' (el "reset") Ev.click (fun _ ->
      if confirm (v "Remove all the files of the project, and start again from the example?") then
        ignore (let* () = Project.clear (project ()) in App_sharing.seed ()))

let () = hooks.render_files <- render_files
