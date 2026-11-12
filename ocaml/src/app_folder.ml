(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

module V = Idb.Value

let hidden = El.Prop.hidden
let source_hidden () = El.prop hidden (el "source")

let same_text text (data : Tarray.uint8) =
  let bytes = Js.encode text in
  let n = Tarray.length bytes in
  n = Tarray.length data
  && (let rec from i = i >= n || (Js.byte bytes i = Js.byte data i && from (i + 1)) in from 0)

(* ⇄ (a folder on disk) or ☁ (Dropbox) stays pressed while the project is
   linked (synced or waiting for Reconnect); pressed again, it unlinks *)
let folder_title = "Sync the project with a folder on disk, both ways"
let dropbox_title = "Sync the project with a folder of your Dropbox, both ways"
let unavailable = "Sync with a folder on disk.\nNeeds a desktop Chrome or a Chromium-based browser \
                   (Edge, Opera, Brave…), the only ones with the File System Access API."

(* The kind of a link (None: no link): its kind, "folder" by default *)
let kind_of link =
  Option.map (fun link -> let k = V.get link "kind" in if V.is_none k then V.of_jstr (v "folder") else k) link

let linked link =
  let kind = kind_of link in
  let is k = match kind with Some x -> V.equal x (V.of_jstr (v k)) | None -> false in
  let name = match !folder_sync with Some s -> Sync.name s | None -> Jstr.empty in
  let folder = el "link-folder" and dropbox = el "link-dropbox" in
  if not (El.class' (v "unavailable") folder) then begin
    El.set_at (v "aria-pressed") (Some (v (if is "folder" then "true" else "false"))) folder;
    El.set_prop El.Prop.title (if is "folder" then Jstr.concat [ v "Stop syncing with "; name; v " (the files stay on both sides)" ]
                               else v folder_title) folder
  end;
  El.set_at (v "aria-pressed") (Some (v (if is "dropbox" then "true" else "false"))) dropbox;
  El.set_prop El.Prop.title (match link with
      | Some link when is "dropbox" ->
        let p = V.get link "path" in
        Jstr.concat [ v "Stop syncing with Dropbox: "; (if V.truthy p then V.text p else v "/");
                      v " (the files stay on both sides)" ]
      | _ -> v dropbox_title) dropbox;
  El.set_at (v "data-kind") (Some (match kind with Some k -> V.text k | None -> Jstr.empty)) (el "folder-box");
  if Option.is_none kind then El.set_prop hidden true (el "folder-box")

(* The open file through the editor (its cursor and undo kept), when its
   text is UTF-8; the others into the project *)
let apply entries =
  let rest = List.filter (fun (path, data) ->
      let text =
        if is_open path && not (source_hidden ())
           && Project.is_text path (Some data)
        then Some (Project.decode_text data) else None in
      match text with
      | Some text when same_text text data ->
        let editor = editor () in
        let doc = Cm.Text.to_string (Cm.State.doc (Cm.View.state editor)) in
        let code = Js.Str.code_at in
        let ld = Jstr.length doc and lt = Jstr.length text in
        let a = ref 0 in
        while !a < ld && !a < lt && code doc !a = code text !a do incr a done;
        let a = !a in
        let b = ref 0 in
        while !b < ld - a && !b < lt - a && code doc (ld - 1 - !b) = code text (lt - 1 - !b) do incr b done;
        let b = !b in
        Cm.View.dispatch ~changes:[ { from = a; to_ = Some (ld - b); insert = Jstr.slice ~start:a ~stop:(lt - b) text } ] editor;
        save_edits ();
        false
      | _ -> true)
      entries in
  if not (List.is_empty rest) then
    Project.put_all (project ()) rest

let hooks : Sync.hooks = {
  before = save_edits;
  apply;
  remove_paths = (fun paths -> List.iter (Project.remove (project ())) paths);
  confirm = Window_dialogs.confirm;
  status = (fun state text ->
      let box = el "folder-box" in
      El.set_prop hidden false box;
      El.set_at (v "data-state") (Some (v state)) box;
      Dom.set_text (el "folder-status") text;
      El.set_prop El.Prop.title text (el "folder-status");
      El.set_prop hidden (state <> "permission") (el "folder-reconnect");
      match state with
      | "error" -> notify ~is_error:true text
      | "conflict" -> notify text
      | "stopped" ->
        folder_sync := None;
        linked None;
        notify text
      | _ -> ());
}

(* [String(err.message)] *)
let message err = Option.value (Js_error.message_opt err) ~default:(v "undefined")

let start_folder link : unit Fut.or_error =
  Option.iter Sync.stop !folder_sync;
  let dropbox = V.equal (V.get link "kind") (V.of_jstr (v "dropbox")) in
  match if dropbox then Dropbox.remote (V.to_jstr (V.get link "path")) else Folder.remote (Fs_access.dir_of_value (V.get link "handle")) with
  | exception Js_error.Error err ->
    Console.warn [ v "sync:"; err ];
    notify ~is_error:true ((Jstr.append (v "Cannot sync: ") (message err)));
    ok ()
  | remote ->
    Sync.guard (fun () ->
        let s = Sync.create (project ()) (Sync_link.of_value (if dropbox then link else Folder.upgrade_folder_link link)) remote hooks in
        folder_sync := Some s;
        linked (Some link);
        ignore (Sync.start s);
        ok ())

let unlink ?(quiet = false) () : unit Fut.or_error =
  match !folder_sync with
  | None -> ok ()
  | Some s ->
    let where = s.remote.where () in
    Sync.stop s;
    folder_sync := None;
    linked None;
    let* () = Project.set_folder (project ()).id None in
    if not quiet then notify (Jstr.concat [ v "No longer synced: the files stay in "; where; v " and in the project." ]);
    ok ()

(* What the folder's (or repository's) files replace or join, the first
   time *)
let texts kind = match kind with
  | "github" -> [ "has", "The repository has"; "replace", "Open the repository's files: the project's are removed";
                  "folder", "Merge: files on one side only are kept; on both sides, the repository's";
                  "project", "Merge, but on both sides, the project's are kept (to commit)";
                  "then", "Then Pull brings the changes of the repository, and Commit sends those of the project.";
                  "ok", "Link" ], "Link to "
  | _ -> [ "has", "The folder has"; "replace", "Open the folder's files: the project's are removed";
           "folder", "Merge: files on one side only are copied to the other; on both sides, the folder's are kept";
           "project", "Merge, but on both sides, the project's are kept";
           "then", "From then on, a change on either side goes to the other while the project is open.";
           "ok", "Sync" ], "Sync with "

let ask_folder ?(kind = "folder") name there here has_document : string option Fut.t =
  let dialog = el "folder-dialog" in
  let form = Option.get (Dom.query dialog "form") in
  let texts, title = texts kind in
  List.iter (fun e ->
      let k = Jstr.to_string (Option.value ~default:Jstr.empty (Dom.data e "text")) in
      Dom.set_text e (match List.find_map (fun (k', t) -> if String.equal k' k then Some t else None) texts with
          | Some t -> v t | None -> Jstr.empty))
    (Dom.query_all dialog "[data-text]");
  Dom.set_text (Option.get (Dom.query dialog ".dlg-title")) (Jstr.append (v title) name);
  Dom.set_text (Option.get (Dom.query dialog ".dlg-note"))
    (Jstr.concat [ v (snd (List.find (fun (k, _) -> String.equal k "has") texts)); v (Printf.sprintf " %d file(s)" there);
                   (if has_document then v ", with a document" else Jstr.empty); v (Printf.sprintf "; the project, %d." here) ]);
  (* (none checked: "", taken as cancelled) *)
  let choice () =
    let c = Dialog_element.value form "choice" in
    if Jstr.is_empty c then None else Some (Jstr.to_string c) in
  Dialog_element.set_value form "choice" (v (if has_document then "replace" else "project"));
  Dialog_element.set_return_value dialog Jstr.empty;
  Dialog_element.show_modal dialog;
  let fut, set = Fut.create () in
  Dom.on' ~opts:(Ev.listen_opts ~once:true ()) dialog Ev.close (fun _ ->
      set (if Js.Str.equal (Dialog_element.return_value dialog) (v "ok") then choice () else None));
  fut

let size () = Project.size (project ())

(* A first link: the folder's files (paths), and the project's, joined as
   asked; then synced *)
let link_to link name there : unit Fut.or_error =
  let* prefer =
    if not (List.is_empty there) && size () > 0 then
      let has_document = List.exists (fun p -> Js.Str.equal (Project.extension p) (v "tex")) there in
      Fut.map (fun p -> Ok p) (ask_folder name (List.length there) (size ()) has_document)
    else ok (Some "folder") in
  match prefer with
  | None -> ok ()
  | Some prefer ->
    let* prefer =
      if String.equal prefer "replace" then
        let* () = Project.clear (project ()) in
        ok "folder"
      else ok prefer in
    let link = V.merge link (V.obj [| "base", V.obj [||]; "prefer", V.of_jstr (v prefer) |]) in
    let* () = Project.set_folder (project ()).id (Some link) in
    ignore (start_folder link);
    ok ()

(* Already synced with something else: stop that first? *)
let switching_from kind : bool Fut.or_error =
  match !folder_sync with
  | None -> ok true
  | Some s ->
    let k = V.get (Sync_link.value s.link) "kind" in
    let k = if V.is_none k then V.of_jstr (v "folder") else k in
    if V.equal k (V.of_jstr (v kind)) then let* () = unlink () in ok false
    else if not (Window_dialogs.confirm (Jstr.concat [
        v "Stop syncing with "; s.remote.where (); v "? (the files stay there and in the project)" ]))
    then ok false
    else let* () = unlink ~quiet:true () in ok true

let notify_error text = notify ~is_error:true text
let li ~text = let l = Dom.el "li" in El.set_prop (El.Prop.jstr (v "className")) (v "muted") l; Dom.set_text l text; l
let disabled = El.Prop.bool (v "disabled")

(* The Dropbox folder to sync with, chosen in a dialog: its path, or None *)
let choose_dropbox_folder () : Jstr.t option Fut.or_error =
  let dialog = el "dropbox-dialog" and list = el "dropbox-folders" in
  let path = ref Jstr.empty in
  let rec show to_ : unit Fut.t =
    path := to_;
    Dom.set_text (el "dropbox-path") (if Jstr.is_empty to_ then v "/" else to_);
    El.set_prop disabled (Jstr.is_empty to_) (el "dropbox-up");
    El.set_children list [ li ~text:(v "Loading…") ];
    Fut.map (function
        | Ok folders ->
          if Js.Str.equal !path to_ then begin
            El.set_children list (List.map (fun f ->
                let l = Dom.el "li" in
                let b = Dom.el "button" in
                El.set_prop (El.Prop.jstr (v "type")) (v "button") b;
                Dom.set_text b (Jstr.append (v "📁 ") f.Dropbox.name);
                Dom.on' b Ev.click (fun _ -> ignore (show f.path));
                El.append_children l [ b ];
                l) folders);
            if List.is_empty folders then El.set_children list [ li ~text:(v "No folders here") ]
          end
        | Error err -> El.set_children list [ li ~text:(message err) ])
      (Sync.guard (fun () -> Dropbox.folders to_)) in
  let set_onclick id f = Dialog_element.set_handler (el id) "click" f in
  set_onclick "dropbox-up" (fun () ->
      let p = !path in
      ignore (show (Jstr.slice ~stop:(Js.last_index_of p (v "/")) p)));
  set_onclick "dropbox-new" (fun () ->
      match Window_dialogs.prompt (v "Name of the new folder:") (project ()).name with
      | None -> ()
      | Some name ->
        let name = Js.replace (Js.re ~flags:"g" "/") ~by:"-" (Jstr.trim name) in
        if not (Jstr.is_empty name) then
          ignore (Fut.map (function
              | Ok made -> ignore (show made)
              | Error err -> notify_error (Jstr.append (v "Cannot make the folder: ") (message err)))
              (Sync.guard (fun () -> Dropbox.create_folder (Jstr.concat [ !path; v "/"; name ])))));
  set_onclick "dropbox-disconnect" (fun () ->
      Dom_more.close dialog;
      ignore (Fut.map (function Ok _ -> notify (v "Disconnected from Dropbox") | Error _ -> ())
                (Sync.guard Dropbox.disconnect)));
  Fut.await (Sync.guard Dropbox.account_name) (function
      | Ok name ->
        Dom.set_text (el "dropbox-account") (match name with Some name -> Jstr.append (v "Dropbox of ") name | None -> v "Dropbox")
      | Error _ -> ());
  Dialog_element.set_return_value dialog Jstr.empty;
  Dialog_element.show_modal dialog;
  ignore (show Jstr.empty);
  let fut, set = Fut.create () in
  Dom.on' ~opts:(Ev.listen_opts ~once:true ()) dialog Ev.close (fun _ ->
      set (Ok (if Js.Str.equal (Dialog_element.return_value dialog) (v "ok") then Some !path else None)));
  fut

let setup () =
  Dom.on' (el "link-folder") Ev.click (fun _ ->
      if not (Folder.folder_supported ()) then Dialog_element.show_modal (el "folder-unavailable-dialog")
      else ignore (
          let* switching = switching_from "folder" in
          if not switching then ok ()
          else
            let picked = Fs_access.show_directory_picker ~id:"texpresso-project" ~mode:"readwrite" in
            Fut.bind picked (function
                | Error err ->
                  let abort = match Js_error.name err with Some n -> Js.Str.equal n (v "AbortError") | None -> false in
                  if not abort then notify_error (Jstr.append (v "Cannot open the folder: ") (message err));
                  ok ()
                | Ok handle ->
                  save_edits ();
                  let* paths = Folder.folder_paths handle in
                  link_to (V.obj [| "handle", Fs_access.dir_to_value handle |]) (Fs_access.name handle) paths)));
  Dom.on' (el "link-dropbox") Ev.click (fun _ -> ignore (
      let* switching = switching_from "dropbox" in
      if not switching then ok ()
      else
        let connected = Sync.guard (fun () ->
            let* c = Dropbox.connected () in
            if c then ok () else Fut.map (Result.map ignore) (Dropbox.connect ())) in
        Fut.bind connected (function
            | Error err -> notify_error (Jstr.append (v "Not connected to Dropbox: ") (message err)); ok ()
            | Ok () ->
              let* path = choose_dropbox_folder () in
              match path with
              | None -> ok ()
              | Some path when Jstr.is_empty path
                            && not (Window_dialogs.confirm (v "Sync with the whole of what TeXpresso sees of your Dropbox?")) ->
                ok ()
              | Some path ->
                save_edits ();
                Fut.bind (Sync.guard (fun () -> Dropbox.dropbox_paths path)) (function
                    | Error err -> notify_error (Jstr.append (v "Cannot read the folder: ") (message err)); ok ()
                    | Ok there ->
                      link_to (V.obj [| "kind", V.of_jstr (v "dropbox"); "path", V.of_jstr path |])
                        (Jstr.append (v "Dropbox: ") (if not (Jstr.is_empty path) then path else v "/"))
                        there))));
  Dom.on' (el "folder-reconnect") Ev.click (fun _ -> ignore (
      Fut.map (function
          | Ok () -> Ok ()
          | Error err -> notify_error (Jstr.append (v "Cannot reconnect: ") (message err)); Ok ())
        (Sync.guard (fun () ->
             match !folder_sync with
             | None -> ok ()
             | Some s ->
               let* allowed = Sync.permitted ~prompt:true s in
               if allowed then Option.iter (fun s -> ignore (Sync.start s)) !folder_sync;
               ok ()))))
