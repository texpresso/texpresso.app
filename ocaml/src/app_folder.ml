(* A folder on disk (Chrome, Edge, Opera on desktop: see folder.ml) or of
   Dropbox (dropbox.ml), synced both ways while the project is open
   (sync.ml). Also: the dialog asking what the files of a folder or of a
   repository (app_github) replace or join, the first time.

   The sync is the object of JavaScript of Sync (the script's folderSync),
   its link JSON.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let folder_sync () = get "folderSync"
let set_folder_sync x = Jv.set !js "folderSync" x
let source_hidden () = Js.truthy (Dom.get_prop (el "source") "hidden")

let same_text text data =
  let bytes = Js.encode text in
  let n = Tarray.length bytes in
  n = Jv.to_int (Jv.get data "length")
  && (let rec from i = i >= n || (Js.byte bytes i = Jv.to_int (Jv.Jarray.get data i) && from (i + 1)) in from 0)

(* ⇄ (a folder on disk) or ☁ (Dropbox) stays pressed while the project is
   linked (synced or waiting for Reconnect); pressed again, it unlinks *)
let folder_title = "Sync the project with a folder on disk, both ways"
let dropbox_title = "Sync the project with a folder of your Dropbox, both ways"
let unavailable = "Sync with a folder on disk.\nNeeds a desktop Chrome or a Chromium-based browser \
                   (Edge, Opera, Brave…), the only ones with the File System Access API."

let kind_of link = if Jv.is_none link then None else let k = Jv.get link "kind" in Some (if Jv.is_none k then Jv.of_string "folder" else k)

let linked link =
  let kind = kind_of link in
  let is k = match kind with Some x -> Jv.strict_equal x (Jv.of_string k) | None -> false in
  let name = let s = folder_sync () in if Jv.is_none s then Jv.undefined else Jv.get s "name" in
  let folder = el "link-folder" and dropbox = el "link-dropbox" in
  if not (El.class' (v "unavailable") folder) then begin
    El.set_at (v "aria-pressed") (Some (v (if is "folder" then "true" else "false"))) folder;
    Dom.set_prop folder "title" (Jv.of_jstr (if is "folder" then Jstr.concat [ v "Stop syncing with "; str name; v " (the files stay on both sides)" ]
                                             else v folder_title))
  end;
  El.set_at (v "aria-pressed") (Some (v (if is "dropbox" then "true" else "false"))) dropbox;
  Dom.set_prop dropbox "title" (Jv.of_jstr (if is "dropbox" then
                                               let p = Jv.get link "path" in
                                               Jstr.concat [ v "Stop syncing with Dropbox: "; (if Js.truthy p then str p else v "/");
                                                             v " (the files stay on both sides)" ]
                                             else v dropbox_title));
  Jv.set (Dom.get_prop (el "folder-box") "dataset") "kind" (match kind with Some k -> k | None -> Jv.of_string "");
  if kind = None then Dom.set_prop (el "folder-box") "hidden" Jv.true'

(* The open file through the editor (its cursor and undo kept), when its
   text is UTF-8; the others into the project *)
let apply entries =
  let rest = ref [] in
  List.iter (fun e ->
      let path = Jv.Jarray.get e 0 and data = Jv.Jarray.get e 1 in
      let text =
        if Jv.strict_equal path (get "openPath") && not (source_hidden ()) && Project.is_text (Jv.to_jstr path) data
        then Some (Project.decode_text (Tarray.of_jv data)) else None in
      match text with
      | Some text when same_text text data ->
        let editor = editor () in
        let doc = Jv.to_jstr (Jv.call (Jv.get (Jv.get editor "state") "doc") "toString" [||]) in
        let code = Js.Str.code_at in
        let ld = Jstr.length doc and lt = Jstr.length text in
        let a = ref 0 in
        while !a < ld && !a < lt && code doc !a = code text !a do incr a done;
        let a = !a in
        let b = ref 0 in
        while !b < ld - a && !b < lt - a && code doc (ld - 1 - !b) = code text (lt - 1 - !b) do incr b done;
        let b = !b in
        ignore (Jv.call editor "dispatch" [| Jv.obj [| "changes", Jv.obj [|
            "from", Jv.of_int a; "to", Jv.of_int (ld - b); "insert", Jv.of_jstr (Jstr.slice ~start:a ~stop:(lt - b) text) |] |] |]);
        save_edits ()
      | _ -> rest := e :: !rest)
    (Jv.to_list Fun.id entries);
  if !rest <> [] then ignore (Jv.call (project ()) "putAll" [| Jv.of_list Fun.id (List.rev !rest) |])

let hooks = lazy (Jv.obj [|
    "before", Jv.callback ~arity:1 (fun _ -> save_edits (); Jv.undefined);
    "apply", Jv.callback ~arity:1 (fun entries -> apply entries; Jv.undefined);
    "remove", Jv.callback ~arity:1 (fun paths ->
        List.iter (fun p -> ignore (Jv.call (project ()) "remove" [| p |])) (Jv.to_list Fun.id paths); Jv.undefined);
    "confirm", Jv.callback ~arity:1 (fun text -> Jv.call Jv.global "confirm" [| text |]);
    "status", Jv.callback ~arity:2 (fun state text ->
        let box = el "folder-box" in
        Dom.set_prop box "hidden" Jv.false';
        Jv.set (Dom.get_prop box "dataset") "state" state;
        Dom.set_prop (el "folder-status") "textContent" text;
        Dom.set_prop (el "folder-status") "title" text;
        Dom.set_prop (el "folder-reconnect") "hidden" (Jv.of_bool (not (Jv.strict_equal state (Jv.of_string "permission"))));
        let is s = Jv.strict_equal state (Jv.of_string s) in
        if is "error" then ignore (call "notify" [| text; Jv.true' |]);
        if is "conflict" then notify (str text);
        if is "stopped" then begin
          set_folder_sync Jv.null;
          linked Jv.null;
          notify (str text)
        end;
        Jv.undefined);
  |])

let message err = str (Jv.get err "message")

let start_folder link : unit Fut.or_error =
  let s = folder_sync () in
  if not (Jv.is_none s) then ignore (Jv.call s "stop" [||]);
  let dropbox = Jv.strict_equal (Jv.get link "kind") (Jv.of_string "dropbox") in
  let start remote =
    let s = Jv.new' (Jv.get Sync.exports "Sync")
        [| project (); (if dropbox then link else Folder.upgrade_folder_link link); remote; Lazy.force hooks |] in
    set_folder_sync s;
    linked link;
    ignore (Jv.call s "start" [||]) in
  let failed err =
    Console.warn [ Jv.of_string "sync:"; Jv.of_error err ];
    ignore (call "notify" [| Jv.of_jstr (Jstr.append (v "Cannot sync: ") (message (Jv.repr err))); Jv.true' |]) in
  if dropbox then
    Fut.bind (Sync.guard (fun () ->
        let* m = Sync.await_js (call "loadDropbox" [||]) in
        ok (Jv.new' (Jv.get m "DropboxRemote") [| link |]))) (function
        | Error err -> failed err; ok ()
        | Ok remote -> Sync.guard (fun () -> start remote; ok ()))
  else
    match Jv.new' (Jv.get Folder.exports "FolderRemote") [| Jv.get link "handle" |] with
    | exception Jv.Error err -> failed err; ok ()
    | remote -> Sync.guard (fun () -> start remote; ok ())

let unlink ?(quiet = false) () : unit Fut.or_error =
  let s = folder_sync () in
  let where = Jv.get (Jv.get s "remote") "where" in
  ignore (Jv.call s "stop" [||]);
  set_folder_sync Jv.null;
  linked Jv.null;
  let* () = Project.set_folder (project_ml ()).id Jv.null in
  if not quiet then notify (Jstr.concat [ v "No longer synced: the files stay in "; str where; v " and in the project." ]);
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

let ask_folder ?(kind = "folder") name there here has_document : Jv.t Fut.t =
  let dialog = el "folder-dialog" in
  let form = Option.get (Dom.query dialog "form") in
  let texts, title = texts kind in
  List.iter (fun e ->
      let k = Option.value ~default:Jstr.empty (Dom.data e "text") in
      Dom.set_prop e "textContent" (match List.assoc_opt (Jstr.to_string k) texts with
          | Some t -> Jv.of_string t | None -> Jv.undefined))
    (Dom.query_all dialog "[data-text]");
  Dom.set_text (Option.get (Dom.query dialog ".dlg-title")) (Jstr.append (v title) name);
  Dom.set_text (Option.get (Dom.query dialog ".dlg-note"))
    (Jstr.concat [ v (List.assoc "has" texts); v (Printf.sprintf " %d file(s)" there);
                   (if has_document then v ", with a document" else Jstr.empty); v (Printf.sprintf "; the project, %d." here) ]);
  let choice () = Jv.get (Jv.get (Dom.get_prop form "elements") "choice") "value" in
  Jv.set (Jv.get (Dom.get_prop form "elements") "choice") "value" (Jv.of_string (if has_document then "replace" else "project"));
  Dom.set_prop dialog "returnValue" (Jv.of_string "");
  ignore (Jv.call (El.to_jv dialog) "showModal" [||]);
  let fut, set = Fut.create () in
  ignore (Jv.call (El.to_jv dialog) "addEventListener" [| Jv.of_string "close"; Jv.callback ~arity:1 (fun _ ->
      set (if Jv.strict_equal (Dom.get_prop dialog "returnValue") (Jv.of_string "ok") then choice () else Jv.null);
      Jv.undefined); Jv.obj [| "once", Jv.true' |] |]);
  fut

let size () = Jv.to_int (Jv.get (files ()) "size")

(* A first link: the folder's files (paths), and the project's, joined as
   asked; then synced *)
let link_to link name there : unit Fut.or_error =
  let* prefer =
    if there <> [] && size () > 0 then
      let has_document = List.exists (fun p -> Jstr.equal (Project.extension p) (v "tex")) there in
      Fut.map (fun p -> Ok p) (ask_folder name (List.length there) (size ()) has_document)
    else ok (Jv.of_string "folder") in
  if Jv.is_none prefer || not (Js.truthy prefer) then ok ()
  else
    let* prefer =
      if Jv.strict_equal prefer (Jv.of_string "replace") then
        let* () = Project.clear (project_ml ()) in
        ok (Jv.of_string "folder")
      else ok prefer in
    let link = Js.merge link (Jv.obj [| "base", Jv.obj [||]; "prefer", prefer |]) in
    let* () = Project.set_folder (project_ml ()).id link in
    ignore (start_folder link);
    ok ()

(* Already synced with something else: stop that first? *)
let switching_from kind : bool Fut.or_error =
  let s = folder_sync () in
  if Jv.is_none s then ok true
  else
    let k = Jv.get (Jv.get s "link") "kind" in
    let k = if Jv.is_none k then Jv.of_string "folder" else k in
    if Jv.strict_equal k (Jv.of_string kind) then let* () = unlink () in ok false
    else if not (Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_jstr (Jstr.concat [
        v "Stop syncing with "; str (Jv.get (Jv.get s "remote") "where"); v "? (the files stay there and in the project)" ]) |]))
    then ok false
    else let* () = unlink ~quiet:true () in ok true

let notify_error text = ignore (call "notify" [| Jv.of_jstr text; Jv.true' |])
let li ~text = let l = Dom.el "li" in Dom.set_prop l "className" (Jv.of_string "muted"); Dom.set_text l text; l

(* The Dropbox folder to sync with, chosen in a dialog: its path, or null *)
let choose_dropbox_folder () : Jv.t Fut.or_error =
  let* m = Sync.await_js (call "loadDropbox" [||]) in
  let dropbox = Jv.get m "Dropbox" in
  let dialog = el "dropbox-dialog" and list = el "dropbox-folders" in
  let path = ref Jstr.empty in
  let rec show to_ : unit Fut.t =
    path := to_;
    Dom.set_text (el "dropbox-path") (if Jstr.is_empty to_ then v "/" else to_);
    Dom.set_prop (el "dropbox-up") "disabled" (Jv.of_bool (Jstr.is_empty to_));
    El.set_children list [ li ~text:(v "Loading…") ];
    Fut.map (function
        | Ok folders ->
          if Jstr.equal !path to_ then begin
            let folders = Jv.to_list Fun.id folders in
            El.set_children list (List.map (fun f ->
                let l = Dom.el "li" in
                let b = Dom.el "button" in
                Dom.set_prop b "type" (Jv.of_string "button");
                Dom.set_text b (Jstr.append (v "📁 ") (str (Jv.get f "name")));
                Dom.on' b Ev.click (fun _ -> ignore (show (Jv.to_jstr (Jv.get f "path"))));
                El.append_children l [ b ];
                l) folders);
            if folders = [] then El.set_children list [ li ~text:(v "No folders here") ]
          end
        | Error err -> El.set_children list [ li ~text:(message (Jv.repr err)) ])
      (Sync.guard (fun () -> Sync.await_js (Jv.call dropbox "folders" [| Jv.of_jstr to_ |]))) in
  let set_onclick id f = Dom.set_prop (el id) "onclick" (Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined)) in
  set_onclick "dropbox-up" (fun () ->
      let p = !path in
      ignore (show (Jstr.slice ~stop:(Js.last_index_of p (v "/")) p)));
  set_onclick "dropbox-new" (fun () ->
      let name = Jv.call Jv.global "prompt" [| Jv.of_string "Name of the new folder:"; Jv.of_jstr (project_ml ()).name |] in
      if not (Jv.is_none name) then begin
        let name = Js.replace (Js.re ~flags:"g" "/") ~by:"-" (Jstr.trim (Jv.to_jstr name)) in
        if not (Jstr.is_empty name) then
          ignore (Fut.map (function
              | Ok made -> ignore (show (Jv.to_jstr made))
              | Error err -> notify_error (Jstr.append (v "Cannot make the folder: ") (message (Jv.repr err))))
              (Sync.guard (fun () -> Sync.await_js (Jv.call dropbox "createFolder" [| Jv.of_jstr (Jstr.concat [ !path; v "/"; name ]) |]))))
      end);
  set_onclick "dropbox-disconnect" (fun () ->
      ignore (Jv.call (El.to_jv dialog) "close" [||]);
      ignore (Fut.map (function Ok _ -> notify (v "Disconnected from Dropbox") | Error _ -> ())
                (Sync.await_js (Jv.call dropbox "disconnect" [||]))));
  ignore (Jv.call (Jv.call dropbox "accountName" [||]) "then" [| Jv.callback ~arity:1 (fun name ->
      Dom.set_text (el "dropbox-account") (if Js.truthy name then Jstr.append (v "Dropbox of ") (str name) else v "Dropbox");
      Jv.undefined) |]);
  Dom.set_prop dialog "returnValue" (Jv.of_string "");
  ignore (Jv.call (El.to_jv dialog) "showModal" [||]);
  ignore (show Jstr.empty);
  let fut, set = Fut.create () in
  ignore (Jv.call (El.to_jv dialog) "addEventListener" [| Jv.of_string "close"; Jv.callback ~arity:1 (fun _ ->
      set (Ok (if Jv.strict_equal (Dom.get_prop dialog "returnValue") (Jv.of_string "ok") then Jv.of_jstr !path else Jv.null));
      Jv.undefined); Jv.obj [| "once", Jv.true' |] |]);
  fut

let setup () =
  Dom.on' (el "link-folder") Ev.click (fun _ ->
      if not (Folder.folder_supported ()) then ignore (Jv.call (El.to_jv (el "folder-unavailable-dialog")) "showModal" [||])
      else ignore (
          let* switching = switching_from "folder" in
          if not switching then ok ()
          else
            let picked = Sync.await_js (Jv.call Jv.global "showDirectoryPicker"
                                          [| Jv.obj [| "id", Jv.of_string "texpresso-project"; "mode", Jv.of_string "readwrite" |] |]) in
            Fut.bind picked (function
                | Error err ->
                  let err = Jv.repr err in
                  if not (Jv.is_none err) && not (Jv.strict_equal (Jv.get err "name") (Jv.of_string "AbortError")) then
                    notify_error (Jstr.append (v "Cannot open the folder: ") (message err));
                  ok ()
                | Ok handle ->
                  save_edits ();
                  let* paths = Folder.folder_paths handle in
                  link_to (Jv.obj [| "handle", handle |]) (str (Jv.get handle "name")) paths)));
  Dom.on' (el "link-dropbox") Ev.click (fun _ -> ignore (
      let* switching = switching_from "dropbox" in
      if not switching then ok ()
      else
        let connected = Sync.guard (fun () ->
            let* m = Sync.await_js (call "loadDropbox" [||]) in
            let dropbox = Jv.get m "Dropbox" in
            let* c = Sync.await_js (Jv.call dropbox "connected" [||]) in
            let* _ = if Js.truthy c then ok Jv.undefined else Sync.await_js (Jv.call dropbox "connect" [||]) in
            ok m) in
        Fut.bind connected (function
            | Error err -> notify_error (Jstr.append (v "Not connected to Dropbox: ") (message (Jv.repr err))); ok ()
            | Ok m ->
              let* path = choose_dropbox_folder () in
              if Jv.is_null path then ok ()
              else if not (Js.truthy path)
                   && not (Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_string "Sync with the whole of what TeXpresso sees of your Dropbox?" |]))
              then ok ()
              else begin
                save_edits ();
                Fut.bind (Sync.guard (fun () -> Sync.await_js (Jv.call m "dropboxPaths" [| path |]))) (function
                    | Error err -> notify_error (Jstr.append (v "Cannot read the folder: ") (message (Jv.repr err))); ok ()
                    | Ok there ->
                      link_to (Jv.obj [| "kind", Jv.of_string "dropbox"; "path", path |])
                        (Jstr.append (v "Dropbox: ") (if Js.truthy path then str path else v "/"))
                        (Jv.to_list Jv.to_jstr there))
              end)));
  Dom.on' (el "folder-reconnect") Ev.click (fun _ -> ignore (
      let s = folder_sync () in
      Fut.map (function
          | Ok () -> Ok ()
          | Error err -> notify_error (Jstr.append (v "Cannot reconnect: ") (message (Jv.repr err))); Ok ())
        (Sync.guard (fun () ->
             if Jv.is_none s then ok ()
             else
               let* allowed = Sync.await_js (Jv.call s "permitted" [| Jv.true' |]) in
               if Js.truthy allowed then ignore (Jv.call (folder_sync ()) "start" [||]);
               ok ()))))

let exports =
  let promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) (Sync.guard f) in
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "hooks", Jv.callback ~arity:1 (fun _ -> Lazy.force hooks);
    "startFolder", Jv.callback ~arity:1 (fun link -> promise (fun () -> start_folder link));
    "askFolder", Jv.callback ~arity:5 (fun name there here doc kind ->
        Fut.to_promise ~ok:Fun.id (Fut.map (fun x -> Ok x)
                                     (ask_folder ?kind:(if Jv.is_undefined kind then None else Some (Jv.to_string kind))
                                        (str name) (Jv.to_int there) (Jv.to_int here) (Js.truthy doc))));
    "FOLDER_UNAVAILABLE", Jv.of_string unavailable;
  |]
