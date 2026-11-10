(* The folder on disk a project is synced with, both ways (the File System
   Access API: Chrome, Edge and Opera on desktop): a remote of sync.ml.

     if folder_supported () then ...
     Sync.create project link (Folder.remote handle) hooks

   A file's stamp is its modification time and size: there is no reliable
   way yet to be told of changes on disk, the folder is read every poll_ms.

   The handles are those of the browser (FileSystemDirectoryHandle...).

   (A port of ui/folder.js.) *)

let poll_ms = 2000.

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok
let await_js = Sync.await_js

let folder_supported () = Jv.typeof (Jv.get Jv.global "showDirectoryPicker") = v "function"

(* path → FileSystemFileHandle of the files under dir, in the order listed *)
let rec walk ?(prefix = Jstr.empty) dir : (Jstr.t * Jv.t) list Fut.or_error =
  let entries = Jv.call dir "entries" [||] in
  let rec next acc =
    let* step = await_js (Jv.call entries "next" [||]) in
    if Js.truthy (Jv.get step "done") then ok (List.rev acc)
    else begin
      let value = Jv.get step "value" in
      let name = Jv.to_jstr (Jv.Jarray.get value 0) and handle = Jv.Jarray.get value 1 in
      if Sync.ignored_dir name then next acc
      else if Jv.strict_equal (Jv.get handle "kind") (Jv.of_string "directory") then
        let* inner = walk ~prefix:(Jstr.concat [ prefix; name; v "/" ]) handle in
        next (List.rev_append inner acc)
      else next ((Jstr.append prefix name, handle) :: acc)
    end in
  next []

(* The paths of a folder that are synced (for the first link) *)
let folder_paths handle =
  let* files = walk handle in
  ok (Sync.synced_paths (List.map fst files))

let parent_of root path create =
  let parts = Jstr.cuts ~sep:(v "/") path in
  let rec go dir = function
    | [ name ] -> ok (dir, name)
    | part :: rest ->
      let* dir = await_js (Jv.call dir "getDirectoryHandle" [| Jv.of_jstr part; Jv.obj [| "create", Jv.of_bool create |] |]) in
      go dir rest
    | [] -> ok (dir, Jstr.empty) in
  go root parts

let text x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let stamp_of file = Jv.of_jstr (Jstr.concat [ text (Jv.get file "lastModified"); v ":"; text (Jv.get file "size") ])

(* Links made before stamps: { hash, mtime, size } entries *)
let upgrade_folder_link link =
  let entries = Jv.call (Jv.get Jv.global "Object") "values" [| Jv.get link "base" |] in
  List.iter (fun entry ->
      if Jv.is_undefined (Jv.get entry "stamp") && not (Jv.is_undefined (Jv.get entry "mtime")) then begin
        Jv.set entry "stamp" (Jv.of_jstr (Jstr.concat [ text (Jv.get entry "mtime"); v ":"; text (Jv.get entry "size") ]));
        Jv.delete entry "mtime";
        Jv.delete entry "size"
      end)
    (Jv.to_list Fun.id entries);
  link

let name_of err = if Jv.is_none err then None else Jv.to_option Jv.to_string (Jv.get err "name")

let remote handle : Sync.remote =
  let name () = Jv.to_jstr (Jv.get handle "name") in
  { name;
    where = (fun () -> Jstr.append (v "the folder ") (name ()));
    poll_ms = (fun () -> poll_ms);
    (* Permission to read and write, asked if needed (prompt: only from a
       click). Granted for the session, or for good in an installed app. *)
    permitted = (fun prompt ->
        let mode = Jv.obj [| "mode", Jv.of_string "readwrite" |] in
        let granted p = Jv.strict_equal p (Jv.of_string "granted") in
        let* state = await_js (Jv.call handle "queryPermission" [| mode |]) in
        if granted state then ok true
        else if not prompt then ok false
        else
          let* state = await_js (Jv.call handle "requestPermission" [| mode |]) in
          ok (granted state));
    list = (fun () ->
        let* files = walk handle in
        let rec go acc = function
          | [] -> ok (List.rev acc)
          | (path, h) :: rest ->
            let* file = await_js (Jv.call h "getFile" [||]) in
            let read () =
              let* buffer = await_js (Jv.call file "arrayBuffer" [||]) in
              ok (Brr.Tarray.of_buffer Brr.Tarray.Uint8 (Brr.Tarray.Buffer.of_jv buffer)) in
            go ((path, { Sync.stamp = stamp_of file; size = Jv.to_float (Jv.get file "size"); read }) :: acc) rest in
        go [] files);
    write = (fun path data _ ->
        let* dir, name = parent_of handle path true in
        let* h = await_js (Jv.call dir "getFileHandle" [| Jv.of_jstr name; Jv.obj [| "create", Jv.true' |] |]) in
        let* writable = await_js (Jv.call h "createWritable" [||]) in
        let* _ = await_js (Jv.call writable "write" [| Brr.Tarray.to_jv data |]) in
        let* _ = await_js (Jv.call writable "close" [||]) in
        let* file = await_js (Jv.call h "getFile" [||]) in
        ok (Some (stamp_of file)));
    remove = (fun path _ ->
        Fut.map (function
            | Error err when name_of (Jv.of_error err) = Some "NotFoundError" -> Ok ()
            | r -> r)
          (guard (fun () ->
               let* dir, name = parent_of handle path false in
               let* _ = await_js (Jv.call dir "removeEntry" [| Jv.of_jstr name |]) in
               ok ())));
    failure = (fun err ->
        match name_of err with
        | Some "NotAllowedError" -> Some "permission"
        | Some "NotFoundError" -> Some "gone"
        | _ -> None);
    watch = None;
    unwatch = None;
    js = Jv.undefined }

(* The remote as the class FolderRemote of folder.js *)
let remote_js handle =
  let r = remote handle in
  let promise ok f = Fut.to_promise ~ok (guard f) in
  let o = Jv.obj [|
      "handle", handle;
      "pollMs", Jv.of_float poll_ms;
      "permitted", Jv.callback ~arity:1 (fun prompt -> promise Jv.of_bool (fun () -> r.permitted (Js.truthy prompt)));
      "list", Jv.callback ~arity:1 (fun _ ->
          promise (fun files ->
              let map = Jv.new' (Jv.get Jv.global "Map") [||] in
              List.iter (fun (path, (f : Sync.file)) ->
                  ignore (Jv.call map "set" [| Jv.of_jstr path; Jv.obj [|
                      "stamp", f.stamp; "size", Jv.of_float f.size;
                      "read", Jv.callback ~arity:1 (fun _ -> promise Brr.Tarray.to_jv f.read) |] |]))
                files;
              map)
            r.list);
      "write", Jv.callback ~arity:3 (fun path data _ ->
          promise (fun s -> Option.value s ~default:Jv.null)
            (fun () -> r.write (Jv.to_jstr path) (Brr.Tarray.of_jv data) None));
      "remove", Jv.callback ~arity:2 (fun path known -> promise (fun () -> Jv.undefined) (fun () -> r.remove (Jv.to_jstr path) known));
      "failure", Jv.callback ~arity:1 (fun err -> match r.failure err with Some f -> Jv.of_string f | None -> Jv.null);
    |] in
  let r = { r with js = o } in
  Jv.set o "_ml" (Jv.repr r);
  Js.getter o "name" (fun () -> Jv.of_jstr (r.name ()));
  Js.getter o "where" (fun () -> Jv.of_jstr (r.where ()));
  o

let exports =
  Jv.obj [|
    "folderSupported", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (folder_supported ()));
    "folderPaths", Jv.callback ~arity:1 (fun handle ->
        Fut.to_promise ~ok:(Jv.of_list Jv.of_jstr) (guard (fun () -> folder_paths handle)));
    "upgradeFolderLink", Jv.callback ~arity:1 upgrade_folder_link;
    "FolderRemote", Jv.callback ~arity:1 remote_js;
  |]
