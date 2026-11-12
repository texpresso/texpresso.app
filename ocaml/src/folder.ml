(* (A port of ui/folder.js.) *)

let poll_ms = 2000.

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok

let folder_supported = Fs_access.supported

(* path → FileSystemFileHandle of the files under dir, in the order listed *)
let rec walk ?(prefix = Jstr.empty) dir : (Jstr.t * Fs_access.file_handle) list Fut.or_error =
  let entries = Fs_access.entries dir in
  let rec next acc =
    let* step = Fs_access.next entries in
    match step with
    | None -> ok (List.rev acc)
    | Some (name, _) when Sync.ignored_dir name -> next acc
    | Some (name, Fs_access.Dir handle) ->
      let* inner = walk ~prefix:(Jstr.concat [ prefix; name; v "/" ]) handle in
      next (List.rev_append inner acc)
    | Some (name, Fs_access.File handle) -> next ((Jstr.append prefix name, handle) :: acc) in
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
      let* dir = Fs_access.directory dir part ~create in
      go dir rest
    | [] -> ok (dir, Jstr.empty) in
  go root parts

let num x = Jstr.v (Js.num_str x)
let stamp_of file =
  Untyped.string (Jstr.concat [ num (Fs_access.last_modified file); v ":"; num (Fs_access.size file) ])

(* Links made before stamps: { hash, mtime, size } entries *)
let upgrade_folder_link link =
  let module V = Idb.Value in
  List.iter (fun entry ->
      if V.is_undefined (V.get entry "stamp") && not (V.is_undefined (V.get entry "mtime")) then begin
        V.set entry "stamp" (V.of_jstr (Jstr.concat [ V.text (V.get entry "mtime"); v ":"; V.text (V.get entry "size") ]));
        V.delete entry "mtime";
        V.delete entry "size"
      end)
    (V.values (V.get link "base"));
  link

let name_of err = Js_more.error_name (Untyped.error err)

let remote handle : Sync.remote =
  let name () = Fs_access.name handle in
  { name;
    where = (fun () -> Jstr.append (v "the folder ") (name ()));
    poll_ms = (fun () -> poll_ms);
    (* Permission to read and write, asked if needed (prompt: only from a
       click). Granted for the session, or for good in an installed app. *)
    permitted = (fun prompt ->
        let* granted = Fs_access.query_permission handle ~mode:"readwrite" in
        if granted then ok true
        else if not prompt then ok false
        else Fs_access.request_permission handle ~mode:"readwrite");
    list = (fun () ->
        let* files = walk handle in
        let rec go acc = function
          | [] -> ok (List.rev acc)
          | (path, h) :: rest ->
            let* file = Fs_access.get_file h in
            let read () = Fs_access.bytes file in
            go ((path, { Sync.stamp = stamp_of file; size = Fs_access.size file; read }) :: acc) rest in
        go [] files);
    write = (fun path data _ ->
        let* dir, name = parent_of handle path true in
        let* h = Fs_access.file_handle dir name ~create:true in
        let* writable = Fs_access.create_writable h in
        let* () = Fs_access.write writable data in
        let* () = Fs_access.close writable in
        let* file = Fs_access.get_file h in
        ok (Some (stamp_of file)));
    remove = (fun path _ ->
        Fut.map (function
            | Error err when Option.equal String.equal (Js_more.error_name err) (Some "NotFoundError") -> Ok ()
            | r -> r)
          (guard (fun () ->
               let* dir, name = parent_of handle path false in
               let* () = Fs_access.remove_entry dir name in
               ok ())));
    failure = (fun err ->
        match name_of err with
        | Some "NotAllowedError" -> Some "permission"
        | Some "NotFoundError" -> Some "gone"
        | _ -> None);
    watch = None;
    unwatch = None }
