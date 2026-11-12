(*   let t = Sync.create project link remote hooks
     start t, stop t, request t                     (* request: a pass soon *)

   (A port of ui/sync.js.) *)

open Brr

let max_size = 50. *. 1024. *. 1024. (* larger files are left out *)
let many_files = 5 (* removing more files than this, and most, asks *)

(* Not synced: hidden files and folders, outputs of a desktop LaTeX *)
let ignored_dirs = [ "node_modules"; "__pycache__" ]
let outputs = [ "aux"; "log"; "out"; "toc"; "lof"; "lot"; "fls"; "fdb_latexmk"; "synctex"; "bcf";
                "blg"; "nav"; "snm"; "vrb"; "xdv"; "dvi"; "ilg"; "run.xml"; "synctex.gz" ]

let v = Jstr.v
let starts_with prefix s = Jstr.starts_with ~prefix:(v prefix) s

let ignored_dir name = starts_with "." name || List.exists (String.equal (Jstr.to_string name)) ignored_dirs

let stem path = Jstr.slice ~stop:(-4) path

let ignored path tex_stems =
  let parts = Jstr.cuts ~sep:(v "/") path in
  let dirs = List.filteri (fun i _ -> i < List.length parts - 1) parts in
  let name = List.nth parts (List.length parts - 1) in
  List.exists (starts_with ".") parts
  || List.exists (fun p -> List.exists (String.equal (Jstr.to_string p)) ignored_dirs || starts_with "_minted" p) dirs
  || (let lower = Js.Str.lower name in
      Jstr.ends_with ~suffix:(v ".synctex.gz") lower || Jstr.ends_with ~suffix:(v ".run.xml") lower)
  || (let ext = Project.extension name in
      List.exists (String.equal (Jstr.to_string ext)) outputs
      (* The PDF of a document, next to its source *)
      || (Js.Str.equal ext (v "pdf") && Js.Tbl.mem tex_stems (stem path)))

let stems paths =
  let t = Js.Tbl.create 16 in
  List.iter (fun p -> if Js.Str.equal (Project.extension p) (v "tex") then Js.Tbl.replace t (stem p) ()) paths;
  t

(* The paths of a remote that are synced (for the first link) *)
let synced_paths paths =
  let stems = stems paths in
  List.filter (fun p -> not (ignored p stems)) paths

let guard = Js_error.guard
let ( let* ) f k = Fut.bind f (function Ok x -> guard (fun () -> k x) | Error e -> Fut.return (Error e))
let ok x = Fut.return (Ok x)

let hashes : (Tarray.uint8, Jstr.t) Weak_map.t Lazy.t = lazy (Weak_map.create ()) (* bytes → hex SHA-256 *)
let hash_of (bytes : Tarray.uint8) : Jstr.t Fut.or_error =
  let hashes = Lazy.force hashes in
  match Weak_map.find_opt hashes bytes with
  | Some hash when not (Jstr.is_empty hash) -> ok hash
  | _ ->
    let open Brr_webcrypto in
    let subtle = Crypto.subtle Crypto.crypto in
    let* digest = Subtle_crypto.digest subtle (Crypto_algo.v Crypto_algo.sha_256) bytes in
    let digest = Tarray.of_buffer Tarray.Uint8 digest in
    let hex = Jstr.concat (List.init (Tarray.length digest) (fun i -> v (Printf.sprintf "%02x" (Js.byte digest i)))) in
    Weak_map.replace hashes bytes hex;
    ok hex

let same_bytes (a : Tarray.uint8 option) (b : Tarray.uint8 option) =
  match a, b with
  | None, None -> true (* (both absent too) *)
  | Some a, Some b ->
    a == b
    || (let n = Tarray.length a in
        n = Tarray.length b && (let rec go i = i = n || (Js.byte a i = Js.byte b i && go (i + 1)) in go 0))
  | _ -> false

let conflict_name path =
  let dot = Js.last_index_of path (v ".") in
  if dot > Js.last_index_of path (v "/") then
    Jstr.concat [ Jstr.slice ~stop:dot path; v ".conflict"; Jstr.slice ~start:dot path ]
  else Jstr.append path (v ".conflict")

(* A file of the remote *)
type file = { stamp : Jstr.t; size : float; read : unit -> Tarray.uint8 Fut.or_error }

type remote = {
  name : unit -> Jstr.t;
  where : unit -> Jstr.t;
  poll_ms : unit -> float;
  permitted : bool -> bool Fut.or_error;
  list : unit -> (Jstr.t * file) list Fut.or_error; (* in the order of the remote *)
  write : Jstr.t -> Tarray.uint8 -> Jstr.t option -> Jstr.t option Fut.or_error; (* None: changed there *)
  remove : Jstr.t -> Jstr.t option -> unit Fut.or_error;
  failure : Js_error.t -> string option;
  watch : ((unit -> unit) -> unit) option;
  unwatch : (unit -> unit) option;
}

type hooks = {
  before : unit -> unit;
  apply : (Jstr.t * Tarray.uint8) list -> unit;
  remove_paths : Jstr.t list -> unit;
  confirm : Jstr.t -> bool;
  status : string -> Jstr.t -> unit;
}

type t = {
  project : Project.t;
  link : Sync_link.t; (* { base, prefer, ... } *)
  remote : remote;
  hooks : hooks;
  mutable timer : int option;
  mutable due : float;
  mutable running : bool;
  mutable again : bool;
  mutable stopped : bool;
  mutable on_focus : Ev.listener option;
  mutable subscribed : bool;
}

let name t = t.remote.name ()

let permitted ?(prompt = false) t = t.remote.permitted prompt

let performance_now () = Performance.now_ms G.performance

(* Base entries *)
let base t = t.link
let known_keys base = Sync_link.paths base
let set_entry base path hash stamp = Sync_link.set base path ~hash ~stamp
let delete_entry base path = Sync_link.remove base path

let stop t =
  t.stopped <- true;
  Option.iter G.stop_timer t.timer;
  Option.iter Ev.unlisten t.on_focus;
  t.on_focus <- None;
  Option.iter (fun f -> f ()) t.remote.unwatch

let message = Js_error.message

type got = { data : Tarray.uint8; hash : Jstr.t; got_stamp : Jstr.t }

let rec request ?ms t =
  let poll = t.remote.poll_ms () in
  let ms = Option.value ms ~default:poll in
  if not t.stopped then
    if t.running then (if ms < poll then t.again <- true)
    else if Option.is_some t.timer && t.due <= performance_now () +. ms then ()
    else begin
      Option.iter G.stop_timer t.timer;
      t.due <- performance_now () +. ms;
      t.timer <- Some (G.set_timeout ~ms:(int_of_float ms) (fun () ->
          t.timer <- None;
          if Js.Str.equal (Document.visibility_state G.document) Document.Visibility_state.hidden && ms >= poll then request t
          else begin
            let run = guard (fun () -> pass t) in
            t.running <- true;
            Fut.await run (fun result ->
                let finally () =
                  t.running <- false;
                  let again = t.again in
                  t.again <- false;
                  request ~ms:(if again then 0. else poll) t in
                match result with
                | Ok () -> finally ()
                | Error err -> Fut.await (guard (fun () -> failed t err)) (fun _ -> finally ()))
          end))
    end

and failed t err : unit Fut.or_error =
  Console.warn [ v "sync:"; err ];
  let* failure = match t.remote.failure err with
    | Some f -> ok (Some f)
    | None ->
      let* allowed = Fut.map (function Ok b -> Ok b | Error _ -> Ok false) (guard (fun () -> permitted t)) in
      ok (if allowed then None else Some "permission") in
  (match failure with
   | Some "permission" ->
     stop t;
     t.hooks.status "permission" (Jstr.append (v "Reconnect ") (name t))
   | Some "gone" ->
     stop t;
     t.hooks.status "error" (Jstr.append (name t) (v " is gone"))
   | _ -> t.hooks.status "error" (Jstr.concat [ name t; v ": "; message err ]));
  ok ()

and pass t : unit Fut.or_error =
  t.hooks.before ();
  let project = t.project and base = base t and remote = t.remote in
  let* there = remote.list () in
  let there_tbl = Js.Tbl.create 64 in
  List.iter (fun (path, file) -> Js.Tbl.replace there_tbl path file) there;
  let file_paths = Project.keys project in
  let stems = stems (List.map fst there @ file_paths) in
  (* (in the order of a Set: first seen) *)
  let paths =
    let seen = Js.Tbl.create 64 in
    List.filter (fun p -> if Js.Tbl.mem seen p then false else (Js.Tbl.replace seen p (); true))
      (List.map fst there @ file_paths @ known_keys base) in
  let first = List.is_empty (known_keys base) in
  let to_project = ref [] and remove_here = ref [] and to_remote = ref [] and remove_there = ref [] in
  let add r x = r := x :: !r in
  let conflicts = ref 0 and changed = ref false in
  let rec each = function
    | [] -> ok ()
    | path :: rest when ignored path stems -> each rest
    | path :: rest ->
      let known = Sync_link.find base path in
      let file = Js.Tbl.find_opt there_tbl path and app = Project.file project path in
      match file with
      | Some f when f.size > max_size -> each rest
      | _ ->
        let remote_changed = match file with
          | Some f -> (match known with Some k -> not (Option.equal Js.Str.equal (Some f.stamp) k.stamp) | None -> true)
          | None -> Option.is_some known in
        let* app_hash = match app with Some a -> Fut.map (Result.map Option.some) (hash_of a) | None -> ok None in
        let app_changed = match app_hash with
          | Some h -> (match known with Some k -> not (Option.equal Js.Str.equal (Some h) k.hash) | None -> true)
          | None -> Option.is_some known in
        if not remote_changed && not app_changed then each rest
        else begin
          let read f =
            let* data = f.read () in
            let* hash = hash_of data in
            ok { data; hash; got_stamp = f.stamp } in
          let same got = match app_hash with Some h -> Js.Str.equal got.hash h | None -> false in
          let keep got = set_entry base path got.hash got.got_stamp; changed := true in
          let* () =
            if not app_changed then begin
              (* Changed there only *)
              match file with
              | None -> add remove_here path; ok ()
              | Some f ->
                let* got = read f in
                if same got then keep got else add to_project (path, got, app);
                ok ()
            end else if not remote_changed then begin
              (* Changed here only *)
              (match app, app_hash with
               | Some a, Some h -> add to_remote (path, a, Some h)
               | _ -> add remove_there path);
              ok ()
            end else match file, app, app_hash with
              | None, None, _ -> delete_entry base path; changed := true; ok ()
              | None, Some a, h -> add to_remote (path, a, h); ok () (* edited here, deleted there: kept *)
              | Some f, _, _ ->
                let* got = read f in
                (match app, app_hash with
                 | None, _ -> add to_project (path, got, None) (* deleted here, edited there: kept *)
                 | Some _, _ when same got -> keep got
                 | Some a, h when first && Option.equal Js.Str.equal (Sync_link.prefer t.link) (Some (v "project")) ->
                   add to_remote (path, a, h)
                 | Some a, _ ->
                   add to_project (path, got, app);
                   if not first then begin
                     add to_remote (conflict_name path, a, None);
                     incr conflicts
                   end);
                ok () in
          each rest
        end in
  let* () = each paths in
  let to_project = List.rev !to_project and remove_here = List.rev !remove_here in
  let to_remote = List.rev !to_remote and remove_there = List.rev !remove_there in
  (* Many removals at once: asked, and refused, the sync stops (it would
     bring the files back), nothing removed *)
  let synced = List.length (known_keys base) in
  let many n = n > many_files && float n > float synced /. 2. in
  let n_there = List.length remove_there and n_here = List.length remove_here in
  let count n = v (string_of_int n) in
  if (many n_there
      && not (t.hooks.confirm (Jstr.concat [ v "Delete "; count n_there; v " files of "; remote.where ();
                                             v ", removed from the project?" ])))
  || (many n_here
      && not (t.hooks.confirm (Jstr.concat [ v "Remove "; count n_here; v " files from the project, deleted from ";
                                             remote.where (); v "?" ])))
  then begin
    stop t;
    let* () = Project.set_folder project.Project.id Sync_link.no_link in
    t.hooks.status "stopped" (Jstr.concat [ v "No longer synced with "; name t; v ": nothing was deleted" ]);
    ok ()
  end else begin
    if not (List.is_empty to_remote && List.is_empty remove_there && List.is_empty to_project && List.is_empty remove_here) then
      t.hooks.status "syncing" (Jstr.concat [ v "Syncing with "; name t; v "…" ]);
    let rec write = function
      | [] -> ok ()
      | (path, data, hash) :: rest ->
        (* Written over the version listed, if any: changed since, it is not *)
        let listed = Option.map (fun f -> f.stamp) (Js.Tbl.find_opt there_tbl path) in
        let* stamp = remote.write path data listed in
        (match stamp with
         | None -> t.again <- true (* changed there meanwhile: next pass *)
         | Some stamp ->
           (* (a conflict copy is not in the project: the next pass brings it) *)
           Option.iter (fun hash -> set_entry base path hash stamp) hash;
           changed := true);
        write rest in
    let* () = write to_remote in
    let rec remove = function
      | [] -> ok ()
      | path :: rest ->
        let* () = remote.remove path (Option.bind (Sync_link.find base path) (fun e -> e.stamp)) in
        delete_entry base path;
        changed := true;
        remove rest in
    let* () = remove remove_there in
    (* Into the project, unless edited meanwhile (the next pass sees both
       changed): checked and applied at once, nothing typed in between *)
    t.hooks.before ();
    let entries = List.filter_map (fun (path, got, expected) ->
        if not (same_bytes (Project.file project path) expected) then None
        else begin
          set_entry base path got.hash got.got_stamp;
          Some (path, got.data)
        end)
        to_project in
    if not (List.is_empty entries) then begin t.hooks.apply entries; changed := true end;
    if not (List.is_empty remove_here) then begin
      t.hooks.remove_paths remove_here;
      List.iter (delete_entry base) remove_here;
      changed := true
    end;
    (* The files written before the base that says so (a reload in between:
       they would look changed here, and go back there) *)
    let* () =
      if !changed then
        let* () = Project.flush project in
        Project.set_folder project.Project.id (Sync_link.stored t.link)
      else ok () in
    if !conflicts > 0 then
      t.hooks.status "conflict"
        (Jstr.concat [ count !conflicts; v " file(s) changed both here and in "; remote.where ();
                       v ": the version there is kept, the project's saved as NAME.conflict.EXT" ])
    else t.hooks.status "synced" (Jstr.append (v "Synced with ") (name t));
    ok ()
  end

let start t : bool Fut.or_error =
  let* allowed = Fut.map (function Ok b -> Ok b | Error _ -> Ok false) (guard (fun () -> permitted t)) in
  if not allowed then begin
    t.hooks.status "permission" (Jstr.append (v "Reconnect ") (name t));
    ok false
  end else begin
    t.stopped <- false;
    if Option.is_none t.on_focus then
      t.on_focus <- Some (Ev.listen Ev.focus (fun _ -> request ~ms:0. t) (Window.as_target G.window));
    if not t.subscribed then
      Project.on_change t.project (fun _ -> if not t.stopped then request ~ms:300. t);
    t.subscribed <- true;
    Option.iter (fun watch -> watch (fun () -> request ~ms:0. t)) t.remote.watch;
    request ~ms:0. t;
    ok true
  end

let create project link remote hooks =
  let t = { project; link; remote; hooks; timer = None; due = 0.; running = false; again = false;
            stopped = true; on_focus = None; subscribed = false } in
  t
