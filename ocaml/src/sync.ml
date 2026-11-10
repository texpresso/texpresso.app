(* A project synced with a remote copy, both ways: a folder on disk
   (ui/folder.js) or a folder of Dropbox (ui/dropbox.js).

     let t = Sync.create project link remote hooks  (* link: see Project.folder *)
     start t, stop t, request t                     (* request: a pass soon *)

   A pass compares each file with the version last synced (link.base: path →
   { hash, stamp }, kept with the project; stamp: what the remote says of its
   version, that changes with it): a file changed on one side only goes to
   the other, deleted or not. Changed on both: the same contents are fine;
   otherwise, on the first pass, link.prefer ('folder' or 'project')
   decides, and after it the remote's version wins and the project's is
   written next to it as NAME.conflict.EXT. Passes run every remote.poll_ms
   while the page is visible, when the remote says it changed
   (remote.watch), when the page gets the focus, and soon after a change in
   the project.

   A pass removing more than a few files, and most of those synced, asks
   first (a project reset, a folder emptied or moved away).

   The remote ([remote], or an object of JavaScript with these methods):
     name, where              its name ('proj'); 'the folder proj', in sentences
     pollMs                   between passes
     permitted(prompt) → bool access granted (prompt: may ask, from a click)
     list() → Map             path → { stamp, size, read() → bytes } (all files)
     write(path, bytes, listed) → stamp, or null if it changed there meanwhile
                              (listed: { stamp } of the version it replaces, if any)
     remove(path, known)      (known: its base entry; gone already: fine)
     failure(err)             'permission', 'gone', or null (other errors)
     watch(f) / unwatch()     optional: f() when the remote changes

   Hooks, from the page:
     before ()                the edits of the editor into the project
     apply entries            (path, bytes) changed there, into the project
                              (the open file through the editor)
     remove paths             deleted there
     confirm text → bool      before removing many files
     status state text        'synced', 'syncing', 'conflict', 'error',
                              'permission' (to reconnect, from a click), 'stopped'

   The link and its base are those stored by Project (objects of
   JavaScript); stamps are compared as JavaScript does (===).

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

let ignored_dir name = starts_with "." name || List.mem (Jstr.to_string name) ignored_dirs

let stem path = Jstr.slice ~stop:(-4) path

let ignored path tex_stems =
  let parts = Jstr.cuts ~sep:(v "/") path in
  let dirs = List.filteri (fun i _ -> i < List.length parts - 1) parts in
  let name = List.nth parts (List.length parts - 1) in
  List.exists (starts_with ".") parts
  || List.exists (fun p -> List.mem (Jstr.to_string p) ignored_dirs || starts_with "_minted" p) dirs
  || (let lower = Js.Str.lower name in
      Jstr.ends_with ~suffix:(v ".synctex.gz") lower || Jstr.ends_with ~suffix:(v ".run.xml") lower)
  || (let ext = Project.extension name in
      List.mem (Jstr.to_string ext) outputs
      (* The PDF of a document, next to its source *)
      || (Jstr.equal ext (v "pdf") && Js.Tbl.mem tex_stems (stem path)))

let stems paths =
  let t = Js.Tbl.create 16 in
  List.iter (fun p -> if Jstr.equal (Project.extension p) (v "tex") then Js.Tbl.replace t (stem p) ()) paths;
  t

(* The paths of a remote that are synced (for the first link) *)
let synced_paths paths =
  let stems = stems paths in
  List.filter (fun p -> not (ignored p stems)) paths

let guard f = try f () with Jv.Error e -> Fut.return (Error e)
let ( let* ) f k = Fut.bind f (function Ok x -> guard (fun () -> k x) | Error e -> Fut.return (Error e))
let ok x = Fut.return (Ok x)
let await_js p = try Js.await_js p with Jv.Error e -> Fut.return (Error e)

let hashes = lazy (Jv.new' (Jv.get Jv.global "WeakMap") [||]) (* bytes → hex SHA-256 *)
let hash_of (bytes : Tarray.uint8) : Jstr.t Fut.or_error =
  let hashes = Lazy.force hashes in
  let hash = Jv.call hashes "get" [| Tarray.to_jv bytes |] in
  if Js.truthy hash then ok (Jv.to_jstr hash)
  else
    let subtle = Jv.get (Jv.get Jv.global "crypto") "subtle" in
    let* digest = await_js (Jv.call subtle "digest" [| Jv.of_string "SHA-256"; Tarray.to_jv bytes |]) in
    let digest = Tarray.of_buffer Tarray.Uint8 (Tarray.Buffer.of_jv digest) in
    let hex = Jstr.concat (List.init (Tarray.length digest) (fun i -> v (Printf.sprintf "%02x" (Js.byte digest i)))) in
    ignore (Jv.call hashes "set" [| Tarray.to_jv bytes; Jv.of_jstr hex |]);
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
type file = { stamp : Jv.t; size : float; read : unit -> Tarray.uint8 Fut.or_error }

type remote = {
  name : unit -> Jstr.t;
  where : unit -> Jstr.t;
  poll_ms : unit -> float;
  permitted : bool -> bool Fut.or_error;
  list : unit -> (Jstr.t * file) list Fut.or_error; (* in the order of the remote *)
  write : Jstr.t -> Tarray.uint8 -> Jv.t option -> Jv.t option Fut.or_error; (* None: changed there *)
  remove : Jstr.t -> Jv.t -> unit Fut.or_error;
  failure : Jv.t -> string option;
  watch : ((unit -> unit) -> unit) option;
  unwatch : (unit -> unit) option;
  js : Jv.t; (* the remote, in JavaScript *)
}

type hooks = {
  before : unit -> unit;
  apply : (Jstr.t * Tarray.uint8) list -> unit;
  remove_paths : Jstr.t list -> unit;
  confirm : Jstr.t -> bool;
  status : string -> Jstr.t -> unit;
}

(* A remote of JavaScript (its methods called as such), or one made in
   OCaml (its _ml) *)
let remote_of_js (r : Jv.t) : remote =
  let ml = Jv.get r "_ml" in
  if not (Jv.is_undefined ml) then Obj.magic ml
  else
    let meth k = let f = Jv.get r k in if Jv.is_none f then None else Some f in
    { name = (fun () -> Jv.to_jstr (Jv.get r "name"));
      where = (fun () -> Jv.to_jstr (Jv.get r "where"));
      poll_ms = (fun () -> Jv.to_float (Jv.get r "pollMs"));
      permitted = (fun prompt -> Fut.map (Result.map Js.truthy) (await_js (Jv.call r "permitted" [| Jv.of_bool prompt |])));
      list = (fun () ->
          let* map = await_js (Jv.call r "list" [||]) in
          let entries = Jv.call (Jv.get Jv.global "Array") "from" [| map |] in
          ok (List.map (fun e ->
              let f = Jv.Jarray.get e 1 in
              Jv.to_jstr (Jv.Jarray.get e 0),
              { stamp = Jv.get f "stamp"; size = Jv.to_float (Jv.get f "size");
                read = (fun () -> Fut.map (Result.map Tarray.of_jv) (await_js (Jv.call f "read" [||]))) })
              (Jv.to_list Fun.id entries)));
      write = (fun path data listed ->
          let* stamp = await_js (Jv.call r "write" [| Jv.of_jstr path; Tarray.to_jv data;
                                                      Option.value listed ~default:Jv.undefined |]) in
          ok (if Jv.is_null stamp then None else Some stamp));
      remove = (fun path known -> Fut.map (Result.map ignore) (await_js (Jv.call r "remove" [| Jv.of_jstr path; known |])));
      failure = (fun err -> Jv.to_option Jv.to_string (Jv.call r "failure" [| err |]));
      watch = Option.map (fun _ f -> ignore (Jv.call r "watch" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |])) (meth "watch");
      unwatch = Option.map (fun _ () -> ignore (Jv.call r "unwatch" [||])) (meth "unwatch");
      js = r }

let hooks_of_js (h : Jv.t) : hooks =
  let pairs entries = Jv.of_list (fun (p, d) -> Jv.of_list Fun.id [ Jv.of_jstr p; Tarray.to_jv d ]) entries in
  { before = (fun () -> ignore (Jv.call h "before" [||]));
    apply = (fun entries -> ignore (Jv.call h "apply" [| pairs entries |]));
    remove_paths = (fun paths -> ignore (Jv.call h "remove" [| Jv.of_list Jv.of_jstr paths |]));
    confirm = (fun text -> Js.truthy (Jv.call h "confirm" [| Jv.of_jstr text |]));
    status = (fun state text -> ignore (Jv.call h "status" [| Jv.of_string state; Jv.of_jstr text |])) }

type t = {
  project : Project.t;
  link : Jv.t; (* { base, prefer, ... } *)
  remote : remote;
  hooks : hooks;
  mutable timer : int option;
  mutable due : float;
  mutable running : bool;
  mutable again : bool;
  mutable stopped : bool;
  mutable on_focus : Jv.t;
  mutable subscribed : bool;
}

let name t = t.remote.name ()

let permitted ?(prompt = false) t = t.remote.permitted prompt

let performance_now () = Jv.to_float (Jv.call (Jv.get Jv.global "performance") "now" [||])
let window_listener meth ev f = ignore (Jv.call Jv.global meth [| Jv.of_string ev; f |])

(* Base entries *)
let base t = Jv.get t.link "base"
let known_keys base = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Object") "keys" [| base |])
let set_entry base path hash stamp =
  Jv.set' base path (Jv.obj [| "hash", Jv.of_jstr hash; "stamp", stamp |])
let delete_entry base path =
  ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| base; Jv.of_jstr path |])

let stop t =
  t.stopped <- true;
  Option.iter G.stop_timer t.timer;
  window_listener "removeEventListener" "focus" t.on_focus;
  Option.iter (fun f -> f ()) t.remote.unwatch

let message err =
  let m = if Jv.is_none err then Jv.undefined else Jv.get err "message" in
  Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| (if Jv.is_none m then err else m) |])

type got = { data : Tarray.uint8; hash : Jstr.t; got_stamp : Jv.t }

let rec request ?ms t =
  let poll = t.remote.poll_ms () in
  let ms = Option.value ms ~default:poll in
  if not t.stopped then
    if t.running then (if ms < poll then t.again <- true)
    else if t.timer <> None && t.due <= performance_now () +. ms then ()
    else begin
      Option.iter G.stop_timer t.timer;
      t.due <- performance_now () +. ms;
      t.timer <- Some (G.set_timeout ~ms:(int_of_float ms) (fun () ->
          t.timer <- None;
          let document = Jv.get Jv.global "document" in
          if Jv.strict_equal (Jv.get document "visibilityState") (Jv.of_string "hidden") && ms >= poll then request t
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
                | Error err -> Fut.await (guard (fun () -> failed t (Jv.of_error err))) (fun _ -> finally ()))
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
  let first = known_keys base = [] in
  let to_project = ref [] and remove_here = ref [] and to_remote = ref [] and remove_there = ref [] in
  let add r x = r := x :: !r in
  let conflicts = ref 0 and changed = ref false in
  let rec each = function
    | [] -> ok ()
    | path :: rest when ignored path stems -> each rest
    | path :: rest ->
      let known = Jv.get' base path in
      let file = Js.Tbl.find_opt there_tbl path and app = Project.file project path in
      match file with
      | Some f when f.size > max_size -> each rest
      | _ ->
        let remote_changed = match file with
          | Some f -> not (Js.truthy known) || not (Jv.strict_equal f.stamp (Jv.get known "stamp"))
          | None -> Js.truthy known in
        let* app_hash = match app with Some a -> Fut.map (Result.map Option.some) (hash_of a) | None -> ok None in
        let app_changed = match app_hash with
          | Some h -> not (Js.truthy known) || not (Jv.strict_equal (Jv.of_jstr h) (Jv.get known "hash"))
          | None -> Js.truthy known in
        if not remote_changed && not app_changed then each rest
        else begin
          let read f =
            let* data = f.read () in
            let* hash = hash_of data in
            ok { data; hash; got_stamp = f.stamp } in
          let same got = match app_hash with Some h -> Jstr.equal got.hash h | None -> false in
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
                 | Some a, h when first && Jv.strict_equal (Jv.get t.link "prefer") (Jv.of_string "project") ->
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
    let* () = Project.set_folder project.Project.id Jv.null in
    t.hooks.status "stopped" (Jstr.concat [ v "No longer synced with "; name t; v ": nothing was deleted" ]);
    ok ()
  end else begin
    if to_remote <> [] || remove_there <> [] || to_project <> [] || remove_here <> [] then
      t.hooks.status "syncing" (Jstr.concat [ v "Syncing with "; name t; v "…" ]);
    let rec write = function
      | [] -> ok ()
      | (path, data, hash) :: rest ->
        (* Written over the version listed, if any: changed since, it is not *)
        let listed = Option.map (fun f -> Jv.obj [| "stamp", f.stamp |]) (Js.Tbl.find_opt there_tbl path) in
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
        let* () = remote.remove path (Jv.get' base path) in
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
    if entries <> [] then begin t.hooks.apply entries; changed := true end;
    if remove_here <> [] then begin
      t.hooks.remove_paths remove_here;
      List.iter (delete_entry base) remove_here;
      changed := true
    end;
    (* The files written before the base that says so (a reload in between:
       they would look changed here, and go back there) *)
    let* () =
      if !changed then
        let* () = Project.flush project in
        Project.set_folder project.Project.id t.link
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
    window_listener "addEventListener" "focus" t.on_focus;
    if not t.subscribed then
      Project.on_change t.project (fun _ -> if not t.stopped then request ~ms:300. t);
    t.subscribed <- true;
    Option.iter (fun watch -> watch (fun () -> request ~ms:0. t)) t.remote.watch;
    request ~ms:0. t;
    ok true
  end

let create project link remote hooks =
  let t = { project; link; remote; hooks; timer = None; due = 0.; running = false; again = false;
            stopped = true; on_focus = Jv.undefined; subscribed = false } in
  t.on_focus <- Jv.callback ~arity:1 (fun _ -> request ~ms:0. t; Jv.undefined);
  t

(* new Sync(project, link, remote, hooks), ignoredDir(name), syncedPaths(paths) *)
let exports =
  let promise ok f = Fut.to_promise ~ok (guard f) in
  Jv.obj [|
    "Sync", Jv.callback ~arity:4 (fun project link remote hooks ->
        let t = create (Project.of_js project) link (remote_of_js remote) (hooks_of_js hooks) in
        let o = Jv.obj [|
            "_ml", Jv.repr t; "project", project; "link", link; "remote", remote; "hooks", hooks;
            "permitted", Jv.callback ~arity:1 (fun prompt ->
                promise Jv.of_bool (fun () -> permitted ~prompt:(Js.truthy prompt) t));
            "start", Jv.callback ~arity:1 (fun _ -> promise Jv.of_bool (fun () -> start t));
            "stop", Jv.callback ~arity:1 (fun _ -> stop t; Jv.undefined);
            "request", Jv.callback ~arity:1 (fun ms ->
                (if Jv.is_undefined ms then request t else request ~ms:(Jv.to_float ms) t); Jv.undefined);
          |] in
        Js.getter o "name" (fun () -> Jv.of_jstr (name t));
        o);
    "ignoredDir", Jv.callback ~arity:1 (fun name -> Jv.of_bool (ignored_dir (Jv.to_jstr name)));
    "syncedPaths", Jv.callback ~arity:1 (fun paths -> Jv.of_list Jv.of_jstr (synced_paths (Jv.to_list Jv.to_jstr paths)));
  |]
