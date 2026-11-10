(* The projects, kept in IndexedDB so that they survive reloads.

     let* t = Project.open_ (Some id)   (* or the last one used *)
     t.id, t.name
     t.share                (* { room, key } if shared (see collab.js), else null *)
     t.bundle               (* the name of its bundle (see config.js) *)
     t.engine               (* the engine it is compiled with (ENGINES of config.js) *)
     t.files                (* path → Uint8Array *)
     main t                 (* the file to compile *)
     put t path data, remove t path, rename t from to_, set_main t path
     flush t                (* write pending changes *)

     list (), create name entries, set_name id name, delete id,
     folder id, set_folder id link  (* see ui/folder.js *)

   Listeners registered with on_change t f are called as f { put, remove }
   with the paths that changed; meta changes (main file...) call f {}.

   Stores: projects (id → { id, name, created, modified, share, bundle,
   engine }), files ([id, path] → bytes), meta (id → { main, open, ... }),
   state ('current' → id).

   What IndexedDB keeps is JavaScript: the records, the meta of a project
   (its fields are those of the page), the values of the state store; the
   files of a project are a Map, which the page reads. The changes given to
   the listeners are objects.

   (A port of ui/project.js.) *)

open Brr

(* Kept from the former name of the app, so stored projects are not lost *)
let db_name = "texstation"
let db_version = 2
let save_delay = 300

let text_extensions =
  [ "tex"; "sty"; "cls"; "bib"; "bst"; "bbx"; "cbx"; "lbx"; "dbx"; "txt"; "md"; "cfg"; "def"; "clo";
    "fd"; "ltx"; "dtx"; "ins"; "csv"; "dat"; "tsv"; "tikz"; "pgf"; "lua"; "bbl"; "aux"; "ist"; "idx";
    "mf"; "mp"; "json"; "xml"; "svg"; "yaml"; "yml"; "map"; "enc"; "latexmkrc" ]

let v = Jstr.v
let str (x : Jv.t) = Jv.to_jstr x
let encoder = lazy (Jv.new' (Jv.get Jv.global "TextEncoder") [||])
let latin1_decoder = lazy (Jv.new' (Jv.get Jv.global "TextDecoder") [| Jv.of_string "latin1" |])

let extension_re = Js.re {|\.([^./]+)$|}
let extension path =
  match Js.exec extension_re path with
  | Some r -> Js.Str.lower (Option.get (Js.group r 1))
  | None -> Jstr.empty

(* Text files are edited, others are only previewed *)
let is_text path (data : Jv.t) =
  List.mem (Jstr.to_string (extension path)) text_extensions
  || (Js.truthy data && not (Jv.to_int (Jv.get data "length") > 1 lsl 20)
      && not (Jv.to_bool (Jv.call data "includes" [| Jv.of_int 0 |]))
      && Js.decode_fatal (Tarray.of_jv data) <> None)

let decode_text (data : Tarray.uint8) =
  match Js.decode_fatal data with
  | Some s -> s
  | None -> Jv.to_jstr (Jv.call (Lazy.force latin1_decoder) "decode" [| Tarray.to_jv data |])

(* A relative path without "." or ".." components, or None *)
let normalize_path path =
  let parts = Jstr.cuts ~sep:(v "/") (Jstr.concat ~sep:(v "/") (Jstr.cuts ~sep:(v "\\") path)) in
  let rec go acc = function
    | [] -> if acc = [] then None else Some (Jstr.concat ~sep:(v "/") (List.rev acc))
    | part :: rest ->
      if Jstr.is_empty part || Jstr.equal part (v ".") then go acc rest
      else if Jstr.equal part (v "..") then None
      else go (part :: acc) rest in
  go [] parts

let guard f = try f () with Jv.Error e -> Fut.return (Error e)
let ( let* ) f k = Fut.bind f (function Ok x -> guard (fun () -> k x) | Error e -> Fut.return (Error e))
let ok x = Fut.return (Ok x)

(* A future set once: the first of its callbacks *)
let once () =
  let fut, set = Fut.create () in
  let settled = ref false in
  fut, fun x -> if not !settled then begin settled := true; set x end

let callback f = Jv.callback ~arity:1 (fun e -> f e; Jv.undefined)

let request req : Jv.t Fut.or_error =
  let fut, set = once () in
  Jv.set req "onsuccess" (callback (fun _ -> set (Ok (Jv.get req "result"))));
  Jv.set req "onerror" (callback (fun _ -> set (Error (Jv.to_error (Jv.get req "error")))));
  fut

let new_id () =
  let crypto = Jv.get Jv.global "crypto" in
  if Js.truthy crypto && Js.truthy (Jv.get crypto "randomUUID") then str (Jv.call crypto "randomUUID" [||])
  else
    let math = Jv.get Jv.global "Math" in
    let base36 x = str (Jv.call x "toString" [| Jv.of_int 36 |]) in
    Jstr.append (Jstr.slice ~start:2 (base36 (Jv.call math "random" [||])))
      (base36 (Jv.call (Jv.get Jv.global "Date") "now" [||]))

let now () = Jv.call (Jv.get Jv.global "Date") "now" [||]

(* The keys of the files of a project: [id, path] for any path *)
let project_keys id =
  Jv.call (Jv.get Jv.global "IDBKeyRange") "bound"
    [| Jv.of_list Jv.of_jstr [ id ]; Jv.of_array Fun.id [| Jv.of_jstr id; Jv.of_array Fun.id [||] |] |]

let store tx name = Jv.call tx "objectStore" [| Jv.of_string name |]
let put s value key = ignore (Jv.call s "put" [| value; key |])
let delete s key = ignore (Jv.call s "delete" [| key |])
let get s key = request (Jv.call s "get" [| key |])
let file_key id path = Jv.of_list Jv.of_jstr [ id; path ]
(* { ...a, ...b } *)
let merge a b = Jv.call (Jv.get Jv.global "Object") "assign" [| Jv.obj [||]; a; b |]

let upgrade db tx old_version =
  if old_version < 1 then begin
    ignore (Jv.call db "createObjectStore" [| Jv.of_string "files" |]);
    ignore (Jv.call db "createObjectStore" [| Jv.of_string "meta" |])
  end;
  if old_version < 2 then begin
    (* Version 1 had a single project: its files become those of the first
       project *)
    let projects = Jv.call db "createObjectStore" [| Jv.of_string "projects" |] in
    ignore (Jv.call db "createObjectStore" [| Jv.of_string "state" |]);
    let files = store tx "files" and meta = store tx "meta" in
    let id = new_id () and now = now () in
    let on req f = Jv.set req "onsuccess" (callback (fun e -> f (Jv.get (Jv.get e "target") "result"))) in
    on (Jv.call files "getAllKeys" [||]) (fun keys ->
        on (Jv.call files "getAll" [||]) (fun values ->
            List.iteri (fun i key ->
                put files (Jv.Jarray.get values i) (Jv.of_list Fun.id [ Jv.of_jstr id; key ]);
                delete files key)
              (Jv.to_list Fun.id keys);
            on (Jv.call meta "get" [| Jv.of_string "project" |]) (fun saved ->
                delete meta (Jv.of_string "project");
                if Jv.Jarray.length keys <> 0 || Js.truthy saved then begin
                  if Js.truthy saved then put meta saved (Jv.of_jstr id);
                  put projects (Jv.obj [| "id", Jv.of_jstr id; "name", Jv.of_string "My project";
                                          "created", now; "modified", now |]) (Jv.of_jstr id)
                end)))
  end

(* The browser may close the connection on its own (Firefox when the page
   is frozen, Safari in the background, site data cleared...): a closed one
   is opened again (see transaction, flush)

   But not when a newer version of the app has the database: another tab
   upgrading it (or deleting it) asks this one to close its connection,
   else it waits; the database of an older version is not opened either.
   This tab is then replaced: on_replaced lets the page save its edits (a
   transaction started at once still completes), then nothing is opened
   again (it could recreate a deleted database). on_blocked tells the page
   when it waits for the tabs of a former version, that do not close. *)
let db_promise : Jv.t option Fut.t option ref = ref None
let replaced = ref false
let replaced_listeners = ref []
let blocked_listener = ref None

let on_replaced listener = if !replaced then listener () else replaced_listeners := !replaced_listeners @ [ listener ]
let on_blocked listener = blocked_listener := Some listener

let replace () =
  if not !replaced then begin
    replaced := true;
    db_promise := Some (Fut.return None);
    let listeners = !replaced_listeners in
    replaced_listeners := [];
    List.iter (fun listener -> try listener () with Jv.Error e -> Console.error [ Jv.of_error e ]) listeners
  end

let name_of err = let n = if Jv.is_none err then Jv.undefined else Jv.get err "name" in
  if Jv.is_none n then None else Some (Jv.to_string n)

let open_db () =
  if !replaced then Fut.return None
  else match !db_promise with
    | Some p -> p
    | None ->
      let promise, set = once () in
      db_promise := Some promise;
      let idb = Jv.get Jv.global "indexedDB" in
      if not (Js.truthy idb) then set None
      else begin
        let failed err =
          if name_of err = Some "VersionError" then begin
            Console.warn [ v "project: the database is of a newer version of the app" ];
            replace ()
          end else Console.warn [ v "project: cannot open IndexedDB, files will not be saved:"; err ];
          set None in
        match Jv.call idb "open" [| Jv.of_string db_name; Jv.of_int db_version |] with
        | exception Jv.Error e -> failed (Jv.of_error e)
        | req ->
          Jv.set req "onupgradeneeded" (callback (fun e ->
              upgrade (Jv.get req "result") (Jv.get req "transaction") (Jv.to_int (Jv.get e "oldVersion"))));
          Jv.set req "onblocked" (callback (fun _ -> Option.iter (fun f -> f ()) !blocked_listener));
          Fut.await (request req) (function
              | Error e -> failed (Jv.of_error e)
              | Ok db ->
                Jv.set db "onclose" (callback (fun _ ->
                    match !db_promise with Some p when p == promise -> db_promise := None | _ -> ()));
                Jv.set db "onversionchange" (callback (fun _ ->
                    replace ();
                    ignore (Jv.call db "close" [||])));
                set (Some db))
      end;
      promise

let closing err = name_of (Jv.of_error err) = Some "InvalidStateError"

let stores names = match names with [ s ] -> Jv.of_string s | _ -> Jv.of_list Jv.of_string names

(* A transaction of the database, on a new connection if it was closed *)
let transaction ?(mode = "readonly") names : Jv.t option Fut.or_error =
  let rec go retried =
    Fut.bind (open_db ()) (function
        | None -> ok None
        | Some db ->
          match Jv.call db "transaction" [| stores names; Jv.of_string mode |] with
          | tx -> ok (Some tx)
          | exception Jv.Error err ->
            if not (closing err) || retried then Fut.return (Error err)
            else begin
              if not !replaced then db_promise := None;
              go true
            end) in
  go false

(* transaction(...).catch(() => null) *)
let transaction_or_none ?mode names = Fut.map (function Ok tx -> Ok tx | Error _ -> Ok None) (transaction ?mode names)

(* The bundle of the projects made before bundles had names *)
let first_bundle = v "tt2026"
(* The name of a bundle recorded under a former name *)
let bundle_name (name : Jv.t) =
  if Jv.strict_equal name (Jv.of_string "tl2026") then v "tt2026"
  else if Jv.is_none name then first_bundle
  else str name
(* The engine of a project: XeLaTeX for those made before there was a
   choice, and for an engine this version of the app does not know *)
let engine_name (name : Jv.t) =
  if Jv.to_bool (Jv.call (Config.get "ENGINES") "has" [| name |]) then name else Config.get "DEFAULT_ENGINE"

let done_ tx : unit Fut.or_error =
  let fut, set = once () in
  let failed = callback (fun _ -> set (Error (Jv.to_error (Jv.get tx "error")))) in
  Jv.set tx "oncomplete" (callback (fun _ -> set (Ok ())));
  Jv.set tx "onerror" failed;
  Jv.set tx "onabort" failed;
  fut

type t = {
  mutable db : Jv.t; (* null: nothing is saved *)
  id : Jstr.t;
  mutable name : Jstr.t;
  mutable share : Jv.t;
  mutable bundle : Jstr.t;
  mutable engine : Jv.t;
  mutable record : Jv.t;
  files : Jv.t; (* Map: path → Uint8Array *)
  mutable meta : Jv.t; (* { main, open, ... } *)
  listeners : (Jv.t -> unit) Dynarray.t;
  unsaved : Tarray.uint8 option Js.Tbl.t; (* path → data | None (deleted) *)
  mutable meta_unsaved : bool;
  mutable save_timer : int;
  mutable js : Jv.t; (* the object of JavaScript *)
}

let make db record =
  { db; id = str (Jv.get record "id"); name = str (Jv.get record "name");
    share = (let s = Jv.get record "share" in if Jv.is_none s then Jv.null else s);
    bundle = bundle_name (Jv.get record "bundle"); engine = engine_name (Jv.get record "engine");
    record; files = Jv.new' (Jv.get Jv.global "Map") [||];
    meta = Jv.obj [| "main", Jv.null; "open", Jv.null |];
    listeners = Dynarray.create (); unsaved = Js.Tbl.create 16; meta_unsaved = false; save_timer = 0;
    js = Jv.undefined }

(* The files *)
let file t path : Tarray.uint8 option =
  let d = Jv.call t.files "get" [| Jv.of_jstr path |] in if Jv.is_undefined d then None else Some (Tarray.of_jv d)
let has t path = Jv.to_bool (Jv.call t.files "has" [| path |])
let set_file t path (data : Tarray.uint8) = ignore (Jv.call t.files "set" [| Jv.of_jstr path; Tarray.to_jv data |])
let delete_file t path = Jv.to_bool (Jv.call t.files "delete" [| Jv.of_jstr path |])
let keys t = Jv.to_list str (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call t.files "keys" [||] |])

let list () : Jv.t Fut.or_error =
  let* tx = transaction [ "projects" ] in
  match tx with
  | Some tx -> request (Jv.call (store tx "projects") "getAll" [||])
  | None -> ok (Jv.of_array Fun.id [||])

(* A new project, with files given as (path, bytes): its id *)
let create ?(share = Jv.null) ?bundle ?engine name entries : Jstr.t Fut.or_error =
  (* (undefined: the default) *)
  let bundle = match bundle with Some b when not (Jv.is_undefined b) -> b | _ -> Config.get "DEFAULT_BUNDLE" in
  let engine = match engine with Some e when not (Jv.is_undefined e) -> e | _ -> Config.get "DEFAULT_ENGINE" in
  let share = if Jv.is_undefined share then Jv.null else share in
  let id = new_id () and now = now () in
  let* tx = transaction ~mode:"readwrite" [ "projects"; "files" ] in
  match tx with
  | None -> ok id
  | Some tx ->
    put (store tx "projects")
      (Jv.obj (Array.append [| "id", Jv.of_jstr id; "name", name; "created", now; "modified", now;
                               "bundle", bundle; "engine", engine |]
                 (if Js.truthy share then [| "share", share |] else [||])))
      (Jv.of_jstr id);
    List.iter (fun (path, data) -> put (store tx "files") data (file_key id path)) entries;
    let* () = done_ tx in
    ok id

(* The values of the state store *)
let state_key key = Jv.of_string key
let state key : Jv.t Fut.or_error =
  let* tx = transaction_or_none [ "state" ] in
  match tx with
  | None -> ok Jv.null
  | Some tx -> let* value = get (store tx "state") (state_key key) in ok (if Jv.is_none value then Jv.null else value)
let set_state key value : unit Fut.or_error =
  let* tx = transaction_or_none ~mode:"readwrite" [ "state" ] in
  match tx with
  | None -> ok ()
  | Some tx ->
    if Js.truthy value then put (store tx "state") value (state_key key) else delete (store tx "state") (state_key key);
    done_ tx

(* What the project is synced with (ui/sync.js), in the state store: a
   folder on disk { handle, base, prefer } (ui/folder.js), or a folder of
   Dropbox { kind: 'dropbox', path, base, prefer } (ui/dropbox.js); or null *)
let folder id = state ("folder:" ^ Jstr.to_string id)
let set_folder id value = set_state ("folder:" ^ Jstr.to_string id) value

(* Files written by TeX kept across sessions (the page's outputs pane), in
   the state store: { keep: { path: bool }, files: { path: bytes } } *)
let outputs id = state ("outputs:" ^ Jstr.to_string id)
let set_outputs id value = set_state ("outputs:" ^ Jstr.to_string id) value

let update id values : unit Fut.or_error =
  let* tx = transaction ~mode:"readwrite" [ "projects" ] in
  match tx with
  | None -> ok ()
  | Some tx ->
    let s = store tx "projects" in
    let* record = get s (Jv.of_jstr id) in
    if Js.truthy record then put s (merge record values) (Jv.of_jstr id);
    done_ tx

let set_name_of id name = update id (Jv.obj [| "name", name |])

(* A copy of the project id named name (its files and settings, not its
   sharing nor its syncs): the id of the copy *)
let copy id name : Jv.t Fut.or_error =
  let* tx = transaction [ "projects"; "files"; "meta" ] in
  match tx with
  | None -> ok Jv.null
  | Some tx ->
    let files = store tx "files" in
    let record = get (store tx "projects") (Jv.of_jstr id) in
    let keys = request (Jv.call files "getAllKeys" [| project_keys id |]) in
    let values = request (Jv.call files "getAll" [| project_keys id |]) in
    let meta = get (store tx "meta") (Jv.of_jstr id) in
    let* record = record in
    let* keys = keys in
    let* values = values in
    let* meta = meta in
    if not (Js.truthy record) then ok Jv.null
    else begin
      let entries = List.mapi (fun i key -> str (Jv.Jarray.get key 1), Jv.Jarray.get values i) (Jv.to_list Fun.id keys) in
      let* copy = create ~bundle:(Jv.get record "bundle") ~engine:(Jv.get record "engine") name entries in
      let* () =
        if not (Js.truthy meta) then ok ()
        else
          let* out = transaction ~mode:"readwrite" [ "meta" ] in
          let out = Option.value out ~default:Jv.null in
          put (store out "meta") meta (Jv.of_jstr copy);
          done_ out in
      ok (Jv.of_jstr copy)
    end

let delete_project id : unit Fut.or_error =
  let* tx = transaction ~mode:"readwrite" [ "projects"; "files"; "meta" ] in
  match tx with
  | None -> ok ()
  | Some tx ->
    delete (store tx "projects") (Jv.of_jstr id);
    delete (store tx "files") (project_keys id);
    delete (store tx "meta") (Jv.of_jstr id);
    let* () = done_ tx in
    let* () = set_folder id Jv.null in
    let* () = set_outputs id Jv.null in
    set_state ("github:" ^ Jstr.to_string id) Jv.null

(* A project brought from the app at its former address (import.html): its
   record, meta and files ((path, bytes)), and its entries of the state
   store ((key, value), as 'folder:' + id). Not when a project of this id is
   here already (brought before): false *)
let bring ~record ~meta ~files ~state : bool Fut.or_error =
  let* tx = transaction ~mode:"readwrite" [ "projects"; "files"; "meta"; "state" ] in
  match tx with
  | None -> Fut.return (Error (Jv.Error.v (v "this browser does not let the app keep files")))
  | Some tx ->
    let projects = store tx "projects" in
    let id = Jv.get record "id" in
    let* key = request (Jv.call projects "getKey" [| id |]) in
    if not (Jv.is_undefined key) then ok false
    else begin
      put projects record id;
      if Js.truthy meta then put (store tx "meta") meta id;
      List.iter (fun (path, data) -> put (store tx "files") data (Jv.of_list Fun.id [ id; path ])) files;
      List.iter (fun (key, value) -> put (store tx "state") value key) state;
      let* () = done_ tx in
      ok true
    end

(* Entries of the state store brought along (the accounts, the current
   project): those not set here *)
let bring_state entries : unit Fut.or_error =
  let* tx = transaction ~mode:"readwrite" [ "state" ] in
  match tx with
  | None -> ok ()
  | Some tx ->
    let s = store tx "state" in
    let rec go = function
      | [] -> done_ tx
      | (key, value) :: rest ->
        let* there = request (Jv.call s "getKey" [| key |]) in
        if Jv.is_undefined there then put s value key;
        go rest in
    go entries

(* Changes *)

let on_change t f = Dynarray.add_last t.listeners f

let notify t change =
  (* (listeners added meanwhile are called too) *)
  let i = ref 0 in
  while !i < Dynarray.length t.listeners do
    (Dynarray.get t.listeners !i) change;
    incr i
  done

let paths_js names = Jv.of_list Jv.of_jstr names

(* A sorted list of the paths *)
let paths t =
  let a = Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call t.files "keys" [||] |] in
  Jv.to_list str (Jv.call a "sort" [| Jv.callback ~arity:2 (fun a b -> Jv.call a "localeCompare" [| b |]) |])

let tex_files t = List.filter (fun p -> Jstr.equal (extension p) (v "tex")) (paths t)

let main t = Jv.get t.meta "main"

(* Persistence: changes are written in batches *)

(* Resolves once written. The transaction starts at once when it can: flush
   runs as the page is hidden, maybe closed *)
let rec flush ?(retry = true) t : unit Fut.or_error =
  G.stop_timer t.save_timer;
  t.save_timer <- 0;
  if Jv.is_null t.db || (Js.Tbl.length t.unsaved = 0 && not t.meta_unsaved) then ok ()
  else match Jv.call t.db "transaction" [| stores [ "files"; "meta"; "projects" ]; Jv.of_string "readwrite" |] with
    | exception Jv.Error err ->
      (* The browser closed the connection: on a new one, the changes still
         pending *)
      if not (closing err) || not retry then begin
        Console.warn [ v "project: cannot save:"; Jv.of_error err ];
        ok ()
      end else begin
        if not !replaced then db_promise := None;
        Fut.bind (open_db ()) (fun db ->
            match db with
            | Some db when not (Jv.is_null t.db) -> t.db <- db; guard (fun () -> flush ~retry:false t)
            | _ -> ok ())
      end
    | tx ->
      let files = store tx "files" in
      Js.Tbl.iter (fun path data ->
          match data with
          | Some data -> put files (Tarray.to_jv data) (file_key t.id path)
          | None -> delete files (file_key t.id path))
        t.unsaved;
      if t.meta_unsaved then put (store tx "meta") (merge t.meta (Jv.obj [||])) (Jv.of_jstr t.id);
      t.record <- merge t.record (Jv.obj [| "name", Jv.of_jstr t.name; "modified", now () |]);
      put (store tx "projects") t.record (Jv.of_jstr t.id);
      Js.Tbl.reset t.unsaved;
      t.meta_unsaved <- false;
      Fut.map (function
          | Ok () -> Ok ()
          | Error err -> Console.warn [ v "project: cannot save:"; Jv.of_error err ]; Ok ())
        (done_ tx)

let schedule_save t =
  G.stop_timer t.save_timer;
  t.save_timer <- G.set_timeout ~ms:save_delay (fun () -> ignore (flush t))

let save t path data =
  if not (Jv.is_null t.db) then begin
    Js.Tbl.replace t.unsaved path data;
    schedule_save t
  end

let save_meta t =
  if not (Jv.is_null t.db) then begin
    t.meta_unsaved <- true;
    schedule_save t
  end

let set_meta t values =
  ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| t.meta; values |]);
  save_meta t

let set_main ?(silent = false) t path =
  Jv.set t.meta "main" path;
  save_meta t;
  if not silent then notify t (Jv.obj [| "main", path |])

let main_re = Js.re {|\\documentclass|\\begin\s*\{document\}|}
let main_tex_re = Js.re {|(^|\/)main\.tex$|}

(* The .tex file with \documentclass, preferring main.tex *)
let guess_main t =
  let candidates = List.filter (fun p -> Js.test main_re (decode_text (Option.get (file t p)))) (tex_files t) in
  match List.find_opt (Js.test main_tex_re) candidates with
  | Some p -> Jv.of_jstr p
  | None ->
    match candidates, tex_files t with
    | p :: _, _ | [], p :: _ -> Jv.of_jstr p
    | [], [] -> Jv.null

let put_file ?(silent = false) t path (data : Tarray.uint8) =
  set_file t path data;
  save t path (Some data);
  if not (Js.truthy (main t)) && Jstr.equal (extension path) (v "tex") then set_main t (Jv.of_jstr path);
  if not silent then notify t (Jv.obj [| "put", paths_js [ path ] |])

(* Several files at once (uploads) *)
let put_all t entries =
  List.iter (fun (path, data) -> put_file ~silent:true t path data) entries;
  notify t (Jv.obj [| "put", paths_js (List.map fst entries) |])

let is_meta t k path = Jv.strict_equal (Jv.get t.meta k) (Jv.of_jstr path)

let remove t path =
  if delete_file t path then begin
    save t path None;
    if is_meta t "main" path then set_main ~silent:true t (guess_main t);
    if is_meta t "open" path then set_meta t (Jv.obj [| "open", Jv.null |]);
    notify t (Jv.obj [| "remove", paths_js [ path ] |])
  end

let rename t from to_ =
  match file t from with
  | Some data when not (Jstr.equal from to_) ->
    ignore (delete_file t from);
    set_file t to_ data;
    save t from None;
    save t to_ (Some data);
    if is_meta t "main" from then Jv.set t.meta "main" (Jv.of_jstr to_);
    if is_meta t "open" from then Jv.set t.meta "open" (Jv.of_jstr to_);
    save_meta t;
    notify t (Jv.obj [| "put", paths_js [ to_ ]; "remove", paths_js [ from ] |])
  | _ -> ()

(* Several renames at once (a folder moved): (from, to) pairs *)
let rename_all t pairs =
  let pairs = List.filter (fun (from, to_) -> not (Jstr.equal from to_) && has t (Jv.of_jstr from)) pairs in
  if pairs <> [] then begin
    let moved = List.map (fun (from, to_) -> from, to_, Option.get (file t from)) pairs in
    List.iter (fun (from, _, _) -> ignore (delete_file t from); save t from None) moved;
    List.iter (fun (from, to_, data) ->
        set_file t to_ data;
        save t to_ (Some data);
        if is_meta t "main" from then Jv.set t.meta "main" (Jv.of_jstr to_);
        if is_meta t "open" from then Jv.set t.meta "open" (Jv.of_jstr to_))
      moved;
    save_meta t;
    let targets = List.fold_left (fun acc (_, to_, _) -> if List.exists (Jstr.equal to_) acc then acc else acc @ [ to_ ]) [] moved in
    notify t (Jv.obj [| "put", paths_js targets;
                        "remove", paths_js (List.filter_map (fun (from, _, _) ->
                            if List.exists (Jstr.equal from) targets then None else Some from) moved) |])
  end

(* Several files deleted at once (a folder) *)
let remove_all t paths =
  let paths = List.filter (delete_file t) paths in
  if paths <> [] then begin
    List.iter (fun path -> save t path None) paths;
    if List.exists (is_meta t "main") paths then set_main ~silent:true t (guess_main t);
    if List.exists (is_meta t "open") paths then set_meta t (Jv.obj [| "open", Jv.null |]);
    notify t (Jv.obj [| "remove", paths_js paths |])
  end

(* Empty folders, made in the files pane: kept with the project until a
   file goes in (the files alone say which folders exist) *)
let folders t = let f = Jv.get t.meta "folders" in if Jv.is_none f then Jv.of_array Fun.id [||] else f

let set_folders t folders =
  let unique = Jv.call (Jv.get Jv.global "Array") "from" [| Jv.new' (Jv.get Jv.global "Set") [| folders |] |] in
  set_meta t (Jv.obj [| "folders", Jv.call unique "sort" [||] |])

let clear t : unit Fut.or_error =
  let paths = keys t in
  ignore (Jv.call t.files "clear" [||]);
  Js.Tbl.reset t.unsaved;
  t.meta <- Jv.obj [| "main", Jv.null; "open", Jv.null |];
  let finish () = notify t (Jv.obj [| "remove", paths_js paths |]); ok () in
  if Jv.is_null t.db then finish ()
  else
    let* tx = transaction_or_none ~mode:"readwrite" [ "files"; "meta" ] in
    match tx with
    | None -> finish ()
    | Some tx ->
      delete (store tx "files") (project_keys t.id);
      delete (store tx "meta") (Jv.of_jstr t.id);
      Fut.bind (done_ tx) (fun _ -> guard finish)

(* Forget pending changes and save nothing more (the project is deleted) *)
let discard t =
  G.stop_timer t.save_timer;
  Js.Tbl.reset t.unsaved;
  t.meta_unsaved <- false;
  t.db <- Jv.null

let set_name t name =
  t.name <- name;
  t.record <- merge t.record (Jv.obj [| "name", Jv.of_jstr name |]);
  update t.id (Jv.obj [| "name", Jv.of_jstr name |])

(* Shared as { room, key }, or no more (null) *)
let set_share t share =
  t.share <- share;
  let value = if Jv.is_none share then Jv.undefined else share in
  t.record <- merge t.record (Jv.obj [| "share", value |]);
  update t.id (Jv.obj [| "share", value |])

let set_bundle t bundle =
  t.bundle <- bundle;
  t.record <- merge t.record (Jv.obj [| "bundle", Jv.of_jstr bundle |]);
  update t.id (Jv.obj [| "bundle", Jv.of_jstr bundle |])

let set_engine t engine =
  t.engine <- engine;
  t.record <- merge t.record (Jv.obj [| "engine", engine |]);
  update t.id (Jv.obj [| "engine", engine |])

let loaded t =
  (* Save pending changes when the page is hidden (or closed) *)
  let document = Jv.get Jv.global "document" in
  ignore (Jv.call document "addEventListener" [| Jv.of_string "visibilitychange"; callback (fun _ ->
      if Jv.strict_equal (Jv.get document "visibilityState") (Jv.of_string "hidden") then ignore (flush t)) |]);
  t

(* The project with this id, else the one used last, else a new one *)
let open_ id : t Fut.or_error =
  Fut.bind (open_db ()) (fun db ->
      guard (fun () ->
          match db with
          | None ->
            ok (loaded (make Jv.null (Jv.obj [| "id", Jv.of_string "local"; "name", Jv.of_string "Project";
                                                "bundle", Config.get "DEFAULT_BUNDLE" |])))
          | Some _ ->
            let get_in name key =
              let* tx = transaction [ name ] in
              get (store (Option.value tx ~default:Jv.null) name) key in
            let* record = if Js.truthy id then get_in "projects" id else ok id in
            let* record =
              if Js.truthy record then ok record
              else
                let* current = get_in "state" (Jv.of_string "current") in
                if Js.truthy current then get_in "projects" current else ok current in
            let* record =
              if Js.truthy record then ok record
              else
                let* all = list () in
                let sorted = Jv.call all "sort" [| Jv.callback ~arity:2 (fun a b ->
                    Jv.of_float (Jv.to_float (Jv.get b "modified") -. Jv.to_float (Jv.get a "modified"))) |] in
                ok (Jv.Jarray.get sorted 0) in
            let* record =
              if Js.truthy record then ok record
              else let* id = create (Jv.of_string "My project") [] in get_in "projects" (Jv.of_jstr id) in
            Fut.bind (open_db ()) (fun db ->
                guard (fun () ->
                    let project = make (Option.value db ~default:Jv.null) record in
                    let* tx = transaction ~mode:"readwrite" [ "files"; "meta"; "state" ] in
                    let tx = Option.value tx ~default:Jv.null in
                    let files = store tx "files" and meta = store tx "meta" in
                    let keys = request (Jv.call files "getAllKeys" [| project_keys project.id |]) in
                    let values = request (Jv.call files "getAll" [| project_keys project.id |]) in
                    let saved = get meta (Jv.get record "id") in
                    let* keys = keys in
                    let* values = values in
                    let* saved = saved in
                    put (store tx "state") (Jv.get record "id") (Jv.of_string "current");
                    List.iteri (fun i key ->
                        ignore (Jv.call project.files "set" [| Jv.Jarray.get key 1; Jv.Jarray.get values i |]))
                      (Jv.to_list Fun.id keys);
                    if Js.truthy saved then ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| project.meta; saved |]);
                    (* Created with files: the main file is guessed *)
                    if Jv.to_int (Jv.get project.files "size") <> 0 && not (has project (main project)) then
                      set_main ~silent:true project (guess_main project);
                    ok (loaded project)))))

(* The class of project.js *)

let promise ok f = Fut.to_promise ~ok (guard f)
let undefined () = Jv.undefined
let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k
let pairs v f = List.map (fun p -> f (Jv.Jarray.get p 0) (Jv.Jarray.get p 1)) (Jv.to_list Fun.id v)
let bytes_of data = if Jv.typeof data = v "string" then Jv.call (Lazy.force encoder) "encode" [| data |] else data

let rec to_js t =
  if Jv.is_undefined t.js then begin
    let silent o = Js.truthy (opt o "silent") in
    let o = Jv.obj [|
        "_ml", Jv.repr t;
        "discard", Jv.callback ~arity:1 (fun _ -> discard t; Jv.undefined);
        "setName", Jv.callback ~arity:1 (fun name -> promise undefined (fun () -> set_name t (str name)));
        "setShare", Jv.callback ~arity:1 (fun share -> promise undefined (fun () -> set_share t share));
        "setBundle", Jv.callback ~arity:1 (fun bundle -> promise undefined (fun () -> set_bundle t (str bundle)));
        "setEngine", Jv.callback ~arity:1 (fun engine -> promise undefined (fun () -> set_engine t engine));
        "onChange", Jv.callback ~arity:1 (fun f -> on_change t (fun change -> ignore (Jv.apply f [| change |])); Jv.undefined);
        "notify", Jv.callback ~arity:1 (fun change -> notify t change; Jv.undefined);
        "paths", Jv.callback ~arity:1 (fun _ -> paths_js (paths t));
        "texFiles", Jv.callback ~arity:1 (fun _ -> paths_js (tex_files t));
        "put", Jv.callback ~arity:3 (fun path data o ->
            put_file ~silent:(silent o) t (str path) (Tarray.of_jv (bytes_of data)); Jv.undefined);
        "putAll", Jv.callback ~arity:1 (fun entries ->
            put_all t (pairs entries (fun p d -> str p, Tarray.of_jv (bytes_of d))); Jv.undefined);
        "remove", Jv.callback ~arity:1 (fun path -> remove t (str path); Jv.undefined);
        "rename", Jv.callback ~arity:2 (fun from to_ -> rename t (str from) (str to_); Jv.undefined);
        "renameAll", Jv.callback ~arity:1 (fun p -> rename_all t (pairs p (fun a b -> str a, str b)); Jv.undefined);
        "removeAll", Jv.callback ~arity:1 (fun p -> remove_all t (Jv.to_list str p); Jv.undefined);
        "folders", Jv.callback ~arity:1 (fun _ -> folders t);
        "setFolders", Jv.callback ~arity:1 (fun f -> set_folders t f; Jv.undefined);
        "guessMain", Jv.callback ~arity:1 (fun _ -> guess_main t);
        "setMain", Jv.callback ~arity:2 (fun path o -> set_main ~silent:(silent o) t path; Jv.undefined);
        "setMeta", Jv.callback ~arity:1 (fun values -> set_meta t values; Jv.undefined);
        "clear", Jv.callback ~arity:1 (fun _ -> promise undefined (fun () -> clear t));
        "save", Jv.callback ~arity:2 (fun path data ->
            save t (str path) (if Js.truthy data then Some (Tarray.of_jv data) else None); Jv.undefined);
        "saveMeta", Jv.callback ~arity:1 (fun _ -> save_meta t; Jv.undefined);
        "flush", Jv.callback ~arity:1 (fun retry ->
            let retry = Jv.is_undefined retry || Js.truthy retry in
            promise undefined (fun () -> flush ~retry t));
      |] in
    Js.getter o "id" (fun () -> Jv.of_jstr t.id);
    Js.getter o "name" (fun () -> Jv.of_jstr t.name);
    Js.getter o "share" (fun () -> t.share);
    Js.getter o "bundle" (fun () -> Jv.of_jstr t.bundle);
    Js.getter o "engine" (fun () -> t.engine);
    Js.getter o "record" (fun () -> t.record);
    Js.getter o "files" (fun () -> t.files);
    Js.getter o "meta" (fun () -> t.meta);
    Js.getter o "main" (fun () -> main t);
    t.js <- o
  end;
  t.js

and of_js o : t = Obj.magic (Jv.get o "_ml")

let exports =
  let p f = promise Fun.id f in
  let project = Jv.callback ~arity:2 (fun db record -> to_js (make (if Jv.is_none db then Jv.null else db) record)) in
  let statics = [
    "list", Jv.callback ~arity:1 (fun _ -> p list);
    "create", Jv.callback ~arity:3 (fun name entries o ->
        let given k = let x = opt o k in if Jv.is_undefined x then None else Some x in
        let entries = if Jv.is_undefined entries then [] else pairs entries (fun path data -> str path, data) in
        promise Jv.of_jstr (fun () ->
            create ?share:(given "share") ?bundle:(given "bundle") ?engine:(given "engine") name entries));
    "copy", Jv.callback ~arity:2 (fun id name -> p (fun () -> copy (str id) name));
    "setName", Jv.callback ~arity:2 (fun id name -> promise undefined (fun () -> set_name_of (str id) name));
    "update", Jv.callback ~arity:2 (fun id values -> promise undefined (fun () -> update (str id) values));
    "delete", Jv.callback ~arity:1 (fun id -> promise undefined (fun () -> delete_project (str id)));
    "folder", Jv.callback ~arity:1 (fun id -> p (fun () -> folder (str id)));
    "setFolder", Jv.callback ~arity:2 (fun id value -> promise undefined (fun () -> set_folder (str id) value));
    "state", Jv.callback ~arity:1 (fun key -> p (fun () -> state (Jv.to_string key)));
    "setState", Jv.callback ~arity:2 (fun key value -> promise undefined (fun () -> set_state (Jv.to_string key) value));
    "bring", Jv.callback ~arity:1 (fun o ->
        promise Jv.of_bool (fun () ->
            bring ~record:(Jv.get o "record") ~meta:(Jv.get o "meta")
              ~files:(pairs (Jv.get o "files") (fun a b -> a, b)) ~state:(pairs (Jv.get o "state") (fun a b -> a, b))));
    "bringState", Jv.callback ~arity:1 (fun entries ->
        promise undefined (fun () -> bring_state (pairs entries (fun a b -> a, b))));
    "outputs", Jv.callback ~arity:1 (fun id -> p (fun () -> outputs (str id)));
    "setOutputs", Jv.callback ~arity:2 (fun id value -> promise undefined (fun () -> set_outputs (str id) value));
    "open", Jv.callback ~arity:1 (fun id ->
        promise to_js (fun () -> open_ (if Jv.is_undefined id then Jv.null else id)));
    "loaded", Jv.callback ~arity:1 (fun o -> to_js (loaded (of_js o)));
  ] in
  List.iter (fun (k, f) -> Jv.set project k f) statics;
  Jv.obj [|
    "Project", project;
    "isText", Jv.callback ~arity:2 (fun path data -> Jv.of_bool (is_text (str path) data));
    "decodeText", Jv.callback ~arity:1 (fun data -> Jv.of_jstr (decode_text (Tarray.of_jv data)));
    "normalizePath", Jv.callback ~arity:1 (fun path ->
        Js.nullable Jv.of_jstr (normalize_path (str path)));
    "extension", Jv.callback ~arity:1 (fun path -> Jv.of_jstr (extension (str path)));
    "onReplaced", Jv.callback ~arity:1 (fun f -> on_replaced (fun () -> ignore (Jv.apply f [||])); Jv.undefined);
    "onBlocked", Jv.callback ~arity:1 (fun f -> on_blocked (fun () -> ignore (Jv.apply f [||])); Jv.undefined);
    "FIRST_BUNDLE", Jv.of_jstr first_bundle;
    "bundleName", Jv.callback ~arity:1 (fun name -> Jv.of_jstr (bundle_name name));
    "engineName", Jv.callback ~arity:1 engine_name;
  |]
