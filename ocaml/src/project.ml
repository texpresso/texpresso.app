(* Listeners registered with on_change t f are called as f { put, remove,
   main_changed } with the paths that changed. The files of a project are a
   Map of JavaScript, which the page reads (see project_js.ml).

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

module V = Idb.Value

let extension = Path.extension

(* Text files are edited, others are only previewed *)
let is_text path (data : Tarray.uint8 option) =
  List.exists (String.equal (Jstr.to_string (extension path))) text_extensions
  || (match data with
      | Some data ->
        Tarray.length data <= 1 lsl 20
        && not (Uint8.includes data 0)
        && Option.is_some (Js.decode_fatal data)
      | None -> false)

let decode_text (data : Tarray.uint8) =
  match Js.decode_fatal data with
  | Some s -> s
  | None -> Text_decoder.latin1 data


let guard = Fut_result.guard
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

(* A future set once: the first of its callbacks *)
let once () =
  let fut, set = Fut.create () in
  let settled = ref false in
  fut, fun x -> if not !settled then begin settled := true; set x end

let new_id () =
  match Js_crypto.random_uuid () with
  | Some id -> id
  | None ->
    Jstr.append (Jstr.slice ~start:2 (Js_number.to_string ~radix:36 (Js_number.random ()))) (Js_number.to_string ~radix:36 (Js_date.now ()))

let now () = V.of_float (Js_date.now ())

let str = V.of_jstr
(* The keys of the files of a project: [id, path] for any path *)
let project_keys id = Idb.bound (V.of_list [ str id ]) (V.of_list [ str id; V.of_list [] ])

let store = Idb.store
let file_key id path = V.of_list [ str id; str path ]
(* The values of a list, by index (undefined out of it) *)
let at values i = if i < Array.length values then values.(i) else V.undefined

let upgrade db tx old_version =
  if old_version < 1 then begin
    ignore (Idb.create_store db "files");
    ignore (Idb.create_store db "meta")
  end;
  if old_version < 2 then begin
    (* Version 1 had a single project: its files become those of the first
       project *)
    let projects = Idb.create_store db "projects" in
    ignore (Idb.create_store db "state");
    let files = store tx "files" and meta = store tx "meta" in
    let id = new_id () and now = now () in
    Idb.on_success (Idb.get_all_keys files) (fun keys ->
        Idb.on_success (Idb.get_all files) (fun values ->
            let values = Array.of_list values in
            List.iteri (fun i key ->
                Idb.put files (at values i) (V.of_list [ str id; key ]);
                Idb.delete files key)
              keys;
            Idb.on_success (Idb.get meta (str (v "project"))) (fun saved ->
                Idb.delete meta (str (v "project"));
                if not (List.is_empty keys) || V.truthy saved then begin
                  if V.truthy saved then Idb.put meta saved (str id);
                  Idb.put projects (V.obj [| "id", str id; "name", str (v "My project");
                                             "created", now; "modified", now |]) (str id)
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
let db_promise : Idb.db option Fut.t option ref = ref None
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
    List.iter (fun listener -> match Js_error.catch listener with Ok () -> () | Error e -> Console.error [ e ]) listeners
  end

let is_error name err = Option.equal Js.Str.equal (Js_error.name err) (Some (Jstr.v name))

let open_db () =
  if !replaced then Fut.return None
  else match !db_promise with
    | Some p -> p
    | None ->
      let promise, set = once () in
      db_promise := Some promise;
      if not (Idb.available ()) then set None
      else begin
        let failed err =
          if is_error "VersionError" err then begin
            Console.warn [ v "project: the database is of a newer version of the app" ];
            replace ()
          end else Console.warn [ v "project: cannot open IndexedDB, files will not be saved:"; err ];
          set None in
        match Idb.open_ db_name db_version with
        | Error e -> failed e
        | Ok req ->
          Idb.on_upgrade_needed req upgrade;
          Idb.on_blocked req (fun () -> Option.iter (fun f -> f ()) !blocked_listener);
          Fut.await (Idb.await req) (function
              | Error e -> failed e
              | Ok db ->
                Idb.on_close db (fun () ->
                    match !db_promise with Some p when p == promise -> db_promise := None | _ -> ());
                Idb.on_version_change db (fun () ->
                    replace ();
                    Idb.close db);
                set (Some db))
      end;
      promise

let closing = is_error "InvalidStateError"

(* A transaction of the database, on a new connection if it was closed *)
let transaction ?(mode = "readonly") names : Idb.transaction option Fut.or_error =
  let rec go retried =
    Fut.bind (open_db ()) (function
        | None -> ok None
        | Some db ->
          match Idb.transaction db names ~mode with
          | Ok tx -> ok (Some tx)
          | Error err ->
            if not (closing err) || retried then Fut.return (Error err)
            else begin
              if not !replaced then db_promise := None;
              go true
            end) in
  go false

(* transaction(...).catch(() => null) *)
let transaction_or_none ?mode names = Fut.map (function Ok tx -> Ok tx | Error _ -> Ok None) (transaction ?mode names)

(* (the database closed as it was used) *)
let closed () = Fut.return (Error (Js_error.v (Jstr.v "project: the database is closed")))

(* The bundle of the projects made before bundles had names *)
let first_bundle = v "tt2026"
(* The name of a bundle recorded under a former name *)
let bundle_name = function
  | Some name when Js.Str.equal name (v "tl2026") -> v "tt2026"
  | None -> first_bundle
  | Some name -> name
(* The engine of a project: XeLaTeX for those made before there was a
   choice, and for an engine this version of the app does not know *)
let engine_name = function
  | Some name when Option.is_some (Config.engine_title name) -> name
  | _ -> Config.default_engine ()
(* (a value that is not null or undefined, as text) *)
let jstr_opt x = if V.is_none x then None else Some (V.to_jstr x)

(* The meta of a project: its fields typed, in the order they came (as
   Object.assign keeps them), with the fields this version does not know
   (or of another type) kept as they are *)
type zoom = Zoom_name of Jstr.t | Zoom_scale of float
type view = { top : int; head : int }
type meta = {
  mutable main : Jstr.t option;
  mutable open_ : Jstr.t option;
  mutable folders : Jstr.t list option;
  mutable zoom : zoom option;
  mutable slides : bool option;
  mutable views : (Jstr.t * view) list option;
  mutable hidden : (Jstr.t * bool) list option;
  mutable hide_aux : bool option;
  mutable other : (Jstr.t * Idb.value) list;
  mutable keys : Jstr.t list;
}
type meta_field =
  | Open of Jstr.t option
  | Folders of Jstr.t list
  | Zoom of zoom
  | Slides of bool
  | Views of (Jstr.t * view) list
  | Hidden of (Jstr.t * bool) list
  | Hide_aux of bool

let initial_meta () =
  { main = None; open_ = None; folders = None; zoom = None; slides = None; views = None; hidden = None;
    hide_aux = None; other = []; keys = [ v "main"; v "open" ] }

let add_key m k = if not (List.exists (Js.Str.equal k) m.keys) then m.keys <- m.keys @ [ k ]
let drop_other m k = m.other <- List.filter (fun (k', _) -> not (Js.Str.equal k k')) m.other

let field_name = function
  | Open _ -> "open" | Folders _ -> "folders" | Zoom _ -> "zoom" | Slides _ -> "slides" | Views _ -> "views"
  | Hidden _ -> "hidden" | Hide_aux _ -> "hideAux"

let set_field m f =
  let k = v (field_name f) in
  add_key m k;
  drop_other m k;
  match f with
  | Open p -> m.open_ <- p
  | Folders l -> m.folders <- Some l
  | Zoom z -> m.zoom <- Some z
  | Slides b -> m.slides <- Some b
  | Views l -> m.views <- Some l
  | Hidden l -> m.hidden <- Some l
  | Hide_aux b -> m.hide_aux <- Some b

(* A field of a meta kept (o[k] = x), decoded *)
let decode_view x =
  match V.number (V.get x "top"), V.number (V.get x "head") with
  | Some top, Some head when Float.is_integer top && Float.is_integer head ->
    Some { top = Float.to_int top; head = Float.to_int head }
  | _ -> None
let all f l = List.fold_right (fun x acc -> match acc, f x with Some acc, Some y -> Some (y :: acc) | _ -> None) l (Some [])
let decode_field k x : meta_field option =
  match Jstr.to_string k with
  | "open" -> Some (Open (jstr_opt x))
  | "folders" when V.is_array x ->
    Option.map (fun l -> Folders l) (all V.string (V.to_list x))
  | "zoom" ->
    (match V.string x, V.number x with
     | Some s, _ -> Some (Zoom (Zoom_name s))
     | None, Some n -> Some (Zoom (Zoom_scale n))
     | None, None -> None)
  | "slides" -> Option.map (fun b -> Slides b) (V.bool x)
  | "views" when V.truthy x && not (V.is_array x) ->
    Option.map (fun l -> Views l)
      (all (fun (p, x) -> if V.truthy x then Option.map (fun w -> p, w) (decode_view x) else None) (V.entries x))
  | "hidden" when V.truthy x && not (V.is_array x) ->
    Option.map (fun l -> Hidden l) (all (fun (p, x) -> Option.map (fun b -> p, b) (V.bool x)) (V.entries x))
  | "hideAux" -> Option.map (fun b -> Hide_aux b) (V.bool x)
  | _ -> None
let assign_value m k x =
  match Jstr.to_string k with
  | "main" -> m.main <- jstr_opt x
  | _ ->
    match decode_field k x with
    | Some f -> set_field m f
    | None ->
      add_key m k;
      if List.exists (fun (k', _) -> Js.Str.equal k k') m.other
      then m.other <- List.map (fun (k', y) -> if Js.Str.equal k k' then k', x else k', y) m.other
      else m.other <- m.other @ [ k, x ]

let nullable_str = function Some s -> str s | None -> V.null
let encode_meta m =
  V.obj' (List.map (fun k ->
      k, match Jstr.to_string k, m with
      | "main", { main; _ } -> nullable_str main
      | "open", { open_; _ } -> nullable_str open_
      | "folders", { folders = Some l; _ } -> V.of_list (List.map str l)
      | "zoom", { zoom = Some (Zoom_name s); _ } -> str s
      | "zoom", { zoom = Some (Zoom_scale x); _ } -> V.of_float x
      | "slides", { slides = Some b; _ } -> V.of_bool b
      | "views", { views = Some l; _ } ->
        V.obj' (List.map (fun (p, w) -> p, V.obj [| "top", V.of_float (float w.top); "head", V.of_float (float w.head) |]) l)
      | "hidden", { hidden = Some l; _ } -> V.obj' (List.map (fun (p, b) -> p, V.of_bool b) l)
      | "hideAux", { hide_aux = Some b; _ } -> V.of_bool b
      | _ -> match List.find_opt (fun (k', _) -> Js.Str.equal k k') m.other with Some (_, x) -> x | None -> V.undefined)
      m.keys)

let done_ = Idb.complete

(* What changed in a project: the paths put (new or changed), those
   removed, whether the main file changed *)
type change = { put : Jstr.t list; remove : Jstr.t list; main_changed : bool }
let change ?(put = []) ?(remove = []) ?(main_changed = false) () = { put; remove; main_changed }

type t = {
  mutable db : Idb.db option; (* None: nothing is saved *)
  id : Jstr.t;
  mutable name : Jstr.t;
  mutable share : Idb.value option;
  mutable bundle : Jstr.t;
  mutable engine : Jstr.t;
  mutable record : Idb.value;
  files : Tarray.uint8 Js_map.t; (* path → bytes, in the order they came *)
  mutable meta : meta;
  listeners : (change -> unit) Dynarray.t;
  unsaved : Tarray.uint8 option Js.Tbl.t; (* path → data | None (deleted) *)
  mutable meta_unsaved : bool;
  mutable save_timer : int;
}

let make db record =
  { db; id = V.to_jstr (V.get record "id"); name = V.to_jstr (V.get record "name");
    share = (let s = V.get record "share" in if V.is_none s then None else Some s);
    bundle = bundle_name (jstr_opt (V.get record "bundle")); engine = engine_name (jstr_opt (V.get record "engine"));
    record; files = Js_map.create ();
    meta = initial_meta ();
    listeners = Dynarray.create (); unsaved = Js.Tbl.create 16; meta_unsaved = false; save_timer = 0 }

(* The files *)
let file t path : Tarray.uint8 option = Js_map.find_opt t.files path
let has t path = Js_map.mem t.files path
let size t = Js_map.length t.files
let set_file t path (data : Tarray.uint8) = Js_map.replace t.files path data
let delete_file t path = Js_map.remove t.files path
(* The paths, in the order they came *)
let keys t = Js_map.keys t.files
(* The files, in the order they came *)
let entries t = Js_map.bindings t.files

let list () : Idb.value list Fut.or_error =
  let* tx = transaction [ "projects" ] in
  match tx with
  | Some tx -> Idb.await (Idb.get_all (store tx "projects"))
  | None -> ok []

module Listed = struct
  type t = { id : Jstr.t; name : Jstr.t; engine : Jstr.t option; modified : float; share : Idb.value }
end

let listed () =
  let* list = list () in
  let text x = if V.is_none x then Jstr.empty else V.text x in
  let of_record p : Listed.t =
    { id = text (V.get p "id"); name = text (V.get p "name"); engine = V.string (V.get p "engine");
      modified = V.to_float (V.get p "modified"); share = V.get p "share" } in
  (* (NaN: as old as any) *)
  let newer (a : Listed.t) (b : Listed.t) =
    let d = b.modified -. a.modified in if Float.is_nan d || d = 0. then 0 else if d < 0. then -1 else 1 in
  ok (List.stable_sort newer (List.map of_record list))

(* A new project, with files given as (path, bytes): its id *)
let create_raw ?(share = V.null) ?bundle ?engine name entries : Jstr.t Fut.or_error =
  (* (undefined: the default) *)
  let bundle = match bundle with Some b when not (V.is_undefined b) -> b | _ -> str (Config.default_bundle ()) in
  let engine = match engine with Some e when not (V.is_undefined e) -> e | _ -> str (Config.default_engine ()) in
  let share = if V.is_undefined share then V.null else share in
  let id = new_id () and now = now () in
  let* tx = transaction ~mode:"readwrite" [ "projects"; "files" ] in
  match tx with
  | None -> ok id
  | Some tx ->
    Idb.put (store tx "projects")
      (V.obj (Array.append [| "id", str id; "name", name; "created", now; "modified", now;
                              "bundle", bundle; "engine", engine |]
                (if V.truthy share then [| "share", share |] else [||])))
      (str id);
    List.iter (fun (path, data) -> Idb.put (store tx "files") data (file_key id path)) entries;
    let* () = done_ tx in
    ok id

let create ?share ?bundle ?engine name entries =
  create_raw ?share ?bundle:(Option.map str bundle) ?engine:(Option.map str engine) (str name) entries

(* The values of the state store *)
let state_key key = str (v key)
let state key : Idb.value option Fut.or_error =
  let* tx = transaction_or_none [ "state" ] in
  match tx with
  | None -> ok None
  | Some tx ->
    let* value = Idb.await (Idb.get (store tx "state") (state_key key)) in
    ok (if V.is_none value then None else Some value)
let set_state key value : unit Fut.or_error =
  let* tx = transaction_or_none ~mode:"readwrite" [ "state" ] in
  match tx with
  | None -> ok ()
  | Some tx ->
    (match value with
     | Some value when V.truthy value -> Idb.put (store tx "state") value (state_key key)
     | _ -> Idb.delete (store tx "state") (state_key key));
    done_ tx

(* What the project is synced with (sync.ml), in the state store: a
   folder on disk { handle, base, prefer } (folder.ml), or a folder of
   Dropbox { kind: 'dropbox', path, base, prefer } (dropbox.ml); or none *)
let folder id = state ("folder:" ^ Jstr.to_string id)
let set_folder id value = set_state ("folder:" ^ Jstr.to_string id) value

(* Files written by TeX kept across sessions (the page's outputs pane), in
   the state store: { keep: { path: bool }, files: { path: bytes } } *)
let outputs id = state ("outputs:" ^ Jstr.to_string id)
let set_outputs id value = set_state ("outputs:" ^ Jstr.to_string id) value

(* The files written by TeX kept for the next visit: { keep, files, over } *)
type kept = { keep : bool Js_map.t; files : Tarray.uint8 Js_map.t; over : Tarray.uint8 Js_map.t }
let map_of f x =
  let m = Js_map.create () in
  if V.truthy x then List.iter (fun (k, x) -> Js_map.replace m k (f x)) (V.entries x);
  m
let kept id =
  Fut.map (Result.map (fun x ->
      let field k = match x with Some x when V.truthy x -> V.get x k | _ -> V.undefined in
      { keep = map_of V.truthy (field "keep"); files = map_of V.to_bytes (field "files");
        over = map_of V.to_bytes (field "over") }))
    (outputs id)
let encode_kept k =
  let obj f m = V.obj' (List.map (fun (p, x) -> p, f x) (Js_map.bindings m)) in
  V.obj [| "keep", obj V.of_bool k.keep; "files", obj V.of_bytes k.files; "over", obj V.of_bytes k.over |]
let set_kept id k = set_outputs id (Some (encode_kept k))

let update id values : unit Fut.or_error =
  let* tx = transaction ~mode:"readwrite" [ "projects" ] in
  match tx with
  | None -> ok ()
  | Some tx ->
    let s = store tx "projects" in
    let* record = Idb.await (Idb.get s (str id)) in
    if V.truthy record then Idb.put s (V.merge record values) (str id);
    done_ tx

let set_name_of id name = update id (V.obj [| "name", str name |])

(* A copy of the project id named name (its files and settings, not its
   sharing nor its syncs): the id of the copy *)
let copy id name : Jstr.t option Fut.or_error =
  let* tx = transaction [ "projects"; "files"; "meta" ] in
  match tx with
  | None -> ok None
  | Some tx ->
    let files = store tx "files" in
    let record = Idb.await (Idb.get (store tx "projects") (str id)) in
    let keys = Idb.await (Idb.get_all_keys ~range:(project_keys id) files) in
    let values = Idb.await (Idb.get_all ~range:(project_keys id) files) in
    let meta = Idb.await (Idb.get (store tx "meta") (str id)) in
    let* record = record in
    let* keys = keys in
    let* values = values in
    let* meta = meta in
    if not (V.truthy record) then ok None
    else begin
      let values = Array.of_list values in
      let entries = List.mapi (fun i key -> V.to_jstr (V.index key 1), at values i) keys in
      let* copy = create_raw ~bundle:(V.get record "bundle") ~engine:(V.get record "engine") (str name) entries in
      let* () =
        if not (V.truthy meta) then ok ()
        else
          let* out = transaction ~mode:"readwrite" [ "meta" ] in
          match out with
          | None -> closed ()
          | Some out ->
            Idb.put (store out "meta") meta (str copy);
            done_ out in
      ok (Some copy)
    end

let delete_project id : unit Fut.or_error =
  let* tx = transaction ~mode:"readwrite" [ "projects"; "files"; "meta" ] in
  match tx with
  | None -> ok ()
  | Some tx ->
    Idb.delete (store tx "projects") (str id);
    Idb.delete_range (store tx "files") (project_keys id);
    Idb.delete (store tx "meta") (str id);
    let* () = done_ tx in
    let* () = set_folder id None in
    let* () = set_outputs id None in
    set_state ("github:" ^ Jstr.to_string id) None

(* A project brought from the app at its former address (import.html): its
   record, meta and files ((path, bytes)), and its entries of the state
   store ((key, value), as 'folder:' + id). Not when a project of this id is
   here already (brought before): false *)
let bring ~record ~meta ~files ~state : bool Fut.or_error =
  let* tx = transaction ~mode:"readwrite" [ "projects"; "files"; "meta"; "state" ] in
  match tx with
  | None -> Fut.return (Error (Js_error.v (Jstr.v "this browser does not let the app keep files")))
  | Some tx ->
    let projects = store tx "projects" in
    let id = V.get record "id" in
    let* key = Idb.await (Idb.get_key projects id) in
    if not (V.is_undefined key) then ok false
    else begin
      Idb.put projects record id;
      if V.truthy meta then Idb.put (store tx "meta") meta id;
      List.iter (fun (path, data) -> Idb.put (store tx "files") data (V.of_list [ id; path ])) files;
      List.iter (fun (key, value) -> Idb.put (store tx "state") value key) state;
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
        let* there = Idb.await (Idb.get_key s key) in
        if V.is_undefined there then Idb.put s value key;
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

(* A sorted list of the paths *)
let paths t = List.stable_sort Js_string.locale_compare (keys t)

let tex_files t = List.filter (fun p -> Js.Str.equal (extension p) (v "tex")) (paths t)

(* A field of the meta naming a file (main, open) *)
let meta_path t k = match k with "main" -> t.meta.main | "open" -> t.meta.open_ | _ -> None
let main t = t.meta.main

(* Persistence: changes are written in batches *)

(* Resolves once written. The transaction starts at once when it can: flush
   runs as the page is hidden, maybe closed *)
let rec flush ?(retry = true) t : unit Fut.or_error =
  G.stop_timer t.save_timer;
  t.save_timer <- 0;
  match t.db with
  | None -> ok ()
  | Some _ when Js.Tbl.length t.unsaved = 0 && not t.meta_unsaved -> ok ()
  | Some db ->
    match Idb.transaction db [ "files"; "meta"; "projects" ] ~mode:"readwrite" with
    | Error err ->
      (* The browser closed the connection: on a new one, the changes still
         pending *)
      if not (closing err) || not retry then begin
        Console.warn [ v "project: cannot save:"; err ];
        ok ()
      end else begin
        if not !replaced then db_promise := None;
        Fut.bind (open_db ()) (fun db ->
            match db with
            | Some db when Option.is_some t.db -> t.db <- Some db; guard (fun () -> flush ~retry:false t)
            | _ -> ok ())
      end
    | Ok tx ->
      let files = store tx "files" in
      Js.Tbl.iter (fun path data ->
          match data with
          | Some data -> Idb.put files (V.of_bytes data) (file_key t.id path)
          | None -> Idb.delete files (file_key t.id path))
        t.unsaved;
      if t.meta_unsaved then Idb.put (store tx "meta") (encode_meta t.meta) (str t.id);
      t.record <- V.merge t.record (V.obj [| "name", str t.name; "modified", now () |]);
      Idb.put (store tx "projects") t.record (str t.id);
      Js.Tbl.reset t.unsaved;
      t.meta_unsaved <- false;
      Fut.map (function
          | Ok () -> Ok ()
          | Error err -> Console.warn [ v "project: cannot save:"; err ]; Ok ())
        (done_ tx)

let schedule_save t =
  G.stop_timer t.save_timer;
  t.save_timer <- G.set_timeout ~ms:save_delay (fun () -> ignore (flush t))

let save t path data =
  if Option.is_some t.db then begin
    Js.Tbl.replace t.unsaved path data;
    schedule_save t
  end

let save_meta t =
  if Option.is_some t.db then begin
    t.meta_unsaved <- true;
    schedule_save t
  end

let set_meta t fields =
  List.iter (set_field t.meta) fields;
  save_meta t

let set_main ?(silent = false) t path =
  t.meta.main <- path;
  save_meta t;
  if not silent then notify t (change ~main_changed:true ())

let main_re = Js.re {|\\documentclass|\\begin\s*\{document\}|}
let main_tex_re = Js.re {|(^|\/)main\.tex$|}

(* The .tex file with \documentclass, preferring main.tex *)
let guess_main t =
  let candidates = List.filter (fun p -> Js.test main_re (decode_text (Option.get (file t p)))) (tex_files t) in
  match List.find_opt (Js.test main_tex_re) candidates with
  | Some p -> Some p
  | None ->
    match candidates, tex_files t with
    | p :: _, _ | [], p :: _ -> Some p
    | [], [] -> None

let put_file ?(silent = false) t path (data : Tarray.uint8) =
  set_file t path data;
  save t path (Some data);
  if (match main t with None -> true | Some m -> Jstr.is_empty m) && Js.Str.equal (extension path) (v "tex") then
    set_main t (Some path);
  if not silent then notify t (change ~put:[ path ] ())

let put_text ?silent t path text = put_file ?silent t path (Js.encode text)

(* Several files at once (uploads) *)
let put_all t entries =
  List.iter (fun (path, data) -> put_file ~silent:true t path data) entries;
  notify t (change ~put:(List.map fst entries) ())

let is_meta t k path = match meta_path t k with Some p -> Js.Str.equal p path | None -> false

let remove t path =
  if delete_file t path then begin
    save t path None;
    if is_meta t "main" path then set_main ~silent:true t (guess_main t);
    if is_meta t "open" path then set_meta t [ Open None ];
    notify t (change ~remove:[ path ] ())
  end

let rename t from to_ =
  match file t from with
  | Some data when not (Js.Str.equal from to_) ->
    ignore (delete_file t from);
    set_file t to_ data;
    save t from None;
    save t to_ (Some data);
    if is_meta t "main" from then t.meta.main <- Some to_;
    if is_meta t "open" from then t.meta.open_ <- Some to_;
    save_meta t;
    notify t (change ~put:[ to_ ] ~remove:[ from ] ())
  | _ -> ()

(* Several renames at once (a folder moved): (from, to) pairs *)
let rename_all t pairs =
  let pairs = List.filter (fun (from, to_) -> not (Js.Str.equal from to_) && has t from) pairs in
  if not (List.is_empty pairs) then begin
    let moved = List.map (fun (from, to_) -> from, to_, Option.get (file t from)) pairs in
    List.iter (fun (from, _, _) -> ignore (delete_file t from); save t from None) moved;
    List.iter (fun (from, to_, data) ->
        set_file t to_ data;
        save t to_ (Some data);
        if is_meta t "main" from then t.meta.main <- Some to_;
        if is_meta t "open" from then t.meta.open_ <- Some to_)
      moved;
    save_meta t;
    let targets = List.fold_left (fun acc (_, to_, _) -> if List.exists (Js.Str.equal to_) acc then acc else acc @ [ to_ ]) [] moved in
    notify t (change ~put:targets ~remove:(List.filter_map (fun (from, _, _) ->
        if List.exists (Js.Str.equal from) targets then None else Some from) moved) ())
  end

(* Several files deleted at once (a folder) *)
let remove_all t paths =
  let paths = List.filter (delete_file t) paths in
  if not (List.is_empty paths) then begin
    List.iter (fun path -> save t path None) paths;
    if List.exists (is_meta t "main") paths then set_main ~silent:true t (guess_main t);
    if List.exists (is_meta t "open") paths then set_meta t [ Open None ];
    notify t (change ~remove:paths ())
  end

(* Empty folders, made in the files pane: kept with the project until a
   file goes in (the files alone say which folders exist) *)
let folders t = Option.value ~default:[] t.meta.folders

let set_folders t folders =
  let unique = List.sort_uniq Jstr.compare folders in
  set_meta t [ Folders unique ]

let clear t : unit Fut.or_error =
  let paths = keys t in
  Js_map.clear t.files;
  Js.Tbl.reset t.unsaved;
  t.meta <- initial_meta ();
  let finish () = notify t (change ~remove:paths ()); ok () in
  if Option.is_none t.db then finish ()
  else
    let* tx = transaction_or_none ~mode:"readwrite" [ "files"; "meta" ] in
    match tx with
    | None -> finish ()
    | Some tx ->
      Idb.delete_range (store tx "files") (project_keys t.id);
      Idb.delete (store tx "meta") (str t.id);
      Fut.bind (done_ tx) (fun _ -> guard finish)

(* Forget pending changes and save nothing more (the project is deleted) *)
let discard t =
  G.stop_timer t.save_timer;
  Js.Tbl.reset t.unsaved;
  t.meta_unsaved <- false;
  t.db <- None

let set_record t k value =
  t.record <- V.merge t.record (V.obj [| k, value |]);
  update t.id (V.obj [| k, value |])

let set_name t name =
  t.name <- name;
  set_record t "name" (str name)

(* Shared as { room, key }, or no more (None) *)
let set_share t share =
  t.share <- share;
  set_record t "share" (match share with Some s when not (V.is_none s) -> s | _ -> V.undefined)

let set_bundle t bundle =
  t.bundle <- bundle;
  set_record t "bundle" (str bundle)

let set_engine t engine =
  t.engine <- engine;
  set_record t "engine" (str engine)

let loaded t =
  (* Save pending changes when the page is hidden (or closed) *)
  let document = G.document in
  ignore (Ev.listen Ev.visibilitychange (fun _ ->
      if Js.Str.equal (Document.visibility_state document) Document.Visibility_state.hidden then ignore (flush t))
      (Document.as_target document));
  t

(* The project with this id, else the one used last, else a new one *)
let open_ id : t Fut.or_error =
  Fut.bind (open_db ()) (fun db ->
      guard (fun () ->
          match db with
          | None ->
            ok (loaded (make None (V.obj [| "id", str (v "local"); "name", str (v "Project");
                                            "bundle", str (Config.default_bundle ()) |])))
          | Some _ ->
            let get_in name key =
              let* tx = transaction [ name ] in
              match tx with
              | Some tx -> Idb.await (Idb.get (store tx name) key)
              | None -> closed () in
            let* record = match id with
              | Some id when not (Jstr.is_empty id) -> get_in "projects" (str id)
              | _ -> ok V.null in
            let* record =
              if V.truthy record then ok record
              else
                let* current = get_in "state" (str (v "current")) in
                if V.truthy current then get_in "projects" current else ok current in
            let* record =
              if V.truthy record then ok record
              else
                let* all = list () in
                let sorted = List.stable_sort (fun a b ->
                    let d = V.to_float (V.get b "modified") -. V.to_float (V.get a "modified") in
                    if Float.is_nan d || d = 0. then 0 else if d < 0. then -1 else 1) all in
                ok (match sorted with r :: _ -> r | [] -> V.undefined) in
            let* record =
              if V.truthy record then ok record
              else let* id = create (v "My project") [] in get_in "projects" (str id) in
            Fut.bind (open_db ()) (fun db ->
                guard (fun () ->
                    let project = make db record in
                    let* tx = transaction ~mode:"readwrite" [ "files"; "meta"; "state" ] in
                    match tx with
                    | None -> closed ()
                    | Some tx ->
                      let files = store tx "files" and meta = store tx "meta" in
                      let keys = Idb.await (Idb.get_all_keys ~range:(project_keys project.id) files) in
                      let values = Idb.await (Idb.get_all ~range:(project_keys project.id) files) in
                      let saved = Idb.await (Idb.get meta (V.get record "id")) in
                      let* keys = keys in
                      let* values = values in
                      let* saved = saved in
                      Idb.put (store tx "state") (V.get record "id") (str (v "current"));
                      let values = Array.of_list values in
                      List.iteri (fun i key ->
                          Js_map.replace project.files (V.to_jstr (V.index key 1)) (V.to_bytes (at values i)))
                        keys;
                      if V.truthy saved then List.iter (fun (k, x) -> assign_value project.meta k x) (V.entries saved);
                      (* Created with files: the main file is guessed *)
                      if size project <> 0 && not (match main project with Some m -> has project m | None -> false) then
                        set_main ~silent:true project (guess_main project);
                      ok (loaded project)))))

let id t = t.id
let name t = t.name
let share t = t.share
let bundle t = t.bundle
let engine t = t.engine
let meta t = t.meta
let files (t : t) = t.files
