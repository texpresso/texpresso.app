(* The IndexedDB database of the projects (see project.mli): opened once,
   upgraded from the versions before, opened again when the browser closed
   it, never after a tab of a newer version of the app took it. *)

open Brr

(* Kept from the former name of the app, so stored projects are not lost *)
let db_name = "texstation"
let db_version = 2

let v = Jstr.v

module V = Idb.Value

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
let store = Idb.store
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

(* The connection closed as it was used: opened again at the next use
   (unless replaced) *)
let forget_connection () = if not !replaced then db_promise := None
