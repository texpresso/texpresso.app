(* One tab at a time edits a project: the others show an overlay, with a
   button to take over. The tab that gives way saves its edits first.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let lock_name () = Jstr.append (v "texpresso-project-") (project_ml ()).id
let channel = lazy (
  let c = Jv.get Jv.global "BroadcastChannel" in
  if Js.truthy c then Some (Jv.new' c [| Jv.of_string "texpresso-locks" |]) else None)

(* Set while this tab holds the lock *)
let release_lock : (unit -> unit) option ref = ref None
let held () = !release_lock <> None

let destroy_shared () =
  let shared = shared () in
  let r = if Jv.is_none shared then Jv.undefined else Jv.call shared "destroy" [||] in
  set_shared Jv.null;
  r

(* Rather than taking this project from the other tab, another one *)
let lock_others () : unit Fut.or_error =
  let* list = Project.list () in
  let id = (project_ml ()).id in
  let list = List.filter (fun p -> not (Jv.strict_equal (Jv.get p "id") (Jv.of_jstr id))) (Jv.to_list Fun.id list) in
  let list = List.stable_sort (fun a b ->
      let d = Jv.to_float (Jv.get b "modified") -. Jv.to_float (Jv.get a "modified") in
      if Float.is_nan d || d = 0. then 0 else if d < 0. then -1 else 1) list in
  let option = Jv.get Jv.global "Option" in
  El.set_children (el "lock-project")
    (List.map (fun p -> El.of_jv (Jv.new' option [| Jv.get p "name"; Jv.get p "id" |])) list);
  Dom.set_prop (el "lock-open") "hidden" (Jv.of_bool (list = []));
  Dom.set_prop (el "lock-project") "hidden" (Jv.of_bool (list = []));
  Dom.set_text (Option.get (Dom.query (el "lock-others") "label"))
    (v (if list <> [] then "Or open another project:" else "Or work on another project:"));
  ok ()

(* reload: the page must be reloaded (a newer version of the app has the
   database), rather than taking the project back *)
let locked_out ?(reload = false) message =
  Dom.set_text (el "lock-message")
    (if reload then message
     else Jstr.append message (v " To avoid conflicting changes, a project is edited in one tab at a time."));
  Dom.set_prop (el "lock-claim") "hidden" (Jv.of_bool reload);
  Dom.set_prop (el "lock-reload") "hidden" (Jv.of_bool (not reload));
  Dom.set_prop (el "lock-others") "hidden" (Jv.of_bool reload);
  if not reload then ignore (lock_others ());
  let document = Jv.get Jv.global "document" in
  let header = Jv.call document "querySelector" [| Jv.of_string "header" |] in
  Dom.style (el "lock") "top" (Dom.px (Jv.to_float (Jv.get header "offsetHeight")));
  Dom.set_prop (el "lock") "hidden" Jv.false';
  let folder = folder_sync () in
  if not (Jv.is_none folder) then ignore (Jv.call folder "stop" [||]);
  Dom.set_prop (el "share") "disabled" Jv.true';
  Jv.set (Jv.call document "querySelector" [| Jv.of_string "main" |]) "inert" Jv.true';
  let active = Jv.get document "activeElement" in
  if not (Jv.is_none active) then ignore (Jv.call active "blur" [||])

let taken = v "This project was opened in another tab."

(* The lock (navigator.locks: { ifAvailable } or { steal }): whether this
   tab has it *)
let hold_lock options : bool Fut.t =
  let fut, set = Fut.create () in
  let locks = Jv.get (Jv.get Jv.global "navigator") "locks" in
  let request = Jv.call locks "request" [| Jv.of_jstr (lock_name ()); options; Jv.callback ~arity:1 (fun lock ->
      if Jv.is_none lock then begin set false; Jv.undefined end (* ifAvailable, and taken *)
      else begin
        set true;
        Jv.new' (Jv.get Jv.global "Promise") [| Jv.callback ~arity:2 (fun resolve _ ->
            release_lock := Some (fun () -> ignore (Jv.apply resolve [||]));
            Jv.undefined) |]
      end) |] in
  ignore (Jv.call request "catch" [| Jv.callback ~arity:1 (fun _ ->
      (* Stolen by a tab that could not wait: save nothing more *)
      release_lock := None;
      Project.discard (project_ml ());
      ignore (destroy_shared ());
      locked_out taken;
      Jv.undefined) |]);
  fut

let give_way () : unit Fut.or_error =
  match !release_lock with
  | None -> ok ()
  | Some release ->
    save_edits ();
    let t = project_ml () in
    let* () = Project.flush t in
    Project.discard t;
    let shared = shared () in
    let* _ = if Jv.is_none shared then ok Jv.undefined else Sync.await_js (Jv.call shared "destroy" [||]) in
    set_shared Jv.null;
    release_lock := None;
    locked_out taken;
    release ();
    ok ()

let setup () : unit Fut.or_error =
  Dom.on' (el "lock-open") Ev.click (fun _ ->
      App_projects.open_project (Jv.to_jstr (Dom.get_prop (el "lock-project") "value")));
  Dom.on' (el "lock-new") Ev.click (fun _ -> El.click (el "new-project"));
  let name = lock_name () in
  Option.iter (fun c ->
      ignore (Jv.call c "addEventListener" [| Jv.of_string "message"; Jv.callback ~arity:1 (fun e ->
          if Jv.strict_equal (Jv.get (Jv.get e "data") "claim") (Jv.of_jstr name) then ignore (give_way ());
          Jv.undefined) |]))
    (Lazy.force channel);
  (* Take the lock from the tab holding it, then start again with the files
     it saved *)
  Dom.on' (el "lock-claim") Ev.click (fun _ ->
      Dom.set_prop (el "lock-claim") "disabled" Jv.true';
      Option.iter (fun c -> ignore (Jv.call c "postMessage" [| Jv.obj [| "claim", Jv.of_jstr name |] |]))
        (Lazy.force channel);
      let waited, set = Fut.create () in
      let settled = ref false in
      let settle x = if not !settled then begin settled := true; set x end in
      Fut.await (hold_lock (Jv.obj [||])) (fun _ -> settle true);
      ignore (G.set_timeout ~ms:2000 (fun () -> settle false));
      ignore (Fut.bind waited (fun waited ->
          Fut.map (fun _ -> leaving := true; reload ())
            (if waited then Fut.return true else hold_lock (Jv.obj [| "steal", Jv.true' |])))));
  (* Another tab runs a newer version of the app, which changed the
     database: this one saves its edits, gives the project up, and asks to
     be reloaded (see on_replaced in project.ml) *)
  Project.on_replaced (fun () ->
      if not !leaving then begin
        leaving := true;
        save_edits ();
        let t = project_ml () in
        ignore (Project.flush ~retry:false t); (* its transaction starts now, before the database closes *)
        Project.discard t;
        ignore (destroy_shared ());
        Option.iter (fun release -> release ()) !release_lock;
        release_lock := None;
        locked_out ~reload:true (v "TeXpresso was updated in another tab: reload this one to keep editing. \
                                    Your edits were saved.")
      end);
  Dom.on' (el "lock-reload") Ev.click (fun _ -> reload ());
  (* Without the lock, nothing is saved: the other tab has the latest files *)
  let locks = Jv.get (Jv.get Jv.global "navigator") "locks" in
  if not !leaving && Js.truthy locks then
    Fut.map (fun held ->
        if not held then begin
          Project.discard (project_ml ());
          locked_out (v "This project is open in another tab.")
        end;
        Ok ())
      (hold_lock (Jv.obj [| "ifAvailable", Jv.true' |]))
  else ok ()

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> Fut.to_promise ~ok:(fun () -> Jv.undefined) (Sync.guard setup));
    "held", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (held ()));
  |]
