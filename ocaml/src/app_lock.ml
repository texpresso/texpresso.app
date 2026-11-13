(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let lock_name () = Jstr.append (v "texpresso-project-") (project ()).id
let channel = lazy (Broadcast_channel.create "texpresso-locks")

(* Set while this tab holds the lock *)
let release_lock : (unit -> unit) option ref = ref None
let held () = Option.is_some !release_lock

let destroy_shared () =
  let r = match shared () with Some sh -> Fut_result.guard (fun () -> Collab.destroy sh) | None -> Fut_result.ok () in
  set_shared None;
  r

let hidden = El.Prop.hidden

(* Rather than taking this project from the other tab, another one *)
let lock_others () : unit Fut.or_error =
  let* list = Project.list () in
  let id = Idb.Value.of_jstr (project ()).id in
  let list = List.filter (fun p -> not (Idb.Value.equal (Idb.Value.get p "id") id)) list in
  let modified p = Idb.Value.to_float (Idb.Value.get p "modified") in
  let list = List.stable_sort (fun a b ->
      let d = modified b -. modified a in
      if Float.is_nan d || d = 0. then 0 else if d < 0. then -1 else 1) list in
  (* (new Option(name, id)) *)
  El.set_children (el "lock-project")
    (List.map (fun p ->
         let name = Idb.Value.text (Idb.Value.get p "name") in
         El.option ~at:[ At.value (Idb.Value.text (Idb.Value.get p "id")) ]
           (if Jstr.is_empty name then [] else [ El.txt name ])) list);
  El.set_prop hidden (List.is_empty list) (el "lock-open");
  El.set_prop hidden (List.is_empty list) (el "lock-project");
  Dom.set_text (Option.get (Dom.query (el "lock-others") "label"))
    (v (if not (List.is_empty list) then "Or open another project:" else "Or work on another project:"));
  ok ()

(* reload: the page must be reloaded (a newer version of the app has the
   database), rather than taking the project back *)
let locked_out ?(reload = false) message =
  Dom.set_text (el "lock-message")
    (if reload then message
     else Jstr.append message (v " To avoid conflicting changes, a project is edited in one tab at a time."));
  El.set_prop hidden reload (el "lock-claim");
  El.set_prop hidden (not reload) (el "lock-reload");
  El.set_prop hidden reload (el "lock-others");
  if not reload then ignore (lock_others ());
  let header = Option.get (El.find_first_by_selector (v "header")) in
  Dom.style (el "lock") "top" (Dom.px (snd (Page_dom.size header)));
  El.set_prop hidden false (el "lock");
  Option.iter Sync.stop !folder_sync;
  El.set_prop (El.Prop.bool (v "disabled")) true (el "share");
  El.set_prop (El.Prop.bool (v "inert")) true (Option.get (El.find_first_by_selector (v "main")));
  Option.iter (El.set_has_focus false) (Document.active_el G.document)

let taken = v "This project was opened in another tab."

(* The lock (navigator.locks, waiting, if available or stolen): whether
   this tab has it *)
let hold_lock mode : bool Fut.t =
  let fut, set = Fut.create () in
  Web_locks.hold (lock_name ()) mode
    ~granted:(function
        | None -> set false (* if available, and taken *)
        | Some release -> set true; release_lock := Some release)
    ~lost:(fun () ->
        (* Stolen by a tab that could not wait: save nothing more *)
        release_lock := None;
        Project.discard (project ());
        ignore (destroy_shared ());
        locked_out taken);
  fut

let give_way () : unit Fut.or_error =
  match !release_lock with
  | None -> ok ()
  | Some release ->
    save_edits ();
    let t = project () in
    let* () = Project.flush t in
    Project.discard t;
    let* () = match shared () with Some sh -> Fut_result.guard (fun () -> Collab.destroy sh) | None -> ok () in
    set_shared None;
    release_lock := None;
    locked_out taken;
    release ();
    ok ()

let setup () : unit Fut.or_error =
  Dom.on' (el "lock-open") Ev.click (fun _ ->
      App_projects.open_project (El.prop El.Prop.value (el "lock-project")));
  Dom.on' (el "lock-new") Ev.click (fun _ -> El.click (el "new-project"));
  let name = lock_name () in
  Option.iter (fun c ->
      Broadcast_channel.on_message c (fun data ->
          if Json_value.equal_jstr (Json_value.get data "claim") name then ignore (give_way ())))
    (Lazy.force channel);
  (* Take the lock from the tab holding it, then start again with the files
     it saved *)
  Dom.on' (el "lock-claim") Ev.click (fun _ ->
      El.set_prop (El.Prop.bool (v "disabled")) true (el "lock-claim");
      Option.iter (fun c -> Broadcast_channel.post c (Json_value.obj [ "claim", Json_value.of_jstr name ]))
        (Lazy.force channel);
      let waited, set = Fut.create () in
      let settled = ref false in
      let settle x = if not !settled then begin settled := true; set x end in
      Fut.await (hold_lock Web_locks.Wait) (fun _ -> settle true);
      ignore (G.set_timeout ~ms:2000 (fun () -> settle false));
      ignore (Fut.bind waited (fun waited ->
          Fut.map (fun _ -> leaving := true; reload ())
            (if waited then Fut.return true else hold_lock Web_locks.Steal))));
  (* Another tab runs a newer version of the app, which changed the
     database: this one saves its edits, gives the project up, and asks to
     be reloaded (see on_replaced in project.ml) *)
  Project.on_replaced (fun () ->
      if not !leaving then begin
        leaving := true;
        save_edits ();
        let t = project () in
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
  if not !leaving && Web_locks.supported () then
    Fut.map (fun held ->
        if not held then begin
          Project.discard (project ());
          locked_out (v "This project is open in another tab.")
        end;
        Ok ())
      (hold_lock Web_locks.If_available)
  else ok ()
