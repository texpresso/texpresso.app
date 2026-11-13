(*   let share = new_share ()                   { room, key }
     let shared = create project share ~is_open ...
     start shared ~seed
     connect shared / destroy shared

   A peer is known to Yjs (the origin of its updates) by an origin of its
   own.

   (A port of ui/collab.js.) *)

open Brr
open Collab_protocol

let v = Jstr.v
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let nobody = 0. (* the Yjs client of the files as they were when shared *)

(* -----------------------------------------------------------
   Links
   ----------------------------------------------------------- *)
let base64url = Base64url.encode
let random n = Js_crypto.random_bytes n

let new_share () : Share.t =
  let room = base64url (random 16) in
  { room; key = base64url (random 16) }

(* The page with #join=room.key: the key stays in the browser (the
   fragment is not sent to the server) *)
let share_link (share : Share.t) =
  let fragment = Jstr.concat [ v "join="; share.room; v "."; share.key ] in
  Uri.to_jstr (Result.get_ok (Uri.with_uri ~fragment (Window.location G.window)))

(* Forget the document of a share kept in this browser *)
let forget_share (share : Share.t) : unit Fut.t =
  Yjs.Persistence.delete_database (Jstr.append (v "texpresso-share-") share.room)

let join_re = lazy (Js.re {|^([A-Za-z0-9_-]{8,64})\.([A-Za-z0-9_-]{22})$|})
let parse_join value : Share.t option =
  match Js.exec (Lazy.force join_re) value with
  | Some m -> Some { room = Option.get (Js.group m 1); key = Option.get (Js.group m 2) }
  | None -> None

(* -----------------------------------------------------------
   The user, as other peers see them (name and cursor color)
   ----------------------------------------------------------- *)
let user_key = "texpresso.user"
let colors = [| "#30bced"; "#6eeb83"; "#ffbc42"; "#ee6352"; "#9ac2c9"; "#8acb88"; "#1be7ff"; "#d17ee8"; "#f7a072" |]

let set_user user = User.save user_key user

let get_user () =
  match User.load user_key with
  | Some user -> user
  | None ->
    let name = Printf.sprintf "Guest %d" (int_of_float (Float.floor (math_random () *. 900.)) + 100) in
    let color = colors.(int_of_float (Float.floor (math_random () *. float (Array.length colors)))) in
    let user = User.v ~name:(v name) ~color:(v color) in
    set_user user;
    user

(* The id of this browser in a shared project, its own (random, kept here
   per room): the others tell its messages in the chat by it (app_chat.ml),
   across renames; nothing links it to the other projects, nor to the id of
   feedback and crash reports. (Storage blocked: one each time.) *)
let member_id (share : Share.t) =
  let key = "texpresso.chat.id." ^ Jstr.to_string share.room in
  match Local_storage.get_item key with
  | Some id when not (Jstr.is_empty id) -> id
  | _ -> let id = random_uuid () in Local_storage.set_item key id; id

let user_state share user = User.state user ~uid:(member_id share)

(* -----------------------------------------------------------
   A shared project: the project and its Yjs document, kept the same
   ----------------------------------------------------------- *)
let same_bytes = Uint8.equal

(* Change a Y.Text into a text, by replacing only what differs *)
let set_text ytext text =
  let old = Yjs.Text.to_jstr ytext in
  if not (Js.Str.equal old text) then begin
    let lo = Jstr.length old and lt = Jstr.length text in
    let code s i = Js.Str.code_at s i in
    let start = ref 0 in
    while !start < lo && !start < lt && code old !start = code text !start do incr start done;
    let start = !start in
    let end_ = ref 0 in
    while !end_ < lo - start && !end_ < lt - start && code old (lo - 1 - !end_) = code text (lt - 1 - !end_) do incr end_ done;
    let end_ = !end_ in
    Yjs.Doc.transact (Yjs.Text.doc ytext) (fun () ->
        Yjs.Text.delete ytext start (lo - start - end_);
        Yjs.Text.insert ytext start (Jstr.slice ~start ~stop:(lt - end_) text))
  end

type shared = {
  project : Project.t;
  share : Share.t;
  is_open : Jstr.t -> bool;
  signaling_url : Jstr.t;
  ice_servers : Webrtc.Ice_servers.t;
  shared_on_peers : int -> unit;
  on_name : Jstr.t -> unit;
  on_bundle : Jstr.t -> unit;
  on_engine : Jstr.t -> unit;
  sdoc : Yjs.doc;
  files : Yjs.map;
  meta : Yjs.map;
  sawareness : Yjs.Awareness.t;
  undo_managers : Yjs.Undo_manager.t Js.Tbl.t; (* path → Y.UndoManager *)
  (* The users of the clients seen since the page was opened, kept when
     they leave: client → { name, color } (see authors.ml), a Map *)
  authors : Client_users.t;
  mutable provider : Collab_mesh.t option;
  mutable applying : bool; (* changes from the document are put in the project *)
  persistence : Yjs.Persistence.t;
  mutable mailbox : Mailbox.t option;
  mutable sdestroyed : bool;
}

let transact t f = Yjs.Doc.transact t.sdoc f
let meta_set t k x = Yjs.Map.set_string t.meta k x

let can_keep t = Option.is_some t.mailbox
let kept t = match t.mailbox with Some m -> Mailbox.state m | None -> None
let keep t = match t.mailbox with Some m -> Mailbox.keep m | None -> Room.missing "keep"
let stop_keeping t = match t.mailbox with Some m -> Mailbox.stop m | None -> Room.missing "stop"
let peers t = match t.provider with Some p -> Collab_mesh.count p | None -> 0

(* A file of the project into the document *)
let put_file t path =
  match Project.file t.project path with
  | None -> Yjs.Map.delete t.files path
  | Some bytes ->
    let value = Yjs.Map.file t.files path in
    if Project.is_text path (Some bytes) then begin
      let text = Project.decode_text bytes in
      match value with
      | Text ytext -> set_text ytext text
      | _ -> Yjs.Map.set_text t.files path (Yjs.Text.create text)
    end else
      match value with
      | Bytes b when same_bytes b bytes -> ()
      | _ -> Yjs.Map.set_bytes t.files path bytes

let on_local t (change : Project.change) =
  transact t (fun () ->
      List.iter (fun path -> Yjs.Map.delete t.files path) change.remove;
      List.iter (put_file t) change.put;
      if change.main_changed then meta_set t "main" (Project.main t.project))

let set_name t name = meta_set t "name" (Some name)
let set_bundle t bundle = meta_set t "bundle" (Some bundle)
let set_engine t engine = meta_set t "engine" (Some engine)

let on_remote_meta t =
  t.applying <- true;
  Fun.protect ~finally:(fun () -> t.applying <- false) (fun () ->
      let project = t.project in
      (match Yjs.Map.string t.meta "main" with
       | Undefined -> ()
       | m ->
         let main = match m with String s -> Some s | _ -> None in
         if not (Option.equal Js.Str.equal main (Project.main project))
            && (match main with None -> true | Some m -> Project.has project m) then
           Project.set_main project main);
      let name = match Yjs.Map.string t.meta "name" with String s when not (Jstr.is_empty s) -> Some s | _ -> None in
      let named = Option.is_some name in
      (match name with Some name when not (Js.Str.equal name (Project.name project)) -> t.on_name name | _ -> ());
      (* Once the document has come (with a name): shared before bundles
         had names, it has none *)
      let bundle = Project.bundle_name (match Yjs.Map.string t.meta "bundle" with Yjs.Map.String s -> Some s | _ -> None) in
      let same_bundle = Js.Str.equal bundle (Project.bundle project) in
      if named && not same_bundle then t.on_bundle bundle;
      (* (none: shared before there was a choice, XeLaTeX) *)
      let engine = Project.engine_name (match Yjs.Map.string t.meta "engine" with Yjs.Map.String s -> Some s | _ -> None) in
      if named && same_bundle && not (Js.Str.equal engine (Project.engine project)) then t.on_engine engine)

let apply t paths =
  if not (List.is_empty paths) then begin
    let put = ref [] in
    t.applying <- true;
    Fun.protect ~finally:(fun () -> t.applying <- false) (fun () ->
        List.iter (fun path ->
            match Yjs.Map.file t.files path with
            | Absent -> if Project.has t.project path then Project.remove t.project path
            | value ->
              let data = match value with
                | Text ytext -> Js.encode (Yjs.Text.to_jstr ytext)
                | Bytes b | Other b -> b
                | Absent -> assert false in
              Project.put_file ~silent:true t.project path data;
              put := path :: !put) paths;
        if not (List.is_empty !put) then Project.notify t.project (Project.change ~put:(List.rev !put) ()));
    (* The main file may have come before its file *)
    on_remote_meta t
  end

let same t path (value : Yjs.Map.file) =
  match Project.file t.project path with
  | None -> false
  | Some data ->
    match value with
    | Text ytext -> same_bytes (Js.encode (Yjs.Text.to_jstr ytext)) data
    | Bytes b | Other b -> same_bytes b data
    | Absent -> false

(* The project like the document. Files only in the project (added while
   the document could not be saved) go in the document. *)
let pull t =
  let changed = List.filter_map (fun (path, value) -> if same t path value then None else Some path)
      (Yjs.Map.files t.files) in
  apply t changed;
  let extra = List.filter (fun p -> not (Yjs.Map.has t.files p)) (Project.keys t.project) in
  if not (List.is_empty extra) then transact t (fun () -> List.iter (put_file t) extra);
  on_remote_meta t

let on_remote t events =
  let paths = ref [] and replaced = ref [] in
  let add l x = if not (List.exists (Js.Str.equal x) !l) then l := x :: !l in
  List.iter (fun event ->
      if Yjs.Map.Event.target_is event t.files then
        List.iter (fun key -> add paths key; add replaced key) (Yjs.Map.Event.keys event)
      else Option.iter (add paths) (Yjs.Map.Event.path_key event)) events;
  (* The open file gets the edits of its text in the editor *)
  apply t (List.filter (fun p -> List.exists (Js.Str.equal p) !replaced || not (t.is_open p)) (List.rev !paths))

(* Load the document, then put in it the project's files if seed (the
   first time it is shared), else make the project like it *)
let start t ~seed : unit Fut.or_error =
  let* () = Yjs.Persistence.when_synced t.persistence in
  if seed then
    (* The files as they are when shared were written by nobody: their
       text is not marked as the sharer's (see authors.ml) *)
    Yjs.Doc.as_client t.sdoc nobody (fun () ->
        transact t (fun () ->
            List.iter (put_file t) (Project.keys t.project);
            let p = t.project in
            meta_set t "main" (Project.main p);
            List.iter (fun (k, x) -> meta_set t k (Some x)) [ "name", (Project.name p); "bundle", (Project.bundle p); "engine", (Project.engine p) ]))
  else pull t;
  Yjs.Map.observe_deep t.files (fun events ~local -> if not local then on_remote t events);
  Yjs.Map.observe t.meta (fun ~local -> if not local then on_remote_meta t);
  Project.on_change t.project (fun change -> if not (t.applying || t.sdestroyed) then on_local t change);
  ok ()

let connect t =
  if Option.is_none t.provider then begin
    Option.iter (fun m -> ignore (Mailbox.start m)) t.mailbox;
    t.provider <- Some (Collab_mesh.create t.sdoc t.sawareness ~share:t.share
                          ~signaling:t.signaling_url ~ice_servers:t.ice_servers
                          ~on_peers:(fun count ->
                              (* The others left: the mailbox stores after a pause *)
                              if count = 0 then Option.iter Mailbox.alone t.mailbox;
                              t.shared_on_peers count))
  end

(* The users here, this one first: [{ name, color, self }] *)
let users t =
  let own = Yjs.Doc.client_id t.sdoc in
  let users = List.filter_map (fun (client, state) ->
      match User.of_state state with
      | Some user ->
        let self = Float.equal client own in
        Some (self, User.with_self user self)
      | None -> None) (Yjs.Awareness.states t.sawareness) in
  List.map snd (List.stable_sort (fun (a, _) (b, _) -> Bool.compare b a) users)

let set_user_name t name =
  let user = User.with_name (get_user ()) name in
  set_user user;
  User.local t.sawareness (user_state t.share user)

let text t path =
  match Yjs.Map.file t.files path with Text ytext -> Some ytext | _ -> None

let undo_manager t path =
  let ytext = Option.get (text t path) in
  let manager = Js.Tbl.find_opt t.undo_managers path in
  match manager with
  | Some m when Yjs.Undo_manager.is_of m ytext -> m
  | _ ->
    Option.iter Yjs.Undo_manager.destroy manager;
    let m = Yjs.Undo_manager.create ytext in
    Js.Tbl.replace t.undo_managers path m;
    m

let flush_mailbox t = match t.mailbox with Some m -> Mailbox.flush m | None -> ok ()

let destroy t : unit Fut.or_error =
  t.sdestroyed <- true;
  let* () = flush_mailbox t in
  Option.iter Mailbox.destroy t.mailbox;
  let* () = match t.provider with Some p -> Collab_mesh.destroy p | None -> ok () in
  t.provider <- None;
  Js.Tbl.iter (fun _ m -> Yjs.Undo_manager.destroy m) t.undo_managers;
  let* () = Yjs.Persistence.destroy t.persistence in
  Yjs.Doc.destroy t.sdoc;
  ok ()

(* Stop sharing: forget the document (the project keeps its files) *)
let clear t : unit Fut.or_error =
  t.sdestroyed <- true;
  let* () = flush_mailbox t in
  Option.iter (fun m -> Mailbox.destroy m; Mailbox.forget m) t.mailbox;
  let* () = match t.provider with Some p -> Collab_mesh.destroy p | None -> ok () in
  t.provider <- None;
  let* () = Yjs.Persistence.clear_data t.persistence in
  Yjs.Doc.destroy t.sdoc;
  ok ()

let create project (share : Share.t) ~is_open ~signaling ~ice_servers ~on_peers ~on_name ~on_bundle ~on_engine
    ~mailbox ~on_kept ~on_away =
  let doc = Yjs.Doc.create () in
  let awareness = Yjs.Awareness.create doc in
  let authors = Client_users.create () in
  let persistence = Yjs.Persistence.create (Jstr.append (v "texpresso-share-") share.room) doc in
  let t = {
    project; share; is_open; signaling_url = signaling; ice_servers; shared_on_peers = on_peers; on_name; on_bundle;
    on_engine; sdoc = doc; files = Yjs.Doc.get_map doc "files"; meta = Yjs.Doc.get_map doc "meta";
    sawareness = awareness; undo_managers = Js.Tbl.create 4; authors; provider = None; applying = false; persistence;
    mailbox = None; sdestroyed = false } in
  ignore (Yjs.Awareness.on_change awareness (fun () ->
      List.iter (fun (client, state) ->
          Option.iter (Client_users.replace authors client) (User.of_state state)) (Yjs.Awareness.states awareness)));
  User.local awareness (user_state share (get_user ()));
  let user_of u = { Mailbox_protocol.name = User.name u; color = User.color u } in
  let of_user (u : Mailbox_protocol.user) = User.v ~name:u.name ~color:u.color in
  if not (List.is_empty mailbox) then
    t.mailbox <- Some (Mailbox.create mailbox ~room:share.room ~key:share.key doc
                         ~user:(fun () -> user_of (get_user ()))
                         ~author_of:(fun client -> Option.map user_of (Client_users.find authors client))
                         ~peers:(fun () -> peers t)
                         ~on_state:(fun state ->
                             Kept.local awareness (Option.is_some state);
                             on_kept state)
                         ~on_away:(fun users away ->
                             List.iter (fun (c, u) -> Client_users.replace authors c (of_user u)) away;
                             on_away (List.map of_user users)));
  (* Another peer keeps the room, or stopped: read it *)
  let others_kept = ref false in
  ignore (Yjs.Awareness.on_change awareness (fun () ->
      let own = Yjs.Doc.client_id doc in
      let kept = List.exists (fun (client, state) -> Kept.of_state state && not (Float.equal client own))
          (Yjs.Awareness.states awareness) in
      (match t.mailbox with
       | Some m when not (Bool.equal kept !others_kept)
                     && not (Bool.equal kept (Option.is_some (Mailbox.state m))) ->
         ignore (Mailbox.refresh m)
       | _ -> ());
      others_kept := kept));
  t

let doc sh = sh.sdoc
let awareness sh = sh.sawareness
let authors sh = sh.authors
let share sh = sh.share
