(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let peers_before = ref 0
let others_before = ref []
let keep_declined = ref false

let is_shared () = Option.is_some (shared ())
let users () = match shared () with Some sh -> Collab.users sh | None -> []
let name = Collab_protocol.User.name
let self = Collab_protocol.user_self
let confirm text = Dom_more.confirm (v text)
let share_dialog () = el "share-dialog"
let refresh_authors () = Authors.refresh_authors (App.editor ())
let hidden = El.Prop.hidden
let set_hidden id b = El.set_prop hidden b (el id)
let share_of_project (p : Project.t) = Option.get (Collab_protocol.share_of_value (Project.share p))

(* The shared project, if its changes can be kept on the server *)
let keepable () = match shared () with Some sh when Collab.can_keep sh -> Some sh | _ -> None

(* The changes kept on the server for those who come back (the mailbox,
   see mailbox.ml): offered when the last other person leaves, and in the
   Share dialog *)
let kept_until state = Js_date.day (Mailbox_protocol.expires state)

let render_kept () =
  let sh = keepable () in
  set_hidden "share-keep" (Option.is_none sh);
  Option.iter (fun sh ->
    let kept = Collab.kept sh and button = el "share-keep-button" in
    Dom.set_text (el "share-keep-text")
      (match kept with
       | None ->
         v "Changes go from browser to browser only while both are open. Keep them on the server, encrypted, \
            for those who come back while nobody else is online?"
       | Some kept when Mailbox_protocol.full kept -> v "This project is too big for its changes to be kept on the server."
       | Some kept -> Jstr.concat [ v "Changes are kept on the server, encrypted, until "; kept_until kept;
                                    v " (7 days after the last one), without guarantee: the copy in each browser stays the reference." ]);
    Dom.set_text button (v (if Option.is_some kept then "Stop keeping" else "Keep changes"));
    El.set_prop (El.Prop.jstr (v "className")) (v (if Option.is_some kept then "" else "primary")) button)
    sh

let render_share () =
  let button = el "share" in
  let on = is_shared () in
  let users = users () and peers = match shared () with Some sh -> Collab.peers sh | None -> 0 in
  if not on then set_hidden "keep-offer" true;
  set_hidden "authors" (not on);
  El.set_class (v "on") on button;
  Dom.set_text button (if not on then v "Share" else if peers > 0 then v (Printf.sprintf "Shared · %d" (peers + 1)) else v "Shared");
  El.set_prop El.Prop.title (
      if not on then v "Edit this project with others"
      else if peers > 0 then
        let others = List.filter_map (fun u -> if self u then None else Some (name u)) users in
        Jstr.append (v "Editing with ")
          (if List.is_empty others then v (Printf.sprintf "%d other(s)" peers) else Jstr.concat ~sep:(v ", ") others)
      else v "Shared: nobody else has it open") button;
  let dialog = share_dialog () in
  if Dom_more.is_open dialog then begin
    El.set_class (v "on") on dialog;
    if on then begin
      El.set_prop El.Prop.value (Collab.share_link (share_of_project (project ()))) (el "share-link");
      let share_name = el "share-name" in
      if not (match Document.active_el G.document with Some a -> a == share_name | None -> false) then
        El.set_prop El.Prop.value (name (Collab.get_user ())) share_name;
      render_kept ();
      let spans = if peers = 0 then [] else List.map (fun user ->
          let e = Dom.el ~cls:"user" "span" in
          El.set_inline_style (v "--color") (Collab_protocol.User.color user) e;
          Dom.set_text e (if self user then Jstr.append (name user) (v " (you)") else name user);
          e) users in
      El.set_children (el "share-users")
        (El.txt (v (if peers > 0 then "Here: " else "Nobody else has the project open.")) :: spans)
    end
  end

(* The others left this one alone: offered once a page, while online *)
let offer_keep peers =
  let unkept = match keepable () with Some sh -> Option.is_none (Collab.kept sh) | None -> false in
  if peers > 0 then others_before := List.filter_map (fun u -> if self u then None else Some (name u)) (users ())
  else if !peers_before > 0 && unkept && not !keep_declined && Navigator.online G.navigator then begin
    let who = if List.is_empty !others_before then v "The others" else Jstr.concat ~sep:(v ", ") !others_before in
    Dom.set_text (el "keep-offer-text") (Jstr.append who (v " left. Keep your changes for them on the server?"));
    set_hidden "keep-offer" false
  end;
  if peers > 0 then set_hidden "keep-offer" true;
  peers_before := peers

let start_shared ?(seed = false) () : unit Fut.or_error =
  match Config.signaling_url () with
  | None ->
    notify_error (v "This copy of TeXpresso has no shared projects: the project is edited here alone.");
    ok ()
  | Some signaling ->
  peers_before := 0;
  keep_declined := false;
  let project = project () in
  let why what = Jstr.concat [ v "\""; Project.name project; v "\" is now compiled with "; what;
                               v ", chosen by another person editing it." ] in
  let run f = ignore (Fut_result.guard f) in
  let sh = Collab.create project (share_of_project project)
      ~is_open:(fun path ->
          is_open path
          && (match Js_map.find_opt state_texts path, shared () with
              | Some text, Some sh -> (match Collab.text sh path with Some t -> t == text | None -> false)
              | _ -> false))
      ~signaling ~ice_servers:(Config.ice_servers ())
      ~on_peers:(fun count -> offer_keep count; render_share ())
      ~mailbox:(Config.mailbox_urls ())
      ~on_kept:(fun state ->
          if Option.is_some state then set_hidden "keep-offer" true;
          (match state with
           | Some state when Mailbox_protocol.full state ->
             notify_error (v "This shared project is too big for its changes to be kept on the server.")
           | _ -> ());
          render_share ())
      ~on_away:(fun users ->
          notify (Jstr.concat [ v "Changes made by "; Jstr.concat ~sep:(v ", ") (List.map Collab_protocol.User.name users);
                                v " while you were away are in." ]);
          refresh_authors ())
      ~on_name:(fun name ->
          run (fun () ->
              let* () = Project.set_name project name in
              App_projects.render_projects ();
              ok ()))
      ~on_bundle:(fun name -> run (fun () -> App_projects.use_bundle name (why (bundle_title name))))
      ~on_engine:(fun name ->
          run (fun () -> App_projects.use_engine name (why (engine_title name)))) in
  set_shared (Some sh);
  ignore (Yjs.Awareness.on_change (Collab.awareness sh) render_share);
  let* () = Fut_result.guard (fun () -> Collab.start sh ~seed) in
  Collab.connect sh;
  ok ()

(* The editor states, made again (shared or not) *)
let rebind_states () =
  flush_edits ();
  Js_map.clear states;
  Js_map.clear state_texts;
  let path = open_path () in
  the_open_path := None;
  hooks.open_file path None None

let start_sharing () : unit Fut.or_error =
  if is_shared () || not (App_lock.held ()) then ok ()
  else begin
    flush_edits ();
    let* () = Project.set_share (project ()) (Some (Collab_protocol.share_to_value (Collab.new_share ()))) in
    let* () = start_shared ~seed:true () in
    rebind_states ();
    render_share ();
    ok ()
  end

(* The project stays here as it is; the others keep their copy *)
let stop_sharing () : unit Fut.or_error =
  if not (is_shared ()) then ok ()
  else begin
    flush_edits ();
    let old = Option.get (shared ()) in
    set_shared None;
    let* () = Fut_result.guard (fun () -> Collab.clear old) in
    let* () = Project.set_share (project ()) None in
    rebind_states ();
    render_share ();
    ok ()
  end

(* Who wrote what: the text of the others underlined with their color *)
let show_authors = ref true

let confirm_stop_sharing () =
  if confirm "Stop sharing this project? It stays in this browser as it is now, and the others keep their copy."
  then stop_sharing () else ok ()

let keep_changes () : unit Fut.t =
  set_hidden "keep-offer" true;
  Fut.map (fun r ->
      (match r with
       | Ok _ -> notify (Jstr.concat [ v "Changes are kept until ";
                                       kept_until (match Option.bind (shared ()) Collab.kept with
                                           | Some r -> r | None -> Collab_protocol.Room.missing "expires"); v "." ])
       | Error err -> notify_error (Jstr.concat [ v "The changes cannot be kept: "; Js_error.message err; v "." ]));
      render_share ())
    (match shared () with Some sh -> Fut_result.guard (fun () -> Collab.keep sh) | None -> Fut_result.ok ())

let open_share_dialog () =
  let dialog = share_dialog () in
  Dom_more.set_return_value dialog Jstr.empty;
  Dom_more.show_modal dialog;
  render_share ()

(* A new project starts with the example document *)
let example = ref None (* the text of the example, as seeded *)
let size () = Project.size (project ())
let seed () : unit Fut.or_error =
  if size () > 0 then ok ()
  else
    let* r = Fetch_now.url (v "manual.tex") in
    let* text = Brr_io.Fetch.Body.text (Brr_io.Fetch.Response.as_body r) in
    if size () > 0 then ok ()
    else begin
      example := Some text;
      Project.put_text (project ()) (v "manual.tex") text;
      open_file (v "manual.tex");
      ok ()
    end

let author_tip_timer = Timer.create ()
let hide_author_tip () =
  Timer.cancel author_tip_timer;
  set_hidden "author-tip" true

let set_pressed () = El.set_at (v "aria-pressed") (Some (v (string_of_bool !show_authors))) (el "authors")

let px x = Jstr.append (v (Js.num_str x)) (v "px")

let setup () =
  show_authors := (match Local_storage.get_item "texpresso.authors" with Some s -> not (Jstr.equal s (v "off")) | None -> true);
  set_pressed ();
  Dom.on' (el "authors") Ev.click (fun _ ->
      show_authors := not !show_authors;
      Local_storage.set_item "texpresso.authors" (v (if !show_authors then "on" else "off"));
      set_pressed ();
      refresh_authors ());
  (* Without a pointer to hover the text, a tap shows its author's name *)
  Dom.on' (el "source") Ev.pointerup (fun e ->
      hide_author_tip ();
      let mark =
        if Jstr.equal (Ev.Pointer.type' (Ev.as_type e)) (v "mouse") then None
        else Option.bind (Dom.target e) (fun t -> Dom.closest t ".cm-author") in
      match mark with
      | None -> ()
      | Some mark ->
        let rects = Dom_more.client_rects mark in
        let mouse = Ev.Pointer.as_mouse (Ev.as_type e) in
        let y = Ev.Mouse.client_y mouse and x = Ev.Mouse.client_x mouse in
        let rect = match List.find_opt (fun (r : Dom.rect) -> y >= r.top && y <= r.bottom) rects with
          | Some r -> Some r | None -> (match rects with r :: _ -> Some r | [] -> None) in
        let tip = el "author-tip" in
        Dom.set_text tip (El.prop El.Prop.title mark);
        El.set_inline_style (v "--author") (Dom_more.style_property mark (v "--author")) tip;
        let inner = Dom.inner_width () in
        El.set_inline_style (v "left") (px (Float.min (Float.max x 60.) (inner -. 60.))) tip;
        (* (no box: not shown) *)
        Option.iter (fun (rect : Dom.rect) ->
            El.set_inline_style (v "top") (px (rect.top -. 4.)) tip;
            set_hidden "author-tip" false;
            Timer.after author_tip_timer ~ms:2000 hide_author_tip) rect);
  Dom.on' ~opts:(Ev.listen_opts ~capture:true ~passive:true ()) (el "source") Ev.scroll (fun _ -> hide_author_tip ());
  Dom.on' (el "share-keep-button") Ev.click (fun _ ->
      match shared () with
      | None -> ()
      | Some sh ->
        if Option.is_none (Collab.kept sh) then ignore (keep_changes ())
        else if confirm "Stop keeping the changes on the server? They are deleted there for everyone; \
                         the copy in each browser stays as it is." then
          ignore (Fut.map (fun r ->
              (match r with
               | Ok _ -> ()
               | Error err -> notify_error (Jstr.concat [ v "Not stopped: "; Js_error.message err; v "." ]));
              render_share ())
              (Fut_result.guard (fun () -> Collab.stop_keeping sh))));
  Dom.on' (el "keep-yes") Ev.click (fun _ -> ignore (keep_changes ()));
  Dom.on' (el "keep-no") Ev.click (fun _ -> keep_declined := true; set_hidden "keep-offer" true);
  (* (no signaling: no shared projects) *)
  El.set_prop El.Prop.hidden (Option.is_none (Config.signaling_url ())) (el "share");
  Dom.on' (el "share") Ev.click (fun _ -> open_share_dialog ());
  let dialog = share_dialog () in
  Dom.on' dialog Ev.close (fun _ ->
      let r = Dom_more.return_value dialog in
      if Jstr.equal r (v "share") then
        ignore (let* () = start_sharing () in open_share_dialog (); ok ())
      else if Jstr.equal r (v "stop") then ignore (confirm_stop_sharing ()));
  Dom.on' (el "share-copy") Ev.click (fun _ ->
      let link = el "share-link" in
      El.select_text link;
      ignore (Fut.map (function
          | Ok _ -> notify (v "Link copied")
          | Error _ -> Dom_more.exec_copy ())
          (Fut_result.guard (fun () ->
               Brr_io.Clipboard.write_text (Brr_io.Clipboard.of_navigator G.navigator) (El.prop El.Prop.value link)))));
  (* The system's sharing (phones, the installed app), where there is one *)
  if Dom_more.can_share () then begin
    set_hidden "share-send" false;
    Dom.on' (el "share-send") Ev.click (fun _ ->
        Dom_more.share ~title:(Project.name (project ()))
          ~text:(Jstr.concat [ v "Edit “"; Project.name (project ()); v "” with me in TeXpresso:" ])
          ~url:(El.prop El.Prop.value (el "share-link")))
  end;
  let share_name = el "share-name" in
  Dom.on' share_name Ev.change (fun _ ->
      let name = Jstr.trim (El.prop El.Prop.value share_name) in
      if not (Jstr.is_empty name) then Option.iter (fun sh -> Collab.set_user_name sh name) (shared ());
      render_share ())
