(* Sharing (collab.ml): while this tab edits a shared project, it is
   connected to the other peers, and the editor edits the shared texts. The
   authors of the text, the Share dialog, the changes kept on the server;
   and the example a new project starts with.

   The Shared of the project stays the script's shared.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let peers_before = ref 0
let others_before = ref []
let keep_declined = ref false

let shared_ () = shared ()
let is_shared () = not (Jv.is_none (shared_ ()))
let share_link share = Jv.call Collab.exports "shareLink" [| share |]
let get_user () = Jv.call Collab.exports "getUser" [||]
let users () = if is_shared () then Jv.to_list Fun.id (Jv.call (shared_ ()) "users" [||]) else []
let name u = str (Jv.get u "name")
let self u = Js.truthy (Jv.get u "self")
let notify_error text = ignore (call "notify" [| Jv.of_jstr text; Jv.true' |])
let confirm text = Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_string text |])
let share_dialog () = el "share-dialog"
let refresh_authors () = ignore (Jv.call Authors.exports "refreshAuthors" [| editor () |])

(* The changes kept on the server for those who come back (the mailbox,
   see mailbox.ml): offered when the last other person leaves, and in the
   Share dialog *)
let kept_until state =
  str (Jv.call (Jv.new' (Jv.get Jv.global "Date") [| Jv.get state "expires" |]) "toLocaleDateString"
         [| Jv.of_list Fun.id []; Jv.obj [| "weekday", Jv.of_string "short"; "day", Jv.of_string "numeric"; "month", Jv.of_string "short" |] |])

let render_kept () =
  let sh = shared_ () in
  let can_keep = not (Jv.is_none sh) && Js.truthy (Jv.get sh "canKeep") in
  Dom.set_prop (el "share-keep") "hidden" (Jv.of_bool (not can_keep));
  if can_keep then begin
    let kept = Jv.get sh "kept" and button = el "share-keep-button" in
    Dom.set_text (el "share-keep-text")
      (if not (Js.truthy kept) then
         v "Changes go from browser to browser only while both are open. Keep them on the server, encrypted, \
            for those who come back while nobody else is online?"
       else if Js.truthy (Jv.get kept "full") then v "This project is too big for its changes to be kept on the server."
       else Jstr.concat [ v "Changes are kept on the server, encrypted, until "; kept_until kept;
                          v " (7 days after the last one), without guarantee: the copy in each browser stays the reference." ]);
    Dom.set_text button (v (if Js.truthy kept then "Stop keeping" else "Keep changes"));
    Dom.set_prop button "className" (Jv.of_string (if Js.truthy kept then "" else "primary"))
  end

let render_share () =
  let button = el "share" and sh = shared_ () in
  let on = not (Jv.is_none sh) in
  let users = users () and peers = if on then Jv.to_int (Jv.get sh "peers") else 0 in
  if not on then Dom.set_prop (el "keep-offer") "hidden" Jv.true';
  Dom.set_prop (el "authors") "hidden" (Jv.of_bool (not on));
  El.set_class (v "on") on button;
  Dom.set_text button (if not on then v "Share" else if peers > 0 then v (Printf.sprintf "Shared · %d" (peers + 1)) else v "Shared");
  Dom.set_prop button "title" (Jv.of_jstr (
      if not on then v "Edit this project with others"
      else if peers > 0 then
        let others = List.filter_map (fun u -> if self u then None else Some (name u)) users in
        Jstr.append (v "Editing with ")
          (if others = [] then v (Printf.sprintf "%d other(s)" peers) else Jstr.concat ~sep:(v ", ") others)
      else v "Shared: nobody else has it open"));
  let dialog = share_dialog () in
  if Js.truthy (Dom.get_prop dialog "open") then begin
    El.set_class (v "on") on dialog;
    if on then begin
      Dom.set_prop (el "share-link") "value" (share_link (Jv.get (project ()) "share"));
      let active = Jv.get (Jv.get Jv.global "document") "activeElement" in
      if not (Jv.strict_equal active (El.to_jv (el "share-name"))) then
        Dom.set_prop (el "share-name") "value" (Jv.get (get_user ()) "name");
      render_kept ();
      let spans = if peers = 0 then [] else List.map (fun user ->
          let e = Dom.el "span" in
          Dom.set_prop e "className" (Jv.of_string "user");
          ignore (Jv.call (Jv.get (El.to_jv e) "style") "setProperty" [| Jv.of_string "--color"; Jv.get user "color" |]);
          Dom.set_text e (if self user then Jstr.append (name user) (v " (you)") else name user);
          El.to_jv e) users in
      ignore (Jv.call (El.to_jv (el "share-users")) "replaceChildren"
                (Array.of_list (Jv.of_string (if peers > 0 then "Here: " else "Nobody else has the project open.") :: spans)))
    end
  end

(* The others left this one alone: offered once a page, while online *)
let offer_keep peers =
  let sh = shared_ () in
  if peers > 0 then others_before := List.filter_map (fun u -> if self u then None else Some (name u)) (users ())
  else if !peers_before > 0 && not (Jv.is_none sh) && Js.truthy (Jv.get sh "canKeep") && not (Js.truthy (Jv.get sh "kept"))
          && not !keep_declined && Js.truthy (Jv.get (Jv.get Jv.global "navigator") "onLine") then begin
    let who = if !others_before = [] then v "The others" else Jstr.concat ~sep:(v ", ") !others_before in
    Dom.set_text (el "keep-offer-text") (Jstr.append who (v " left. Keep your changes for them on the server?"));
    Dom.set_prop (el "keep-offer") "hidden" Jv.false'
  end;
  if peers > 0 then Dom.set_prop (el "keep-offer") "hidden" Jv.true';
  peers_before := peers

let start_shared ?(seed = false) () : unit Fut.or_error =
  peers_before := 0;
  keep_declined := false;
  let project = project () in
  let why what = Jstr.concat [ v "\""; str (Jv.get project "name"); v "\" is now compiled with "; what;
                               v ", chosen by another person editing it." ] in
  let sh = Jv.new' (Jv.get Collab.exports "Shared") [| project; Jv.get project "share"; Jv.obj [|
      "isOpen", Jv.callback ~arity:1 (fun path ->
          let texts = get "stateTexts" in
          Jv.of_bool (Jv.strict_equal path (get "openPath") && Js.truthy (Jv.call texts "get" [| path |])
                      && Jv.strict_equal (Jv.call texts "get" [| path |]) (Jv.call (shared_ ()) "text" [| path |])));
      "signaling", Config.get "SIGNALING_URL"; "iceServers", Config.get "ICE_SERVERS";
      "onPeers", Jv.callback ~arity:1 (fun count -> offer_keep (Jv.to_int count); render_share (); Jv.undefined);
      "mailbox", Config.get "MAILBOX_URLS";
      "onKept", Jv.callback ~arity:1 (fun state ->
          if Js.truthy state then Dom.set_prop (el "keep-offer") "hidden" Jv.true';
          if Js.truthy state && Js.truthy (Jv.get state "full") then
            notify_error (v "This shared project is too big for its changes to be kept on the server.");
          render_share ();
          Jv.undefined);
      "onAway", Jv.callback ~arity:1 (fun users ->
          notify (Jstr.concat [ v "Changes made by "; Jstr.concat ~sep:(v ", ") (List.map name (Jv.to_list Fun.id users));
                                v " while you were away are in." ]);
          refresh_authors ();
          Jv.undefined);
      "onName", Jv.callback ~arity:1 (fun name ->
          Fut.to_promise ~ok:(fun () -> Jv.undefined) (
            let* _ = Sync.await_js (Jv.call project "setName" [| name |]) in
            App_projects.render_projects ();
            ok ()));
      "onBundle", Jv.callback ~arity:1 (fun name ->
          Fut.to_promise ~ok:(fun () -> Jv.undefined) (App_projects.use_bundle (str name) (why (bundle_title (str name)))));
      "onEngine", Jv.callback ~arity:1 (fun name ->
          Fut.to_promise ~ok:(fun () -> Jv.undefined)
            (App_projects.use_engine name (why (str (Jv.call (Config.get "ENGINES") "get" [| name |])))));
    |] |] in
  set_shared sh;
  ignore (Jv.call (Jv.get sh "awareness") "on" [| Jv.of_string "change"; Jv.callback ~arity:1 (fun _ -> render_share (); Jv.undefined) |]);
  let* _ = Sync.await_js (Jv.call sh "start" [| Jv.of_bool seed |]) in
  ignore (Jv.call sh "connect" [||]);
  ok ()

(* The editor states, made again (shared or not) *)
let rebind_states () =
  ignore (call "flushEdits" [||]);
  ignore (Jv.call (get "states") "clear" [||]);
  ignore (Jv.call (get "stateTexts") "clear" [||]);
  let path = get "openPath" in
  Jv.set !js "openPath" Jv.null;
  ignore (call "openFile" [| path |])

let start_sharing () : unit Fut.or_error =
  if is_shared () || not (App_lock.held ()) then ok ()
  else begin
    ignore (call "flushEdits" [||]);
    let* _ = Sync.await_js (Jv.call (project ()) "setShare" [| Jv.call Collab.exports "newShare" [||] |]) in
    let* () = start_shared ~seed:true () in
    rebind_states ();
    render_share ();
    ok ()
  end

(* The project stays here as it is; the others keep their copy *)
let stop_sharing () : unit Fut.or_error =
  if not (is_shared ()) then ok ()
  else begin
    ignore (call "flushEdits" [||]);
    let old = shared_ () in
    set_shared Jv.null;
    let* _ = Sync.await_js (Jv.call old "clear" [||]) in
    let* _ = Sync.await_js (Jv.call (project ()) "setShare" [| Jv.null |]) in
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
  Dom.set_prop (el "keep-offer") "hidden" Jv.true';
  Fut.map (fun r ->
      (match r with
       | Ok _ -> notify (Jstr.concat [ v "Changes are kept until "; kept_until (Jv.get (shared_ ()) "kept"); v "." ])
       | Error err -> notify_error (Jstr.concat [ v "The changes cannot be kept: "; str (Jv.get (Jv.repr err) "message"); v "." ]));
      render_share ())
    (Sync.guard (fun () -> Sync.await_js (Jv.call (shared_ ()) "keep" [||])))

let open_share_dialog () =
  let dialog = share_dialog () in
  Dom.set_prop dialog "returnValue" (Jv.of_string "");
  ignore (Jv.call (El.to_jv dialog) "showModal" [||]);
  render_share ()

(* A new project starts with the example document *)
let example = ref Jv.null (* the text of the example, as seeded *)
let size () = Jv.to_int (Jv.get (files ()) "size")
let seed () : unit Fut.or_error =
  if size () > 0 then ok ()
  else
    let* r = Sync.await_js (Jv.call Jv.global "fetch" [| Jv.of_string "manual.tex" |]) in
    let* text = Sync.await_js (Jv.call r "text" [||]) in
    if size () > 0 then ok ()
    else begin
      example := text;
      ignore (Jv.call (project ()) "put" [| Jv.of_string "manual.tex"; text |]);
      ignore (call "openFile" [| Jv.of_string "manual.tex" |]);
      ok ()
    end

let author_tip_timer = ref Jv.null
let hide_author_tip () =
  ignore (Jv.call Jv.global "clearTimeout" [| !author_tip_timer |]);
  Dom.set_prop (el "author-tip") "hidden" Jv.true'

let set_pressed () = El.set_at (v "aria-pressed") (Some (v (string_of_bool !show_authors))) (el "authors")

let setup () =
  (try show_authors := not (Jv.strict_equal (Jv.call (Jv.get Jv.global "localStorage") "getItem" [| Jv.of_string "texpresso.authors" |])
                              (Jv.of_string "off"))
   with Jv.Error _ -> ());
  set_pressed ();
  Dom.on' (el "authors") Ev.click (fun _ ->
      show_authors := not !show_authors;
      (try ignore (Jv.call (Jv.get Jv.global "localStorage") "setItem"
                     [| Jv.of_string "texpresso.authors"; Jv.of_string (if !show_authors then "on" else "off") |])
       with Jv.Error _ -> ());
      set_pressed ();
      refresh_authors ());
  (* Without a pointer to hover the text, a tap shows its author's name *)
  ignore (Jv.call (El.to_jv (el "source")) "addEventListener" [| Jv.of_string "pointerup"; Jv.callback ~arity:1 (fun e ->
      hide_author_tip ();
      let target = Jv.get e "target" in
      let mark =
        if Jv.strict_equal (Jv.get e "pointerType") (Jv.of_string "mouse") || Jv.is_none (Jv.get target "closest") then Jv.null
        else Jv.call target "closest" [| Jv.of_string ".cm-author" |] in
      if Js.truthy mark then begin
        let rects = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call mark "getClientRects" [||] |]) in
        let y = Jv.to_float (Jv.get e "clientY") and x = Jv.to_float (Jv.get e "clientX") in
        let rect = match List.find_opt (fun r -> y >= Jv.to_float (Jv.get r "top") && y <= Jv.to_float (Jv.get r "bottom")) rects with
          | Some r -> r | None -> (match rects with r :: _ -> r | [] -> Jv.undefined) in
        let tip = el "author-tip" in
        Dom.set_prop tip "textContent" (Jv.get mark "title");
        let style = Jv.get (El.to_jv tip) "style" in
        ignore (Jv.call style "setProperty" [| Jv.of_string "--author"; Jv.call (Jv.get mark "style") "getPropertyValue" [| Jv.of_string "--author" |] |]);
        let inner = Jv.to_float (Jv.get Jv.global "innerWidth") in
        let num f = str (Jv.of_float f) in
        Jv.set style "left" (Jv.of_jstr (Jstr.append (num (Float.min (Float.max x 60.) (inner -. 60.))) (v "px")));
        Jv.set style "top" (Jv.of_jstr (Jstr.append (num (Jv.to_float (Jv.get rect "top") -. 4.)) (v "px")));
        Dom.set_prop tip "hidden" Jv.false';
        author_tip_timer := Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> hide_author_tip (); Jv.undefined); Jv.of_int 2000 |]
      end;
      Jv.undefined) |]);
  ignore (Jv.call (El.to_jv (el "source")) "addEventListener" [| Jv.of_string "scroll"; Jv.callback ~arity:1 (fun _ -> hide_author_tip (); Jv.undefined);
                                                                 Jv.obj [| "capture", Jv.true'; "passive", Jv.true' |] |]);
  Dom.on' (el "share-keep-button") Ev.click (fun _ ->
      if is_shared () then
        if not (Js.truthy (Jv.get (shared_ ()) "kept")) then ignore (keep_changes ())
        else if confirm "Stop keeping the changes on the server? They are deleted there for everyone; \
                         the copy in each browser stays as it is." then
          ignore (Fut.map (fun r ->
              (match r with
               | Ok _ -> ()
               | Error err -> notify_error (Jstr.concat [ v "Not stopped: "; str (Jv.get (Jv.repr err) "message"); v "." ]));
              render_share ())
              (Sync.guard (fun () -> Sync.await_js (Jv.call (shared_ ()) "stopKeeping" [||])))));
  Dom.on' (el "keep-yes") Ev.click (fun _ -> ignore (keep_changes ()));
  Dom.on' (el "keep-no") Ev.click (fun _ -> keep_declined := true; Dom.set_prop (el "keep-offer") "hidden" Jv.true');
  Dom.on' (el "share") Ev.click (fun _ -> open_share_dialog ());
  let dialog = share_dialog () in
  ignore (Jv.call (El.to_jv dialog) "addEventListener" [| Jv.of_string "close"; Jv.callback ~arity:1 (fun _ ->
      let r = Dom.get_prop dialog "returnValue" in
      if Jv.strict_equal r (Jv.of_string "share") then
        ignore (let* () = start_sharing () in open_share_dialog (); ok ())
      else if Jv.strict_equal r (Jv.of_string "stop") then ignore (confirm_stop_sharing ());
      Jv.undefined) |]);
  Dom.on' (el "share-copy") Ev.click (fun _ ->
      let link = El.to_jv (el "share-link") in
      ignore (Jv.call link "select" [||]);
      ignore (Fut.map (function
          | Ok _ -> notify (v "Link copied")
          | Error _ -> ignore (Jv.call (Jv.get Jv.global "document") "execCommand" [| Jv.of_string "copy" |]))
          (Sync.guard (fun () -> Sync.await_js (Jv.call (Jv.get (Jv.get Jv.global "navigator") "clipboard") "writeText" [| Jv.get link "value" |])))));
  ignore (Jv.call (El.to_jv (el "share-name")) "addEventListener" [| Jv.of_string "change"; Jv.callback ~arity:1 (fun e ->
      let name = Jstr.trim (Jv.to_jstr (Jv.get (Jv.get e "target") "value")) in
      if not (Jstr.is_empty name) && is_shared () then ignore (Jv.call (shared_ ()) "setUserName" [| Jv.of_jstr name |]);
      render_share ();
      Jv.undefined) |])

let exports =
  let promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) f in
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "startShared", Jv.callback ~arity:1 (fun seed -> promise (Sync.guard (fun () -> start_shared ~seed:(Js.truthy seed) ())));
    "startSharing", Jv.callback ~arity:1 (fun _ -> promise (Sync.guard start_sharing));
    "stopSharing", Jv.callback ~arity:1 (fun _ -> promise (Sync.guard stop_sharing));
    "renderShare", Jv.callback ~arity:1 (fun _ -> render_share (); Jv.undefined);
    "showAuthors", Jv.callback ~arity:1 (fun _ -> Jv.of_bool !show_authors);
    "example", Jv.callback ~arity:1 (fun _ -> !example);
    "seed", Jv.callback ~arity:1 (fun _ -> promise (Sync.guard seed));
  |]
