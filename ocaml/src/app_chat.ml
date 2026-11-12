(* The chat of a shared project: its messages are in the Yjs document of the
   project (the array "chat"), so they travel with the files: at once to
   those who have it open, later to the others (from whoever has it open
   then, or from the mailbox when the room is kept). A message may point to
   a place of a text file, the cursor or the selection, as Yjs relative
   positions, which follow the edits; a click on it selects the place in the
   editor. *)

open Brr
open App
open App_jv

let max_messages = 500 (* the oldest are dropped beyond *)
let quote_length = 80

let y () = Cm_jv.get "Y"
let now () = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "now" [||])
let date at = Jv.new' (Jv.get Jv.global "Date") [| Jv.of_float at |]
let time at = Jv.to_jstr (Jv.call (date at) "toLocaleTimeString"
                            [| Jv.undefined; Jv.obj [| "hour", Jv.of_string "2-digit"; "minute", Jv.of_string "2-digit" |] |])
let day at = Jv.to_jstr (Jv.call (date at) "toLocaleDateString" [||])

(* The array of the messages of the shared project, and what listens to it *)
type chat = { sh : Collab.shared; messages : Jv.t; observer : Jv.t; on_users : Jv.t }
let current : chat option ref = ref None
(* The place attached to the message being written *)
let attached : Jv.t option ref = ref None

let pane () = Option.get (Dom.query (el "feedback-dialog") ".pane[data-tab=chat]")
let q sel = Option.get (Dom.query (pane ()) sel)
let tab_button () = Option.get (Dom.query (el "feedback-dialog") ".tabs [data-tab=chat]")

(* Whether the chat is in sight: the panel open, not collapsed, at the chat *)
let shown () =
  let dialog = el "feedback-dialog" in
  Js.truthy (Dom.get_prop dialog "open") && not (El.class' (v "collapsed") dialog)
  && Jv.strict_equal (Jv.get (Dom.get_prop dialog "dataset") "tab") (Jv.of_string "chat")

let me_in sh m = Js.Str.equal (str (Jv.get m "uid")) (Collab.member_id sh.Collab.share)
let messages c = Jv.to_list Fun.id (Jv.call c.messages "toArray" [||])
let at m = Jv.to_float (Jv.get m "at")

(* Read up to: the time of the last message seen in this browser, per room
   (messages loaded again from the browser's copy are not new) *)
let read_key c = "texpresso.chat.read." ^ Jstr.to_string c.sh.share.room
let read_upto c = match Local_storage.get_item (read_key c) with Some s -> Js.number s | None -> 0.
let is_new c m = not (me_in c.sh m) && at m > read_upto c
let unread c = List.length (List.filter (is_new c) (messages c))

let show_unread () =
  let n = match !current with Some c -> unread c | None -> 0 in
  Dom.set_text (tab_button ()) (v (if n = 0 then "Chat" else Printf.sprintf "Chat (%d)" n));
  App_assistance.refresh_buttons ()

(* The messages read when the chat came in sight (after this time) are
   highlighted once, by the next rendering *)
let fresh_after = ref Float.infinity
let render_ref = ref (fun () -> ())
let mark_read () =
  match !current with
  | Some c when shown () ->
    let last = List.fold_left (fun a m -> Float.max a (at m)) (read_upto c) (messages c) in
    if last > read_upto c then begin
      fresh_after := read_upto c;
      (try Local_storage.set_item (read_key c) (Jstr.of_float last) with Jv.Error _ -> ());
      show_unread ();
      !render_ref ()
    end
  | _ -> ()

(* The people, by their id in the project (Collab.member_id): their name and color now, as
   those online show them, else as their last message *)
let people c =
  let t = Js.Strings.create 8 in
  List.iter (fun m -> Js.Strings.replace t (Jstr.to_string (str (Jv.get m "uid"))) (Jv.get m "user")) (messages c);
  List.iter (fun u -> let uid = Jv.get u "uid" in if Js.truthy uid then Js.Strings.replace t (Jv.to_string uid) u)
    (List.map Collab_protocol.User.to_jv (Collab.users c.sh));
  t
let user_of people m = Option.value (Js.Strings.find_opt people (Jstr.to_string (str (Jv.get m "uid")))) ~default:(Jv.get m "user")
let names_of people =
  String.concat "\n" (List.sort String.compare (Js.Strings.fold (fun uid u acc ->
      (uid ^ " " ^ Jstr.to_string (str (Jv.get u "name")) ^ " " ^ Jstr.to_string (str (Jv.get u "color"))) :: acc) people []))
let names_shown = ref ""

(* {1 Places} *)

(* The place of the cursor or the selection in the editor, if in a text
   file of the shared project *)
let place_here () =
  match !current, open_path () with
  | Some c, Some path when not (Js.truthy (Dom.get_prop (el "source") "hidden")) ->
    let text = Js.nullable Yjs.Text.to_jv (Collab.text c.sh path) in
    if Jv.is_none text then None
    else begin
      let state = Jv.get (editor ()) "state" in
      let main = Jv.get (Jv.get state "selection") "main" in
      let from = Jv.to_int (Jv.get main "from") and to_ = Jv.to_int (Jv.get main "to") in
      let doc = Jv.get state "doc" in
      let line = Jv.call doc "lineAt" [| Jv.of_int from |] in
      let quote =
        if from = to_ then Jv.to_jstr (Jv.get line "text")
        else Jv.to_jstr (Jv.call doc "sliceString" [| Jv.of_int from; Jv.of_int to_ |]) in
      let quote = Jstr.trim (Js.replace (Js.re ~flags:"g" {|\s+|}) ~by:" " quote) in
      let quote = if Jstr.length quote > quote_length then Jstr.append (Js.Str.slice quote 0 quote_length) (v "…") else quote in
      let rel at assoc = Jv.call (y ()) "relativePositionToJSON"
          [| Jv.call (y ()) "createRelativePositionFromTypeIndex" [| text; Jv.of_int at; Jv.of_int assoc |] |] in
      Some (Jv.obj [| "path", Jv.of_jstr path; "from", rel from 0; "to", rel to_ (-1);
                      "line", Jv.get line "number"; "quote", Jv.of_jstr quote |])
    end
  | _ -> None

(* Where a place is now: its offsets in its file, if they still exist *)
let resolve c place =
  let abs k =
    let json = Jv.get place k in
    if Jv.is_none json then None
    else
      let a = Jv.call (y ()) "createAbsolutePositionFromRelativePosition"
          [| Jv.call (y ()) "createRelativePositionFromJSON" [| json |]; Yjs.Doc.to_jv c.sh.sdoc |] in
      if Jv.is_none a then None else Some (Jv.to_int (Jv.get a "index")) in
  match abs "from", abs "to" with
  | Some from, Some to_ -> Some (from, Int.max from to_)
  | Some from, None -> Some (from, from)
  | _ -> None

let label_of place =
  Jstr.concat [ v "📍 "; str (Jv.get place "path"); v ":"; str (Jv.get place "line");
                (let q = str (Jv.get place "quote") in if Jstr.is_empty q then Jstr.empty else Jstr.concat [ v " “"; q; v "”" ]) ]

(* The place selected in the editor, the preview following *)
let go_to place =
  match !current with
  | None -> ()
  | Some c ->
    let path = Jv.to_jstr (Jv.get place "path") in
    if not (has_file path) then notify (Jstr.append path (v " is no longer in the project."))
    else begin
      open_file path;
      App_layout.reveal "edit";
      match resolve c place with
      | None -> notify (v "This place was deleted since.")
      | Some (from, to_) ->
        let ed = editor () in
        let len = Jv.to_int (Jv.get (Jv.get (Jv.get ed "state") "doc") "length") in
        let from = Int.min from len and to_ = Int.min to_ len in
        ignore (Jv.call ed "dispatch" [| Jv.obj [|
            "selection", Jv.obj [| "anchor", Jv.of_int from; "head", Jv.of_int to_ |];
            "effects", Jv.call (Cm_jv.get "EditorView") "scrollIntoView" [| Jv.of_int from; Jv.obj [| "y", Jv.of_string "center" |] |];
            "userEvent", Jv.of_string "select.chat" |] |]);
        ignore (Jv.call ed "focus" [||]);
        send_cursor ()
    end

let show_attached () =
  let box = q ".attached" in
  Dom.set_prop box "hidden" (Jv.of_bool (Option.is_none !attached));
  Option.iter (fun p -> Dom.set_text (Option.get (Dom.query box "span")) (label_of p)) !attached

(* {1 Messages} *)

let render () =
  let log = q ".log" in
  match !current with
  | None -> El.set_children log []
  | Some c ->
    let at_bottom =
      let f k = Jv.to_float (Dom.get_prop log k) in
      f "scrollHeight" -. f "scrollTop" -. f "clientHeight" < 40. in
    let items = messages c in
    let people = people c in
    names_shown := names_of people;
    let fresh = !fresh_after in
    fresh_after := Float.infinity;
    let last_day = ref None in
    let els = List.concat_map (fun m ->
        let at = Jv.to_float (Jv.get m "at") in
        let d = day at in
        let mark =
          if Option.equal Js.Str.equal (Some d) !last_day then []
          else begin
            last_day := Some d;
            [ Dom.el ~cls:"day" ~text:(if Js.Str.equal d (day (now ())) then v "Today" else d) "div" ]
          end in
        let mine = me_in c.sh m in
        let b = Dom.el ~cls:(if mine then "msg me" else "msg them") "div" in
        if not mine && at > fresh then El.set_class (v "fresh") true b;
        let user = user_of people m in
        if not mine then begin
          let who = Dom.el ~cls:"who" ~text:(str (Jv.get user "name")) "span" in
          ignore (Jv.call (Jv.get (El.to_jv who) "style") "setProperty" [| Jv.of_string "--color"; Jv.get user "color" |]);
          El.append_children b [ who ]
        end;
        El.append_children b [ El.txt (str (Jv.get m "text")) ];
        let place = Jv.get m "place" in
        if Js.truthy place then begin
          let p = Dom.el ~cls:"place" ~text:(label_of place) "button" in
          Dom.set_prop p "type" (Jv.of_string "button");
          Dom.set_prop p "title" (Jv.of_string "Show this place in the editor");
          Dom.on' p Ev.click (fun _ -> go_to place);
          El.append_children b [ p ]
        end;
        El.append_children b [ Dom.el ~cls:"meta" ~text:(time at) "span" ];
        mark @ [ b ])
        items in
    let els = if List.is_empty els
      then [ Dom.el ~cls:"note" ~text:(v "Write to the people editing this project. Messages stay with it: those away read them when they come back.") "div" ]
      else els in
    El.set_children log els;
    if at_bottom then Dom.set_prop log "scrollTop" (Dom.get_prop log "scrollHeight")

let send text =
  match !current with
  | None -> ()
  | Some c ->
    let user = Collab_protocol.User.to_jv (Collab.get_user ()) in
    let m = Jv.obj [|
        "id", Jv.call (Jv.get Jv.global "crypto") "randomUUID" [||];
        "at", Jv.of_float (now ()); "uid", Jv.of_jstr (Collab.member_id c.sh.share);
        "user", Jv.obj [| "name", Jv.get user "name"; "color", Jv.get user "color" |];
        "text", Jv.of_jstr text;
        "place", (match !attached with Some p -> p | None -> Jv.null) |] in
    ignore (Jv.call (Yjs.Doc.to_jv c.sh.sdoc) "transact" [| Jv.callback ~arity:1 (fun _ ->
        ignore (Jv.call c.messages "push" [| Jv.of_list Fun.id [ m ] |]);
        let n = Jv.to_int (Jv.get c.messages "length") in
        if n > max_messages then ignore (Jv.call c.messages "delete" [| Jv.of_int 0; Jv.of_int (n - max_messages) |]);
        Jv.undefined) |]);
    attached := None;
    show_attached ();
    let log = q ".log" in
    Dom.set_prop log "scrollTop" (Dom.get_prop log "scrollHeight")

(* New messages of the others: counted until read, and told *)
let arrived c event =
  let txn = Jv.get event "transaction" in
  if not (Js.truthy (Jv.get txn "local")) then begin
    let added = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.get (Jv.get event "changes") "added" |]) in
    let added = List.concat_map (fun item -> Jv.to_list Fun.id (Jv.call (Jv.get item "content") "getContent" [||])) added in
    let others = List.filter (is_new c) added in
    if shown () then mark_read ()
    else if not (List.is_empty others) then begin
      let m = List.nth others (List.length others - 1) in
      let text = str (Jv.get m "text") in
      let text = if Jstr.length text > 60 then Jstr.append (Js.Str.slice text 0 60) (v "…") else text in
      notify (Jstr.concat [ str (Jv.get (user_of (people c) m) "name"); v ": "; text ]);
      !App_assistance.blink_buttons ()
    end
  end

(* Shared or not: the tab, its button *)
let changed () =
  let sh = shared () in
  (match !current with
   | Some c when (match sh with Some s -> s != c.sh | None -> true) ->
     ignore (Jv.call c.messages "unobserve" [| c.observer |]);
     ignore (Jv.call (Yjs.Awareness.to_jv c.sh.sawareness) "off" [| Jv.of_string "change"; c.on_users |]);
     current := None
   | _ -> ());
  (match sh, !current with
   | Some sh, None ->
     let messages = Jv.call (Yjs.Doc.to_jv sh.sdoc) "getArray" [| Jv.of_string "chat" |] in
     let observer = Jv.callback ~arity:2 (fun event _ ->
         Option.iter (fun c -> arrived c event) !current; render (); show_unread (); Jv.undefined) in
     ignore (Jv.call messages "observe" [| observer |]);
     (* (someone renamed: their messages too) *)
     let on_users = Jv.callback ~arity:2 (fun _ _ ->
         Option.iter (fun c -> if names_of (people c) <> !names_shown then render ()) !current; Jv.undefined) in
     ignore (Jv.call (Yjs.Awareness.to_jv sh.sawareness) "on" [| Jv.of_string "change"; on_users |]);
     current := Some { sh; messages; observer; on_users }
   | _ -> ());
  if Option.is_none !current then begin attached := None; show_attached () end;
  show_unread ();
  render ();
  Option.iter (fun (p : Feedback.panel) -> p.enable "chat" (Option.is_some !current)) !the_panel

(* The place of the editor attached to a new message, the chat open *)
let send_place () =
  match place_here () with
  | None -> notify (v "Put the cursor in a text file of the project first.")
  | Some p ->
    attached := Some p;
    show_attached ();
    open_panel "chat"

let setup () =
  let form = q ".compose" in
  let input = El.of_jv (Jv.get (Dom.get_prop form "elements") "message") in
  let send_button = q ".send" in
  let fit () =
    Dom.style input "height" "auto";
    Dom.style input "height" (Dom.px (Jv.to_float (Dom.get_prop input "scrollHeight") +. 2.));
    Dom.set_prop send_button "disabled" (Jv.of_bool (Jstr.is_empty (Jstr.trim (Jv.to_jstr (Dom.get_prop input "value"))))) in
  Dom.on' input Ev.input (fun _ -> fit ());
  Dom.on' input Ev.keydown (fun e ->
      if Jstr.equal (Ev.Keyboard.key (Ev.as_type e)) (v "Enter") && not (Ev.Keyboard.shift_key (Ev.as_type e))
         && not (Js.truthy (Jv.get (Ev.to_jv e) "isComposing")) then begin
        Ev.prevent_default e;
        ignore (Jv.call (El.to_jv form) "requestSubmit" [||])
      end);
  Dom.on' form Dom.submit (fun e ->
      Ev.prevent_default e;
      let text = Jstr.trim (Jv.to_jstr (Dom.get_prop input "value")) in
      if not (Jstr.is_empty text) then begin
        Dom.set_prop input "value" (Jv.of_string "");
        fit ();
        send text
      end);
  Dom.on' (q ".attach") Ev.click (fun _ ->
      match place_here () with
      | None -> notify (v "Put the cursor in a text file of the project first.")
      | Some p -> attached := Some p; show_attached (); El.set_has_focus true input);
  Dom.on' (q ".attached .drop") Ev.click (fun _ -> attached := None; show_attached ());
  Dom.on' (q ".attached span") Ev.click (fun _ -> Option.iter go_to !attached);
  (* Read once in sight *)
  let dialog = el "feedback-dialog" in
  let observer = Jv.new' (Jv.get Jv.global "MutationObserver") [| Jv.callback ~arity:1 (fun _ -> mark_read (); Jv.undefined) |] in
  ignore (Jv.call observer "observe" [| El.to_jv dialog; Jv.obj [| "attributes", Jv.true'; "attributeFilter", Jv.of_list Jv.of_string [ "open"; "class"; "data-tab" ] |] |]);
  (* The menu of the editor, in a shared project: send the place *)
  let ed = editor () in
  ignore (Jv.call (Jv.get ed "contentDOM") "addEventListener" [| Jv.of_string "contextmenu"; Jv.callback ~arity:1 (fun e ->
      if not (Js.truthy (Jv.get e "defaultPrevented")) && Option.is_some !current then begin
        ignore (Jv.call e "preventDefault" [||]);
        (* (a click outside the selection puts the cursor there first) *)
        let state = Jv.get ed "state" in
        let pos = Jv.call ed "posAtCoords" [| Jv.obj [| "x", Jv.get e "clientX"; "y", Jv.get e "clientY" |] |] in
        let main = Jv.get (Jv.get state "selection") "main" in
        if not (Jv.is_null pos) && (Jv.to_int pos < Jv.to_int (Jv.get main "from") || Jv.to_int pos > Jv.to_int (Jv.get main "to")) then
          ignore (Jv.call ed "dispatch" [| Jv.obj [| "selection", Jv.obj [| "anchor", pos |] |] |]);
        let text = not (Jstr.is_empty (App_tags.selected_text ())) and read_only = Js.truthy (Jv.get (Jv.get ed "state") "readOnly") in
        let run action () = ignore (Jv.call ed "focus" [||]); App_tags.edit action () in
        App_files.open_file_menu
          ([ Some ((if text then "Send the selection to the chat" else "Send this place to the chat"), send_place); None ]
           @ (if text && not read_only then [ Some ("Cut", run "cut") ] else [])
           @ (if text then [ Some ("Copy", run "copy") ] else [])
           @ (if read_only then [] else [ Some ("Paste", run "paste") ]))
          (Jv.to_float (Jv.get e "clientX")) (Jv.to_float (Jv.get e "clientY"))
      end;
      Jv.undefined) |]);
  chat_place := Some send_place;
  render_ref := render;
  App_assistance.chat_unread := (fun () -> match !current with Some c -> unread c | None -> 0);
  shared_changed := changed;
  changed ()
