(* The chat of a shared project: its messages are in the Yjs document of the
   project (the array "chat"), so they travel with the files: at once to
   those who have it open, later to the others (from whoever has it open
   then, or from the mailbox when the room is kept). A message may point to
   a place of a text file, the cursor or the selection, as Yjs relative
   positions, which follow the edits; a click on it selects the place in the
   editor. *)

open Brr
open App

module J = Json_value

let max_messages = 500 (* the oldest are dropped beyond *)
let quote_length = 80

let now = Js_date.now
let time = Js_date.time
let day = Js_date.date

(* The array of the messages of the shared project, and what listens to it *)
type chat = { sh : Collab.shared; messages : Yjs.Json_array.t; observer : Yjs.Json_array.observer; on_users : Yjs.listener }
let current : chat option ref = ref None
(* The place attached to the message being written *)
let attached : J.t option ref = ref None

let pane () = Option.get (Dom.query (el "feedback-dialog") ".pane[data-tab=chat]")
let q sel = Option.get (Dom.query (pane ()) sel)
let tab_button () = Option.get (Dom.query (el "feedback-dialog") ".tabs [data-tab=chat]")
let hidden = El.Prop.hidden

(* Whether the chat is in sight: the panel open, not collapsed, at the chat *)
let shown () =
  let dialog = el "feedback-dialog" in
  Dom_more.is_open dialog && not (El.class' (v "collapsed") dialog)
  && (match Dom.data dialog "tab" with Some t -> Jstr.equal t (v "chat") | None -> false)

(* A message: { id, at, uid, user: { name, color }, text, place } *)
let uid m = J.text (J.get m "uid")
let me_in sh m = Js.Str.equal (uid m) (Collab.member_id sh.Collab.share)
let messages c = Yjs.Json_array.to_list c.messages
let at m = J.as_float (J.get m "at")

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
      Local_storage.set_item (read_key c) (Jstr.of_float last);
      show_unread ();
      !render_ref ()
    end
  | _ -> ()

(* A user: their name and color (as text) *)
type user = { name : Jstr.t; color : Jstr.t }
let user_of_message m = let u = J.get m "user" in { name = J.text (J.get u "name"); color = J.text (J.get u "color") }

(* The people, by their id in the project (Collab.member_id): their name and color now, as
   those online show them, else as their last message *)
let people c =
  let t = Js.Strings.create 8 in
  List.iter (fun m -> Js.Strings.replace t (Jstr.to_string (uid m)) (user_of_message m)) (messages c);
  List.iter (fun u -> match Collab_protocol.user_uid u with
      | Some uid -> Js.Strings.replace t (Jstr.to_string uid)
                      { name = Collab_protocol.User.name u; color = Collab_protocol.User.color u }
      | None -> ())
    (Collab.users c.sh);
  t
let user_of people m = match Js.Strings.find_opt people (Jstr.to_string (uid m)) with Some u -> u | None -> user_of_message m
let names_of people =
  String.concat "\n" (List.sort String.compare (Js.Strings.fold (fun uid u acc ->
      (uid ^ " " ^ Jstr.to_string u.name ^ " " ^ Jstr.to_string u.color) :: acc) people []))
let names_shown = ref ""

(* {1 Places} *)

let spaces = Js.re ~flags:"g" {|\s+|}

(* The place of the cursor or the selection in the editor, if in a text
   file of the shared project: { path, from, to, line, quote } *)
let place_here () =
  match !current, open_path () with
  | Some c, Some path when not (El.prop hidden (el "source")) ->
    (match Collab.text c.sh path with
     | None -> None
     | Some text ->
       let state = Cm.View.state (editor ()) in
       let main = Cm.Selection.main (Cm.State.selection state) in
       let from = Cm.Selection.from main and to_ = Cm.Selection.to_ main in
       let doc = Cm.State.doc state in
       let line = Cm.Text.line_at doc from in
       let quote =
         if from = to_ then Cm.Text.slice_string doc line.from line.to_
         else Cm.Text.slice_string doc from to_ in
       let quote = Jstr.trim (Js.replace spaces ~by:" " quote) in
       let quote = if Jstr.length quote > quote_length then Jstr.append (Js.Str.slice quote 0 quote_length) (v "…") else quote in
       let rel at assoc = Yjs.Relative_position.of_index text at ~assoc in
       Some (J.obj [ "path", J.of_jstr path; "from", rel from 0; "to", rel to_ (-1);
                     "line", J.of_int line.number; "quote", J.of_jstr quote ]))
  | _ -> None

(* Where a place is now: its offsets in its file, if they still exist *)
let resolve c place =
  let abs k =
    let json = J.get place k in
    if J.is_none json then None else Yjs.Relative_position.index c.sh.sdoc json in
  match abs "from", abs "to" with
  | Some from, Some to_ -> Some (from, Int.max from to_)
  | Some from, None -> Some (from, from)
  | _ -> None

let label_of place =
  Jstr.concat [ v "📍 "; J.text (J.get place "path"); v ":"; J.text (J.get place "line");
                (let q = J.text (J.get place "quote") in if Jstr.is_empty q then Jstr.empty else Jstr.concat [ v " “"; q; v "”" ]) ]

(* The place selected in the editor, the preview following *)
let go_to place =
  match !current with
  | None -> ()
  | Some c ->
    let path = J.as_jstr (J.get place "path") in
    if not (has_file path) then notify (Jstr.append path (v " is no longer in the project."))
    else begin
      open_file path;
      App_layout.reveal "edit";
      match resolve c place with
      | None -> notify (v "This place was deleted since.")
      | Some (from, to_) ->
        let ed = editor () in
        let len = Cm.Text.length (Cm.State.doc (Cm.View.state ed)) in
        let from = Int.min from len and to_ = Int.min to_ len in
        Cm.View.dispatch ed ~anchor:from ~head:to_ ~effects:[ Cm.View.scroll_into_view ~y:"center" from ]
          ~user_event:"select.chat";
        Cm.View.focus ed;
        send_cursor ()
    end

let show_attached () =
  let box = q ".attached" in
  El.set_prop hidden (Option.is_none !attached) box;
  Option.iter (fun p -> Dom.set_text (Option.get (Dom.query box "span")) (label_of p)) !attached

(* {1 Messages} *)

let scroll_top = El.Prop.float (v "scrollTop")

let render () =
  let log = q ".log" in
  match !current with
  | None -> El.set_children log []
  | Some c ->
    let at_bottom = El.scroll_h log -. El.scroll_y log -. El.inner_h log < 40. in
    let items = messages c in
    let people = people c in
    names_shown := names_of people;
    let fresh = !fresh_after in
    fresh_after := Float.infinity;
    let last_day = ref None in
    let els = List.concat_map (fun m ->
        let at = at m in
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
          let who = Dom.el ~cls:"who" ~text:user.name "span" in
          El.set_inline_style (v "--color") user.color who;
          El.append_children b [ who ]
        end;
        El.append_children b [ El.txt (J.text (J.get m "text")) ];
        let place = J.get m "place" in
        if J.truthy place then begin
          let p = Dom.el ~cls:"place" ~text:(label_of place) "button" in
          El.set_prop (El.Prop.jstr (v "type")) (v "button") p;
          El.set_prop El.Prop.title (v "Show this place in the editor") p;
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
    if at_bottom then El.set_prop scroll_top (El.scroll_h log) log

let send text =
  match !current with
  | None -> ()
  | Some c ->
    let user = Collab.get_user () in
    let m = J.obj [
        "id", J.of_jstr (Collab_protocol.random_uuid ());
        "at", J.of_float (now ()); "uid", J.of_jstr (Collab.member_id c.sh.share);
        "user", J.obj [ "name", J.of_jstr (Collab_protocol.User.name user); "color", J.of_jstr (Collab_protocol.User.color user) ];
        "text", J.of_jstr text;
        "place", (match !attached with Some p -> p | None -> J.null) ] in
    Yjs.Doc.transact c.sh.sdoc (fun () ->
        Yjs.Json_array.push c.messages [ m ];
        let n = Yjs.Json_array.length c.messages in
        if n > max_messages then Yjs.Json_array.delete c.messages 0 (n - max_messages));
    attached := None;
    show_attached ();
    let log = q ".log" in
    El.set_prop scroll_top (El.scroll_h log) log

(* New messages of the others: counted until read, and told *)
let arrived c ~local ~added =
  if not local then begin
    let others = List.filter (is_new c) (added ()) in
    if shown () then mark_read ()
    else if not (List.is_empty others) then begin
      let m = List.nth others (List.length others - 1) in
      let text = J.text (J.get m "text") in
      let text = if Jstr.length text > 60 then Jstr.append (Js.Str.slice text 0 60) (v "…") else text in
      notify (Jstr.concat [ (user_of (people c) m).name; v ": "; text ]);
      !App_assistance.blink_buttons ()
    end
  end

(* Shared or not: the tab, its button *)
let changed () =
  let sh = shared () in
  (match !current with
   | Some c when (match sh with Some s -> s != c.sh | None -> true) ->
     Yjs.Json_array.unobserve c.messages c.observer;
     Yjs.Awareness.off_change c.sh.sawareness c.on_users;
     current := None
   | _ -> ());
  (match sh, !current with
   | Some sh, None ->
     let messages = Yjs.Json_array.get sh.sdoc "chat" in
     let observer = Yjs.Json_array.observe messages (fun ~local ~added ->
         Option.iter (fun c -> arrived c ~local ~added) !current; render (); show_unread ()) in
     (* (someone renamed: their messages too) *)
     let on_users = Yjs.Awareness.on_change sh.sawareness (fun () ->
         Option.iter (fun c -> if names_of (people c) <> !names_shown then render ()) !current) in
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

let contextmenu : Ev.Mouse.t Ev.type' = Ev.Type.create (v "contextmenu")

let setup () =
  let form = q ".compose" in
  let input = Dom_more.form_element form "message" in
  let send_button = q ".send" in
  let fit () =
    Dom.style input "height" "auto";
    Dom.style input "height" (Dom.px (El.scroll_h input +. 2.));
    El.set_prop (El.Prop.bool (v "disabled")) (Jstr.is_empty (Jstr.trim (El.prop El.Prop.value input))) send_button in
  Dom.on' input Ev.input (fun _ -> fit ());
  Dom.on' input Ev.keydown (fun e ->
      let k = Ev.as_type e in
      if Jstr.equal (Ev.Keyboard.key k) (v "Enter") && not (Ev.Keyboard.shift_key k)
         && not (Ev.Keyboard.is_composing k) then begin
        Ev.prevent_default e;
        Dom_more.request_submit form
      end);
  Dom.on' form Dom.submit (fun e ->
      Ev.prevent_default e;
      let text = Jstr.trim (El.prop El.Prop.value input) in
      if not (Jstr.is_empty text) then begin
        El.set_prop El.Prop.value Jstr.empty input;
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
  Dom_more.on_attributes (el "feedback-dialog") [ "open"; "class"; "data-tab" ] mark_read;
  (* The menu of the editor, in a shared project: send the place *)
  let ed = editor () in
  Dom.on' (Cm.View.content_dom ed) contextmenu (fun e ->
      if not (Ev.default_prevented e) && Option.is_some !current then begin
        Ev.prevent_default e;
        (* (a click outside the selection puts the cursor there first) *)
        let x = Ev.Mouse.client_x (Ev.as_type e) and y = Ev.Mouse.client_y (Ev.as_type e) in
        let main = Cm.Selection.main (Cm.State.selection (Cm.View.state ed)) in
        (match Cm.View.pos_at_coords ed ~x ~y with
         | Some pos when pos < Cm.Selection.from main || pos > Cm.Selection.to_ main -> Cm.View.dispatch ed ~anchor:pos
         | _ -> ());
        let text = not (Jstr.is_empty (App_tags.selected_text ())) and read_only = Cm.state_read_only (Cm.View.state ed) in
        let run action () = Cm.View.focus ed; App_tags.edit action () in
        App_files.open_file_menu
          ([ Some ((if text then "Send the selection to the chat" else "Send this place to the chat"), send_place); None ]
           @ (if text && not read_only then [ Some ("Cut", run "cut") ] else [])
           @ (if text then [ Some ("Copy", run "copy") ] else [])
           @ (if read_only then [] else [ Some ("Paste", run "paste") ]))
          x y
      end);
  chat_place := Some send_place;
  render_ref := render;
  App_assistance.chat_unread := (fun () -> match !current with Some c -> unread c | None -> 0);
  shared_changed := changed;
  changed ()
