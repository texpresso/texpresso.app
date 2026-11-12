(* (A port of sections of the script of index.html.) *)

open Brr
open App

let put_silent path text = Project.put_text ~silent:true (project ()) path text
let next_version () =
  let v = !text_version + 1 in
  text_version := v;
  v

(* A text sent whole (after it is the text last sent: textOf) *)
let sent_whole path version =
  let data = file path in
  if Option.is_some data && Project.is_text path data then
    Option.iter (Edits.whole sent_edits path version) (App_index.text_of path)

let unsaved = Js_set.create () (* paths sent as patches, not yet in the project *)
let save_timer = ref 0

let is_ascii bytes =
  let n = Tarray.length bytes in
  let rec go i = i >= n || (Js.byte bytes i < 0x80 && go (i + 1)) in
  go 0

(* UTF-8 length of the first n UTF-16 units of s *)
let utf8_length s n =
  let bytes = ref n in
  for k = 0 to n - 1 do
    let c = Js.Str.code_at s k in
    if c >= 0x80 then begin
      if c < 0x800 then bytes := !bytes + 1
      else if c >= 0xd800 && c < 0xdc00 then bytes := !bytes + 2 (* surrogate pair: 4 bytes *)
      else if c < 0xdc00 || c >= 0xe000 then bytes := !bytes + 2
    end
  done;
  !bytes

(* UTF-8 offsets of ascending positions of a text *)
let byte_offsets doc positions ascii =
  if ascii then positions
  else begin
    let result = ref [] and chars = ref 0 and bytes = ref 0 and rest = ref positions in
    if not (List.is_empty !rest) then
      Cm.Text_chunks.iter doc (fun str ->
          let len = Jstr.length str in
          let rec take () = match !rest with
            | p :: r when p <= !chars + len -> result := (!bytes + utf8_length str (p - !chars)) :: !result; rest := r; take ()
            | _ -> () in
          take ();
          bytes := !bytes + utf8_length str len;
          chars := !chars + len;
          not (List.is_empty !rest));
    List.rev !result @ List.map (fun _ -> !bytes) !rest
  end

(* The paths of the sets, once each, in order *)
let union a b =
  let seen = Js_set.create () in
  List.filter (fun p -> if Js_set.mem seen p then false else (Js_set.add seen p; true)) (Js_set.elements a @ Js_set.elements b)

(* Save the texts sent as patches in the project, and those not sent yet
   (they stay to be sent: edited is kept), as the page leaves *)
let save_edits () =
  G.stop_timer !save_timer;
  save_timer := 0;
  List.iter (fun path ->
      match editor_state path with
      | Some state when has_file path -> put_silent path (Cm.Text.to_string (Cm.State.doc state))
      | _ -> ())
    (union unsaved edited);
  Js_set.clear unsaved

let sent_text_of path state =
  { doc = Cm.State.doc state; ascii = is_ascii (Option.get (file path)); changes = None }
let sent_text_find path = Js.Tbl.find_opt sent_texts path

(* Save the edited texts in the project; the engine gets them with the next
   sendFiles. *)
let flush_edits () =
  save_edits ();
  (match open_path () with
   | Some path when Js_map.mem states path -> Js_map.replace states path (Cm.View.state (editor ()))
   | _ -> ());
  List.iter (fun path ->
      match Js_map.find_opt states path with
      | Some state when has_file path ->
        put_silent path (Cm.Text.to_string (Cm.State.doc state));
        Js_set.add pending_put path;
        Js.Tbl.replace sent_texts path (sent_text_of path state);
        (match !the_overlay with
         | Some o -> Overlay.sent o path (Cm.State.doc state) (next_version ())
         | None -> ());
        sent_whole path (!text_version)
      | _ -> ())
    (Js_set.elements edited);
  Js_set.clear edited

(* Send the edits of files the worker has as patches, the others in full
   (with the next sendFiles). Returns true if a patch was sent. *)
let send_patches () =
  let sent = ref false in
  List.iter (fun path ->
      match editor_state path with
      | Some state when has_file path -> begin
        match sent_text_find path with
        | None -> begin
          put_silent path (Cm.Text.to_string (Cm.State.doc state));
          Js_set.add pending_put path;
          Js.Tbl.replace sent_texts path (sent_text_of path state);
          (match !the_overlay with
           | Some o -> Overlay.sent o path (Cm.State.doc state) (next_version ())
           | None -> ());
          sent_whole path (!text_version)
        end
        | Some ({ changes = Some changes; _ } as sent_text) -> begin
          let ranges = ref [] in
          Cm.Changes.iter_changes changes (fun from_a to_a _ _ inserted ->
              ranges := (from_a, to_a, Js.encode (Cm.Text.to_string inserted)) :: !ranges);
          let ranges = List.rev !ranges in
          let offsets = Array.of_list (byte_offsets sent_text.doc (List.concat_map (fun (a, b, _) -> [ a; b ]) ranges)
                                         sent_text.ascii) in
          let edits = List.mapi (fun i (_, _, text) -> offsets.(2 * i), offsets.(2 * i + 1), text) ranges in
          let version = next_version () in
          Edits.patch sent_edits path version edits;
          Engine_requests.patch (Option.get !worker) ~path ~version edits;
          sent_text.doc <- Cm.State.doc state;
          sent_text.changes <- None;
          Option.iter (fun o -> Overlay.sent o path (Cm.State.doc state) version) !the_overlay;
          Js_set.add unsaved path;
          sent := true
        end
        | Some _ -> ()
      end
      | _ -> ())
    (Js_set.elements edited);
  Js_set.clear edited;
  if !sent then begin
    G.stop_timer !save_timer;
    save_timer := G.set_timeout ~ms:1000 save_edits
  end;
  !sent

(* The engine takes a snapshot just before the cursor line. *)
let cursor_timer = ref 0
let send_cursor () =
  G.stop_timer !cursor_timer;
  match !worker, open_path () with
  | Some worker, Some path when not (El.prop El.Prop.hidden (el "source")) ->
    let state = Cm.View.state (editor ()) in
    let head = Cm.Selection.head (Cm.Selection.main (Cm.State.selection state)) in
    (* The sent text is ASCII if the current one is: patches are sent just
       after *)
    let ascii = match sent_text_find path with Some s -> s.ascii | None -> false in
    let offset = List.hd (byte_offsets (Cm.State.doc state) [ head ] ascii) in
    Engine_requests.cursor worker ~path ~offset
  | _ -> ()

(* The frames and the slide shown follow the cursor and the edits *)
let slides_timer = ref 0
let on_slides_edit ?(from_preview = false) () =
  G.stop_timer !slides_timer;
  if not from_preview then App_tags.cursor_moved ();
  slides_timer := G.set_timeout ~ms:300 (fun () ->
      if Option.equal Js.Str.equal (main ()) (open_path ()) then App_slides.update_slides ();
      App_slides.update_frames ();
      App_slides.follow ();
      ignore (App_tags.mark_cursor ()))

(* from_preview: placed by a click or a drag on the preview, which shows it
   already (the preview does not scroll under the pointer) *)
let on_cursor from_preview =
  App_slides.paged := false;
  App_outline.when_idle "outline-mark" App_outline.mark;
  (* The caret follows at once, kept on screen *)
  if not from_preview then App_tags.cursor_moved ();
  if App_tags.show_cursor () && Option.is_some (App_index.tag_index ()) then App_tags.mark_cursor ();
  G.stop_timer !cursor_timer;
  cursor_timer := G.set_timeout ~ms:300 (fun () -> send_cursor (); on_slides_edit ~from_preview ())

let non_ascii = Js.re {|[^\x00-\x7f]|}
let on_edit changes =
  last_edit := performance_now ();
  App_slides.paged := false;
  App_slides.follow_pending := true;
  on_slides_edit ();
  (match open_path () with
   | Some path -> begin
       Js_set.add edited path;
       match sent_text_find path with
       | Some sent_text ->
         sent_text.changes <- Some (match sent_text.changes with Some before -> Cm.Changes.compose before changes | None -> changes);
         if sent_text.ascii then
           Cm.Changes.iter_changes changes (fun _ _ _ _ inserted ->
               if Js.test non_ascii (Cm.Text.to_string inserted) then sent_text.ascii <- false)
       | None -> ()
     end
   | None -> ());
  App_compile.request_compile ();
  Option.iter Overlay.update !the_overlay

(* Changes made outside of the editor (uploads, renames...) *)
let watch_project () =
  Project.on_change (project ()) (fun change ->
      let put = change.put and remove = change.remove in
      let forget path =
        Js_set.remove edited path;
        Js.Tbl.remove sent_texts path;
        Js_set.remove unsaved path in
      List.iter (fun path ->
          Js_set.add pending_put path;
          Js_set.remove pending_remove path;
          forget path;
          sent_whole path (next_version ());
          if is_open path then App_views.save_view ();
          if Js_map.remove states path && is_open path then hooks.open_file (Some path) None None)
        put;
      List.iter (fun path ->
          Js_set.add pending_remove path;
          Js_set.remove pending_put path;
          ignore (Js_map.remove states path);
          forget path)
        remove;
      (* The engine cannot forget a file: start again *)
      if not (List.is_empty remove) || change.main_changed then need_restart := true;
      let open_ = open_path () in
      if (match open_ with Some o -> List.exists (Js.Str.equal o) remove | None -> false)
      || (Option.is_none open_ && not (List.is_empty put)) then begin
        let p = project () in
        let target = match Project.main p with Some m -> Some m | None -> List.nth_opt (Project.paths p) 0 in
        hooks.open_file target None None
      end;
      App_files.render_files ();
      App_files.render_main_select ();
      App_slides.update_slides ();
      App_compile.request_compile ())

let setup () =
  ignore (Ev.listen Ev.visibilitychange (fun _ ->
      if Js.Str.equal (Document.visibility_state G.document) Document.Visibility_state.hidden && not !leaving then begin
        save_edits ();
        ignore (Project.flush (project ()))
      end) (Document.as_target G.document))

let () =
  hooks.save_edits <- save_edits;
  hooks.flush_edits <- flush_edits;
  hooks.send_cursor <- send_cursor;
  hooks.sent_whole <- sent_whole;
  hooks.send_patches <- send_patches
