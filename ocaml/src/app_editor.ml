(* The edits of the editor and the engine: the texts the worker has, so
   that changes are sent as patches; the edits saved in the project; the
   cursor sent to the engine; what an edit or a move of the cursor starts;
   the changes of the project made outside of the editor.

   The editor, its states, the path open, the overlay and the version of
   the texts sent stay the script's for now (editor, states, openPath,
   overlay, textVersion, edited, sentTexts).

   (A port of sections of the script of index.html.) *)

open Brr
open App

let open_path () = get "openPath"
let edited () = get "edited"
let sent_texts () = get "sentTexts"
let states () = get "states"
let has_file p = Jv.to_bool (Jv.call (files ()) "has" [| p |])
let file p = Jv.call (files ()) "get" [| p |]
let set_has s x = Jv.to_bool (Jv.call s "has" [| x |])
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])
let set_timeout f ms = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_int ms |]
let list_of iterable = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| iterable |])
let overlay () = get "overlay"
let next_version () =
  let v = Jv.to_int (get "textVersion") + 1 in
  Jv.set !js "textVersion" (Jv.of_int v);
  v

(* A text sent whole (after it is the text last sent: textOf) *)
let sent_whole path version =
  let data = file path in
  if not (Jv.is_undefined data) && Project.is_text (Jv.to_jstr path) data then
    ignore (Jv.call (get "sentEdits") "whole" [| path; Jv.of_int version; App_tags.text_of path |])

let unsaved = Jv.new' (Jv.get Jv.global "Set") [||] (* paths sent as patches, not yet in the project *)
let save_timer = ref Jv.null

let is_ascii bytes =
  let n = Jv.to_int (Jv.get bytes "length") in
  let rec go i = i >= n || (Jv.to_int (Jv.Jarray.get bytes i) < 0x80 && go (i + 1)) in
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
    let iter = Jv.call doc "iter" [||] in
    let continue = ref true in
    while !continue && !rest <> [] do
      if Js.truthy (Jv.get (Jv.call iter "next" [||]) "done") then continue := false
      else begin
        let str = Jv.to_jstr (Jv.get iter "value") in
        let len = Jstr.length str in
        let rec take () = match !rest with
          | p :: r when p <= !chars + len -> result := (!bytes + utf8_length str (p - !chars)) :: !result; rest := r; take ()
          | _ -> () in
        take ();
        bytes := !bytes + utf8_length str len;
        chars := !chars + len
      end
    done;
    List.rev !result @ List.map (fun _ -> !bytes) !rest
  end

let editor_state path = call "editorState" [| path |]

(* Save the texts sent as patches in the project, and those not sent yet
   (they stay to be sent: edited is kept), as the page leaves *)
let save_edits () =
  clear_timeout !save_timer;
  save_timer := Jv.null;
  let paths = Jv.new' (Jv.get Jv.global "Set") [| Jv.call (Jv.of_list Fun.id (list_of unsaved)) "concat" [| Jv.call (Jv.get Jv.global "Array") "from" [| edited () |] |] |] in
  List.iter (fun path ->
      let state = editor_state path in
      if Js.truthy state && has_file path then
        ignore (Jv.call (project ()) "put" [| path; Jv.call (Jv.get state "doc") "toString" [||]; Jv.obj [| "silent", Jv.true' |] |]))
    (list_of paths);
  ignore (Jv.call unsaved "clear" [||])

let sent_text_of path state =
  Jv.obj [| "doc", Jv.get state "doc"; "ascii", Jv.of_bool (is_ascii (file path)); "changes", Jv.null |]

(* Save the edited texts in the project; the engine gets them with the next
   sendFiles. *)
let flush_edits () =
  save_edits ();
  let path = open_path () and states = states () in
  if Js.truthy path && set_has states path then ignore (Jv.call states "set" [| path; Jv.get (editor ()) "state" |]);
  List.iter (fun path ->
      let state = Jv.call states "get" [| path |] in
      if Js.truthy state && has_file path then begin
        ignore (Jv.call (project ()) "put" [| path; Jv.call (Jv.get state "doc") "toString" [||]; Jv.obj [| "silent", Jv.true' |] |]);
        ignore (Jv.call (get "pendingPut") "add" [| path |]);
        ignore (Jv.call (sent_texts ()) "set" [| path; sent_text_of path state |]);
        let o = overlay () in
        if not (Jv.is_none o) then ignore (Jv.call o "sent" [| path; Jv.get state "doc"; Jv.of_int (next_version ()) |]);
        sent_whole path (Jv.to_int (get "textVersion"))
      end)
    (list_of (edited ()));
  ignore (Jv.call (edited ()) "clear" [||])

(* Send the edits of files the worker has as patches, the others in full
   (with the next sendFiles). Returns true if a patch was sent. *)
let send_patches () =
  let sent = ref false in
  List.iter (fun path ->
      let state = editor_state path and sent_text = Jv.call (sent_texts ()) "get" [| path |] in
      if Js.truthy state && has_file path then begin
        if Jv.is_none sent_text then begin
          ignore (Jv.call (project ()) "put" [| path; Jv.call (Jv.get state "doc") "toString" [||]; Jv.obj [| "silent", Jv.true' |] |]);
          ignore (Jv.call (get "pendingPut") "add" [| path |]);
          ignore (Jv.call (sent_texts ()) "set" [| path; sent_text_of path state |]);
          let o = overlay () in
          if not (Jv.is_none o) then ignore (Jv.call o "sent" [| path; Jv.get state "doc"; Jv.of_int (next_version ()) |]);
          sent_whole path (Jv.to_int (get "textVersion"))
        end else if Js.truthy (Jv.get sent_text "changes") then begin
          let ranges = ref [] in
          ignore (Jv.call (Jv.get sent_text "changes") "iterChanges" [| Jv.callback ~arity:5 (fun from_a to_a _ _ inserted ->
              ranges := (Jv.to_int from_a, Jv.to_int to_a, Tarray.to_jv (Js.encode (Jv.to_jstr (Jv.call inserted "toString" [||])))) :: !ranges;
              Jv.undefined) |]);
          let ranges = List.rev !ranges in
          let offsets = Array.of_list (byte_offsets (Jv.get sent_text "doc") (List.concat_map (fun (a, b, _) -> [ a; b ]) ranges)
                                         (Js.truthy (Jv.get sent_text "ascii"))) in
          let edits = Jv.of_list Fun.id (List.mapi (fun i (_, _, text) ->
              Jv.of_list Fun.id [ Jv.of_int offsets.(2 * i); Jv.of_int offsets.(2 * i + 1); text ]) ranges) in
          let version = next_version () in
          ignore (Jv.call (get "sentEdits") "patch" [| path; Jv.of_int version; edits |]);
          ignore (Jv.call !App_compile.worker "postMessage" [|
              Jv.obj [| "cmd", Jv.of_string "patch"; "path", path; "edits", edits; "version", Jv.of_int version |];
              Jv.of_list (fun (_, _, text) -> Jv.get text "buffer") ranges |]);
          Jv.set sent_text "doc" (Jv.get state "doc");
          Jv.set sent_text "changes" Jv.null;
          let o = overlay () in
          if not (Jv.is_none o) then ignore (Jv.call o "sent" [| path; Jv.get state "doc"; Jv.of_int version |]);
          ignore (Jv.call unsaved "add" [| path |]);
          sent := true
        end
      end)
    (list_of (edited ()));
  ignore (Jv.call (edited ()) "clear" [||]);
  if !sent then begin
    clear_timeout !save_timer;
    save_timer := set_timeout save_edits 1000
  end;
  !sent

(* The engine takes a snapshot just before the cursor line. *)
let cursor_timer = ref Jv.null
let send_cursor () =
  clear_timeout !cursor_timer;
  let path = open_path () in
  if Js.truthy !App_compile.worker && Js.truthy path && not (Js.truthy (Dom.get_prop (el "source") "hidden")) then begin
    let state = Jv.get (editor ()) "state" in
    let head = Jv.to_int (Jv.get (Jv.get (Jv.get state "selection") "main") "head") in
    (* The sent text is ASCII if the current one is: patches are sent just
       after *)
    let sent_text = Jv.call (sent_texts ()) "get" [| path |] in
    let ascii = not (Jv.is_none sent_text) && Js.truthy (Jv.get sent_text "ascii") in
    let offset = List.hd (byte_offsets (Jv.get state "doc") [ head ] ascii) in
    ignore (Jv.call !App_compile.worker "postMessage" [| Jv.obj [| "cmd", Jv.of_string "cursor"; "path", path; "offset", Jv.of_int offset |] |])
  end

(* The frames and the slide shown follow the cursor and the edits *)
let slides_timer = ref Jv.null
let on_slides_edit ?(from_preview = false) () =
  clear_timeout !slides_timer;
  if not from_preview then App_tags.cursor_moved := true;
  slides_timer := set_timeout (fun () ->
      if Jv.strict_equal (open_path ()) (Jv.get (project ()) "main") then App_slides.update_slides ();
      App_slides.update_frames ();
      App_slides.follow ();
      ignore (App_tags.mark_cursor ())) 300

(* from_preview: placed by a click or a drag on the preview, which shows it
   already (the preview does not scroll under the pointer) *)
let on_cursor from_preview =
  App_slides.paged := false;
  App_outline.when_idle "outline-mark" App_outline.mark;
  (* The caret follows at once, kept on screen *)
  if not from_preview then App_tags.cursor_moved := true;
  if App_tags.show_cursor () && not (Jv.is_null (App_tags.tag_index ())) then ignore (App_tags.mark_cursor ());
  clear_timeout !cursor_timer;
  cursor_timer := set_timeout (fun () -> send_cursor (); on_slides_edit ~from_preview ()) 300

let non_ascii = Js.re {|[^\x00-\x7f]|}
let on_edit changes =
  App_compile.last_edit := performance_now ();
  App_slides.paged := false;
  App_slides.follow_pending := true;
  on_slides_edit ();
  let path = open_path () in
  if Js.truthy path then begin
    ignore (Jv.call (edited ()) "add" [| path |]);
    let sent_text = Jv.call (sent_texts ()) "get" [| path |] in
    if Js.truthy sent_text then begin
      let before = Jv.get sent_text "changes" in
      Jv.set sent_text "changes" (if Js.truthy before then Jv.call before "compose" [| changes |] else changes);
      if Js.truthy (Jv.get sent_text "ascii") then
        ignore (Jv.call changes "iterChanges" [| Jv.callback ~arity:5 (fun _ _ _ _ inserted ->
            if Js.test non_ascii (Jv.to_jstr (Jv.call inserted "toString" [||])) then Jv.set sent_text "ascii" Jv.false';
            Jv.undefined) |])
    end
  end;
  App_compile.request_compile ();
  let o = overlay () in
  if not (Jv.is_none o) then ignore (Jv.call o "update" [||])

(* Changes made outside of the editor (uploads, renames...) *)
let watch_project () =
  ignore (Jv.call (project ()) "onChange" [| Jv.callback ~arity:1 (fun change ->
      let list k = let l = Jv.get change k in if Jv.is_undefined l then [] else Jv.to_list Fun.id l in
      let put = list "put" and remove = list "remove" and main = Jv.get change "main" in
      let pending_put = get "pendingPut" and pending_remove = get "pendingRemove" in
      let forget path =
        ignore (Jv.call (edited ()) "delete" [| path |]);
        ignore (Jv.call (sent_texts ()) "delete" [| path |]);
        ignore (Jv.call unsaved "delete" [| path |]) in
      List.iter (fun path ->
          ignore (Jv.call pending_put "add" [| path |]);
          ignore (Jv.call pending_remove "delete" [| path |]);
          forget path;
          sent_whole path (next_version ());
          if Jv.strict_equal path (open_path ()) then App_views.save_view ();
          if Jv.to_bool (Jv.call (states ()) "delete" [| path |]) && Jv.strict_equal path (open_path ()) then
            App_views.open_file path Jv.null Jv.null)
        put;
      List.iter (fun path ->
          ignore (Jv.call pending_remove "add" [| path |]);
          ignore (Jv.call pending_put "delete" [| path |]);
          ignore (Jv.call (states ()) "delete" [| path |]);
          forget path)
        remove;
      (* The engine cannot forget a file: start again *)
      if remove <> [] || not (Jv.is_undefined main) then App_compile.need_restart := true;
      let open_ = open_path () in
      if List.exists (Jv.strict_equal open_) remove || (not (Js.truthy open_) && put <> []) then begin
        let p = project () in
        let m = Jv.get p "main" in
        let target = if not (Jv.is_none m) then m
          else let first = Jv.Jarray.get (Jv.call p "paths" [||]) 0 in if Jv.is_none first then Jv.null else first in
        App_views.open_file target Jv.null Jv.null
      end;
      App_files.render_files ();
      App_files.render_main_select ();
      App_slides.update_slides ();
      App_compile.request_compile ();
      Jv.undefined) |])

let setup () =
  ignore (Jv.call (Jv.get Jv.global "document") "addEventListener" [| Jv.of_string "visibilitychange"; Jv.callback ~arity:1 (fun _ ->
      if Jv.strict_equal (Jv.get (Jv.get Jv.global "document") "visibilityState") (Jv.of_string "hidden") && not !leaving then begin
        save_edits ();
        ignore (Jv.call (project ()) "flush" [||])
      end;
      Jv.undefined) |])

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "watchProject", Jv.callback ~arity:1 (fun _ -> watch_project (); Jv.undefined);
    "sentWhole", Jv.callback ~arity:2 (fun path version -> sent_whole path (Jv.to_int version); Jv.undefined);
    "byteOffsets", Jv.callback ~arity:3 (fun doc positions ascii ->
        Jv.of_list Jv.of_int (byte_offsets doc (Jv.to_list Jv.to_int positions) (Js.truthy ascii)));
    "saveEdits", Jv.callback ~arity:1 (fun _ -> save_edits (); Jv.undefined);
    "flushEdits", Jv.callback ~arity:1 (fun _ -> flush_edits (); Jv.undefined);
    "sendPatches", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (send_patches ()));
    "sendCursor", Jv.callback ~arity:1 (fun _ -> send_cursor (); Jv.undefined);
    "onCursor", Jv.callback ~arity:1 (fun p -> on_cursor (Js.truthy p); Jv.undefined);
    "onEdit", Jv.callback ~arity:1 (fun changes -> on_edit changes; Jv.undefined);
  |]
