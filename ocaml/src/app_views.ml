(* The view of each text file, so that it opens where it was left: in this
   tab, the exact scroll position (while the text is the same); in the
   project (meta.views, kept across reloads), its first line on screen and
   its cursor. Opening a file, and the preview of files that are not text.

   The editor's states and the path open stay the script's (states,
   openPath).

   (A port of a section of the script of index.html.) *)

open Brr
open App

(* The path of the file open, or null *)
let open_path_js () = Js.nullable Jv.of_jstr (open_path ())

let scrolls = Jv.new' (Jv.get Jv.global "Map") [||] (* path → { effect, doc } *)
let view_timer = ref Jv.null
let source_hidden () = Js.truthy (Dom.get_prop (el "source") "hidden")
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])
let meta () = (project ()).meta
let scroll_into_view pos o = Jv.call (Cm.get "EditorView") "scrollIntoView" [| Jv.of_int pos; Jv.obj o |]
let line_of doc n = Jv.call doc "line" [| Jv.of_int (max 1 (min n (Jv.to_int (Jv.get doc "lines")))) |]

let save_view () =
  clear_timeout !view_timer;
  view_timer := Jv.null;
  let ed = editor () and path = open_path_js () in
  if Js.truthy path && not (source_hidden ()) && Jv.to_int (Jv.get (Jv.get ed "scrollDOM") "clientHeight") <> 0 then begin
    let state = Jv.get ed "state" in
    let doc = Jv.get state "doc" in
    ignore (Jv.call scrolls "set" [| path; Jv.obj [| "effect", Jv.call ed "scrollSnapshot" [||]; "doc", doc |] |]);
    let height = Jv.to_float (Jv.get (Jv.call (Jv.get ed "scrollDOM") "getBoundingClientRect" [||]) "top")
                 -. Jv.to_float (Jv.get ed "documentTop") +. 1. in
    let block = Jv.call ed "lineBlockAtHeight" [| Jv.of_float height |] in
    let top = Jv.to_int (Jv.get (Jv.call doc "lineAt" [| Jv.get block "from" |]) "number") in
    let head = Jv.to_int (Jv.get (Jv.get (Jv.get state "selection") "main") "head") in
    let views = Jv.get (meta ()) "views" in
    let old = if Jv.is_none views then Jv.undefined else Jv.get' views (Jv.to_jstr path) in
    if not (Js.truthy old && Jv.strict_equal (Jv.get old "top") (Jv.of_int top) && Jv.strict_equal (Jv.get old "head") (Jv.of_int head)) then begin
      let fresh = Jv.obj [||] in
      if not (Jv.is_none views) then
        List.iter (fun e ->
            let p = Jv.Jarray.get e 0 in
            if has_file (Jv.to_jstr p) then Jv.set' fresh (Jv.to_jstr p) (Jv.Jarray.get e 1))
          (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| views |]));
      Jv.set' fresh (Jv.to_jstr path) (Jv.obj [| "top", Jv.of_int top; "head", Jv.of_int head |]);
      Project.set_meta (project ()) (Jv.obj [| "views", fresh |])
    end
  end

(* fresh: the state was just made (its cursor is the saved one) *)
let restore_view path fresh =
  let ed = editor () in
  let doc = Jv.get (Jv.get ed "state") "doc" in
  let scroll = Jv.call scrolls "get" [| path |] in
  if not (Jv.is_none scroll) && Jv.strict_equal (Jv.get scroll "doc") doc then
    ignore (Jv.call ed "dispatch" [| Jv.obj [| "effects", Jv.get scroll "effect" |] |])
  else
    let views = Jv.get (meta ()) "views" in
    let view = if Jv.is_none views then Jv.undefined else Jv.get' views (Jv.to_jstr path) in
    if not (Js.truthy view) then
      ignore (Jv.call ed "dispatch" [| Jv.obj [| "effects", scroll_into_view 0 [| "y", Jv.of_string "start" |] |] |])
    else begin
      let top = Jv.get (line_of doc (Jv.to_int (Jv.get view "top"))) "from" in
      ignore (Jv.call ed "dispatch" [| Jv.obj [|
          "selection", (if fresh then Jv.obj [| "anchor", Jv.of_int (min (Jv.to_int (Jv.get view "head")) (Jv.to_int (Jv.get doc "length"))) |]
                        else Jv.undefined);
          "effects", scroll_into_view (Jv.to_int top) [| "y", Jv.of_string "start"; "yMargin", Jv.of_int 0 |] |] |])
    end

(* Preview of files that are not text *)
let binary_url = ref Jv.null
let image_types = [ "png", "image/png"; "jpg", "image/jpeg"; "jpeg", "image/jpeg"; "gif", "image/gif"; "webp", "image/webp" ]
let show_binary path data =
  let box = el "binary" in
  if Js.truthy !binary_url then ignore (Jv.call (Jv.get Jv.global "URL") "revokeObjectURL" [| !binary_url |]);
  binary_url := Jv.null;
  Dom.set_text box (if Js.truthy path
                    then Jstr.append (str path) (Jstr.append (v ": ") (Jstr.append (Jv.to_jstr (Jv.call (Jv.of_float (Jv.to_float (Jv.get data "length") /. 1024.)) "toFixed" [| Jv.of_int 1 |])) (v " KiB.")))
                    else v "No file selected.");
  if Js.truthy path then begin
    let p = Jv.to_jstr path in
    let ext = Jstr.to_string (Project.extension p) in
    match List.assoc_opt ext image_types with
    | Some type_ ->
      let img = Dom.el "img" in
      binary_url := Jv.call (Jv.get Jv.global "URL") "createObjectURL"
          [| Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Fun.id [ data ]; Jv.obj [| "type", Jv.of_string type_ |] |] |];
      Dom.set_prop img "src" !binary_url;
      El.append_children box [ img ]
    | None ->
      if ext = "pdf" then
        ignore (Fut.map (function
            | Some (drawable : Images.drawable) when Jv.strict_equal (open_path_js ()) path ->
              ignore (Jv.call (El.to_jv box) "append" [| drawable.source |])
            | _ -> ())
            (Images.get (viewer ()).images (Jv.to_string path) 1 1.5))
      else if App_files.archive_kind p data then
        ignore (Fut.map (function
            | Error err ->
              ignore (Jv.call (El.to_jv box) "append" [| Jv.of_jstr (Jstr.concat [ v " Cannot read the archive: "; str (Jv.get (Jv.repr err) "message"); v "." ]) |])
            | Ok files ->
              if Jv.strict_equal (open_path_js ()) path then begin
                let button = Dom.el "button" in
                Dom.set_text button (v "Extract…");
                Dom.on' button Ev.click (fun _ -> ignore (App_files.extract_zip p));
                let list = Dom.el "ul" in
                Dom.set_prop list "className" (Jv.of_string "zip-list");
                El.set_children list (List.map (fun (name, _) -> let li = Dom.el "li" in Dom.set_text li name; li) files);
                ignore (Jv.call (El.to_jv box) "append" [| Jv.of_string (Printf.sprintf " %d file(s). " (List.length files));
                                                           El.to_jv button; El.to_jv list |])
              end)
            (Zip.read_archive p (Tarray.of_jv data)))
  end

(* (column: in bytes from 1, as the engine has it) *)
let open_file path line column =
  let has p = has_file (Jv.to_jstr p) in
  let path = if Js.truthy path && not (has path) then Jv.null else path in
  let current = open_path_js () in
  if Js.truthy path && not (Jv.strict_equal path current) then App_files.open_dirs_of (Jv.to_jstr path);
  let switched = not (Jv.strict_equal path current) in
  if Js.truthy current && switched then save_view ();
  let ed = editor () and states = states in
  if Js.truthy current && Jv.to_bool (Jv.call states "has" [| current |]) then
    ignore (Jv.call states "set" [| current; Jv.get ed "state" |]);
  the_open_path := (let p = path in if Jv.is_none p then None else Some (Jv.to_jstr p));
  Project.set_meta (project ()) (Jv.obj [| "open", path |]);
  Dom.set_text (el "file-title") (if Jv.is_none path then v "No file" else str path);
  let data = if Js.truthy path then file (Jv.to_jstr path) else None in
  let text = Js.truthy path && Project.is_text (Jv.to_jstr path) data in
  Dom.set_prop (el "source") "hidden" (Jv.of_bool (not text));
  Dom.set_prop (el "binary") "hidden" (Jv.of_bool text);
  if text then begin
    let fresh = not (Jv.to_bool (Jv.call states "has" [| path |])) in
    ignore (Jv.call ed "setState" [| state_of (Jv.to_jstr path) |]);
    ignore (Jv.call ed "dispatch" [| Jv.obj [| "effects", Jv.of_list Fun.id [
        Jv.call ((Lazy.force editor_theme)) "reconfigure" [| if Js.truthy (call "isDark" [||]) then Cm.get "oneDark" else Jv.of_list Fun.id [] |];
        Jv.call ((Lazy.force editor_keys)) "reconfigure" [| !App_settings.keys |];
        Jv.call ((Lazy.force editor_spell)) "reconfigure" [| App_spelling.spell_for path |] ] |] |]);
    if Js.truthy line then begin
      let doc = Jv.get (Jv.get ed "state") "doc" in
      let at = line_of doc (Jv.to_int line) in
      let pos = Jv.to_int (Jv.get at "from")
                + (if Js.truthy column then min (Complete.from_bytes (Jv.to_jstr (Jv.get at "text")) (Jv.to_int column - 1)) (Jv.to_int (Jv.get at "length")) else 0) in
      ignore (Jv.call ed "dispatch" [| Jv.obj [| "selection", Jv.obj [| "anchor", Jv.of_int pos |];
                                                 "effects", scroll_into_view pos [| "y", Jv.of_string "center" |] |] |])
    end else if switched || fresh then restore_view path fresh;
    ignore (Jv.call ed "focus" [||]);
    ignore (call "sendCursor" [||])
  end else show_binary path (match data with Some d -> Tarray.to_jv d | None -> Jv.undefined);
  App_files.render_files ();
  App_slides.update_frames ();
  App_slides.follow ();
  App_tags.cursor_moved := true;
  ignore (App_tags.mark_cursor ())

let setup () =
  let ed = editor () in
  ignore (Jv.call (Jv.get ed "scrollDOM") "addEventListener" [| Jv.of_string "scroll"; Jv.callback ~arity:1 (fun _ ->
      clear_timeout !view_timer;
      view_timer := Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> save_view (); Jv.undefined); Jv.of_int 500 |];
      Jv.undefined); Jv.obj [| "passive", Jv.true' |] |]);
  ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string "pagehide"; Jv.callback ~arity:1 (fun _ -> save_view (); Jv.undefined) |]);
  ignore (Jv.call (Jv.get Jv.global "document") "addEventListener" [| Jv.of_string "visibilitychange"; Jv.callback ~arity:1 (fun _ ->
      if Js.truthy (Jv.get (Jv.get Jv.global "document") "hidden") then save_view (); Jv.undefined) |])

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "saveView", Jv.callback ~arity:1 (fun _ -> save_view (); Jv.undefined);
    "openFile", Jv.callback ~arity:3 (fun path line column -> open_file path line column; Jv.undefined);
  |]
