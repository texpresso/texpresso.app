(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok
let query name = Json_value.of_int (snd (List.find (fun (n, _) -> String.equal n name) Complete.query))
let doc () = Cm.State.doc (Cm.View.state (editor ()))

(* The fields of the answer, null without an engine (or after 3 s) *)
let questions : (Json_value.t -> unit) Js.Ints.t = Js.Ints.create 8
let question_id = ref 0
let ask question : Json_value.t Fut.t =
  match !worker with
  | None -> Fut.return Json_value.null
  | Some worker ->
    incr question_id;
    let qid = !question_id in
    let answer, set = Fut.create () in
    Js.Ints.replace questions qid set;
    Engine_requests.query worker ~qid question;
    ignore (G.set_timeout ~ms:3000 (fun () ->
        if Js.Ints.mem questions qid then begin
          Js.Ints.remove questions qid;
          set Json_value.null
        end));
    answer
let answered o =
  let qid = Json_value.as_int (Json_value.get o "qid") in
  (match Js.Ints.find_opt questions qid with Some f -> f (Json_value.get o "fields") | None -> ());
  Js.Ints.remove questions qid

let tex_file = Js.re ~flags:"i" {|\.(tex|sty|cls|ltx|dtx|bbx|cbx|def)$|}
let is_tex_file path = Js.test tex_file (Option.value path ~default:Jstr.empty)

(* The \label{NAME} of the TeX files, as edited *)
let label_re = Js.re ~flags:"g" {|\\label\{([^}\n]+)\}|}
let tex_name = Js.re ~flags:"i" {|\.tex$|}
let document_labels () =
  let labels = ref [] in
  List.iter (fun (path, data) ->
      if Js.test tex_name path then begin
        let text =
          if is_open path then Cm.Text.to_string (doc ())
          else match Js_map.find_opt states path with
            | Some st -> Cm.Text.to_string (Cm.State.doc st)
            | None -> if Project.is_text path (Some data) then Project.decode_text data else Jstr.empty in
        List.iteri (fun i line ->
            Array.iter (fun m ->
                labels := { Complete.label = Option.get (Js.group m 1); file = path; line = i + 1 } :: !labels)
              (Js.match_all label_re line))
          (Jstr.cuts ~sep:(v "\n") text)
      end)
    (Project.entries (project ()));
  List.rev !labels

(* Completion (complete.ml): the control sequences the engine has at the
   cursor, the arguments of \begin, \ref, \cite, \usepackage... *)
let tex_complete = lazy (Complete.tex_completion ~ask ~path:open_path ~labels:document_labels
                           ~files:App_preview.bundle_names)

let path_json = function Some p -> Json_value.of_jstr p | None -> Json_value.null

(* Whether the document loads the package at that line of the file open
   (LaTeX defines \ver@NAME.sty) *)
let package_loaded ?path name line =
  let path = match path with Some p -> Some p | None -> open_path () in
  let arg = Jstr.concat [ v "ver@"; name; v ".sty" ] in
  Fut.map (fun fields ->
      Json_value.truthy fields && Json_value.length fields > 0 && Json_value.equal_jstr (Json_value.nth fields 0) arg)
    (ask (Json_value.obj [ "kind", query "prefix"; "path", path_json path; "line", Json_value.of_int line;
                           "column", Json_value.of_int 0; "arg", Json_value.of_jstr arg; "flag", Json_value.of_int 0 ]))

let primitive_re = Js.re "primitive" and format_re = Js.re "format"

(* The hint of the control sequence or environment (hints.ml), from where
   the engine has it defined (without an engine, as LaTeX does) *)
let hint_at state (target : Hints.target option) : Hints.hint option Fut.or_error =
  match target with
  | None -> ok None
  | Some { Hints.from; environment = Some env; _ } ->
    let line = Cm.Text.line_at (Cm.State.doc state) from in
    let* fields = Fut.map Result.ok
        (ask (Json_value.obj [ "kind", query "environments"; "path", path_json (open_path ());
                               "line", Json_value.of_int line.number; "column", Json_value.of_int (from - line.from);
                               "arg", Json_value.of_jstr env ])) in
    let where = ref (if Json_value.truthy fields then Some (Hints.defined_in (v "?")) else None) in
    let n = if Json_value.is_none fields then 0 else Json_value.length fields in
    let i = ref 0 in
    while !i + 5 <= n do
      if Json_value.equal_jstr (Json_value.nth fields !i) env then begin
        let path = Json_value.nth fields (!i + 2) in
        where := Some (Hints.defined_in (if Json_value.is_none path then Jstr.empty else Json_value.text path))
      end;
      i := !i + 5
    done;
    Hints.hint_for ~kind:"environments" env !where
  | Some { Hints.from; to_; environment = None } ->
    let* def = Fut.map Result.ok (Complete.definition_at state (from + 1) ask (Option.get (open_path ()))) in
    match def with
    | Some { Complete.name; _ } when Jstr.is_empty name -> ok None
    | _ ->
      let where = match def with
        | None -> None
        | Some { Complete.defined = `At (path, _, _); _ } -> Some (Hints.defined_in path)
        | Some { Complete.defined = `Not reason; _ } ->
          if Js.test primitive_re reason then Some { (Hints.defined_in Jstr.empty) with Hints.primitive = true }
          else if Js.test format_re reason then Some (Hints.defined_in Jstr.empty)
          else
            let line = (Cm.Text.line_at (Cm.State.doc state) from).number in
            Some { (Hints.defined_in (v "?")) with
                   Hints.undefined = Js.Str.equal reason (v "undefined");
                   loaded = (fun name -> Fut.map Result.ok (package_loaded name line)) } in
      let name = match def with
        | Some { Complete.name; _ } -> name
        | None -> Cm.State.slice_doc state from to_ in
      Hints.hint_for name where

let scroll_to view at =
  Cm.View.dispatch ~anchor:at ~effects:[ Cm.View.scroll_into_view ~y:"center" at ] view
let line_of doc n = Cm.Text.line doc (Int.max 1 (Int.min n (Cm.Text.lines doc)))
(* The position of a column in bytes of a line *)
let at_column doc (line : Cm.Text.line) column =
  line.from + Int.min (Complete.from_bytes (Cm.Text.slice_string doc line.from line.to_) column) (line.to_ - line.from)

(* A definition in a file of the distribution: shown read only *)
let definition_view : Cm.View.t option ref = ref None
let show_bundle_file ~name ~path ~line:def_line ~column =
  let file = Jstr.slice ~start:(Jstr.length (v "bundle://")) path in
  let defined_in () = notify (Jstr.concat [ name; v ": defined in "; file; v (Printf.sprintf ", line %d." def_line) ]) in
  Fut.map (fun data ->
      match data with
      | None -> defined_in ()
      | Some data ->
        let doc = Project.decode_text data in
        Option.iter Cm.Editing.destroy !definition_view;
        let dialog = el "definition-dialog" in
        let close_keys = List.map (fun key -> Cm.Keymap.binding key (fun _ -> Dom_more.close dialog; true)) [ "Escape"; "Alt-," ] in
        let view = Cm.View.create ~parent:(el "definition-view") (Cm.State.create ~doc (Cm.Extension.list [
            (* (Escape closes, also with a selection; Alt+, as from a definition) *)
            Cm.Extension.highest (Cm.Keymap.of_ close_keys);
            Cm.Extension.export "basicSetup"; Cm.Setup.stex ();
            Cm.Setup.read_only true; Cm.Extension.export "lineWrapping";
            (if is_dark () then Cm.Extension.export "oneDark" else Cm.Extension.list []) ])) in
        definition_view := Some view;
        let named = not (Jstr.is_empty name) in
        Dom.set_text (el "definition-title")
          (Jstr.concat [ (if named then Jstr.append name (v " in ") else Jstr.empty); file; v (Printf.sprintf ", line %d" def_line) ]);
        if named then
          Fut.await (Hints.hint_for name (Some (Hints.defined_in path))) (function
              | Ok (Some { Hints.package = Some pkg; _ }) when Dom_more.is_open dialog ->
                let a = Dom.el "a" in
                El.set_at (Jstr.v "href") (Some pkg.docs) a;
                El.set_at (Jstr.v "target") (Some (v "_blank")) a;
                El.set_at (Jstr.v "rel") (Some (v "noopener")) a;
                Dom.set_text a (Jstr.append (v "documentation of ") pkg.pname);
                El.append_children (el "definition-title") [ a ]
              | _ -> ());
        Dom_more.show_modal dialog;
        let vdoc = Cm.State.doc (Cm.View.state view) in
        let line = line_of vdoc def_line in
        let at = at_column vdoc line column in
        let end_ = Int.min line.to_ (at + Jstr.length name) in
        Cm.View.dispatch ~anchor:at ~head:end_ ~effects:[ Cm.View.scroll_into_view ~y:"center" at ] view;
        Cm.View.focus view)
    (Prefetch.get App_preview.bundle_files (Jstr.to_string file))

(* Go to the definition of the control sequence at the cursor (F12, Alt+.),
   as the engine knows it: in a file of the project, or shown from the
   distribution; Alt+, comes back *)
let definition_stack : (Jstr.t * int) list ref = ref [] (* path, pos before each jump: the last first *)
let can_go_back () = not (List.is_empty !definition_stack)
let go_to_definition pos : unit Fut.t =
  match open_path () with
  | None -> Fut.return ()
  | Some _ when El.prop El.Prop.hidden (el "source") -> Fut.return ()
  | Some path ->
    let ed = editor () in
    let state = Cm.View.state ed in
    let pos = match pos with Some p -> p | None -> Cm.Selection.head (Cm.Selection.main (Cm.State.selection state)) in
    Fut.bind (Complete.definition_at state pos ask path) (function
        | None -> notify (v "The definitions are known once the engine has started."); Fut.return ()
        | Some { name; defined = `Not reason } ->
          notify (if not (Jstr.is_empty name) then Jstr.concat [ name; v ": "; reason; v "." ]
                  else v "No control sequence here.");
          Fut.return ()
        | Some { name; defined = `At (def_path, line, column) } ->
          if Jstr.starts_with ~prefix:(v "bundle://") def_path then show_bundle_file ~name ~path:def_path ~line ~column
          else if not (has_file def_path) then begin
            notify (Jstr.concat [ name; v ": defined in "; def_path; v (Printf.sprintf ", line %d." line) ]);
            Fut.return ()
          end else begin
            definition_stack := (path, pos) :: !definition_stack;
            if List.length !definition_stack > 100 then
              definition_stack := List.filteri (fun i _ -> i < 100) !definition_stack;
            open_file ~line def_path;
            let doc = doc () in
            scroll_to (editor ()) (at_column doc (line_of doc line) column);
            Fut.return ()
          end)

let go_back () =
  match !definition_stack with
  | [] -> false
  | (path, pos) :: rest ->
    definition_stack := rest;
    if has_file path then begin
      open_file path;
      scroll_to (editor ()) (Int.min pos (Cm.Text.length (doc ())))
    end;
    true

(* The future determined first *)
let first a b =
  let f, set = Fut.create () in
  let decided = ref false in
  let decide x = if not !decided then begin decided := true; set x end in
  Fut.await a decide;
  Fut.await b decide;
  f

let cs_re = Js.re ~flags:"gu" {|\\(?:[\p{L}@_:]+|[^\p{L}\s])|}
let contextmenu : Ev.Mouse.t Ev.type' = Ev.Type.create (v "contextmenu")
let close : Ev.Type.void Ev.type' = Ev.Type.void (v "close")

let setup () =
  let dialog = el "definition-dialog" in
  Dom.on' (el "definition-close") Ev.click (fun _ -> Dom_more.close dialog);
  Dom.on' dialog close (fun _ ->
      Option.iter Cm.Editing.destroy !definition_view;
      definition_view := None;
      Cm.View.focus (editor ()));
  (* On a control sequence, the menu of the editor offers its definition *)
  let ed = editor () in
  Dom.on' (Cm.View.content_dom ed) contextmenu (fun e ->
      if not (Ev.default_prevented e) && is_tex_file (open_path ()) then begin
        let m = Ev.as_type e in
        let x = Ev.Mouse.client_x m and y = Ev.Mouse.client_y m in
        match Cm.View.pos_at_coords ed ~x ~y with
        | None -> ()
        | Some pos ->
          let state = Cm.View.state ed in
          let doc = Cm.State.doc state in
          let line = Cm.Text.line_at doc pos in
          let col = pos - line.from in
          let matches = Js.match_all cs_re (Cm.Text.slice_string doc line.from line.to_) in
          let whole m = Option.value (Js.group m 0) ~default:Jstr.empty in
          match Array.find_opt (fun m ->
              let i = Regexp.Result.start_index m in
              i <= col && col <= i + Js.Str.length (whole m)) matches with
          | None -> ()
          | Some m ->
            Ev.prevent_default e;
            let text = not (Jstr.is_empty (App_tags.selected_text ())) and read_only = Cm.Editing.read_only state in
            let run action () = Cm.View.focus ed; App_tags.edit action () in
            let at = line.from + Regexp.Result.start_index m + 1 in
            (* (the menu does not wait for the engine) *)
            let timeout = Fut.map (fun () -> Ok None) (Fut.tick ~ms:300) in
            let cs = Jstr.to_string (whole m) in
            Fut.await (first (hint_at state (Hints.hint_target_at state at)) timeout) (function
              | Error _ -> ()
              | Ok hint ->
                App_files.open_file_menu
                  ([ Some ("Go to the definition of " ^ cs, fun () -> ignore (go_to_definition (Some at))) ]
                   @ (match hint with
                      | Some { Hints.package = Some pkg; _ } ->
                        [ Some ("Documentation of " ^ Jstr.to_string pkg.pname, fun () ->
                              ignore (Window.open' ~name:(v "_blank") ~features:(v "noopener") G.window pkg.docs)) ]
                      | _ -> [])
                   @ [ None ]
                   @ (if text && not read_only then [ Some ("Cut", run "cut") ] else [])
                   @ (if text then [ Some ("Copy", run "copy") ] else [])
                   @ (if read_only then [] else [ Some ("Paste", run "paste") ]))
                  x y)
      end)

let () =
  hooks.ask_engine <- ask;
  hooks.show_bundle_file <- (fun ~name ~path ~line ~column -> ignore (show_bundle_file ~name ~path ~line ~column));
  hooks.package_loaded <- (fun name line path -> package_loaded ~path name line)
