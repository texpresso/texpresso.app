(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok
let doc () = Cm.State.doc (Cm.View.state (editor ()))

(* The fields of the answer, None without an engine (or after 3 s): asked
   by app_compile.ml *)
let ask = App_compile.ask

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
let citations : (Jstr.t -> (Jstr.t * Jstr.t * (unit -> unit)) list) ref = ref (fun _ -> [])
let tex_complete = lazy (Complete.when_idle := App_outline.when_idle;
                         Complete.tex_completion ~citations:(fun prefix -> !citations prefix)
                           ~ask ~path:open_path ~labels:document_labels ~files:App_preview.bundle_names ())

(* Whether the document loads the package at that line of the file open
   (LaTeX defines \ver@NAME.sty); as the engine has it now (flag 2,
   QUERY_NOW in rmain.c: the run does not go back to the line) *)
let package_loaded ?path name line =
  let path = match path with Some p -> Some p | None -> open_path () in
  let arg = Jstr.concat [ v "ver@"; name; v ".sty" ] in
  match path with
  | None -> Fut.return false
  | Some path ->
    Fut.map (function Some (first :: _) -> Jstr.equal first arg | _ -> false)
      (ask { Engine_messages.Page.kind = Prefix; path; line; column = 0; arg = Some arg; flag = Some 2 })

let primitive_re = Js.re "primitive" and format_re = Js.re "format"

(* The hint of the control sequence or environment (hints.ml), from where
   the engine has it defined (without an engine, as LaTeX does): now, not at
   the place hovered (flag 2: no run back to it) *)
let hint_at state (target : Hints.target option) : Hints.hint option Fut.or_error =
  match target with
  | None -> ok None
  | Some { Hints.from; environment = Some env; _ } ->
    let line = Cm.Text.line_at (Cm.State.doc state) from in
    let* fields = match open_path () with
      | None -> ok None
      | Some path ->
        Fut.map Result.ok
          (ask { Engine_messages.Page.kind = Environments; path; line = line.number; column = from - line.from;
                 arg = Some env; flag = Some 2 }) in
    (* (groups of 5 fields: name, kind, path, line, text) *)
    let rec where found = function
      | name :: _ :: path :: _ :: _ :: rest ->
        where (if Jstr.equal name env then Some (Hints.defined_in path) else found) rest
      | _ -> found in
    let where = match fields with
      | None -> None
      | Some fields -> where (Some (Hints.defined_in (v "?"))) fields in
    Hints.hint_for ~kind:"environments" env where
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
  line.from + Int.min (Utf.units_of_bytes (Cm.Text.slice_string doc line.from line.to_) column) (line.to_ - line.from)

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
                Context_menu.open_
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
  hooks.show_bundle_file <- (fun ~name ~path ~line ~column -> ignore (show_bundle_file ~name ~path ~line ~column));
  hooks.bundle_file <- (fun name -> Prefetch.get App_preview.bundle_files (Jstr.to_string name));
  hooks.package_loaded <- (fun name line path -> package_loaded ~path name line)
