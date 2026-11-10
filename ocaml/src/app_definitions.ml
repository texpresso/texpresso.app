(* Questions to the engine (tex_query, see worker.ml), and what they give
   the editor: completion (complete.ml), the hints of control sequences
   (hints.ml), going to definitions (in the project, or shown from the
   distribution).

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok
let open_path () = get "openPath"
let query name = Jv.of_int (List.assoc name Complete.query)
let doc () = Jv.get (Jv.get (editor ()) "state") "doc"

(* The fields of the answer, null without an engine (or after 3 s) *)
let questions : (int, Jv.t -> unit) Hashtbl.t = Hashtbl.create 8
let question_id = ref 0
let ask question : Jv.t Fut.t =
  let worker = get "worker" in
  if not (Js.truthy worker) then Fut.return Jv.null
  else begin
    incr question_id;
    let qid = !question_id in
    let answer, set = Fut.create () in
    Hashtbl.replace questions qid set;
    ignore (Jv.call worker "postMessage" [| Js.merge (Jv.obj [| "cmd", Jv.of_string "query"; "qid", Jv.of_int qid |]) question |]);
    ignore (G.set_timeout ~ms:3000 (fun () ->
        if Hashtbl.mem questions qid then begin
          Hashtbl.remove questions qid;
          set Jv.null
        end));
    answer
  end
let answered o =
  let qid = Jv.to_int (Jv.get o "qid") in
  (match Hashtbl.find_opt questions qid with Some f -> f (Jv.get o "fields") | None -> ());
  Hashtbl.remove questions qid

let tex_file = Js.re ~flags:"i" {|\.(tex|sty|cls|ltx|dtx|bbx|cbx|def)$|}
let is_tex_file path = Js.test tex_file (if Jv.is_none path then Jstr.empty else str path)

(* The \label{NAME} of the TeX files, as edited *)
let label_re = Js.re ~flags:"g" {|\\label\{([^}\n]+)\}|}
let tex_name = Js.re ~flags:"i" {|\.tex$|}
let document_labels () =
  let labels = ref [] in
  List.iter (fun entry ->
      let path = Jv.Jarray.get entry 0 and data = Jv.Jarray.get entry 1 in
      if Js.test tex_name (Jv.to_jstr path) then begin
        let text =
          if Jv.strict_equal path (open_path ()) then Jv.call (doc ()) "toString" [||]
          else
            let st = Jv.call (get "states") "get" [| path |] in
            if not (Jv.is_none st) then Jv.call (Jv.get st "doc") "toString" [||]
            else if Project.is_text (Jv.to_jstr path) data then Jv.of_jstr (Project.decode_text (Tarray.of_jv data))
            else Jv.of_string "" in
        List.iteri (fun i line ->
            Array.iter (fun m ->
                labels := { Complete.label = Option.get (Js.group m 1); file = Jv.to_jstr path; line = i + 1 } :: !labels)
              (Js.match_all label_re line))
          (Jv.to_list Jv.to_jstr (Jv.call text "split" [| Jv.of_string "\n" |]))
      end)
    (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| files () |]));
  List.rev !labels

(* The path of the file open *)
let open_file () = let p = open_path () in if Js.truthy p then Some (Jv.to_jstr p) else None

(* Completion (complete.ml): the control sequences the engine has at the
   cursor, the arguments of \begin, \ref, \cite, \usepackage... *)
let tex_complete = lazy (Complete.tex_completion ~ask ~path:open_file ~labels:document_labels
                           ~files:App_preview.bundle_names)

(* Whether the document loads the package at that line of the file open
   (LaTeX defines \ver@NAME.sty) *)
let package_loaded ?path name line =
  let path = match path with Some p -> Jv.of_jstr p | None -> open_path () in
  let arg = Jstr.concat [ v "ver@"; name; v ".sty" ] in
  Fut.map (fun fields ->
      Js.truthy fields && Jv.to_int (Jv.get fields "length") > 0 && Jv.strict_equal (Jv.Jarray.get fields 0) (Jv.of_jstr arg))
    (ask (Jv.obj [| "kind", query "prefix"; "path", path; "line", Jv.of_int line;
                    "column", Jv.of_int 0; "arg", Jv.of_jstr arg; "flag", Jv.of_int 0 |]))

let primitive_re = Js.re "primitive" and format_re = Js.re "format"

(* The hint of the control sequence or environment (hints.ml), from where
   the engine has it defined (without an engine, as LaTeX does) *)
let hint_at state (target : Hints.target option) : Hints.hint option Fut.or_error =
  match target with
  | None -> ok None
  | Some { Hints.from; environment = Some env; _ } ->
    let line = Jv.call (Jv.get state "doc") "lineAt" [| Jv.of_int from |] in
    let* fields = Fut.map Result.ok
        (ask (Jv.obj [| "kind", query "environments"; "path", open_path ();
                        "line", Jv.get line "number"; "column", Jv.of_int (from - Jv.to_int (Jv.get line "from"));
                        "arg", Jv.of_jstr env |])) in
    let where = ref (if Js.truthy fields then Some (Hints.defined_in (v "?")) else None) in
    let n = if Jv.is_none fields then 0 else Jv.to_int (Jv.get fields "length") in
    let i = ref 0 in
    while !i + 5 <= n do
      if Jv.strict_equal (Jv.Jarray.get fields !i) (Jv.of_jstr env) then begin
        let path = Jv.Jarray.get fields (!i + 2) in
        where := Some (Hints.defined_in (if Jv.is_none path then Jstr.empty else Hints.text path))
      end;
      i := !i + 5
    done;
    Hints.hint_for ~kind:"environments" env !where
  | Some { Hints.from; to_; environment = None } ->
    let* def = Fut.map Result.ok (Complete.definition_at state (from + 1) ask (Jv.to_jstr (open_path ()))) in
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
            let line = Jv.to_int (Jv.get (Jv.call (Jv.get state "doc") "lineAt" [| Jv.of_int from |]) "number") in
            Some { (Hints.defined_in (v "?")) with
                   Hints.undefined = Jstr.equal reason (v "undefined");
                   loaded = (fun name -> Fut.map Result.ok (package_loaded name line)) } in
      let name = match def with
        | Some { Complete.name; _ } -> name
        | None -> Jv.to_jstr (Jv.call state "sliceDoc" [| Jv.of_int from; Jv.of_int to_ |]) in
      Hints.hint_for name where

let scroll_to view at =
  ignore (Jv.call view "dispatch" [| Jv.obj [| "selection", Jv.obj [| "anchor", Jv.of_int at |];
                                               "effects", Jv.call (Cm.get "EditorView") "scrollIntoView" [| Jv.of_int at; Jv.obj [| "y", Jv.of_string "center" |] |] |] |])
let line_of doc n = Jv.call doc "line" [| Jv.of_int (max 1 (min n (Jv.to_int (Jv.get doc "lines")))) |]
(* The position of a column in bytes of a line *)
let at_column line column =
  Jv.to_int (Jv.get line "from") + min (Complete.from_bytes (Jv.to_jstr (Jv.get line "text")) column) (Jv.to_int (Jv.get line "length"))

(* A definition in a file of the distribution: shown read only *)
let definition_view = ref Jv.null
let show_bundle_file ~name ~path ~line:def_line ~column =
  let file = Jstr.slice ~start:(Jstr.length (v "bundle://")) path in
  let defined_in () = notify (Jstr.concat [ name; v ": defined in "; file; v (Printf.sprintf ", line %d." def_line) ]) in
  Fut.map (fun data ->
      match data with
      | None -> defined_in ()
      | Some data ->
        let doc = Project.decode_text data in
        if not (Jv.is_null !definition_view) then ignore (Jv.call !definition_view "destroy" [||]);
        let dialog = el "definition-dialog" in
        let close_keys = Jv.of_list (fun key -> Jv.obj [| "key", Jv.of_string key; "run", Jv.callback ~arity:1 (fun _ ->
            ignore (Jv.call (El.to_jv dialog) "close" [||]); Jv.true') |]) [ "Escape"; "Alt-," ] in
        let view_ = Cm.get "EditorView" and state_ = Cm.get "EditorState" in
        definition_view := Jv.new' view_ [| Jv.obj [|
            "parent", El.to_jv (el "definition-view");
            "state", Jv.call state_ "create" [| Jv.obj [| "doc", Jv.of_jstr doc; "extensions", Jv.of_list Fun.id [
                (* (Escape closes, also with a selection; Alt+, as from a definition) *)
                Jv.call (Cm.get "Prec") "highest" [| Jv.call (Cm.get "keymap") "of" [| close_keys |] |];
                Cm.get "basicSetup"; Jv.call (Cm.get "StreamLanguage") "define" [| Cm.get "stex" |];
                Jv.call (Jv.get state_ "readOnly") "of" [| Jv.true' |]; Jv.get view_ "lineWrapping";
                (if Js.truthy (call "isDark" [||]) then Cm.get "oneDark" else Jv.of_list Fun.id []) ] |] |] |] |];
        let named = not (Jstr.is_empty name) in
        Dom.set_text (el "definition-title")
          (Jstr.concat [ (if named then Jstr.append name (v " in ") else Jstr.empty); file; v (Printf.sprintf ", line %d" def_line) ]);
        if named then
          Fut.await (Hints.hint_for name (Some (Hints.defined_in path))) (function
              | Ok (Some { Hints.package = Some pkg; _ }) when Js.truthy (Dom.get_prop dialog "open") ->
                let a = Dom.el "a" in
                Dom.set_prop a "href" (Jv.of_jstr pkg.docs);
                Dom.set_prop a "target" (Jv.of_string "_blank");
                Dom.set_prop a "rel" (Jv.of_string "noopener");
                Dom.set_text a (Jstr.append (v "documentation of ") pkg.pname);
                El.append_children (el "definition-title") [ a ]
              | _ -> ());
        ignore (Jv.call (El.to_jv dialog) "showModal" [||]);
        let vdoc = Jv.get (Jv.get !definition_view "state") "doc" in
        let line = line_of vdoc def_line in
        let at = at_column line column in
        let end_ = min (Jv.to_int (Jv.get line "to")) (at + Jstr.length name) in
        ignore (Jv.call !definition_view "dispatch" [| Jv.obj [|
            "selection", Jv.obj [| "anchor", Jv.of_int at; "head", Jv.of_int end_ |];
            "effects", Jv.call view_ "scrollIntoView" [| Jv.of_int at; Jv.obj [| "y", Jv.of_string "center" |] |] |] |]);
        ignore (Jv.call !definition_view "focus" [||]))
    (Prefetch.get App_preview.bundle_files (Jstr.to_string file))

(* Go to the definition of the control sequence at the cursor (F12, Alt+.),
   as the engine knows it: in a file of the project, or shown from the
   distribution; Alt+, comes back *)
let definition_stack = Jv.of_list Fun.id [] (* { path, pos } before each jump *)
let go_to_definition pos : unit Fut.t =
  let path = open_path () in
  if not (Js.truthy path) || Js.truthy (Dom.get_prop (el "source") "hidden") then Fut.return ()
  else
    let ed = editor () in
    let pos = match pos with Some p -> p | None -> Jv.to_int (Jv.get (Jv.get (Jv.get (Jv.get ed "state") "selection") "main") "head") in
    let from = Jv.obj [| "path", path; "pos", Jv.of_int pos |] in
    Fut.bind (Complete.definition_at (Jv.get ed "state") pos ask (Jv.to_jstr path)) (function
        | None -> notify (v "The definitions are known once the engine has started."); Fut.return ()
        | Some { name; defined = `Not reason } ->
          notify (if not (Jstr.is_empty name) then Jstr.concat [ name; v ": "; reason; v "." ]
                  else v "No control sequence here.");
          Fut.return ()
        | Some { name; defined = `At (def_path, line, column) } ->
          if Jstr.starts_with ~prefix:(v "bundle://") def_path then show_bundle_file ~name ~path:def_path ~line ~column
          else if not (Jv.to_bool (Jv.call (files ()) "has" [| Jv.of_jstr def_path |])) then begin
            notify (Jstr.concat [ name; v ": defined in "; def_path; v (Printf.sprintf ", line %d." line) ]);
            Fut.return ()
          end else begin
            ignore (Jv.call definition_stack "push" [| from |]);
            if Jv.to_int (Jv.get definition_stack "length") > 100 then ignore (Jv.call definition_stack "shift" [||]);
            ignore (call "openFile" [| Jv.of_jstr def_path; Jv.of_int line |]);
            scroll_to (editor ()) (at_column (line_of (doc ()) line) column);
            Fut.return ()
          end)

let go_back () =
  let back = Jv.call definition_stack "pop" [||] in
  if Jv.is_none back then false
  else begin
    if Jv.to_bool (Jv.call (files ()) "has" [| Jv.get back "path" |]) then begin
      ignore (call "openFile" [| Jv.get back "path" |]);
      scroll_to (editor ()) (min (Jv.to_int (Jv.get back "pos")) (Jv.to_int (Jv.get (doc ()) "length")))
    end;
    true
  end

(* The future determined first *)
let first a b =
  let f, set = Fut.create () in
  let decided = ref false in
  let decide x = if not !decided then begin decided := true; set x end in
  Fut.await a decide;
  Fut.await b decide;
  f

let cs_re = Js.re ~flags:"gu" {|\\(?:[\p{L}@_:]+|[^\p{L}\s])|}

let setup () =
  let dialog = el "definition-dialog" in
  Dom.on' (el "definition-close") Ev.click (fun _ -> ignore (Jv.call (El.to_jv dialog) "close" [||]));
  ignore (Jv.call (El.to_jv dialog) "addEventListener" [| Jv.of_string "close"; Jv.callback ~arity:1 (fun _ ->
      if not (Jv.is_null !definition_view) then ignore (Jv.call !definition_view "destroy" [||]);
      definition_view := Jv.null;
      ignore (Jv.call (editor ()) "focus" [||]);
      Jv.undefined) |]);
  (* On a control sequence, the menu of the editor offers its definition *)
  let ed = editor () in
  ignore (Jv.call (Jv.get ed "contentDOM") "addEventListener" [| Jv.of_string "contextmenu"; Jv.callback ~arity:1 (fun e ->
      if not (Js.truthy (Jv.get e "defaultPrevented")) && is_tex_file (open_path ()) then begin
        let pos = Jv.call ed "posAtCoords" [| Jv.obj [| "x", Jv.get e "clientX"; "y", Jv.get e "clientY" |] |] in
        if not (Jv.is_null pos) then begin
          let state = Jv.get ed "state" in
          let line = Jv.call (Jv.get state "doc") "lineAt" [| pos |] in
          let col = Jv.to_int pos - Jv.to_int (Jv.get line "from") in
          let matches = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from"
                                             [| Jv.call (Jv.get line "text") "matchAll" [| Regexp.to_jv cs_re |] |]) in
          match List.find_opt (fun m ->
              let i = Jv.to_int (Jv.get m "index") in
              i <= col && col <= i + Jv.to_int (Jv.get (Jv.Jarray.get m 0) "length")) matches with
          | None -> ()
          | Some m ->
            ignore (Jv.call e "preventDefault" [||]);
            let text = not (Jstr.is_empty (App_tags.selected_text ())) and read_only = Js.truthy (Jv.get state "readOnly") in
            let run action () = ignore (Jv.call ed "focus" [||]); (List.assoc action App_tags.editing) () in
            let at = Jv.to_int (Jv.get line "from") + Jv.to_int (Jv.get m "index") + 1 in
            (* (the menu does not wait for the engine) *)
            let timeout = Fut.map (fun () -> Ok None) (Fut.tick ~ms:300) in
            let cs = Jv.to_string (Jv.Jarray.get m 0) in
            Fut.await (first (hint_at state (Hints.hint_target_at state at)) timeout) (function
              | Error _ -> ()
              | Ok hint ->
                App_files.open_file_menu
                  ([ Some ("Go to the definition of " ^ cs, fun () -> ignore (go_to_definition (Some at))) ]
                   @ (match hint with
                      | Some { Hints.package = Some pkg; _ } ->
                        [ Some ("Documentation of " ^ Jstr.to_string pkg.pname, fun () ->
                              ignore (Jv.call Jv.global "open" [| Jv.of_jstr pkg.docs; Jv.of_string "_blank"; Jv.of_string "noopener" |])) ]
                      | _ -> [])
                   @ [ None ]
                   @ (if text && not read_only then [ Some ("Cut", run "cut") ] else [])
                   @ (if text then [ Some ("Copy", run "copy") ] else [])
                   @ (if read_only then [] else [ Some ("Paste", run "paste") ]))
                  (Jv.to_float (Jv.get e "clientX")) (Jv.to_float (Jv.get e "clientY")))
        end
      end;
      Jv.undefined) |])

let exports =
  let promise f = Fut.to_promise ~ok:Fun.id (Fut.map Result.ok f) in
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "askEngine", Jv.callback ~arity:1 (fun q -> promise (ask q));
    "answered", Jv.callback ~arity:1 (fun o -> answered o; Jv.undefined);
    "isTexFile", Jv.callback ~arity:1 (fun p -> Jv.of_bool (is_tex_file p));
    "packageLoaded", Jv.callback ~arity:3 (fun name line path ->
        promise (Fut.map Jv.of_bool (package_loaded ?path:(if Jv.is_undefined path then None else Some (Jv.to_jstr path))
                                       (Jv.to_jstr name) (Jv.to_int line))));
    "goToDefinition", Jv.callback ~arity:1 (fun pos ->
        promise (Fut.map (fun () -> Jv.undefined) (go_to_definition (if Jv.is_none pos then None else Some (Jv.to_int pos)))));
    "goBack", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (go_back ()));
    "definitionStack", definition_stack;
    "showBundleFile", Jv.callback ~arity:1 (fun def ->
        let int k = Jv.to_int (Jv.get def k) and name = Jv.get def "name" in
        promise (Fut.map (fun () -> Jv.undefined)
                   (show_bundle_file ~name:(if Jv.is_none name then Jstr.empty else Jv.to_jstr name)
                      ~path:(Jv.to_jstr (Jv.get def "path")) ~line:(int "line") ~column:(int "column"))));
  |]
