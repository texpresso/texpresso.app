(* Questions to the engine (tex_query, see worker.ml), and what they give
   the editor: completion (complete.ml), the hints of control sequences
   (hints.ml), going to definitions (in the project, or shown from the
   distribution).

   (A port of a section of the script of index.html.) *)

open Brr
open App

let complete k = Jv.get Complete.exports k
let hints k = Jv.get Hints.exports k
let promise_resolve x = Jv.call (Jv.get Jv.global "Promise") "resolve" [| x |]
let open_path () = get "openPath"
let doc () = Jv.get (Jv.get (editor ()) "state") "doc"

(* A promise of the fields of the answer, null without an engine *)
let questions : (int, Jv.t -> unit) Hashtbl.t = Hashtbl.create 8
let question_id = ref 0
let ask_engine question =
  let worker = get "worker" in
  if not (Js.truthy worker) then promise_resolve Jv.null
  else begin
    incr question_id;
    let qid = !question_id in
    Jv.new' (Jv.get Jv.global "Promise") [| Jv.callback ~arity:2 (fun resolve _ ->
        Hashtbl.replace questions qid (fun fields -> ignore (Jv.apply resolve [| fields |]));
        ignore (Jv.call worker "postMessage" [| Js.merge (Jv.obj [| "cmd", Jv.of_string "query"; "qid", Jv.of_int qid |]) question |]);
        ignore (Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ ->
            if Hashtbl.mem questions qid then begin
              Hashtbl.remove questions qid;
              ignore (Jv.apply resolve [| Jv.null |])
            end;
            Jv.undefined); Jv.of_int 3000 |]);
        Jv.undefined) |]
  end
let ask_engine_js = Jv.callback ~arity:1 ask_engine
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
            let matches = Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call line "matchAll" [| Regexp.to_jv label_re |] |] in
            List.iter (fun m ->
                labels := Jv.obj [| "name", Jv.Jarray.get m 1; "path", path; "line", Jv.of_int (i + 1) |] :: !labels)
              (Jv.to_list Fun.id matches))
          (Jv.to_list Fun.id (Jv.call text "split" [| Jv.of_string "\n" |]))
      end)
    (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| files () |]));
  Jv.of_list Fun.id (List.rev !labels)

(* Completion (complete.ml): the control sequences the engine has at the
   cursor, the arguments of \begin, \ref, \cite, \usepackage... *)
let tex_complete = lazy (Jv.apply (complete "texCompletion") [| Jv.obj [|
    "ask", ask_engine_js;
    "path", Jv.callback ~arity:1 (fun _ -> open_path ());
    "labels", Jv.callback ~arity:1 (fun _ -> document_labels ());
    "files", Jv.callback ~arity:1 (fun _ ->
        Jv.call (Jv.call App_preview.exports "listOfBundle" [||]) "then" [| Jv.callback ~arity:1 (fun list ->
            if Jv.is_none list then Jv.of_list Fun.id [] else Jv.call list "keys" [||]) |]) |] |])

let then_ p f = Jv.call p "then" [| Jv.callback ~arity:1 f |]

(* Whether the document loads the package at that line of the file open
   (LaTeX defines \ver@NAME.sty) *)
let package_loaded ?path name line =
  let path = match path with Some p when not (Jv.is_undefined p) -> p | _ -> open_path () in
  let arg = Jv.of_jstr (Jstr.concat [ v "ver@"; str name; v ".sty" ]) in
  then_ (ask_engine (Jv.obj [| "kind", Jv.get (complete "QUERY") "prefix"; "path", path; "line", line;
                               "column", Jv.of_int 0; "arg", arg; "flag", Jv.of_int 0 |])) (fun fields ->
      Jv.of_bool (Js.truthy fields && Jv.to_int (Jv.get fields "length") > 0 && Jv.strict_equal (Jv.Jarray.get fields 0) arg))

let definition_at state pos = Jv.apply (complete "definitionAt") [| state; Jv.of_int pos; ask_engine_js; open_path () |]
let hint_for ?kind name where =
  Jv.apply (hints "hintFor") (Array.append [| name; where |] (match kind with Some k -> [| Jv.of_string k |] | None -> [||]))

(* The hint of the control sequence or environment (hints.ml), from where
   the engine has it defined (without an engine, as LaTeX does) *)
let hint_at state cs =
  if not (Js.truthy cs) then promise_resolve Jv.null
  else
    let from = Jv.to_int (Jv.get cs "from") in
    let env = Jv.get cs "environment" in
    if Js.truthy env then begin
      let line = Jv.call (Jv.get state "doc") "lineAt" [| Jv.of_int from |] in
      then_ (ask_engine (Jv.obj [| "kind", Jv.get (complete "QUERY") "environments"; "path", open_path ();
                                   "line", Jv.get line "number"; "column", Jv.of_int (from - Jv.to_int (Jv.get line "from")); "arg", env |]))
        (fun fields ->
           let where = ref (if Js.truthy fields then Jv.obj [| "path", Jv.of_string "?" |] else Jv.null) in
           let n = if Jv.is_none fields then 0 else Jv.to_int (Jv.get fields "length") in
           let i = ref 0 in
           while !i + 5 <= n do
             if Jv.strict_equal (Jv.Jarray.get fields !i) env then where := Jv.obj [| "path", Jv.Jarray.get fields (!i + 2) |];
             i := !i + 5
           done;
           hint_for ~kind:"environments" env !where)
    end else
      then_ (definition_at state (from + 1)) (fun def ->
          if Js.truthy def && not (Js.truthy (Jv.get def "name")) then Jv.null
          else
            let reason () = str (Jv.get def "reason") in
            let where =
              if not (Js.truthy def) then Jv.null
              else if Js.truthy (Jv.get def "path") then Jv.obj [| "path", Jv.get def "path" |]
              else if Js.test (Js.re "primitive") (reason ()) then Jv.obj [| "kind", Jv.of_string "primitive" |]
              else if Js.test (Js.re "format") (reason ()) then Jv.obj [||]
              else Jv.obj [| "path", Jv.of_string "?"; "undefined", Jv.of_bool (Jv.strict_equal (Jv.get def "reason") (Jv.of_string "undefined"));
                             "loaded", Jv.callback ~arity:1 (fun name ->
                                 package_loaded name (Jv.get (Jv.call (Jv.get state "doc") "lineAt" [| Jv.of_int from |]) "number")) |] in
            let name = if Js.truthy def && not (Jv.is_none (Jv.get def "name")) then Jv.get def "name"
              else Jv.call state "sliceDoc" [| Jv.get cs "from"; Jv.get cs "to" |] in
            hint_for name where)

let from_bytes text column = Jv.to_int (Jv.apply (complete "fromBytes") [| text; column |])
let scroll_to view at =
  ignore (Jv.call view "dispatch" [| Jv.obj [| "selection", Jv.obj [| "anchor", Jv.of_int at |];
                                               "effects", Jv.call (Cm.get "EditorView") "scrollIntoView" [| Jv.of_int at; Jv.obj [| "y", Jv.of_string "center" |] |] |] |])
let line_of doc n = Jv.call doc "line" [| Jv.of_int (max 1 (min n (Jv.to_int (Jv.get doc "lines")))) |]

(* A definition in a file of the distribution: shown read only *)
let definition_view = ref Jv.null
let show_bundle_file def =
  let path = Jv.to_jstr (Jv.get def "path") in
  let name = Jstr.slice ~start:(Jstr.length (v "bundle://")) path in
  let def_line = Jv.to_int (Jv.get def "line") in
  let defined_in () = notify (Jstr.concat [ str (Jv.get def "name"); v ": defined in "; name; v (Printf.sprintf ", line %d." def_line) ]) in
  Fut.map (fun data ->
      let data = match data with Ok d -> d | Error _ -> Jv.null in
      if not (Js.truthy data) then defined_in ()
      else begin
        let doc = Project.decode_text (Tarray.of_jv data) in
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
        let def_name = Jv.get def "name" in
        Dom.set_text (el "definition-title")
          (Jstr.concat [ (if Js.truthy def_name then Jstr.append (str def_name) (v " in ") else Jstr.empty); name; v (Printf.sprintf ", line %d" def_line) ]);
        if Js.truthy def_name then
          ignore (then_ (hint_for def_name def) (fun hint ->
              let pkg = if Jv.is_none hint then Jv.undefined else Jv.get hint "package" in
              if Js.truthy pkg && Js.truthy (Dom.get_prop dialog "open") then begin
                let a = Dom.el "a" in
                Dom.set_prop a "href" (Jv.get pkg "docs");
                Dom.set_prop a "target" (Jv.of_string "_blank");
                Dom.set_prop a "rel" (Jv.of_string "noopener");
                Dom.set_text a (Jstr.append (v "documentation of ") (str (Jv.get pkg "name")));
                El.append_children (el "definition-title") [ a ]
              end;
              Jv.undefined));
        ignore (Jv.call (El.to_jv dialog) "showModal" [||]);
        let vdoc = Jv.get (Jv.get !definition_view "state") "doc" in
        let line = line_of vdoc def_line in
        let at = Jv.to_int (Jv.get line "from") + min (from_bytes (Jv.get line "text") (Jv.get def "column")) (Jv.to_int (Jv.get line "length")) in
        let end_ = min (Jv.to_int (Jv.get line "to")) (at + Jv.to_int (Jv.get def_name "length")) in
        ignore (Jv.call !definition_view "dispatch" [| Jv.obj [|
            "selection", Jv.obj [| "anchor", Jv.of_int at; "head", Jv.of_int end_ |];
            "effects", Jv.call view_ "scrollIntoView" [| Jv.of_int at; Jv.obj [| "y", Jv.of_string "center" |] |] |] |]);
        ignore (Jv.call !definition_view "focus" [||])
      end)
    (Sync.guard (fun () -> Sync.await_js (Jv.call (get "bundleFiles") "get" [| Jv.of_jstr name |])))

(* Go to the definition of the control sequence at the cursor (F12, Alt+.),
   as the engine knows it: in a file of the project, or shown from the
   distribution; Alt+, comes back *)
let definition_stack = Jv.of_list Fun.id [] (* { path, pos } before each jump *)
let go_to_definition pos =
  let path = open_path () in
  if not (Js.truthy path) || Js.truthy (Dom.get_prop (el "source") "hidden") then promise_resolve Jv.undefined
  else
    let ed = editor () in
    let pos = match pos with Some p -> p | None -> Jv.to_int (Jv.get (Jv.get (Jv.get (Jv.get ed "state") "selection") "main") "head") in
    let from = Jv.obj [| "path", path; "pos", Jv.of_int pos |] in
    then_ (definition_at (Jv.get ed "state") pos) (fun def ->
        if not (Js.truthy def) then (notify (v "The definitions are known once the engine has started."); Jv.undefined)
        else if not (Js.truthy (Jv.get def "path")) then begin
          notify (if Js.truthy (Jv.get def "name") then Jstr.concat [ str (Jv.get def "name"); v ": "; str (Jv.get def "reason"); v "." ]
                  else v "No control sequence here.");
          Jv.undefined
        end
        else if Jstr.starts_with ~prefix:(v "bundle://") (Jv.to_jstr (Jv.get def "path")) then
          Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map (fun () -> Ok ()) (show_bundle_file def))
        else if not (Jv.to_bool (Jv.call (files ()) "has" [| Jv.get def "path" |])) then begin
          notify (Jstr.concat [ str (Jv.get def "name"); v ": defined in "; str (Jv.get def "path"); v ", line "; str (Jv.get def "line"); v "." ]);
          Jv.undefined
        end else begin
          ignore (Jv.call definition_stack "push" [| from |]);
          if Jv.to_int (Jv.get definition_stack "length") > 100 then ignore (Jv.call definition_stack "shift" [||]);
          ignore (call "openFile" [| Jv.get def "path"; Jv.get def "line" |]);
          let doc = doc () in
          let line = line_of doc (Jv.to_int (Jv.get def "line")) in
          let at = Jv.to_int (Jv.get line "from") + min (from_bytes (Jv.get line "text") (Jv.get def "column")) (Jv.to_int (Jv.get line "length")) in
          scroll_to (editor ()) at;
          Jv.undefined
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
            let timeout = Jv.new' (Jv.get Jv.global "Promise") [| Jv.callback ~arity:1 (fun resolve ->
                ignore (Jv.call Jv.global "setTimeout" [| resolve; Jv.of_int 300; Jv.null |]); Jv.undefined) |] in
            let race = Jv.call (Jv.get Jv.global "Promise") "race" [| Jv.of_list Fun.id [
                hint_at state (Jv.apply (hints "hintTargetAt") [| state; Jv.of_int at |]); timeout ] |] in
            let cs = Jv.to_string (Jv.Jarray.get m 0) in
            ignore (then_ race (fun hint ->
                let pkg = if Jv.is_none hint then Jv.undefined else Jv.get hint "package" in
                App_files.open_file_menu
                  ([ Some ("Go to the definition of " ^ cs, fun () -> ignore (go_to_definition (Some at))) ]
                   @ (if Js.truthy pkg then [ Some ("Documentation of " ^ Jv.to_string (Jv.get pkg "name"), fun () ->
                       ignore (Jv.call Jv.global "open" [| Jv.get pkg "docs"; Jv.of_string "_blank"; Jv.of_string "noopener" |])) ] else [])
                   @ [ None ]
                   @ (if text && not read_only then [ Some ("Cut", run "cut") ] else [])
                   @ (if text then [ Some ("Copy", run "copy") ] else [])
                   @ (if read_only then [] else [ Some ("Paste", run "paste") ]))
                  (Jv.to_float (Jv.get e "clientX")) (Jv.to_float (Jv.get e "clientY"));
                Jv.undefined))
        end
      end;
      Jv.undefined) |])

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "askEngine", ask_engine_js;
    "answered", Jv.callback ~arity:1 (fun o -> answered o; Jv.undefined);
    "isTexFile", Jv.callback ~arity:1 (fun p -> Jv.of_bool (is_tex_file p));
    "texComplete", Jv.callback ~arity:1 (fun context -> Jv.apply (Lazy.force tex_complete) [| context |]);
    "packageLoaded", Jv.callback ~arity:3 (fun name line path -> package_loaded ~path name line);
    "hintAt", Jv.callback ~arity:2 hint_at;
    "goToDefinition", Jv.callback ~arity:1 (fun pos -> go_to_definition (if Jv.is_none pos then None else Some (Jv.to_int pos)));
    "goBack", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (go_back ()));
    "definitionStack", definition_stack;
    "showBundleFile", Jv.callback ~arity:1 (fun def ->
        Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map (fun () -> Ok ()) (show_bundle_file def)));
  |]
