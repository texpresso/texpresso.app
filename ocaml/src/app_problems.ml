(* Problems: the errors and warnings of the run shown (diagnostics.ml), in
   the bottom pane, each opening its place; with the package that defines
   an undefined command (hints.ml), the trace of an error (asked of the
   engine), and a fix asked of AI assistance.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let severity_name = Diagnostics.severity_name
let el_of ?cls ?text tag =
  let e = Dom.el tag in
  Option.iter (fun c -> Dom.set_prop e "className" (Jv.of_string c)) cls;
  Option.iter (fun t -> Dom.set_text e t) text;
  e
let button ~cls ~text ~title =
  let b = el_of "button" ~cls ~text:(v text) in
  Dom.set_prop b "type" (Jv.of_string "button");
  Dom.set_prop b "title" (Jv.of_string title);
  b
let msg li = Option.get (Dom.query li ".msg")
let stop e = Ev.stop_propagation e
let num x = string_of_int x
let opt_num = function Some x -> num x | None -> ""

(* The JavaScript object of a problem, as collectProblems made them *)
let problem_js (i, p) = Diagnostics.to_js ~i p

(* A problem fixed by AI assistance, when on *)
let ai_fix_link li (p : Diagnostics.problem) =
  let b = button ~cls:"ai-fix ai-only" ~text:"fix with AI" ~title:"Ask AI assistance to fix it" in
  El.append_children (msg li) [ b ];
  Dom.on' b Ev.click (fun e ->
      stop e;
      let at = match p.file with
        | Some f when not (Jstr.is_empty f) ->
          Jstr.concat [ v " ("; f; (match p.line with Some l when l <> 0 -> v (":" ^ num l) | _ -> Jstr.empty); v ")" ]
        | _ -> Jstr.empty in
      ask_ai (Jstr.concat [ v "Fix this "; v (severity_name p.severity); at; v ": "; p.message ]))

let command_re = lazy (Js.re {|^\\(?:[A-Za-z@]+|.)|})
let bundle_prefix = "bundle://"

(* The trace of an error, asked of the engine when shown: the token at
   fault, the macro calls it was in, innermost first, and the place TeX
   was reading, each opening its place (a file of the distribution: read
   only) *)
let trace_link li (p : Diagnostics.problem) error =
  let b = button ~cls:"trace-link" ~text:"trace" ~title:"The token at fault, and the macro calls it was in" in
  El.append_children (msg li) [ b ];
  Dom.on' b Ev.click (fun e ->
      stop e;
      let next = Jv.get (El.to_jv li) "nextElementSibling" in
      if not (Jv.is_none next) && El.class' (v "trace") (El.of_jv next) then El.remove (El.of_jv next)
      else
        ignore (
          let question = Jv.obj [| "kind", Jv.of_int (List.assoc "trace" Complete.query);
                                   "path", Jv.of_jstr (Option.value ~default:Jstr.empty p.file);
                                   "line", Jv.of_int 0; "column", Jv.of_int 0; "flag", Jv.of_int error |] in
          let* fields = ask_engine question in
          let fields = if Jv.is_none fields then [||] else Array.of_list (Jv.to_list Fun.id fields) in
          let box = el_of "li" ~cls:"trace" in
          let list = Dom.el "ol" in
          El.append_children box [ list ];
          let last = ref None in
          let i = ref 0 in
          while !i + 4 <= Array.length fields do
            let path = Jv.to_jstr fields.(!i) in
            let number x = int_of_float (Js.number (str x)) in
            let line = number fields.(!i + 1) and column = number fields.(!i + 2) in
            let text = Jv.to_jstr fields.(!i + 3) in
            let place = Jstr.concat [ path; v ":"; v (num line); v ":"; v (num column) ] in
            if not (match !last with Some l -> Jstr.equal l place | None -> false) then begin
              last := Some place;
              let bundle = Jstr.starts_with ~prefix:(v bundle_prefix) path in
              let at = Complete.from_bytes text (column - 1) in
              let name = match Js.exec (Lazy.force command_re) (Jstr.slice ~start:at text) with
                | Some m -> Option.get (Js.group m 0) | None -> Jstr.empty in
              let item = Dom.el "li" in
              El.append_children list [ item ];
              let loc = el_of "span" ~cls:"loc"
                  ~text:(Jstr.concat [ (if bundle then Jstr.slice ~start:(String.length bundle_prefix) path else path);
                                       v ":"; v (num line); v ":"; v (num column) ]) in
              let code = Dom.el "code" in
              El.append_children item [ loc; code ];
              let before = Jv.to_jstr (Jv.call (Jv.of_jstr (Jstr.slice ~stop:at text)) "trimStart" [||]) in
              let n = Jstr.length name in
              let mark = el_of "mark" ~text:(if n > 0 then name else Jstr.slice ~start:at ~stop:(at + 1) text) in
              El.append_children code
                [ El.txt (Jstr.slice ~start:(-60) before); mark;
                  El.txt (Jstr.slice ~stop:60 (Jstr.slice ~start:(at + (if n > 0 then n else 1)) text)) ];
              if bundle || has_file path then begin
                El.set_class (v "link") true item;
                Dom.set_prop item "title" (Jv.of_string (if bundle then "Show in the distribution" else "Show in the editor"));
                Dom.on' item Ev.click (fun _ ->
                    if bundle then
                      show_bundle_file (Jv.obj [| "name", Jv.of_jstr name; "path", Jv.of_jstr path; "line", Jv.of_int line;
                                                  "column", Jv.of_int (column - 1) |])
                    else begin
                      open_file ~line ~column path;
                      reveal "edit"
                    end)
              end
            end;
            i := !i + 4
          done;
          if Jv.to_int (Jv.get (Jv.get (El.to_jv list) "children") "length") = 0 then
            Dom.set_text box (v "The engine does not have this error any more: compile again.");
          El.insert_siblings `After li [ box ];
          ok ()))

(* \usepackage{name} in the preamble of the main file: after its last
   \usepackage, else before \begin{document} *)
let begin_document_re = lazy (Js.re ~flags:"m" {|^[ \t]*\\begin\{document\}|})
let usepackage_re = lazy (Js.re ~flags:"gm" {|^[ \t]*\\usepackage\b.*$|})

let add_package name =
  let main = Jv.get (project ()) "main" in
  if not (Js.truthy main) then notify (v "No main file to add the package to.")
  else begin
    open_file (Jv.to_jstr main);
    reveal "edit";
    let editor = editor () in
    let doc = Jv.get (Jv.get editor "state") "doc" in
    let text = Jv.to_jstr (Jv.call doc "toString" [||]) in
    let end_ = Regexp.search (Lazy.force begin_document_re) text in
    let preamble = if end_ < 0 then text else Jstr.slice ~stop:end_ text in
    let last = match List.rev (Array.to_list (Js.match_all (Lazy.force usepackage_re) preamble)) with
      | m :: _ -> Some m | [] -> None in
    let at = match last with
      | Some m -> Regexp.Result.start_index m + Jstr.length (Option.get (Js.group m 0)) + 1
      | None -> if end_ < 0 then 0 else end_ in
    let insert = Jstr.concat [ v "\\usepackage{"; name; v "}\n" ] in
    let length = Jv.to_int (Jv.get doc "length") in
    let pos = min at length in
    ignore (Jv.call editor "dispatch" [| Jv.obj [|
        "changes", Jv.obj [| "from", Jv.of_int pos;
                             "insert", Jv.of_jstr (if pos = length && last <> None then Jstr.append (v "\n") insert else insert) |];
        "selection", Jv.obj [| "anchor", Jv.of_int (pos + Jstr.length insert - 1) |];
        "scrollIntoView", Jv.true' |] |]);
    ignore (Jv.call editor "focus" [||])
  end

(* An undefined command: the package defining it (hints.ml), with a button
   adding it to the preamble *)
let undefined_re = lazy (Js.re "^Undefined control sequence")
let command_name_re = lazy (Js.re ~flags:"g" {|\\([A-Za-z@]+)|})

let suggest_packages li (p : Diagnostics.problem) =
  match p.file, p.line with
  | Some file, Some line when Js.test (Lazy.force undefined_re) p.message && not (Jstr.is_empty file) && line <> 0 ->
    let bytes = Js.nullable Tarray.to_jv (App_index.text_of file) in
    let text =
      if Js.truthy bytes then
        let lines = Jv.call (Jv.of_jstr (decode bytes)) "split" [| Jv.of_string "\n" |] in
        let l = Jv.Jarray.get lines (line - 1) in
        if Jv.is_none l then Jstr.empty else Jv.to_jstr l
      else Jstr.empty in
    let seen = ref [] in
    (* (the command at the column of the error, else those of its line) *)
    let at = match p.column with Some c when c <> 0 -> Some (Complete.from_bytes text (c - 1)) | _ -> None in
    let rec each = function
      | [] -> ok ()
      | m :: rest ->
        let index = Regexp.Result.start_index m in
        let command = Option.get (Js.group m 1) in
        if (match at with Some a -> index <> a | None -> false) then each rest
        else
          let* names = Fut.map (fun n -> Ok n) (Hints.providers_of command) in
          let names = Jv.to_list Jv.to_jstr names in
          if names = [] || List.exists (Jstr.equal command) !seen then each rest
          else begin
            seen := command :: !seen;
            let column = Jv.to_int (Jv.get (Jv.call (Jv.get Jv.global "Array") "from"
                                              [| Jv.of_jstr (Jstr.slice ~stop:(index + 1) text) |]) "length") in
            let* def = ask_engine (Jv.obj [| "kind", Jv.of_int (List.assoc "definition" Complete.query);
                                             "path", Jv.of_jstr file; "line", Jv.of_int line;
                                             "column", Jv.of_int column; "arg", Jv.of_jstr text |]) in
            if Jv.is_none def || Js.truthy (Jv.Jarray.get def 1)
               || not (Jv.strict_equal (Jv.Jarray.get def 2) (Jv.of_string "undefined")) then each rest
            else
              let* loaded = Fut.map (fun l -> Ok l)
                  (Fut.of_list (List.map (fun n -> Fut.map (function Ok x -> Js.truthy x | Error _ -> false)
                                             (package_loaded n line file)) names)) in
              if List.exists Fun.id loaded then each rest
              else begin
                let fix = el_of "span" ~cls:"fix" in
                let first = List.hd names in
                let add = el_of "button" ~text:(Jstr.concat [ v "Add \\usepackage{"; first; v "}" ]) in
                Dom.set_prop add "type" (Jv.of_string "button");
                Dom.set_prop add "title" (Jv.of_jstr (Jstr.concat [ v "\\"; command; v " is defined by ";
                                                                    Jstr.concat ~sep:(v ", ") names ]));
                Dom.on' add Ev.click (fun e -> stop e; add_package first);
                El.append_children fix [ El.txt (Jstr.concat [ v "\\"; command; v ": " ]); add ];
                El.append_children (msg li) [ fix ];
                each rest
              end
          end in
    ignore (each (Array.to_list (Js.match_all (Lazy.force command_name_re) text)))
  | _ -> ()

let icon = function Diagnostics.Error -> "✕" | Warning -> "⚠" | Info -> "ⓘ"

(* The key of a row: the fields of the problem as JavaScript prints them *)
let key (p : Diagnostics.problem) =
  String.concat "\n" [
    severity_name p.severity;
    (match p.file with Some f -> Jstr.to_string f | None -> "null");
    (match p.line with Some l -> num l | None -> "null");
    Diagnostics.field_text p.of_log p.column;
    Jstr.to_string p.message;
    Diagnostics.field_text p.of_log p.error ]

let update () =
  let collected = Diagnostics.collect_problems (Tarray.of_jv (diag_shown ())) (decode (log_shown ())) (fatal_message ()) in
  problems := List.map (fun (i, (p : Diagnostics.problem)) ->
      i, { p with file = Option.map App_engine.project_file p.file }) collected;
  let all = List.map snd !problems in
  let errors = List.length (List.filter (fun (p : Diagnostics.problem) -> p.severity = Error) all) in
  let warnings = List.length all - errors in
  let count = el "problem-count" in
  El.set_children count [];
  let badge cls text = El.append_children count [ el_of "span" ~cls ~text:(v (text ^ " ")) ] in
  if errors > 0 then badge "e" (num errors ^ " ✕");
  if warnings > 0 then badge "w" (num warnings ^ " ⚠");
  (* The rows that stay are kept as they are *)
  let list = el "problems" in
  let rows = ref (List.map (fun li -> Option.value ~default:Jstr.empty (Dom.data li "key"), li) (El.children ~only_els:true list)) in
  El.set_children list (List.map (fun (p : Diagnostics.problem) ->
      let key = Jstr.v (key p) in
      match List.find_opt (fun (k, _) -> Jstr.equal k key) !rows with
      | Some (_, row) ->
        rows := List.filter (fun (k, _) -> not (Jstr.equal k key)) !rows;
        row
      | None ->
        let li = Dom.el "li" in
        Jv.set (Dom.get_prop li "dataset") "key" (Jv.of_jstr key);
        Dom.set_prop li "className" (Jv.of_string (severity_name p.severity));
        Dom.set_prop li "innerHTML" (Jv.of_string "<span class=\"sev\"></span><span class=\"loc\"></span><span class=\"msg\"></span>");
        let q sel = Option.get (Dom.query li sel) in
        Dom.set_text (q ".sev") (v (icon p.severity));
        Dom.set_text (q ".loc") (match p.file with
            | Some f when not (Jstr.is_empty f) ->
              Jstr.concat [ f; (match p.line with Some l when l <> 0 -> v (":" ^ num l) | _ -> Jstr.empty);
                            (match p.column with Some c when c <> 0 -> v (":" ^ num c) | _ -> Jstr.empty) ]
            | _ -> Jstr.empty);
        Dom.set_text (q ".msg") p.message;
        suggest_packages li p;
        Option.iter (trace_link li p) p.error;
        if p.severity <> Info then ai_fix_link li p;
        (match p.file with
         | Some f when not (Jstr.is_empty f) && has_file f ->
           El.set_class (v "link") true li;
           Dom.set_prop li "title" (Jv.of_string "Show in the editor");
           Dom.on' li Ev.click (fun _ -> open_file ?line:p.line ?column:p.column f; reveal "edit")
         | _ -> ());
        li) all);
  if all = [] then Dom.set_prop list "innerHTML" (Jv.of_string "<li class=\"empty\">No problems</li>");
  App_engine.show_fix ()

let exports =
  Jv.obj [|
    "updateProblems", Jv.callback ~arity:1 (fun _ -> update (); Jv.undefined);
    "addPackage", Jv.callback ~arity:1 (fun n -> add_package (Jv.to_jstr n); Jv.undefined);
    "list", Jv.callback ~arity:1 (fun _ -> Jv.of_list problem_js !problems);
  |]
