(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let severity_name = Diagnostics.severity_name
let el_of ?cls ?text tag = Dom.el ?cls ?text tag
let set_jstr k x e = El.set_prop (El.Prop.jstr (v k)) x e
let button ~cls ~text ~title =
  let b = el_of "button" ~cls ~text:(v text) in
  set_jstr "type" (v "button") b;
  set_jstr "title" (v title) b;
  b
let msg li = Option.get (Dom.query li ".msg")
(* The number of a question to the engine *)
let stop e = Ev.stop_propagation e
let num x = string_of_int x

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
let leading_space_re = lazy (Js.re {|^\s+|}) (* (as trimStart) *)
let bundle_prefix = "bundle://"

(* The trace of an error, asked of the engine when shown: the token at
   fault, the macro calls it was in, innermost first, and the place TeX
   was reading, each opening its place (a file of the distribution: read
   only) *)
let trace_question (p : Diagnostics.problem) error =
  { Engine_messages.Page.kind = Trace; path = Option.value ~default:Jstr.empty p.file;
    line = 0; column = 0; arg = None; flag = Some error }

let trace_link li (p : Diagnostics.problem) error =
  let b = button ~cls:"trace-link" ~text:"trace" ~title:"The token at fault, and the macro calls it was in" in
  El.append_children (msg li) [ b ];
  Dom.on' b Ev.click (fun e ->
      stop e;
      let next = match El.parent li with
        | None -> None
        | Some parent ->
          let rec after = function x :: (y :: _ as r) -> if x == li then Some y else after r | _ -> None in
          after (El.children ~only_els:true parent) in
      match next with
      | Some next when El.class' (v "trace") next -> El.remove next
      | _ ->
        ignore (
          let* fields = ask_engine (trace_question p error) in
          let fields = Array.of_list (Option.value ~default:[] fields) in
          let box = el_of "li" ~cls:"trace" in
          let list = Dom.el "ol" in
          El.append_children box [ list ];
          let last = ref None in
          let i = ref 0 in
          while !i + 4 <= Array.length fields do
            let path = fields.(!i) in
            let number x = int_of_float (Js.number x) in
            let line = number fields.(!i + 1) and column = number fields.(!i + 2) in
            let text = fields.(!i + 3) in
            let place = Jstr.concat [ path; v ":"; v (num line); v ":"; v (num column) ] in
            if not (match !last with Some l -> Js.Str.equal l place | None -> false) then begin
              last := Some place;
              let bundle = Jstr.starts_with ~prefix:(v bundle_prefix) path in
              let at = Utf.units_of_bytes text (column - 1) in
              let name = match Js.exec (Lazy.force command_re) (Jstr.slice ~start:at text) with
                | Some m -> Option.get (Js.group m 0) | None -> Jstr.empty in
              let item = Dom.el "li" in
              El.append_children list [ item ];
              let loc = el_of "span" ~cls:"loc"
                  ~text:(Jstr.concat [ (if bundle then Jstr.slice ~start:(String.length bundle_prefix) path else path);
                                       v ":"; v (num line); v ":"; v (num column) ]) in
              let code = Dom.el "code" in
              El.append_children item [ loc; code ];
              let before = Js.replace (Lazy.force leading_space_re) ~by:"" (Jstr.slice ~stop:at text) in
              let n = Jstr.length name in
              let mark = el_of "mark" ~text:(if n > 0 then name else Jstr.slice ~start:at ~stop:(at + 1) text) in
              El.append_children code
                [ El.txt (Jstr.slice ~start:(-60) before); mark;
                  El.txt (Jstr.slice ~stop:60 (Jstr.slice ~start:(at + (if n > 0 then n else 1)) text)) ];
              if bundle || has_file path then begin
                El.set_class (v "link") true item;
                set_jstr "title" (v (if bundle then "Show in the distribution" else "Show in the editor")) item;
                Dom.on' item Ev.click (fun _ ->
                    if bundle then
                      show_bundle_file ~name ~path ~line ~column:(column - 1)
                    else begin
                      open_file ~line ~column path;
                      App_layout.reveal "edit"
                    end)
              end
            end;
            i := !i + 4
          done;
          if List.is_empty (El.children ~only_els:true list) then
            Dom.set_text box (v "The engine does not have this error any more: compile again.");
          El.insert_siblings `After li [ box ];
          ok ()))

(* \usepackage{name} in the preamble of the main file: after its last
   \usepackage, else before \begin{document} *)

(* A problem shown in the editor: at its place; in a file hidden (a
   package of the project...), at the first place of its trace, outward,
   in a file shown (else its own) *)
let show_problem (p : Diagnostics.problem) file =
  let show ?line ?column path = open_file ?line ?column path; App_layout.reveal "edit" in
  match p.error with
  | Some error when App_files.is_hidden file ->
    Fut.await (ask_engine (trace_question p error)) (fun fields ->
        let fields = match fields with Ok (Some l) -> Array.of_list l | _ -> [||] in
        let number x = int_of_float (Js.number x) in
        let rec shown i =
          if i + 4 > Array.length fields then None
          else
            let path = fields.(i) in
            if has_file path && not (App_files.is_hidden path) then Some (path, number fields.(i + 1), number fields.(i + 2))
            else shown (i + 4) in
        match shown 0 with
        | Some (path, line, column) -> show ~line ~column path
        | None -> show ?line:p.line ?column:p.column file)
  | _ -> show ?line:p.line ?column:p.column file
let begin_document_re = lazy (Js.re ~flags:"m" {|^[ \t]*\\begin\{document\}|})
let usepackage_re = lazy (Js.re ~flags:"gm" {|^[ \t]*\\usepackage\b.*$|})

let add_package name =
  match main () with
  | None -> notify (v "No main file to add the package to.")
  | Some main when Jstr.is_empty main -> notify (v "No main file to add the package to.")
  | Some main ->
    open_file main;
    App_layout.reveal "edit";
    let editor = editor () in
    let doc = Cm.State.doc (Cm.View.state editor) in
    let text = Cm.Text.to_string doc in
    let end_ = Regexp.search (Lazy.force begin_document_re) text in
    let preamble = if end_ < 0 then text else Jstr.slice ~stop:end_ text in
    let last = match List.rev (Array.to_list (Js.match_all (Lazy.force usepackage_re) preamble)) with
      | m :: _ -> Some m | [] -> None in
    let at = match last with
      | Some m -> Regexp.Result.start_index m + Jstr.length (Option.get (Js.group m 0)) + 1
      | None -> if end_ < 0 then 0 else end_ in
    let insert = Jstr.concat [ v "\\usepackage{"; name; v "}\n" ] in
    let length = Cm.Text.length doc in
    let pos = Int.min at length in
    Cm.View.dispatch editor
      ~changes:[ { Cm.from = pos; to_ = None;
                   insert = (if pos = length && Option.is_some last then Jstr.append (v "\n") insert else insert) } ]
      ~anchor:(pos + Jstr.length insert - 1) ~scroll_into_view:true;
    Cm.View.focus editor

(* An undefined command: the package defining it (hints.ml), with a button
   adding it to the preamble *)
let undefined_re = lazy (Js.re "^Undefined control sequence")
let command_name_re = lazy (Js.re ~flags:"g" {|\\([A-Za-z@]+)|})

let suggest_packages li (p : Diagnostics.problem) =
  match p.file, p.line with
  | Some file, Some line when Js.test (Lazy.force undefined_re) p.message && not (Jstr.is_empty file) && line <> 0 ->
    let text = match App_index.text_of file with
      | Some bytes ->
        if line < 1 then Jstr.empty
        else Option.value ~default:Jstr.empty (List.nth_opt (Jstr.cuts ~sep:(v "\n") (decode bytes)) (line - 1))
      | None -> Jstr.empty in
    let seen = ref [] in
    (* (the command at the column of the error, else those of its line) *)
    let at = match p.column with Some c when c <> 0 -> Some (Utf.units_of_bytes text (c - 1)) | _ -> None in
    let rec each = function
      | [] -> ok ()
      | m :: rest ->
        let index = Regexp.Result.start_index m in
        let command = Option.get (Js.group m 1) in
        if (match at with Some a -> index <> a | None -> false) then each rest
        else
          let* names = Fut.map (fun n -> Ok n) (Hints.providers_of command) in
          if List.is_empty names || List.exists (Js.Str.equal command) !seen then each rest
          else begin
            seen := command :: !seen;
            let column = Array.length (Js.chars (Jstr.slice ~stop:(index + 1) text)) in
            let* def = ask_engine { Engine_messages.Page.kind = Definition; path = file; line; column; arg = Some text; flag = None } in
            let nth i = Option.bind def (fun d -> List.nth_opt d i) in
            if Option.is_none def || (match nth 1 with Some f -> not (Jstr.is_empty f) | None -> false)
               || not (match nth 2 with Some f -> Js.Str.equal f (v "undefined") | None -> false) then each rest
            else
              let* loaded = Fut.map (fun l -> Ok l)
                  (Fut.of_list (List.map (fun n -> package_loaded n line file) names)) in
              if List.exists Fun.id loaded then each rest
              else begin
                let fix = el_of "span" ~cls:"fix" in
                let first = List.hd names in
                let add = el_of "button" ~text:(Jstr.concat [ v "Add \\usepackage{"; first; v "}" ]) in
                set_jstr "type" (v "button") add;
                set_jstr "title" (Jstr.concat [ v "\\"; command; v " is defined by "; Jstr.concat ~sep:(v ", ") names ]) add;
                Dom.on' add Ev.click (fun e -> stop e; add_package first);
                El.append_children fix [ El.txt (Jstr.concat [ v "\\"; command; v ": " ]); add ];
                El.append_children (msg li) [ fix ];
                each rest
              end
          end in
    ignore (each (Array.to_list (Js.match_all (Lazy.force command_name_re) text)))
  | _ -> ()

(* More of a row: the button of a citation undefined that Zotero has
   (app_zotero) *)
let citation_fix : (El.t -> Diagnostics.problem -> unit) ref = ref (fun _ _ -> ())

let icon = function Diagnostics.Error -> "✕" | Warning -> "⚠" | Info -> "ⓘ"

(* The key of a row: the fields of the problem as JavaScript prints them,
   but its severity (a row stays when it changes) *)
let key (p : Diagnostics.problem) =
  String.concat "\n" [
    (match p.file with Some f -> Jstr.to_string f | None -> "null");
    (match p.line with Some l -> num l | None -> "null");
    Diagnostics.field_text p.of_log p.column;
    Jstr.to_string p.message;
    Diagnostics.field_text p.of_log p.error ]

(* The problems as the engine emits them, through its backtracks
   (problem_track.ml) *)
let track = Problem_track.create ()
let has_stale () = Problem_track.has_stale track
let finish () = Problem_track.finish track

(* The rows of the list, its last line, and the badges, as last shown: the
   list is left alone when they are the same (rebuilt, its rows were laid
   out again at every output) *)
let shown_rows = ref [] and shown_last = ref None and shown_count = ref (-1, -1, false)

let update () =
  let progress = progress () in
  (* (at most the warnings the engine reports: a big document can have
     thousands, the log is read up to them, and one more to tell) *)
  let limit = Diagnostics.limit (Output.data diag) in
  Problem_track.update track ~progress ~diag:(Diagnostics.parse_diagnostics (Output.data diag))
    ~log:(Diagnostics.parse_log ?limit:(Option.map succ limit) (decode (Output.data log)));
  let shown, left = Diagnostics.cap limit (Problem_track.shown track ~progress) in
  let collected = Diagnostics.order shown
      (match !fatal_message with Some m when not (Jstr.is_empty m) -> Some m | _ -> None) in
  problems := List.map (fun (i, (p : Diagnostics.problem)) ->
      i, { p with file = Option.map App_engine.project_file p.file }) collected;
  let all = List.map snd !problems in
  let errors = List.length (List.filter (fun (p : Diagnostics.problem) -> p.severity = Error) all) in
  let warnings = List.length all - errors in
  if !shown_count <> (errors, warnings, left) then begin
    shown_count := (errors, warnings, left);
    let count = el "problem-count" in
    El.set_children count [];
    let badge cls text = El.append_children count [ el_of "span" ~cls ~text:(v (text ^ " ")) ] in
    if errors > 0 then badge "e" (num errors ^ " ✕");
    if warnings > 0 then badge "w" (num warnings ^ (if left then "+" else "") ^ " ⚠")
  end;
  (* The rows that stay are kept as they are *)
  let list = el "problems" in
  let rows = Js.Strings.create 64 in
  List.iter (fun li -> Option.iter (fun k -> Js.Strings.replace rows (Jstr.to_string k) li) (Dom.data li "key"))
    (El.children ~only_els:true list);
  let rows_now = List.map (fun (p : Diagnostics.problem) ->
      let key = Jstr.v (key p) in
      match Js.Strings.find_opt rows (Jstr.to_string key) with
      | Some row ->
        Js.Strings.remove rows (Jstr.to_string key);
        (* (its severity, which may have changed) *)
        if not (El.class' (v (severity_name p.severity)) row) then begin
          List.iter (fun sev -> El.set_class (v (severity_name sev)) (sev = p.severity) row)
            Diagnostics.[ Error; Warning; Info ];
          Option.iter (fun s -> Dom.set_text s (v (icon p.severity))) (Dom.query row ".sev")
        end;
        row
      | None ->
        let li = Dom.el "li" in
        El.set_at (v "data-key") (Some key) li;
        set_jstr "className" (v (severity_name p.severity)) li;
        set_jstr "innerHTML" (v "<span class=\"sev\"></span><span class=\"loc\"></span><span class=\"msg\"></span>") li;
        let q sel = Option.get (Dom.query li sel) in
        Dom.set_text (q ".sev") (v (icon p.severity));
        Dom.set_text (q ".loc") (match p.file with
            | Some f when not (Jstr.is_empty f) ->
              Jstr.concat [ f; (match p.line with Some l when l <> 0 -> v (":" ^ num l) | _ -> Jstr.empty);
                            (match p.column with Some c when c <> 0 -> v (":" ^ num c) | _ -> Jstr.empty) ]
            | _ -> Jstr.empty);
        Dom.set_text (q ".msg") p.message;
        suggest_packages li p;
        !citation_fix li p;
        Option.iter (trace_link li p) p.error;
        if p.severity <> Info then ai_fix_link li p;
        (match p.file with
         | Some f when not (Jstr.is_empty f) && has_file f ->
           El.set_class (v "link") true li;
           set_jstr "title" (v "Show in the editor") li;
           Dom.on' li Ev.click (fun _ -> show_problem p f)
         | _ -> ());
        li) all in
  let last = if List.is_empty all then Some "No problems" else match limit with
    | Some l when left -> Some (Printf.sprintf "More warnings: the first %d only (the log has them all)" l)
    | _ -> None in
  let same = List.length rows_now = List.length !shown_rows && List.for_all2 ( == ) rows_now !shown_rows in
  if not same || last <> !shown_last then begin
    shown_rows := rows_now;
    shown_last := last;
    El.set_children list rows_now;
    Option.iter (fun text -> El.append_children list [ el_of "li" ~cls:"empty" ~text:(v text) ]) last
  end;
  App_engine.show_fix ()
