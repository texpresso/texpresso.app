(* Problems of a compilation: { severity: 'error' | 'warning' | 'info', file,
   line, column, message, error }, file, line and column being null when
   unknown (column: in bytes from 1, where the engine places an error), error
   the index of an error in the clock of the engine (its trace: QUERY.trace),
   or null.

   - errors and some warnings come from the diagnostics channel of the engine
     (CHAN_DIAG in rmain.c): records 'E' or 'W', "#N#" (an error the clock
     recorded), "file:line:column: message", '\0';
   - LaTeX, package and class warnings, and bad boxes, are found in the log.
     Their file is the innermost one open at that point: TeX prints "(name"
     when it opens a file and ")" when it closes it.

   (A port of ui/diagnostics.js.) *)

type severity = Error | Warning | Info

let severity_name = function Error -> "error" | Warning -> "warning" | Info -> "info"

(* A problem. Those of the log have no column nor error (undefined in
   JavaScript, null for those of the diagnostics): [of_log] *)
type problem = {
  severity : severity;
  file : Jstr.t option;
  line : int option;
  column : int option;
  mutable message : Jstr.t;
  error : int option;
  of_log : bool;
}

let dot_slashes_re = Js.re {|^(?:\.\/+)+|}
(* "./name" → "name" *)
let clean_file name = Js.replace dot_slashes_re ~by:"" name

let count_re = Js.re {|^#(\d+)#|}
let location_re = Js.re ~flags:"s" {|^(.*?):(\d+)(?::(\d+))?: |}
let bangs_re = Js.re {|^(?:!\s*)+|}
let lowercase_re = Js.re "^[a-z]"
let parse_diagnostics (bytes : Brr.Tarray.uint8) =
  let text = Js.decode bytes in
  let problems = ref [] in
  Jstr.cuts ~sep:(Jstr.v "\000") text |> List.iter (fun record ->
    if not (Jstr.is_empty record) then begin
      let severity =
        if Jstr.equal (Js.char_at record 0) (Jstr.v "E") then Error else Warning in
      let text = ref (Jstr.slice ~start:1 record) in
      let file = ref None and line = ref None and column = ref None and error = ref None in
      (match Js.exec count_re !text with
       | Some n ->
         error := Option.map Js.int_of (Js.group n 1);
         text := Jstr.slice ~start:(Jstr.length (Brr.Regexp.Result.match' n)) !text
       | None -> ());
      let m = Js.exec location_re !text in
      (match m with
       | Some m ->
         file := Option.map clean_file (Js.group m 1);
         line := Option.map Js.int_of (Js.group m 2);
         column := Option.map Js.int_of (Js.group m 3);
         text := Jstr.slice ~start:(Jstr.length (Brr.Regexp.Result.match' m)) !text
       | None -> ());
      (* The "! " of the terminal, should a message start with it *)
      let text = Jstr.trim (Js.replace bangs_re ~by:"" (Jstr.trim !text)) in
      (* Explanations of a warning come as more warnings, without location *)
      match !problems with
      | last :: _ when m = None && severity = Warning && last.severity = Warning
                       && Js.test lowercase_re text ->
        last.message <- Jstr.concat [last.message; Jstr.sp; text]
      | _ ->
        if not (Jstr.is_empty text) then
          problems := { severity; file = !file; line = !line; column = !column;
                        message = text; error = !error; of_log = false } :: !problems
    end);
  List.rev !problems

let warning_start =
  Js.re {|^(?:(LaTeX|Package|Class|Module)\s*(\S*)\s+Warning:|LaTeX Font Warning:|(Overfull|Underfull) \\[hv]box)|}

let file_like_re = Js.re "[./]"
let digit_re = Js.re {|^\d|}
let paren_prefix_re = Js.re {|^\([^)]*\)\s*|}
let input_line_re = Js.re {|on input line (\d+)\.?|}
let at_lines_re = Js.re {|at lines? (\d+)|}
let detected_re = Js.re {|\s+detected at line.*$|}
let in_paragraph_re = Js.re {|\s+in (paragraph|alignment) at lines?.*$|}
let package_warning_re = Js.re {|^(?:Package|Class|Module)\s+(\S+)\s+Warning:\s*|}
let latex_warning_re = Js.re {|^LaTeX(?: Font)? Warning:\s*|}
let on_input_line_re = Js.re {|\s*on input line \d+\.?|}
(* Warnings of the log text *)
let parse_log log =
  let problems = ref [] in
  let lines = Array.of_list (Jstr.cuts ~sep:Jstr.nl log) in
  let stack = ref [] in (* files open at the current position, innermost first *)
  (* Update the file stack with the parentheses of a line (outside warnings) *)
  let scan_files text =
    let re = Js.re ~flags:"g" {|\((?:"([^"]+)"|([^\s()"]+))|\)|} in
    let rec loop () =
      match Js.exec re text with
      | None -> ()
      | Some m ->
        if Jstr.equal (Brr.Regexp.Result.match' m) (Jstr.v ")") then
          (match !stack with _ :: rest -> stack := rest | [] -> ())
        else begin
          let name = match Js.group m 1 with Some n -> n | None -> Option.get (Js.group m 2) in
          (* Something that looks like a file name; otherwise a parenthesis
             of the text, which is closed by its ")" *)
          stack := (if Js.test file_like_re name && not (Js.test digit_re name)
                    then Some (clean_file name) else None) :: !stack
        end;
        loop ()
    in
    loop ()
  in
  let current_file () = List.find_map Fun.id !stack in
  let n = Array.length lines in
  let i = ref 0 in
  while !i < n do
    let text = lines.(!i) in
    (match Js.exec warning_start text with
     | None -> scan_files text
     | Some m ->
       (* A warning continues on the following lines up to a blank line
          (package warnings indent them with "(name)") *)
       let message = ref text and j = ref (!i + 1) in
       let bad_box = Js.group m 3 <> None in
       if not bad_box then
         while !j < n && not (Jstr.is_empty (Jstr.trim lines.(!j)))
               && not (Js.test warning_start lines.(!j)) do
           message := Jstr.concat [!message; Jstr.sp;
                                   Jstr.trim (Js.replace paren_prefix_re ~by:"" lines.(!j))];
           incr j
         done;
       i := !j - 1;
       let line = ref None and severity = ref Warning in
       (match Js.exec input_line_re !message with
        | Some lm -> line := Option.map Js.int_of (Js.group lm 1)
        | None -> ());
       if bad_box then begin
         severity := Info;
         (match Js.exec at_lines_re !message with
          | Some lm -> line := Option.map Js.int_of (Js.group lm 1)
          | None -> ());
         message := Js.replace detected_re ~by:""
             (Js.replace in_paragraph_re ~by:"" !message)
       end;
       message := Js.replace package_warning_re ~by:"$1: "
           (Js.replace latex_warning_re ~by:"" !message);
       message := Jstr.trim (Js.replace (Js.re ~flags:"g" {|\s+|}) ~by:" "
                               (Js.replace on_input_line_re ~by:"" !message));
       problems := { severity = !severity; file = current_file (); line = !line; column = None;
                     message = !message; error = None; of_log = true } :: !problems);
    incr i
  done;
  List.rev !problems

(* As JavaScript prints a field: null, undefined (of_log) or the number *)
let field_text of_log = function
  | Some x -> string_of_int x
  | None -> if of_log then "undefined" else "null"

(* Errors first, then warnings and bad boxes, in order of position *)
let collect_problems diag log fatal =
  let problems = parse_diagnostics diag @ parse_log log in
  let problems =
    match fatal with
    | Some fatal when not (List.exists (fun p -> p.severity = Error) problems) ->
      problems @ [{ severity = Error; file = None; line = None; column = None;
                    message = fatal; error = None; of_log = true }]
    | _ -> problems
  in
  let rank = function Error -> 0 | Warning -> 1 | Info -> 2 in
  let seen = Hashtbl.create 16 in
  problems
  |> List.filter (fun p ->
      let key = String.concat "\n" [
          severity_name p.severity;
          (match p.file with Some f -> Jstr.to_string f | None -> "null");
          (match p.line with Some l -> string_of_int l | None -> "null");
          field_text p.of_log p.column;
          Jstr.to_string p.message] in
      if Hashtbl.mem seen key then false else (Hashtbl.add seen key (); true))
  |> List.mapi (fun i p -> (i, p))
  |> List.stable_sort (fun (i, a) (j, b) -> compare (rank a.severity, i) (rank b.severity, j))

(* The objects of JavaScript: those of the log without column nor error *)
let to_js ?i p =
  let open Jv in
  let fields =
    [ "severity", of_string (severity_name p.severity);
      "file", Js.nullable of_jstr p.file;
      "line", Js.nullable of_int p.line ]
    @ (if p.of_log then [ "message", of_jstr p.message ]
       else [ "column", Js.nullable of_int p.column;
              "message", of_jstr p.message;
              "error", Js.nullable of_int p.error ])
    @ (match i with Some i -> ["i", of_int i] | None -> []) in
  obj (Array.of_list fields)

let exports =
  Jv.obj [|
    "parseDiagnostics", Jv.callback ~arity:1 (fun bytes ->
        Jv.of_list to_js (parse_diagnostics (Brr.Tarray.of_jv bytes)));
    "parseLog", Jv.callback ~arity:1 (fun log ->
        Jv.of_list to_js (parse_log (Jv.to_jstr log)));
    "collectProblems", Jv.callback ~arity:3 (fun diag log fatal ->
        let fatal = if not (Js.truthy fatal) then None
          else Some (Jv.to_jstr fatal) in
        Jv.of_list (fun (i, p) -> to_js ~i p)
          (collect_problems (Brr.Tarray.of_jv diag) (Jv.to_jstr log) fatal));
  |]
