(* (A port of ui/diagnostics.js.) *)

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
    (* (the limit of the engine: not a problem) *)
    if not (Jstr.is_empty record) && not (Js.Str.equal (Js.char_at record 0) (Jstr.v "L")) then begin
      let severity =
        if Js.Str.equal (Js.char_at record 0) (Jstr.v "E") then Error else Warning in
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
      | last :: _ when Option.is_none m && severity = Warning && last.severity = Warning
                       && Js.test lowercase_re text ->
        last.message <- Jstr.concat [last.message; Jstr.sp; text]
      | _ ->
        if not (Jstr.is_empty text) then
          problems := { severity; file = !file; line = !line; column = !column;
                        message = text; error = !error; of_log = false } :: !problems
    end);
  List.rev !problems

(* The first record, "L" and the number *)
let limit (bytes : Brr.Tarray.uint8) =
  let n = min (Brr.Tarray.length bytes) 16 in
  let head = Js.decode (Brr.Tarray.sub ~stop:n bytes) in
  if Jstr.is_empty head || not (Js.Str.equal (Js.char_at head 0) (Jstr.v "L")) then None
  else
    let num = List.hd (Jstr.cuts ~sep:(Jstr.v "\000") (Jstr.slice ~start:1 head)) in
    match int_of_string_opt (Jstr.to_string num) with Some l when l > 0 -> Some l | _ -> None

let cap limit problems =
  match limit with
  | None -> problems, false
  | Some limit ->
    let others = ref 0 and left = ref false in
    let kept = List.filter (fun p ->
        if p.severity = Error then true
        else if !others < limit then (incr others; true)
        else (left := true; false)) problems in
    kept, !left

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
let parens_re = Js.re ~flags:"g" {|\((?:"([^"]+)"|([^\s()"]+))|\)|}
let spaces_re = Js.re ~flags:"g" {|\s+|}
(* Warnings of the log text *)
let parse_log ?limit log =
  let problems = ref [] and count = ref 0 in
  let full () = match limit with Some l -> !count >= l | None -> false in
  let lines = Array.of_list (Jstr.cuts ~sep:Jstr.nl log) in
  let stack = ref [] in (* files open at the current position, innermost first *)
  (* Update the file stack with the parentheses of a line (outside warnings) *)
  let scan_files text =
    let re = parens_re in
    Brr.Regexp.set_last_index re 0;
    let rec loop () =
      match Js.exec re text with
      | None -> ()
      | Some m ->
        if Js.Str.equal (Brr.Regexp.Result.match' m) (Jstr.v ")") then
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
  while !i < n && not (full ()) do
    let text = lines.(!i) in
    (match Js.exec warning_start text with
     | None -> scan_files text
     | Some m ->
       (* A warning continues on the following lines up to a blank line
          (package warnings indent them with "(name)") *)
       let message = ref text and j = ref (!i + 1) in
       let bad_box = Option.is_some (Js.group m 3) in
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
       message := Jstr.trim (Js.replace spaces_re ~by:" "
                               (Js.replace on_input_line_re ~by:"" !message));
       incr count;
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
let rec collect_problems diag log fatal =
  let limit = limit diag in
  (* (one more than kept: whether some are left out) *)
  order (fst (cap limit (parse_diagnostics diag @ parse_log ?limit:(Option.map succ limit) log))) fatal

and order problems fatal =
  let problems =
    match fatal with
    | Some fatal when not (List.exists (fun p -> p.severity = Error) problems) ->
      problems @ [{ severity = Error; file = None; line = None; column = None;
                    message = fatal; error = None; of_log = true }]
    | _ -> problems
  in
  let rank = function Error -> 0 | Warning -> 1 | Info -> 2 in
  let seen = Js.Strings.create 16 in
  problems
  |> List.filter (fun p ->
      let key = String.concat "\n" [
          severity_name p.severity;
          (match p.file with Some f -> Jstr.to_string f | None -> "null");
          (match p.line with Some l -> string_of_int l | None -> "null");
          field_text p.of_log p.column;
          Jstr.to_string p.message] in
      if Js.Strings.mem seen key then false else (Js.Strings.add seen key (); true))
  |> List.mapi (fun i p -> (i, p))
  |> List.stable_sort (fun (i, a) (j, b) ->
      match Int.compare (rank a.severity) (rank b.severity) with 0 -> Int.compare i j | c -> c)
