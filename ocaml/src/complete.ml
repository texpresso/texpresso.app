(* The usage table (JSON) stays a value of JavaScript (Json_value), as the
   answers of the engine.

   (A port of ui/complete.js.) *)

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok
let text = Json_value.text
let opt' o k = if Json_value.is_none o then Json_value.undefined else Json_value.get' o k
let opt = Json_value.field

let query = [ "complete", 0; "prefix", 1; "environments", 2; "definition", 3; "trace", 4 ]
let q name = match List.find_opt (fun (k, _) -> String.equal k name) query with Some (_, n) -> n | None -> raise Not_found

(* The commands whose arguments are completed, by kind *)
let arguments = [
  "environment", [ "begin"; "end" ];
  "package", [ "usepackage"; "RequirePackage" ];
  "class", [ "documentclass"; "LoadClass" ];
  "label", [ "ref"; "eqref"; "pageref"; "cref"; "Cref"; "cpageref"; "Cpageref"; "autoref"; "Autoref";
             "nameref"; "vref"; "Vref"; "labelcref"; "crefrange" ];
  "citation", [ "cite"; "citep"; "citet"; "citealt"; "citealp"; "citeauthor"; "citeyear"; "nocite";
                "Cite"; "Citep"; "Citet"; "parencite"; "textcite"; "autocite"; "footcite" ];
]
let kind_of command = List.find_map (fun (kind, names) -> if List.exists (String.equal command) names then Some kind else None) arguments

(* UTF-16 units of a string *)
let code = Js.Str.code_at
let is_delimiter c = c = Char.code '{' || c = Char.code '}' || c = Char.code ',' || c = Char.code '\\' || c = Char.code '%'
let is_letter c = (c >= Char.code 'a' && c <= Char.code 'z') || (c >= Char.code 'A' && c <= Char.code 'Z')

type argument = { kind : string; command : Jstr.t; start : int }

(* The argument of a command of [arguments] before column col of the line
   (start: the name being typed, after the brace or the comma of a list) *)
let argument_context text col =
  let i = ref col in
  while !i > 0 && not (is_delimiter (code text (!i - 1))) && col - !i < 200 do decr i done;
  let start = ref !i in
  while !start < col && (code text !start = Char.code ' ' || code text !start = Char.code '\t') do incr start done;
  let j = ref !i in
  (* the elements before, in a list *)
  while code text (!j - 1) = Char.code ',' do
    decr j;
    while !j > 0 && not (is_delimiter (code text (!j - 1))) do decr j done
  done;
  if code text (!j - 1) <> Char.code '{' then None
  else begin
    decr j;
    (* the options, the star *)
    let continue = ref true in
    while !continue && code text (!j - 1) = Char.code ']' do
      let open_ = Js.last_index_of ~from:(!j - 1) text (v "[") in
      if open_ < 0 then continue := false else j := open_
    done;
    if code text (!j - 1) = Char.code '*' then decr j;
    let end_ = !j in
    while !j > 0 && is_letter (code text (!j - 1)) do decr j done;
    if code text (!j - 1) <> Char.code '\\' then None
    else
      let command = Js.Str.slice text !j end_ in
      Option.map (fun kind -> { kind; command; start = !start }) (kind_of (Jstr.to_string command))
  end

let index = Brr.Regexp.Result.start_index
let whole m = Option.value (Js.group m 0) ~default:Jstr.empty
let set_last_index = Brr.Regexp.set_last_index

(* The matches of a regular expression (flag g) from offset from, while f
   says to go on *)
let rec scan re s f =
  match Js.exec re s with
  | Some m -> if f m then scan re s f
  | None -> ()

(* The environment open at offset end of text (of the \begin{NAME} and
   \end{NAME} before it, out of the comments) *)
let open_environment text end_ =
  let stack = ref [] in
  let re = Js.re ~flags:"g" {|%[^\n]*|\\\\|\\(begin|end)\{([^}\n]*)\}|} in
  set_last_index re 0;
  scan re text (fun m ->
      if index m >= end_ then false
      else begin
        (match Js.group m 1 with
         | Some kind when index m + Js.Str.length (whole m) <= end_ ->
           if Js.Str.equal kind (v "begin") then stack := Option.get (Js.group m 2) :: !stack
           else (match !stack with _ :: rest -> stack := rest | [] -> ())
         | _ -> ());
        true
      end);
  match !stack with top :: _ -> Some top | [] -> None

let base path = Jstr.slice ~start:(Js.last_index_of path (v "/") + 1) path

(* An item of an answer: groups of 5 fields (name, kind, path, line, text) *)
type item = { name : Json_value.t; ikind : Json_value.t; path : Json_value.t; line : float; itext : Json_value.t }

let items ?(from = 0) fields =
  let n = Json_value.length fields in
  let rec go i acc =
    if i + 5 > n then List.rev acc
    else
      let f k = Json_value.nth fields (i + k) in
      go (i + 5) ({ name = f 0; ikind = f 1; path = f 2; line = Json_value.number (f 3); itext = f 4 } :: acc) in
  go from []

(* Where an item is defined, for its hint *)
let where_of it =
  Some { (Hints.defined_in (if Json_value.is_none it.path then Jstr.empty else text it.path))
         with primitive = Json_value.equal_jstr it.ikind (v "primitive") }

let bundle_re = Js.re {|^bundle:\/\/|}

(* Where an item is defined, for its detail: "file.tex:12", "format" *)
let place it =
  if Json_value.truthy it.path then Jstr.concat [ base (Js.replace bundle_re ~by:"" (text it.path)); v ":"; v (Js.num_str it.line) ]
  else if Json_value.equal_jstr it.ikind (v "macro") then v "format"
  else Jstr.empty

(* The groups of a macro's text at the top level ({1.2}{3}{Title}...) *)
let groups t =
  let n = Js.Str.length t and out = ref [] and i = ref 0 in
  while !i < n do
    if code t !i = Char.code '{' then begin
      let depth = ref 0 and j = ref !i and stop = ref false in
      while not !stop && !j < n do
        let c = code t !j in
        if c = Char.code '{' then incr depth
        else if c = Char.code '}' then begin decr depth; if !depth = 0 then stop := true end;
        if not !stop then incr j
      done;
      out := Js.replace (Js.re ~flags:"g" "[{}]") ~by:"" (Js.Str.slice t (!i + 1) !j) :: !out;
      i := !j
    end;
    incr i
  done;
  List.rev !out

(* The detail of a label (its number and page) or a citation (its text),
   from the macro \r@NAME or \b@KEY *)
let label_detail kind t =
  let t' = if Json_value.is_none t then Jstr.empty else text t in
  let g = groups t' in
  let nth i = match List.nth_opt g i with Some s -> s | None -> Jstr.empty in
  if kind = "label" then
    Jstr.concat [ v "label "; (if Jstr.is_empty (nth 0) then v "?" else nth 0);
                  (if Jstr.is_empty (nth 1) then Jstr.empty else Jstr.append (v ", page ") (nth 1));
                  (if Jstr.is_empty (nth 2) then Jstr.empty else Jstr.append (v ", ") (nth 2)) ]
  else
    let joined = Jstr.concat ~sep:(v " ") (List.filter (fun s -> not (Jstr.is_empty s)) g) in
    Jstr.append (v "citation ") (if Jstr.is_empty joined then text t else joined)

let types kind = match Option.map Jstr.to_string (Json_value.string kind) with
  | Some "macro" -> "function" | Some "primitive" -> "keyword" | _ -> "keyword"
let max_options = 5000 (* (as the engine: more were left out) *)

(* How often documents use each package, class, environment and command
   (vendor/usage/usage.json, from a sample of arXiv): the options are ranked
   by it, more used first among the matches as good, as used where the
   cursor is (see rank). CodeMirror's scores are apart by 100 between kinds
   of matches, by 1 per character of length within: a boost below 99 only
   orders the matches as good. *)
let usage = Hints.shared (fun () ->
    Fut.map (function Ok x -> x | Error _ -> Json_value.null)
      (guard (fun () ->
           let* url = Fut.return (Brr.Uri.of_jstr (v (Js.url "vendor/usage/usage.json"))) in
           let* r = Fetch_now.url (Brr.Uri.to_jstr url) in
           if Brr_io.Fetch.Response.ok r then
             Fut.map (Result.map Json_value.of_json) (Brr_io.Fetch.Body.json (Brr_io.Fetch.Response.as_body r))
           else ok Json_value.null)))

(* Whether offset pos of text is in math: in $…$, \[…\], \(…\), a math
   environment, out of \text{…} and the like (as vendor/usage/build.sh
   counts them), read from the start of the paragraph (math has no blank
   line) *)
let math_environments =
  List.concat_map (fun e -> [ e; e ^ "*" ])
    [ "equation"; "align"; "gather"; "multline"; "flalign"; "alignat"; "eqnarray"; "math"; "displaymath"; "dmath"; "IEEEeqnarray" ]
let text_argument = [ "text"; "textrm"; "textbf"; "textit"; "textsf"; "texttt"; "textup"; "textnormal"; "mbox";
                      "hbox"; "intertext"; "shortintertext"; "tag" ]

type frame = { mode : [ `Text | `Math ]; depth : int; delimiter : Jstr.t option }

let in_math t pos =
  let blank = ref 0 in
  Array.iter (fun m -> blank := index m)
    (Js.match_all (Js.re ~flags:"g" {|\n[ \t]*\n|}) (Js.Str.slice t 0 pos));
  let stack = ref [ { mode = `Text; depth = -1; delimiter = None } ] in
  let depth = ref 0 and pending = ref None in
  let re = Js.re ~flags:"g" {|%[^\n]*|\\(?:(begin|end)\s*\{([^{}\s]*)\}|([A-Za-z]+)|([^]))|(\$\$?)|([{}])|} in
  set_last_index re !blank;
  let push f = stack := f :: !stack and pop () = match !stack with _ :: rest -> stack := rest | [] -> () in
  let is m i s = match Js.group m i with Some x -> Js.Str.equal x (v s) | None -> false in
  scan re t (fun m ->
      if index m + Js.Str.length (whole m) > pos then false
      else begin
        let top = List.hd !stack in
        let mode = top.mode in
        let closes s = match top.delimiter with Some d -> Js.Str.equal d s | None -> false in
        if is m 6 "{" then begin
          incr depth;
          Option.iter (fun p -> push { mode = p; depth = !depth; delimiter = None }) !pending
        end else if is m 6 "}" then begin
          if List.length !stack > 1 && top.depth = !depth then pop ();
          decr depth
        end;
        pending := None;
        let env () = Option.value (Js.group m 2) ~default:(v "undefined") in
        if is m 1 "begin" then begin
          if List.exists (String.equal (Jstr.to_string (env ()))) math_environments && mode = `Text then
            push { mode = `Math; depth = -1; delimiter = Some (Jstr.append (v "env:") (env ())) }
        end else if is m 1 "end" then begin
          if closes (Jstr.append (v "env:") (env ())) then pop ()
        end else begin
          match Js.group m 3, Js.group m 4, Js.group m 5 with
          | Some cs, _, _ ->
            let cs = Jstr.to_string cs in
            if List.exists (String.equal cs) text_argument && mode = `Math then pending := Some `Text
            else if cs = "ensuremath" && mode = `Text then pending := Some `Math
          | None, Some symbol, _ when is m 4 "(" || is m 4 "[" -> push { mode = `Math; depth = -1; delimiter = Some symbol }
          | None, Some _, _ when is m 4 ")" || is m 4 "]" ->
            if closes (v (if is m 4 ")" then "(" else "[")) then pop ()
          | None, _, Some dollar ->
            if closes dollar then pop ()
            else if mode = `Text then push { mode = `Math; depth = -1; delimiter = Some dollar }
          | _ -> ()
        end;
        true
      end);
  (List.hd !stack).mode = `Math

(* The command before offset end of text at its level of braces, in the
   same math or text (as vendor/usage/build.sh reads it): a name,
   begin{ENV}, end{ENV} or None *)
let previous_command t end_ =
  let re = Js.re ~flags:"g" {|%[^\n]*|\\(?:(begin|end)\s*\{([^{}\s]*)\}|([A-Za-z]+)|([()[\]])|[^])|([{}])|\$|} in
  set_last_index re (Int.max 0 (end_ - 4000));
  let depth = ref 0 in
  let last = Js.Ints.create 16 in
  Js.Ints.replace last 0 None;
  scan re t (fun m ->
      if index m >= end_ || index m + Js.Str.length (whole m) > end_ then false
      else begin
        let g i = Js.group m i in
        (match g 5 with
         | Some b when Js.Str.equal b (v "{") -> incr depth; Js.Ints.replace last !depth None
         | Some _ ->
           Js.Ints.remove last !depth;
           decr depth;
           if not (Js.Ints.mem last !depth) then Js.Ints.replace last !depth None
         | None ->
           match g 1, g 3, g 4 with
           | Some kind, _, _ when not (Jstr.is_empty kind) ->
             Js.Ints.replace last !depth (Some (Jstr.concat [ kind; v "{"; Option.value (g 2) ~default:(v "undefined"); v "}" ]))
           | _, Some cs, _ when not (Jstr.is_empty cs) -> Js.Ints.replace last !depth (Some cs)
           | _, _, Some s when not (Jstr.is_empty s) -> Js.Ints.replace last !depth None (* (into or out of math) *)
           | _ -> if Js.Str.equal (whole m) (v "$") then Js.Ints.replace last !depth None);
        true
      end);
  Option.join (Js.Ints.find_opt last !depth)

type context = { math : bool; preamble : bool; environment : Jstr.t option; previous : Jstr.t option }

let package_path_re = Js.re ~flags:"i" {|\.(sty|cls)$|}

(* Where the cursor is, for the ranking: in math, in the preamble (or a
   package), the innermost environment, the command before *)
let context_at state end_ path =
  let head = Cm.Text.slice_string (Cm.State.doc state) 0 end_ in
  let environment = open_environment head end_ in
  let len = Js.Str.length head in
  let has s = Js.Str.index_of head (v s) 0 >= 0 in
  { (* (in math: a paragraph back at most) *)
    math = in_math (Js.Str.slice_from head (Int.max 0 (len - 20000))) (Int.min end_ 20000);
    preamble = Js.test package_path_re path || (has "\\documentclass" && not (has "\\begin{document}"));
    environment = (match environment with Some e when Js.Str.equal e (v "document") -> None | e -> e);
    previous = previous_command head end_ }

(* How many times the document uses each command (\name) and environment
   (begin{name}): counted again every 2 s at most as it is edited *)
let own_uses = ref (None, 0., Js.Tbl.create 0)
let now = Js_date.now
let uses_of doc =
  let d, time, counts = !own_uses in
  if (match d with Some d -> Cm.Text.equal d doc || now () -. time < 2000. | None -> false) then counts
  else begin
    let counts = Js.Tbl.create 256 in
    let t = Cm.Text.to_string doc in
    Array.iter (fun m ->
        let key = match Js.group m 1 with Some e -> Jstr.concat [ v "begin{"; e; v "}" ] | None -> Option.get (Js.group m 2) in
        Js.Tbl.replace counts key (1 + Option.value (Js.Tbl.find_opt counts key) ~default:0))
      (Js.match_all (Js.re ~flags:"g" {|\\(?:begin\s*\{([^{}\s]+)\}|([A-Za-z@]+))|}) t);
    own_uses := (Some doc, now (), counts);
    counts
  end

let num x = if Json_value.is_none x then None else Some (Json_value.as_float x)
let key = function Some s -> s | None -> v "null"

let share table kind name =
  let documents = Json_value.number (opt table "documents") in
  let documents = if documents = 0. || Float.is_nan documents then 1. else documents in
  Option.value (num (opt' (opt table kind) name)) ~default:0. /. documents
let round = Js.round
let boost table kind name = round (12.5 *. Float.log10 (1. +. 99. *. share table kind name))

(* The boost of a command or environment (kind) where the cursor is: its
   share of the documents using it there (in math, the preamble, the body:
   0 to 25), how much more it is used in the environment or after the
   command before (its lift: up to 70), how many times this document uses
   it (up to 20) *)
let rank table ctx uses kind name =
  let commands = kind = "commands" in
  let base = if commands then (if ctx.math then "math" else if ctx.preamble then "preamble" else "commands")
    else if ctx.math then "mathEnvironments" else "environments" in
  let lift = Option.value ~default:1.
      (num (opt' (opt (opt' (opt table "inEnvironment") (key ctx.environment)) kind) name)) in
  let lift = if commands then Float.max lift (Option.value ~default:1. (num (opt' (opt' (opt table "after") (key ctx.previous)) name)))
    else lift in
  let own = Option.value (Js.Tbl.find_opt uses (if commands then name else Jstr.concat [ v "begin{"; name; v "}" ])) ~default:0 in
  Float.min 98. (boost table base name +. Float.min 70. (round (8. *. Float.log2 lift))
                 +. Float.min 20. (round (5. *. Float.log2 (1. +. float own))))

let control_before_re = Js.re {|\\[^\s\\{}[\]()$&#^_%~]*$|}
let name_end_re = Js.re {|[{},\\%\s]|}
let valid_argument_re = Js.re {|^[^{},\\%\s]*$|}
let valid_command_re = Js.re ~flags:"u" {|^[\p{L}@_:]*$|}

let hint_info f = Some (fun () ->
    guard (fun () ->
        let* h = f () in
        ok (Option.map Hints.hint_element h)))

(* A \label{NAME} of a source *)
type label = { label : Jstr.t; file : Jstr.t; line : int }

let tex_completion ~ask ~path ~labels ~files =
  let module C = Cm.Completion in
  let option ?boost ?info label type_ detail = { C.label; type_; detail; boost; info } in
  let source context : C.result option Fut.or_error =
    let state = C.state context and pos = C.pos context in
    let doc = Cm.State.doc state in
    let line = Cm.Text.line_at doc pos in
    let line_from = line.from and line_text = Cm.Text.slice_string doc line.from line.to_ in
    let col = pos - line_from in
    let before = Js.Str.slice line_text 0 col in
    match path () with
    | None -> ok None
    | Some path_text ->
      let where = [ "path", Json_value.of_jstr path_text; "line", Json_value.of_int line.number; "column", Json_value.of_int col ] in
      let question extra = Json_value.obj (where @ extra) in
      let ask question = Fut.map Result.ok (ask question) in
      begin
      let arg = argument_context line_text col in
      let* table = Fut.map (fun x -> Ok x) (usage ()) in
      let uses = uses_of doc in
      match arg with
      | Some arg ->
        let prefix = Js.Str.slice line_text arg.start col in
        let to_ = ref col in
        while !to_ < Js.Str.length line_text && not (Js.test name_end_re (Js.Str.char_at line_text !to_)) do incr to_ done;
        let result options =
          if List.is_empty options then None
          else Some { C.from = line_from + arg.start; to_ = Some (line_from + !to_); options; valid_for = Some valid_argument_re } in
        begin match arg.kind with
          | "environment" ->
            let* fields = ask (question [ "kind", Json_value.of_int (q "environments"); "arg", Json_value.of_jstr prefix ]) in
            if not (Json_value.truthy fields) then ok None
            else begin
              let open_ =
                if Js.Str.equal arg.command (v "end") then open_environment (Cm.Text.slice_string doc 0 pos) pos
                else None in
              let ctx = context_at state (line_from + arg.start) path_text in
              ok (result (List.map (fun it ->
                  let is_open = match open_ with Some o -> Json_value.equal_jstr it.name o | None -> false in
                  option (Json_value.as_jstr it.name) "class"
                    (if is_open then v "open environment" else Jstr.append (v "environment, ") (place it))
                    ~boost:(if is_open then 99. else rank table ctx uses "environments" (text it.name))
                    ?info:(hint_info (fun () -> Hints.hint_for ~kind:"environments" (text it.name) (where_of it))))
                  (items fields)))
            end
          | "label" | "citation" ->
            let label = arg.kind = "label" in
            let pre = if label then "r@" else "b@" in
            let* fields = ask (question [ "kind", Json_value.of_int (q "prefix"); "arg", Json_value.of_jstr (Jstr.append (v pre) prefix);
                                            "flag", Json_value.of_int 1 ]) in
            let seen = Js.Tbl.create 64 and options = ref [] in
            List.iter (fun it ->
                let name = Jstr.slice ~start:2 (text it.name) in
                (* cleveref also defines \r@NAME@cref; \ref of an unknown
                   label makes it \relax *)
                if not (Jstr.ends_with ~suffix:(v "@cref") name || not (Json_value.equal_jstr it.ikind (v "macro"))
                        || Js.Tbl.mem seen name) then begin
                  Js.Tbl.replace seen name ();
                  options := option name (if label then "variable" else "text") (label_detail arg.kind it.itext) :: !options
                end)
              (items (if Json_value.is_none fields then Json_value.array [] else fields));
            (* the labels of the sources, not in the .aux read yet *)
            if label then
              List.iter (fun { label = name; file; line } ->
                  if not (Js.Tbl.mem seen name) && Jstr.starts_with ~prefix name then begin
                    Js.Tbl.replace seen name ();
                    options := option name "variable" (Jstr.concat [ v "label, "; base file; v ":"; v (string_of_int line) ])
                               :: !options
                  end)
                (labels ());
            ok (result (List.rev !options))
          | "package" | "class" ->
            let package = arg.kind = "package" in
            let suffix = v (if package then ".sty" else ".cls") in
            let* all = Fut.map Result.ok (files ()) in
            let names = Js.Tbl.create 64 and order = ref [] in
            Array.iter (fun name ->
                let name = Jstr.v name in
                if Jstr.ends_with ~suffix name && Jstr.starts_with ~prefix name then begin
                  let n = Jstr.slice ~stop:(Js.Str.length name - Js.Str.length suffix) name in
                  if not (Js.Tbl.mem names n) then begin Js.Tbl.replace names n (); order := n :: !order end
                end)
              all;
            let kind = if package then "packages" else "classes" in
            let ranked = List.stable_sort (fun a b ->
                let d = share table kind b -. share table kind a in
                if d <> 0. && not (Float.is_nan d) then (if d < 0. then -1 else 1)
                else Github.js_compare a b) (List.rev !order) in
            ok (result (List.filteri (fun i _ -> i < max_options) ranked |> List.map (fun name ->
                option name "namespace" (v arg.kind) ~boost:(boost table kind name)
                  ?info:(hint_info (fun () -> Fut.map (fun h -> Ok (Some h)) (Hints.package_hint ~kind:arg.kind name))))))
          | _ -> ok None
        end
      | None ->
        (* A control sequence: after a backslash (the engine checks the
           catcodes there) *)
        if not (Js.test control_before_re before) && not (C.explicit context) then ok None
        else begin
          let* fields = ask (question [ "kind", Json_value.of_int (q "complete"); "arg", Json_value.of_jstr before ]) in
          if not (Json_value.truthy fields) || Json_value.length fields = 0 || C.aborted context then ok None
          else begin
            let prefix = Json_value.nth fields 0 and found = items ~from:1 fields in
            if List.is_empty found then ok None
            else begin
              let* symbol = Fut.map (fun x -> Ok x) (Hints.symbols ()) in
              (* (the context before the backslash) *)
              let prefix_length = Js.Str.length (Json_value.as_jstr prefix) in
              let ctx = context_at state (Int.max 0 (pos - prefix_length - 1)) path_text in
              let detail it =
                let place = place it in
                let kind_place = List.filter (fun s -> not (Jstr.is_empty s))
                    [ (if Json_value.truthy it.ikind then text it.ikind else Jstr.empty); place ] in
                let sym = Json_value.get' symbol (text it.name) in
                Jstr.concat ~sep:(v "  ")
                  (List.filter (fun s -> not (Jstr.is_empty s))
                     [ (if Json_value.truthy sym then text sym else Jstr.empty); Jstr.concat ~sep:(v ", ") kind_place ]) in
              ok (Some {
                  C.from = pos - prefix_length; to_ = None;
                  options = List.map (fun it ->
                      option (Json_value.as_jstr it.name) (types it.ikind) (detail it)
                        ~boost:(rank table ctx uses "commands" (text it.name))
                        ?info:(hint_info (fun () -> Hints.hint_for (text it.name) (where_of it)))) found;
                  (* (the whole list: filtered as the name is typed; more, asked again) *)
                  valid_for = (if List.length found < max_options then Some valid_command_re else None) })
            end
          end
        end
    end in
  fun context -> guard (fun () -> source context)

(* The UTF-16 index of the byte offset b of text (UTF-8) *)
let from_bytes t b =
  let bytes = Js.encode t in
  Js.Str.length (Js.decode (Brr.Tarray.sub ~stop:(Int.min b (Brr.Tarray.length bytes)) bytes))

(* The definition of a control sequence, as the engine has it *)
type definition = {
  name : Jstr.t; (* (empty: no control sequence there) *)
  defined : [ `At of Jstr.t * int * int (* path (bundle://NAME: of the bundle), line, column in bytes *)
            | `Not of Jstr.t (* why: undefined, primitive... *) ];
}

let definition_at state pos ask path : definition option Fut.t =
  let doc = Cm.State.doc state in
  let line = Cm.Text.line_at doc pos in
  let line_text = Cm.Text.slice_string doc line.from line.to_ in
  let head = Js.Str.slice line_text 0 (pos - line.from) in
  let column = Array.length (Js.chars head) in
  Fut.map (fun fields ->
      if not (Json_value.truthy fields) then None
      else
        let f i = Json_value.nth fields i in
        let str i = if Json_value.truthy (f i) then text (f i) else Jstr.empty in
        let number i = Float.to_int (Json_value.number (f i)) in
        Some { name = str 0;
               defined = (if Json_value.truthy (f 1) then `At (str 1, number 2, number 3) else `Not (str 2)) })
    (ask (Json_value.obj [ "kind", Json_value.of_int (q "definition"); "path", Json_value.of_jstr path;
                           "line", Json_value.of_int line.number; "column", Json_value.of_int column;
                           "arg", Json_value.of_jstr line_text ]))
