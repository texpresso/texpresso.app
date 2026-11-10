(* Completion and definitions from the engine, as TeXpresso's editor modes
   (emacs/texpresso.el): the engine knows the control sequences defined at
   each place of the document, with the catcodes there, and where each was
   defined (tex_query in engine/src/rmain.c, through worker.ml).

     let source = tex_completion ~ask ~path ~labels ~files
       ask question: a promise of the fields of the engine's answer (null:
         no engine), question { kind, path, line, column, arg, flag }
       path (): the path of the file edited
       labels (): the \label{NAME} of the sources, [{ name, path, line }]
       files (): a promise of the names of the files of the bundle
   Their options show the hint of the command or package (hints.ml).
     definition_at state pos ask path: a promise of the definition of the
       control sequence at pos: { name, path, line, column } (column in
       bytes, see from_bytes; path bundle://NAME for a file of the bundle),
       or { name, reason }

   The context and the result of a completion are those of CodeMirror, the
   questions and answers of the engine and the usage table (JSON) values of
   JavaScript.

   (A port of ui/complete.js.) *)

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok
let text x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let opt' o k = if Jv.is_none o then Jv.undefined else Jv.get' o k
let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k

let query = [ "complete", 0; "prefix", 1; "environments", 2; "definition", 3; "trace", 4 ]
let q name = List.assoc name query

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
let kind_of command = List.find_map (fun (kind, names) -> if List.mem command names then Some kind else None) arguments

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

let index m = Jv.to_int (Jv.get (Brr.Regexp.Result.to_jv m) "index")
let whole m = Option.value (Js.group m 0) ~default:Jstr.empty
let set_last_index re i = Jv.set (Brr.Regexp.to_jv re) "lastIndex" (Jv.of_int i)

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
           if Jstr.equal kind (v "begin") then stack := Option.get (Js.group m 2) :: !stack
           else (match !stack with _ :: rest -> stack := rest | [] -> ())
         | _ -> ());
        true
      end);
  match !stack with top :: _ -> Some top | [] -> None

let base path = Jstr.slice ~start:(Js.last_index_of path (v "/") + 1) path

(* An item of an answer: groups of 5 fields (name, kind, path, line, text) *)
type item = { name : Jv.t; ikind : Jv.t; path : Jv.t; line : float; itext : Jv.t }

let items ?(from = 0) fields =
  let n = Jv.Jarray.length fields in
  let rec go i acc =
    if i + 5 > n then List.rev acc
    else
      let f k = Jv.Jarray.get fields (i + k) in
      go (i + 5) ({ name = f 0; ikind = f 1; path = f 2;
                    line = Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| f 3 |]); itext = f 4 } :: acc) in
  go from []

let item_js it = Jv.obj [| "name", it.name; "kind", it.ikind; "path", it.path; "line", Jv.of_float it.line; "text", it.itext |]

let bundle_re = Js.re {|^bundle:\/\/|}

(* Where an item is defined, for its detail: "file.tex:12", "format" *)
let place it =
  if Js.truthy it.path then Jstr.concat [ base (Js.replace bundle_re ~by:"" (text it.path)); v ":"; text (Jv.of_float it.line) ]
  else if Jv.strict_equal it.ikind (Jv.of_string "macro") then v "format"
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
  let t' = if Jv.is_none t then Jstr.empty else text t in
  let g = groups t' in
  let nth i = match List.nth_opt g i with Some s -> s | None -> Jstr.empty in
  if kind = "label" then
    Jstr.concat [ v "label "; (if Jstr.is_empty (nth 0) then v "?" else nth 0);
                  (if Jstr.is_empty (nth 1) then Jstr.empty else Jstr.append (v ", page ") (nth 1));
                  (if Jstr.is_empty (nth 2) then Jstr.empty else Jstr.append (v ", ") (nth 2)) ]
  else
    let joined = Jstr.concat ~sep:(v " ") (List.filter (fun s -> not (Jstr.is_empty s)) g) in
    Jstr.append (v "citation ") (if Jstr.is_empty joined then text t else joined)

let types kind = match Jv.to_option Jv.to_string kind with
  | Some "macro" -> "function" | Some "primitive" -> "keyword" | _ -> "keyword"
let max_options = 5000 (* (as the engine: more were left out) *)

(* How often documents use each package, class, environment and command
   (vendor/usage/usage.json, from a sample of arXiv): the options are ranked
   by it, more used first among the matches as good, as used where the
   cursor is (see rank). CodeMirror's scores are apart by 100 between kinds
   of matches, by 1 per character of length within: a boost below 99 only
   orders the matches as good. *)
let usage = Hints.shared (fun () ->
    Fut.map (function Ok x -> x | Error _ -> Jv.null)
      (guard (fun () ->
           let url = Jv.new' (Jv.get Jv.global "URL") [| Jv.of_string (Js.url "vendor/usage/usage.json") |] in
           let* r = Sync.await_js (Jv.apply (Jv.get Jv.global "fetch") [| url |]) in
           if Js.truthy (Jv.get r "ok") then Sync.await_js (Jv.call r "json" [||]) else ok Jv.null)))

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
  let is m i s = match Js.group m i with Some x -> Jstr.equal x (v s) | None -> false in
  scan re t (fun m ->
      if index m + Js.Str.length (whole m) > pos then false
      else begin
        let top = List.hd !stack in
        let mode = top.mode in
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
          if List.mem (Jstr.to_string (env ())) math_environments && mode = `Text then
            push { mode = `Math; depth = -1; delimiter = Some (Jstr.append (v "env:") (env ())) }
        end else if is m 1 "end" then begin
          if top.delimiter = Some (Jstr.append (v "env:") (env ())) then pop ()
        end else begin
          match Js.group m 3, Js.group m 4, Js.group m 5 with
          | Some cs, _, _ ->
            let cs = Jstr.to_string cs in
            if List.mem cs text_argument && mode = `Math then pending := Some `Text
            else if cs = "ensuremath" && mode = `Text then pending := Some `Math
          | None, Some symbol, _ when is m 4 "(" || is m 4 "[" -> push { mode = `Math; depth = -1; delimiter = Some symbol }
          | None, Some _, _ when is m 4 ")" || is m 4 "]" ->
            if top.delimiter = Some (v (if is m 4 ")" then "(" else "[")) then pop ()
          | None, _, Some dollar ->
            if top.delimiter = Some dollar then pop ()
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
  set_last_index re (max 0 (end_ - 4000));
  let depth = ref 0 in
  let last = Hashtbl.create 16 in
  Hashtbl.replace last 0 None;
  scan re t (fun m ->
      if index m >= end_ || index m + Js.Str.length (whole m) > end_ then false
      else begin
        let g i = Js.group m i in
        (match g 5 with
         | Some b when Jstr.equal b (v "{") -> incr depth; Hashtbl.replace last !depth None
         | Some _ ->
           Hashtbl.remove last !depth;
           decr depth;
           if not (Hashtbl.mem last !depth) then Hashtbl.replace last !depth None
         | None ->
           match g 1, g 3, g 4 with
           | Some kind, _, _ when not (Jstr.is_empty kind) ->
             Hashtbl.replace last !depth (Some (Jstr.concat [ kind; v "{"; Option.value (g 2) ~default:(v "undefined"); v "}" ]))
           | _, Some cs, _ when not (Jstr.is_empty cs) -> Hashtbl.replace last !depth (Some cs)
           | _, _, Some s when not (Jstr.is_empty s) -> Hashtbl.replace last !depth None (* (into or out of math) *)
           | _ -> if Jstr.equal (whole m) (v "$") then Hashtbl.replace last !depth None);
        true
      end);
  Option.join (Hashtbl.find_opt last !depth)

type context = { math : bool; preamble : bool; environment : Jstr.t option; previous : Jstr.t option }

let package_path_re = Js.re ~flags:"i" {|\.(sty|cls)$|}

(* Where the cursor is, for the ranking: in math, in the preamble (or a
   package), the innermost environment, the command before *)
let context_at state end_ path =
  let head = Jv.to_jstr (Jv.call (Jv.get state "doc") "sliceString" [| Jv.of_int 0; Jv.of_int end_ |]) in
  let environment = open_environment head end_ in
  let len = Js.Str.length head in
  let has s = Js.Str.index_of head (v s) 0 >= 0 in
  { (* (in math: a paragraph back at most) *)
    math = in_math (Js.Str.slice_from head (max 0 (len - 20000))) (min end_ 20000);
    preamble = Js.test package_path_re path || (has "\\documentclass" && not (has "\\begin{document}"));
    environment = (match environment with Some e when Jstr.equal e (v "document") -> None | e -> e);
    previous = previous_command head end_ }

(* How many times the document uses each command (\name) and environment
   (begin{name}): counted again every 2 s at most as it is edited *)
let own_uses = ref (Jv.null, 0., Js.Tbl.create 0)
let now () = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "now" [||])
let uses_of doc =
  let d, time, counts = !own_uses in
  if Jv.strict_equal d doc || (not (Jv.is_null d) && now () -. time < 2000.) then counts
  else begin
    let counts = Js.Tbl.create 256 in
    let t = Jv.to_jstr (Jv.call doc "toString" [||]) in
    Array.iter (fun m ->
        let key = match Js.group m 1 with Some e -> Jstr.concat [ v "begin{"; e; v "}" ] | None -> Option.get (Js.group m 2) in
        Js.Tbl.replace counts key (1 + Option.value (Js.Tbl.find_opt counts key) ~default:0))
      (Js.match_all (Js.re ~flags:"g" {|\\(?:begin\s*\{([^{}\s]+)\}|([A-Za-z@]+))|}) t);
    own_uses := (doc, now (), counts);
    counts
  end

let num x = if Jv.is_none x then None else Some (Jv.to_float x)
let key = function Some s -> s | None -> v "null"

let share table kind name =
  let documents = Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| opt table "documents" |]) in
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

let promise_of f = Fut.to_promise ~ok:Fun.id (guard f)

let control_before_re = Js.re {|\\[^\s\\{}[\]()$&#^_%~]*$|}
let name_end_re = Js.re {|[{},\\%\s]|}
let valid_argument_re = Js.re {|^[^{},\\%\s]*$|}
let valid_command_re = Js.re ~flags:"u" {|^[\p{L}@_:]*$|}

let hint_info f = Jv.callback ~arity:1 (fun _ ->
    promise_of (fun () ->
        let* h = f () in
        ok (match h with Some h -> Brr.El.to_jv (Hints.hint_element h) | None -> Jv.null)))

let tex_completion ~ask ~path ~labels ~files =
  fun context : Jv.t Fut.or_error ->
    let state = Jv.get context "state" and pos = Jv.to_int (Jv.get context "pos") in
    let line = Jv.call (Jv.get state "doc") "lineAt" [| Jv.of_int pos |] in
    let line_from = Jv.to_int (Jv.get line "from") and line_text = Jv.to_jstr (Jv.get line "text") in
    let col = pos - line_from in
    let before = Js.Str.slice line_text 0 col in
    let where_path = path () in
    let where = [ "path", where_path; "line", Jv.get line "number"; "column", Jv.of_int col ] in
    let question extra = Jv.obj (Array.of_list (where @ extra)) in
    if not (Js.truthy where_path) then ok Jv.null
    else begin
      let path_text = text where_path in
      let arg = argument_context line_text col in
      let* table = Fut.map (fun x -> Ok x) (usage ()) in
      let uses = uses_of (Jv.get state "doc") in
      match arg with
      | Some arg ->
        let prefix = Js.Str.slice line_text arg.start col in
        let to_ = ref col in
        while !to_ < Js.Str.length line_text && not (Js.test name_end_re (Js.Str.char_at line_text !to_)) do incr to_ done;
        let result options =
          if options = [] then Jv.null
          else Jv.obj [| "from", Jv.of_int (line_from + arg.start); "to", Jv.of_int (line_from + !to_);
                         "options", Jv.of_list Fun.id options; "validFor", Brr.Regexp.to_jv valid_argument_re |] in
        begin match arg.kind with
          | "environment" ->
            let* fields = Sync.await_js (ask (question [ "kind", Jv.of_int (q "environments"); "arg", Jv.of_jstr prefix ])) in
            if not (Js.truthy fields) then ok Jv.null
            else begin
              let open_ =
                if Jstr.equal arg.command (v "end") then
                  open_environment (Jv.to_jstr (Jv.call (Jv.get state "doc") "sliceString" [| Jv.of_int 0; Jv.of_int pos |])) pos
                else None in
              let ctx = context_at state (line_from + arg.start) path_text in
              ok (result (List.map (fun it ->
                  let is_open = match open_ with Some o -> Jv.strict_equal it.name (Jv.of_jstr o) | None -> false in
                  Jv.obj [| "label", it.name; "type", Jv.of_string "class";
                            "detail", Jv.of_jstr (if is_open then v "open environment" else Jstr.append (v "environment, ") (place it));
                            "boost", Jv.of_float (if is_open then 99. else rank table ctx uses "environments" (text it.name));
                            "info", hint_info (fun () -> Hints.hint_for ~kind:"environments" (text it.name) (item_js it)) |])
                  (items fields)))
            end
          | "label" | "citation" ->
            let label = arg.kind = "label" in
            let pre = if label then "r@" else "b@" in
            let* fields = Sync.await_js (ask (question [ "kind", Jv.of_int (q "prefix"); "arg", Jv.of_jstr (Jstr.append (v pre) prefix);
                                                         "flag", Jv.of_int 1 ])) in
            let seen = Js.Tbl.create 64 and options = ref [] in
            List.iter (fun it ->
                let name = Jstr.slice ~start:2 (text it.name) in
                (* cleveref also defines \r@NAME@cref; \ref of an unknown
                   label makes it \relax *)
                if not (Jstr.ends_with ~suffix:(v "@cref") name || not (Jv.strict_equal it.ikind (Jv.of_string "macro"))
                        || Js.Tbl.mem seen name) then begin
                  Js.Tbl.replace seen name ();
                  options := Jv.obj [| "label", Jv.of_jstr name; "type", Jv.of_string (if label then "variable" else "text");
                                       "detail", Jv.of_jstr (label_detail arg.kind it.itext) |] :: !options
                end)
              (items (if Jv.is_none fields then Jv.Jarray.create 0 else fields));
            (* the labels of the sources, not in the .aux read yet *)
            if label then
              List.iter (fun l ->
                  let name = text (Jv.get l "name") in
                  if not (Js.Tbl.mem seen name) && Jstr.starts_with ~prefix name then begin
                    Js.Tbl.replace seen name ();
                    options := Jv.obj [| "label", Jv.of_jstr name; "type", Jv.of_string "variable";
                                         "detail", Jv.of_jstr (Jstr.concat [ v "label, "; base (text (Jv.get l "path")); v ":";
                                                                             text (Jv.get l "line") ]) |] :: !options
                  end)
                (Jv.to_list Fun.id (labels ()));
            ok (result (List.rev !options))
          | "package" | "class" ->
            let package = arg.kind = "package" in
            let suffix = v (if package then ".sty" else ".cls") in
            let* all = Fut.map (function Ok x -> Ok x | Error _ -> Ok (Jv.Jarray.create 0))
                (guard (fun () -> Sync.await_js (files ()))) in
            let names = Js.Tbl.create 64 and order = ref [] in
            List.iter (fun name ->
                let name = text name in
                if Jstr.ends_with ~suffix name && Jstr.starts_with ~prefix name then begin
                  let n = Jstr.slice ~stop:(Js.Str.length name - Js.Str.length suffix) name in
                  if not (Js.Tbl.mem names n) then begin Js.Tbl.replace names n (); order := n :: !order end
                end)
              (Jv.to_list Fun.id all);
            let kind = if package then "packages" else "classes" in
            let ranked = List.stable_sort (fun a b ->
                let d = share table kind b -. share table kind a in
                if d <> 0. && not (Float.is_nan d) then (if d < 0. then -1 else 1)
                else Github.js_compare a b) (List.rev !order) in
            ok (result (List.filteri (fun i _ -> i < max_options) ranked |> List.map (fun name ->
                Jv.obj [| "label", Jv.of_jstr name; "type", Jv.of_string "namespace"; "detail", Jv.of_string arg.kind;
                          "boost", Jv.of_float (boost table kind name);
                          "info", hint_info (fun () ->
                              Fut.map (fun h -> Ok (Some h)) (Hints.package_hint ~kind:arg.kind name)) |])))
          | _ -> ok Jv.null
        end
      | None ->
        (* A control sequence: after a backslash (the engine checks the
           catcodes there) *)
        if not (Js.test control_before_re before) && not (Js.truthy (Jv.get context "explicit")) then ok Jv.null
        else begin
          let* fields = Sync.await_js (ask (question [ "kind", Jv.of_int (q "complete"); "arg", Jv.of_jstr before ])) in
          if not (Js.truthy fields) || Jv.Jarray.length fields = 0 || Js.truthy (Jv.get context "aborted") then ok Jv.null
          else begin
            let prefix = Jv.Jarray.get fields 0 and found = items ~from:1 fields in
            if found = [] then ok Jv.null
            else begin
              let* symbol = Fut.map (fun x -> Ok x) (Hints.symbols ()) in
              (* (the context before the backslash) *)
              let prefix_length = Jv.to_int (Jv.get prefix "length") in
              let ctx = context_at state (max 0 (pos - prefix_length - 1)) path_text in
              let detail it =
                let place = place it in
                let kind_place = List.filter (fun s -> not (Jstr.is_empty s))
                    [ (if Js.truthy it.ikind then text it.ikind else Jstr.empty); place ] in
                let sym = Jv.get' symbol (text it.name) in
                Jstr.concat ~sep:(v "  ")
                  (List.filter (fun s -> not (Jstr.is_empty s))
                     [ (if Js.truthy sym then text sym else Jstr.empty); Jstr.concat ~sep:(v ", ") kind_place ]) in
              ok (Jv.obj [|
                  "from", Jv.of_int (pos - prefix_length);
                  "options", Jv.of_list (fun it ->
                      Jv.obj [| "label", it.name; "type", Jv.of_string (types it.ikind);
                                "detail", Jv.of_jstr (detail it);
                                "boost", Jv.of_float (rank table ctx uses "commands" (text it.name));
                                "info", hint_info (fun () -> Hints.hint_for (text it.name) (item_js it)) |]) found;
                  (* (the whole list: filtered as the name is typed; more, asked again) *)
                  "validFor", (if List.length found < max_options then Brr.Regexp.to_jv valid_command_re else Jv.undefined) |])
            end
          end
        end
    end

(* The UTF-16 index of the byte offset b of text (UTF-8) *)
let from_bytes t b =
  let bytes = Js.encode t in
  Js.Str.length (Js.decode (Brr.Tarray.sub ~stop:(min b (Brr.Tarray.length bytes)) bytes))

let definition_at state pos ask path : Jv.t Fut.or_error =
  let line = Jv.call (Jv.get state "doc") "lineAt" [| Jv.of_int pos |] in
  let line_text = Jv.to_jstr (Jv.get line "text") in
  let head = Js.Str.slice line_text 0 (pos - Jv.to_int (Jv.get line "from")) in
  let column = Jv.Jarray.length (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.of_jstr head |]) in
  let* fields = Sync.await_js (ask (Jv.obj [| "kind", Jv.of_int (q "definition"); "path", path; "line", Jv.get line "number";
                                             "column", Jv.of_int column; "arg", Jv.of_jstr line_text |])) in
  if not (Js.truthy fields) then ok Jv.null
  else begin
    let f i = Jv.Jarray.get fields i in
    let number x = Jv.apply (Jv.get Jv.global "Number") [| x |] in
    if not (Js.truthy (f 1)) then ok (Jv.obj [| "name", (if Js.truthy (f 0) then f 0 else Jv.null); "reason", f 2 |])
    else ok (Jv.obj [| "name", f 0; "path", f 1; "line", number (f 2); "column", number (f 3) |]) (* (column: in bytes) *)
  end

let exports =
  Jv.obj [|
    "QUERY", Jv.obj (Array.of_list (List.map (fun (k, n) -> k, Jv.of_int n) query));
    "argumentContext", Jv.callback ~arity:2 (fun t col ->
        match argument_context (text t) (Jv.to_int col) with
        | Some a -> Jv.obj [| "kind", Jv.of_string a.kind; "command", Jv.of_jstr a.command; "start", Jv.of_int a.start |]
        | None -> Jv.null);
    "openEnvironment", Jv.callback ~arity:2 (fun t e -> Js.nullable Jv.of_jstr (open_environment (text t) (Jv.to_int e)));
    "inMath", Jv.callback ~arity:2 (fun t p -> Jv.of_bool (in_math (text t) (Jv.to_int p)));
    "previousCommand", Jv.callback ~arity:2 (fun t e -> Js.nullable Jv.of_jstr (previous_command (text t) (Jv.to_int e)));
    "texCompletion", Jv.callback ~arity:1 (fun o ->
        let f k = Jv.get o k in
        let source = tex_completion
            ~ask:(fun question -> Jv.call (Jv.get Jv.global "Promise") "resolve" [| Jv.apply (f "ask") [| question |] |])
            ~path:(fun () -> Jv.apply (f "path") [||]) ~labels:(fun () -> Jv.apply (f "labels") [||])
            ~files:(fun () -> Jv.call (Jv.get Jv.global "Promise") "resolve" [| Jv.apply (f "files") [||] |]) in
        Jv.callback ~arity:1 (fun context -> promise_of (fun () -> source context)));
    "fromBytes", Jv.callback ~arity:2 (fun t b -> Jv.of_int (from_bytes (text t) (Jv.to_int b)));
    "definitionAt", Jv.callback ~arity:4 (fun state pos ask path ->
        promise_of (fun () ->
            definition_at state (Jv.to_int pos)
              (fun question -> Jv.call (Jv.get Jv.global "Promise") "resolve" [| Jv.apply ask [| question |] |]) path));
  |]
