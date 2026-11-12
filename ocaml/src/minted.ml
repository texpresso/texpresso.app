(* Text is in strings of JavaScript (Jstr.t, offsets in UTF-16 units); the
   token types of Pygments, ASCII, in strings of OCaml.

   Malformed data: a value of the wrong type (a list where a string is
   expected) is taken as missing, and a key path through a string or a list
   fails to load, where JavaScript would carry it along. The keys of
   Object.prototype are not special.

   (A port of minted.js.) *)

let version = "0.7.0" (* that of the bundle's latexminted (minted.sty requires it) *)

let v = Jstr.v
let len = Jstr.length
let ch = Js.char_at (* text[i], "" out of it *)
let slice = Jstr.slice
let ends_with s suffix = Jstr.ends_with ~suffix:(v suffix) s

exception Fail of string (* a TypeError of JavaScript, its message *)

(* ----------------------------------------------------------------
   Python literals (latex2pydata: ast.literal_eval of dicts and lists of
   strings), as objects of JavaScript: the keys of a dict in the order of
   JavaScript (array indices first) *)

type value = Str of Jstr.t | List of value list | Dict of dict
and dict = {
  mutable items : (Jstr.t * value) list; (* in reverse order of insertion *)
  mutable code_at : int array option; (* the offsets in the text of the characters of
                                         the string "code" (-1: made by an escape) *)
}

let new_dict () = { items = []; code_at = None }
let find d k = List.find_map (fun (k', x) -> if Js.Str.equal k k' then Some x else None) d.items
let set d k x =
  if List.exists (fun (k', _) -> Js.Str.equal k k') d.items
  then d.items <- List.map (fun (k', y) -> k', if Js.Str.equal k k' then x else y) d.items
  else d.items <- (k, x) :: d.items

(* An array index: "0", "1"... below 2³² - 1 *)
let index k =
  let s = Jstr.to_string k in
  let n = String.length s in
  if n = 0 || n > 10 || (n > 1 && s.[0] = '0') || not (String.for_all (fun c -> c >= '0' && c <= '9') s)
  then None
  else let f = float_of_string s in if f < 4294967295. then Some f else None

(* Object.entries *)
let entries x =
  match x with
  | Dict d ->
    let items = List.rev d.items in
    let indices = List.filter_map (fun (k, x) -> Option.map (fun i -> i, (k, x)) (index k)) items in
    List.map snd (List.sort (fun (a, _) (b, _) -> compare a b) indices)
    @ List.filter (fun (k, _) -> Option.is_none (index k)) items
  | List l -> List.mapi (fun i x -> Jstr.of_int i, x) l
  | Str s -> List.init (len s) (fun i -> Jstr.of_int i, Str (ch s i))

(* String(x), and `${x}` *)
let rec to_string = function
  | Str s -> s
  | List l -> Jstr.concat ~sep:(v ",") (List.map to_string l)
  | Dict _ -> v "[object Object]"
let str = function Some x -> to_string x | None -> v "undefined"

(* a.k: the string, or None (also if not a string) *)
let get o k = match o with Dict d -> (match find d (v k) with Some (Str s) -> Some s | _ -> None) | _ -> None
(* o[k] when truthy (a string not empty) *)
let opt o k = match get o k with Some s when not (Jstr.is_empty s) -> Some s | _ -> None
let is o k s = match get o k with Some x -> Js.Str.equal x (v s) | None -> false
let field o k = match o with Dict d -> find d (v k) | _ -> None
let truthy = function Some (Str s) -> not (Jstr.is_empty s) | Some _ -> true | None -> false

(* JSON of a value *)
let rec to_jv = function
  | Str s -> Jv.of_jstr s
  | List l -> Jv.of_list to_jv l
  | Dict d ->
    (* (keys set as strings of JavaScript: any text) *)
    let o = Jv.obj [||] in
    List.iter (fun (k, x) -> Jv.set' o k (to_jv x)) (entries (Dict d));
    o
let json ?indent x =
  let args = match indent with Some n -> [| x; Jv.null; Jv.of_int n |] | None -> [| x |] in
  Jv.to_jstr (Jv.call (Jv.get Jv.global "JSON") "stringify" args)

(* \s of JavaScript *)
let is_space c =
  match c with
  | 0x09 | 0x0a | 0x0b | 0x0c | 0x0d | 0x20 | 0xa0 | 0x1680 | 0x2028 | 0x2029 | 0x202f | 0x205f
  | 0x3000 | 0xfeff -> true
  | c -> c >= 0x2000 && c <= 0x200a
let is_octal s = String.length (Jstr.to_string s) = 1 && let c = (Jstr.to_string s).[0] in c >= '0' && c <= '7'

exception Parse_error of string

(* origins: record the offsets of the strings "code" (code_at) *)
let parse_python ?(origins = false) text =
  let n = len text and i = ref 0 and at = ref None in
  let fail what = raise (Parse_error (Printf.sprintf "%s at offset %d" what !i)) in
  let c k = ch text k in
  let is k s = Js.Str.equal (c k) (v s) in
  let space () =
    let rec loop () =
      while !i < n && is_space (Js.char_code text !i) do incr i done;
      if is !i "#" then begin
        while !i < n && not (is !i "\n") do incr i done;
        loop ()
      end in
    loop () in
  let string () =
    let q = c !i in
    let triple = Js.starts_with_at text (Jstr.repeat 3 q) !i in
    let end_ = if triple then Jstr.repeat 3 q else q in
    i := !i + len end_;
    let parts = ref [] and slen = ref 0 and offsets = Dynarray.create () in
    let add s = parts := s :: !parts; slen := !slen + len s in
    let rec loop () =
      if !i >= n then fail "unterminated string";
      if Js.starts_with_at text end_ !i then (i := !i + len end_; Jstr.concat (List.rev !parts))
      else begin
        while Dynarray.length offsets < !slen do Dynarray.add_last offsets (-1) done;
        let x = c !i in
        incr i;
        if not (Js.Str.equal x (v "\\")) then begin
          if Js.Str.equal x (v "\n") && not triple then fail "newline in string";
          Dynarray.add_last offsets (!i - 1);
          add x
        end else begin
          let e = c !i in
          incr i;
          let hex k =
            let h = slice ~start:!i ~stop:(!i + k) text in
            i := !i + k;
            Jv.to_jstr (Jv.call (Jv.get Jv.global "String") "fromCodePoint" [| Jv.of_float (Js.parse_int ~radix:16 h) |]) in
          match Jstr.to_string e with
          | "\n" -> ()
          | "n" -> add (v "\n") | "t" -> add (v "\t") | "r" -> add (v "\r")
          | "a" -> add (v "\x07") | "b" -> add (v "\b") | "f" -> add (v "\x0c") | "v" -> add (v "\x0b")
          | "x" -> add (hex 2) | "u" -> add (hex 4) | "U" -> add (hex 8)
          | "\\" | "'" | "\"" -> add e
          | _ ->
            if is_octal e then begin
              let o = ref e in
              while len !o < 3 && is_octal (c !i) do o := Jstr.append !o (c !i); incr i done;
              add (Jv.to_jstr (Jv.call (Jv.get Jv.global "String") "fromCharCode"
                                 [| Jv.of_float (Js.parse_int ~radix:8 !o) |]))
            end else add (Jstr.append (v "\\") e)
        end;
        loop ()
      end in
    let s = loop () in
    at := Some offsets;
    s in
  let rec value () =
    space ();
    let x = c !i in
    if Js.Str.equal x (v "\"") || Js.Str.equal x (v "'") then begin
      let s = ref (string ()) and offsets = Dynarray.copy (Option.get !at) in
      (* adjacent literals are concatenated *)
      space ();
      while is !i "\"" || is !i "'" do
        let t = string () in
        let a = Option.get !at in
        Dynarray.append offsets a;
        for _ = Dynarray.length a to len t - 1 do Dynarray.add_last offsets (-1) done;
        s := Jstr.append !s t;
        space ()
      done;
      while Dynarray.length offsets < len !s do Dynarray.add_last offsets (-1) done;
      at := Some offsets;
      Str !s
    end
    else if Js.Str.equal x (v "[") || Js.Str.equal x (v "{") then begin
      let list = Js.Str.equal x (v "[") in
      let close = if list then "]" else "}" in
      let items = ref [] and dict = new_dict () in
      incr i;
      let rec loop () =
        space ();
        if is !i close then (incr i; if list then List (List.rev !items) else Dict dict)
        else begin
          let k = value () in
          if not list then begin
            space ();
            if not (is !i ":") then (incr i; fail "expected :");
            incr i;
            at := None;
            let x = value () in
            set dict (to_string k) x;
            (match x, k, !at with
             | Str _, Str k, Some a when origins && Js.Str.equal k (v "code") -> dict.code_at <- Some (Dynarray.to_array a)
             | _ -> ())
          end else items := k :: !items;
          space ();
          if is !i "," then incr i
          else if not (is !i close) then fail ("expected , or " ^ close);
          loop ()
        end in
      loop ()
    end
    else fail "unexpected character" in
  let x = value () in
  space ();
  if !i < n then fail "trailing data";
  x

(* The offsets in bytes (UTF-8) of the characters of text (UTF-16 offsets),
   and of its end *)
let byte_offsets text =
  let b = Array.make (len text + 1) 0 and n = ref 0 in
  for i = 0 to len text - 1 do
    b.(i) <- !n;
    let c = Js.char_code text i in
    n := !n + (if c < 0x80 then 1 else if c < 0x800 then 2 else if c >= 0xD800 && c < 0xDC00 then 4
               else if c >= 0xDC00 && c < 0xE000 then 0 else 3)
  done;
  b.(len text) <- !n;
  b

(* A request: the dict with its key paths (pyopt.lexer) made dicts, and the
   offsets in bytes in the text of the characters of its code (-1 for an
   escape) *)
type request = { d : value; code_at : int array option }

let load_data text =
  let raw = parse_python ~origins:true text in
  let bytes = lazy (byte_offsets text) in
  let expand obj =
    let d = new_dict () in
    List.iter (fun (k, v0) ->
        let x = if Js.Str.equal k (v "cachefiles") then
            (match v0 with Str s -> parse_python s | _ -> raise (Parse_error "cachefiles"))
          else v0 in
        let path = Jstr.cuts ~sep:(v ".") k in
        let rec walk loc = function
          | [last] -> set loc last x
          | p :: rest ->
            (match find loc p with
             | None -> let n = new_dict () in set loc p (Dict n); walk n rest
             | Some (Dict n) -> walk n rest
             | Some _ -> raise (Parse_error "key path through a value"))
          | [] -> () in
        walk d path)
      (entries obj);
    let code_at = match obj with
      | Dict { code_at = Some at; _ } ->
        let b = Lazy.force bytes in
        Some (Array.map (fun a -> if a < 0 then -1 else b.(a)) at)
      | _ -> None in
    { d = Dict d; code_at } in
  match raw with List l -> `Batch (List.map expand l) | x -> `One (expand x)

(* ----------------------------------------------------------------
   Pygments' token types, as the LatexFormatter names them: the short names
   of the type and its parents, from the root (Keyword.Type: k+kt; Text: '',
   written as it is; Text.Whitespace: +w) *)

let short = Js.Strings.of_seq (List.to_seq [
    "Text", ""; "Whitespace", "w"; "Escape", "esc"; "Error", "err"; "Other", "x";
    "Keyword", "k"; "Keyword.Constant", "kc"; "Keyword.Declaration", "kd"; "Keyword.Namespace", "kn";
    "Keyword.Pseudo", "kp"; "Keyword.Reserved", "kr"; "Keyword.Type", "kt";
    "Name", "n"; "Name.Attribute", "na"; "Name.Builtin", "nb"; "Name.Builtin.Pseudo", "bp"; "Name.Class", "nc";
    "Name.Constant", "no"; "Name.Decorator", "nd"; "Name.Entity", "ni"; "Name.Exception", "ne";
    "Name.Function", "nf"; "Name.Function.Magic", "fm"; "Name.Property", "py"; "Name.Label", "nl";
    "Name.Namespace", "nn"; "Name.Other", "nx"; "Name.Tag", "nt"; "Name.Variable", "nv";
    "Name.Variable.Class", "vc"; "Name.Variable.Global", "vg"; "Name.Variable.Instance", "vi";
    "Name.Variable.Magic", "vm";
    "Literal", "l"; "Literal.Date", "ld"; "String", "s"; "String.Affix", "sa"; "String.Backtick", "sb";
    "String.Char", "sc"; "String.Delimiter", "dl"; "String.Doc", "sd"; "String.Double", "s2";
    "String.Escape", "se"; "String.Heredoc", "sh"; "String.Interpol", "si"; "String.Other", "sx";
    "String.Regex", "sr"; "String.Single", "s1"; "String.Symbol", "ss";
    "Number", "m"; "Number.Bin", "mb"; "Number.Float", "mf"; "Number.Hex", "mh"; "Number.Integer", "mi";
    "Number.Integer.Long", "il"; "Number.Oct", "mo";
    "Operator", "o"; "Operator.Word", "ow"; "Punctuation", "p"; "Punctuation.Marker", "pm";
    "Comment", "c"; "Comment.Hashbang", "ch"; "Comment.Multiline", "cm"; "Comment.Preproc", "cp";
    "Comment.PreprocFile", "cpf"; "Comment.Single", "c1"; "Comment.Special", "cs";
    "Generic", "g"; "Generic.Deleted", "gd"; "Generic.Emph", "ge"; "Generic.EmphStrong", "ges";
    "Generic.Error", "gr"; "Generic.Heading", "gh"; "Generic.Inserted", "gi"; "Generic.Output", "go";
    "Generic.Prompt", "gp"; "Generic.Strong", "gs"; "Generic.Subheading", "gu"; "Generic.Traceback", "gt";
  ])
(* The parents of a type: String and Number are Literal's, Whitespace Text's *)
let full = [ "String", "Literal.String"; "Number", "Literal.Number"; "Whitespace", "Text.Whitespace" ]

let starts_with s prefix = String.starts_with ~prefix s

(* (a type Pygments does not name, as its parent's name and the rest:
   Name.Literal, of ssrmint, is nLiteral) *)
let short_name key =
  let key = ref key and rest = ref "" in
  while not (Js.Strings.mem short !key) && String.contains !key '.' do
    let dot = String.rindex !key '.' in
    rest := String.sub !key (dot + 1) (String.length !key - dot - 1) ^ !rest;
    key := String.sub !key 0 dot
  done;
  Option.value (Js.Strings.find_opt short !key) ~default:"" ^ !rest

let style_name typ =
  let head, rest = match String.split_on_char '.' typ with h :: r -> h, r | [] -> "", [] in
  let full = String.split_on_char '.' (Option.value (List.find_map (fun (k, f) -> if String.equal k head then Some f else None) full) ~default:head) @ rest in
  String.concat "+" (List.init (List.length full) (fun n ->
      let key = String.concat "." (List.filteri (fun i _ -> i <= n) full) in
      let key = if starts_with key "Literal.String" || starts_with key "Literal.Number"
        then String.sub key 8 (String.length key - 8) else key in
      short_name (if key = "Text.Whitespace" then "Whitespace" else key)))

let is_comment t = t = "Comment" || starts_with t "Comment."
let is_string t = t = "String" || starts_with t "String."
let is_name t = t = "Name"
let is_keyword t = t = "Keyword" || starts_with t "Keyword."

(* ----------------------------------------------------------------
   highlight.js scopes as Pygments types *)

let scopes = Js.Strings.of_seq (List.to_seq [
    "keyword", "Keyword"; "built_in", "Name.Builtin"; "type", "Keyword.Type"; "literal", "Keyword.Constant";
    "number", "Number"; "operator", "Operator"; "punctuation", "Punctuation";
    "property", "Name.Attribute"; "regexp", "String.Regex"; "string", "String"; "subst", "String.Interpol";
    "char.escape", "String.Escape"; "symbol", "String.Symbol"; "class", "Name.Class";
    "title.class", "Name.Class"; "title.class.inherited", "Name"; "title.function", "Name.Function";
    "title.function.invoke", "Name"; "title", "Name.Function";
    "comment", "Comment"; "doctag", "Comment.Special"; "meta", "Comment.Preproc";
    "meta keyword", "Comment.Preproc"; "meta string", "Comment.PreprocFile"; "section", "Generic.Heading";
    "tag", "Name.Tag"; "name", "Name.Tag"; "attr", "Name.Attribute"; "attribute", "Name.Attribute";
    "variable", "Name.Variable"; "variable.language", "Name.Builtin.Pseudo"; "variable.constant", "Name.Constant";
    "template-variable", "Name.Variable"; "template-tag", "Comment.Preproc"; "link", "String";
    "bullet", "Keyword"; "code", "String.Backtick"; "emphasis", "Generic.Emph"; "strong", "Generic.Strong";
    "formula", "String"; "quote", "Generic.Emph"; "addition", "Generic.Inserted"; "deletion", "Generic.Deleted";
    "selector-tag", "Name.Tag"; "selector-id", "Name.Namespace"; "selector-class", "Name.Class";
    "selector-attr", "Name.Attribute"; "selector-pseudo", "Name.Decorator";
    (* (of our grammars, deploy/highlight-LANG.js: ssr tells its keywords apart) *)
    "keyword.constant", "Keyword.Constant"; "keyword.declaration", "Keyword.Declaration";
    "keyword.namespace", "Keyword.Namespace"; "keyword.pseudo", "Keyword.Pseudo";
    "keyword.reserved", "Keyword.Reserved"; "keyword.type", "Keyword.Type"; "name.literal", "Name.Literal";
  ])

(* Scopes that only group others (their text outside them is split as plain) *)
let containers = [ "params"; "function"; "class"; "title.function.invoke" ]

(* The languages whose plain text is text (Pygments' Text), not names *)
let prose = [ "xml"; "latex"; "markdown"; "bash"; "shell"; "dos"; "powershell"; "plaintext"; "asciidoc" ]

let rust_doc_re = Js.re {|^\/\/[\/!]|}
let upper_re = Js.re ~flags:"u" {|^\p{Lu}|}
let hex_re = Js.re "^0[xX]"
let bin_re = Js.re "^0[bB]"
let oct_re = Js.re "^0[oO]"
let float_re = Js.re "[.eE]"
let single_comment_re = Js.re {|^(\/\/|#|--|%|;)|}
let multiline_comment_re = Js.re {|^\/\*|^\(\*|^\{-|}
let doc_string_re = Js.re {|^("""|''')|}

let scope_type scope text lang =
  let is_lang l = match lang with Some x -> String.equal x l | None -> false in
  if is_lang "rust" && scope = "comment" && Js.test rust_doc_re text then "String.Doc"
  else if scope = "type" && Js.test upper_re text && not (is_lang "haskell") then
    (if is_lang "java" then "Name" else "Name.Class")
  else if is_lang "json" && scope = "attr" then "Name.Tag"
  else begin
    let t = ref (Js.Strings.find_opt scopes scope) and s = ref scope in
    while Option.is_none !t && String.contains !s '.' do
      s := String.sub !s 0 (String.rindex !s '.');
      t := Js.Strings.find_opt scopes !s
    done;
    let t = match !t with
      | Some t -> t
      | None -> Option.value (Js.Strings.find_opt scopes (List.hd (String.split_on_char ' ' scope))) ~default:"Name" in
    (* finer types, as Pygments has them *)
    if t = "Number" then
      (if Js.test hex_re text then "Number.Hex" else if Js.test bin_re text then "Number.Bin"
       else if Js.test oct_re text then "Number.Oct" else if Js.test float_re text then "Number.Float"
       else "Number.Integer")
    else if t = "Comment" then
      (if Js.test single_comment_re text then "Comment.Single"
       else if Js.test multiline_comment_re text then "Comment.Multiline" else t)
    else if t = "String" && Js.test doc_string_re text then "String.Doc"
    else if t = "Comment.Preproc" && Jstr.starts_with ~prefix:(v "@") text then "Name.Decorator"
    else t
  end

(* The text outside the scopes of highlight.js: names, numbers, operators
   and punctuation, as the lexers of Pygments split it *)
let plain = Js.re ~flags:"gu"
    {|(\s+)|([\p{L}_][\p{L}\p{N}_]*)|(\d[\p{L}\p{N}_.]*)|([()[\]{},;:.])|([^\s\p{L}\p{N}_()[\]{},;:.]+)|}

let split_plain text out =
  Array.iter (fun m ->
      let g i = Js.group m i and some = function Some s -> not (Jstr.is_empty s) | None -> false in
      let typ = if some (g 1) then "Text" else if some (g 2) then "Name"
        else if some (g 3) then scope_type "number" (Option.get (g 3)) None
        else if some (g 4) then "Punctuation" else "Operator" in
      Dynarray.add_last out (typ, Brr.Regexp.Result.match' m))
    (Js.match_all plain text)

(* ----------------------------------------------------------------
   The sources (minted/*.json, highlight.js and its languages), by their
   path in the app: a run needing one not loaded yet raises Need, and the
   worker loads it then runs again (the engine waits: host_minted is a
   suspending import of JSPI, see worker.ml). One that could not be loaded
   (offline, never fetched) fails: the code is not highlighted. *)

exception Need of string

let sources : Jstr.t Js.Strings.t = Js.Strings.create 8
let unavailable : unit Js.Strings.t = Js.Strings.create 8

let source path =
  match Js.Strings.find_opt sources path with
  | Some text -> text
  | None when Js.Strings.mem unavailable path -> raise (Fail (path ^ ": not available"))
  | None -> raise (Need path)

(* A source fetched: next to the app, or by texpresso_load (path → a
   promise of its text), which the VS Code extension gives its worker *)
let fetch_source path : (Jstr.t, Jv.Error.t) result Fut.t =
  let hook = Jv.get Jv.global "texpresso_load" in
  if Jv.is_some hook then Fut.map (Result.map Jv.to_jstr) (Js.await_js (Jv.apply hook [| Jv.of_string path |]))
  else
    Fut.bind (Js.await_js (Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string (Js.url path) |])) (function
        | Ok r when Jv.to_bool (Jv.get r "ok") -> Fut.map (Result.map Jv.to_jstr) (Js.await_js (Jv.call r "text" [||]))
        | Ok r -> Fut.return (Error (Jv.Error.v (Jstr.v (Printf.sprintf "%s: HTTP %d" path (Jv.to_int (Jv.get r "status"))))))
        | Error e -> Fut.return (Error e))

(* A script (highlight.js, its languages: classic scripts, their globals
   in the worker's) is run once loaded: by eval, or by texpresso_run_script
   (its text → a promise), which the VS Code extension gives its worker,
   whose CSP forbids eval *)
let run_script text : (unit, Jv.Error.t) result Fut.t =
  let hook = Jv.get Jv.global "texpresso_run_script" in
  if Jv.is_some hook then Fut.map (Result.map ignore) (Js.await_js (Jv.apply hook [| Jv.of_jstr text |]))
  else Fut.return (match Jv.apply (Jv.get Jv.global "eval") [| Jv.of_jstr text |] with
      | _ -> Ok ()
      | exception Jv.Error e -> Error e)

let load path : unit Fut.t =
  let fail e = Brr.Console.warn [ Jv.of_string "minted:"; Jv.Error.message e ]; Js.Strings.replace unavailable path () in
  Fut.bind (fetch_source path) (function
      | Error e -> fail e; Fut.return ()
      | Ok text when String.ends_with ~suffix:".js" path ->
        Fut.map (function Ok () -> Js.Strings.replace sources path text | Error e -> fail e) (run_script text)
      | Ok text -> Js.Strings.replace sources path text; Fut.return ())

(* (a value made of sources, once they are there: not a lazy, which would
   keep the Need it raised) *)
let once f = let v = ref None in fun () -> match !v with Some x -> x | None -> let x = f () in v := Some x; x

let parse_json s = Jv.call (Jv.get Jv.global "JSON") "parse" [| Jv.of_jstr s |]
let lexers = once (fun () -> parse_json (source "minted/lexers.json"))
let styles = once (fun () -> parse_json (source "minted/styles.json"))
let loaded_languages = Js.Strings.create 16

(* (a script: run when loaded) *)
let script path = ignore (source path)
let hljs = once (fun () -> script "vendor/highlight/highlight.min.js"; Jv.get Jv.global "hljs")

let warn e = Brr.Console.warn [ Jv.of_string "minted:"; e ]
let exn_jv = function Jv.Error e -> Jv.repr e | e -> Jv.of_string (Printexc.to_string e)

(* The highlight.js language of a Pygments lexer name, loaded: `Plain for
   plain text; `Unknown if unknown *)
let language name =
  let lex = lexers () in
  let lower = Jstr.lowercased name in
  let candidates = match Jv.find' (Jv.get lex "lexers") lower with
    | Some c -> Jv.to_list Jv.to_jstr c
    | None -> [ lower ] in
  if (match candidates with c :: _ -> Js.Str.equal c (v "plaintext") | [] -> false) then `Plain
  else begin
    let h = hljs () in
    let has c = Js.truthy (Jv.call h "getLanguage" [| Jv.of_jstr c |]) in
    let files = Jv.to_list Jv.to_jstr (Jv.get lex "languages") in
    let rec first = function
      | [] -> `Unknown
      | c :: rest ->
        if has c then `Lang c
        else if List.exists (Js.Str.equal c) files && not (Js.Strings.mem loaded_languages (Jstr.to_string c)) then begin
          (* (offline, a language never fetched is missing: plain text) *)
          match script ("vendor/highlight/languages/" ^ Jstr.to_string c ^ ".min.js") with
          | exception (Need _ as e) -> raise e
          | exception e -> warn (exn_jv e); `Unknown
          | () ->
            Js.Strings.replace loaded_languages (Jstr.to_string c) ();
            if has c then `Lang c else first rest
        end
        else first rest in
    first candidates
  end

let tag_re = Js.re ~flags:"g" "[<>/?!]+|[^<>/?!]+"
let brackets_re = Js.re "^[<>/?!]+$"

(* (type, text) for the code, in order; lang None: plain text *)
let tokenize code lang =
  let out = Dynarray.create () in
  (match lang with
   | None -> Dynarray.add_last out ("Text", code)
   | Some lang ->
     let result = Jv.call (hljs ()) "highlight"
         [| Jv.of_jstr code; Jv.obj [| "language", Jv.of_jstr lang; "ignoreIllegals", Jv.true' |] |] in
     let is_text n = Js.Str.equal (Jv.typeof n) (v "string") in
     let children n = Jv.to_list Fun.id (Jv.get n "children") in
     let rec text n = if is_text n then Jv.to_jstr n else Jstr.concat (List.map text (children n)) in
     let lang_s = Jstr.to_string lang in
     (* type: that of the enclosing scope, as a Pygments type (None: none),
        from the whole text of the scope (numbers, comments); inside strings
        and comments, the scopes keep it *)
     let rec walk node typ =
       List.iter (fun child ->
           if is_text child then begin
             let s = Jv.to_jstr child in
             match typ with
             | Some "Name.Tag" ->
               (* the brackets of a tag: punctuation, as in Pygments *)
               Array.iter (fun m ->
                   let t = Brr.Regexp.Result.match' m in
                   Dynarray.add_last out ((if Js.test brackets_re t then "Punctuation" else "Name.Tag"), t))
                 (Js.match_all tag_re s)
             | Some t -> Dynarray.add_last out (t, s)
             | None -> if List.exists (String.equal lang_s) prose then Dynarray.add_last out ("Text", s) else split_plain s out
           end else begin
             let scope = Jv.get child "scope" in
             if (match typ with Some t -> is_comment t || is_string t | None -> false) || not (Js.truthy scope)
             then walk child typ
             else
               let scope = Jv.to_string scope in
               if List.exists (String.equal scope) containers then walk child None
               else walk child (Some (scope_type scope (text child) (Some lang_s)))
           end)
         (children node) in
     walk (Jv.get (Jv.get result "_emitter") "rootNode") None);
  Dynarray.to_list out

(* ----------------------------------------------------------------
   The options of Pygments that minted passes (command_highlight.py) *)

type messages = {
  mutable warnings : Jstr.t list; (* reversed *)
  mutable errors : Jstr.t list;
  mutable context : value option;
}

let lines_re = Js.re ~flags:"g" {|[^\n]*\n|[^\n]+$|}
let indent_re = Js.re {|^[ \t]*|}

(* textwrap.dedent: the common leading whitespace of the lines that are not
   blank removed, and blank lines made empty *)
let dedent code =
  let margin = ref None in
  let lines = Jstr.cuts ~sep:(v "\n") code in
  List.iter (fun l ->
      if not (Jstr.is_empty (Jstr.trim l)) then begin
        let indent = Brr.Regexp.Result.match' (Option.get (Js.exec indent_re l)) in
        match !margin with
        | None -> margin := Some indent
        | Some m when not (Jstr.starts_with ~prefix:m indent) ->
          let k = ref 0 in
          while !k < len m && !k < len indent && Js.Str.equal (ch m !k) (ch indent !k) do incr k done;
          margin := Some (slice ~stop:!k m)
        | Some _ -> ()
      end)
    lines;
  let m = match !margin with Some m -> len m | None -> 0 in
  Jstr.concat ~sep:(v "\n") (List.map (fun l -> if Jstr.is_empty (Jstr.trim l) then Jstr.empty else slice ~start:m l) lines)

let preprocess error code o =
  let starts = [ "rangestartstring"; "rangestartstringline"; "rangestartafterstring"; "rangestartafterstringline" ] in
  let stops = [ "rangestopstring"; "rangestopstringline"; "rangestopbeforestring"; "rangestopbeforestringline" ] in
  let has k = Option.is_some (opt o k) in
  let count ks = List.length (List.filter has ks) in
  if has "rangeregex" && List.exists has (starts @ stops) then
    (error "Cannot use \"rangeregex\" at the same time as range string options"; None)
  else if count starts > 1 then (error "Cannot use multiple \"rangestart\" options at the same time"; None)
  else if count stops > 1 then (error "Cannot use multiple \"rangestop\" options at the same time"; None)
  else
    let code = ref code in
    let ranged = match opt o "rangeregex" with
      | None -> true
      | Some source ->
        let flags = "g" ^ (if is o "rangeregexdotall" "true" then "s" else "")
                    ^ (if is o "rangeregexmultiline" "true" then "m" else "") in
        match Brr.Regexp.create ~flags:(v flags) source with
        | exception Jv.Error _ -> error "Failed to compile \"rangeregex\" regular expression"; false
        | re ->
          let matches = Js.match_all re !code in
          let n = Js.parse_int (Option.value (opt o "rangeregexmatchnumber") ~default:(v "1")) in
          if Array.length matches = 0 then (error "Failed to find match with regular expression \"rangeregex\""; false)
          else if float (Array.length matches) < n then begin
            error (Printf.sprintf "Failed to find match number %s with regular expression \"rangeregex\""
                     (Js.num_str n));
            false
          end
          else begin
            (* (matches[n - 1][0]: a TypeError out of the matches) *)
            if not (n >= 1. && Float.is_integer n) then raise (Fail "Cannot read properties of undefined (reading '0')");
            code := Brr.Regexp.Result.match' matches.(int_of_float n - 1);
            true
          end in
    let find key f =
      match opt o key with
      | None -> true
      | Some s ->
        let k = Js.index_of !code s in
        if k = -1 then (error (Printf.sprintf "Failed to find string for \"%s\"" key); false)
        else (code := f k (len s); true) in
    (* (the start of the line of k; the end of the line from k, after its \n) *)
    let line_start k = Js.last_index_of ~from:(k - 1) !code (v "\n") + 1 in
    let line_end k = let n = Js.index_of ~from:k !code (v "\n") in if n = -1 then len !code else n + 1 in
    if ranged
    && find "rangestartstring" (fun k _ -> slice ~start:k !code)
    && find "rangestartstringline" (fun k _ -> slice ~start:(line_start k) !code)
    && find "rangestartafterstring" (fun k l -> slice ~start:(k + l) !code)
    && find "rangestartafterstringline" (fun k _ -> slice ~start:(line_end k) !code)
    && find "rangestopstring" (fun k l -> slice ~stop:(k + l) !code)
    && find "rangestopstringline" (fun k l -> slice ~stop:(line_end (k + l)) !code)
    && find "rangestopbeforestring" (fun k _ -> slice ~stop:k !code)
    && find "rangestopbeforestringline" (fun k _ -> slice ~stop:(line_start k) !code)
    then begin
      let lines () = Array.to_list (Array.map Brr.Regexp.Result.match' (Js.match_all lines_re !code)) in
      (match opt o "literatecomment" with
       | Some c ->
         let ls = lines () in
         if List.for_all (Jstr.starts_with ~prefix:c) ls then
           code := Jstr.concat (List.map (slice ~start:(len c)) ls)
       | None -> ());
      if is o "autogobble" "true" then code := dedent !code;
      let gobble = if is o "gobble" "none" then 0.
        else Js.parse_int (Option.value (opt o "gobble") ~default:(v "0")) in
      if gobble <> 0. && not (Float.is_nan gobble) then begin
        let g = if Float.is_integer gobble && Float.abs gobble < 1e9 then int_of_float gobble
          else if gobble > 0. then max_int else min_int + 1 in
        code := Jstr.concat (List.map (fun l -> let s = slice ~start:g l in if Jstr.is_empty s then v "\n" else s) (lines ()))
      end;
      if not (ends_with !code "\n") then code := Jstr.append !code (v "\n");
      Some !code
    end
    else None

let extra = [
  "extrakeywords", "Keyword"; "extrakeywordsconstant", "Keyword.Constant";
  "extrakeywordsdeclaration", "Keyword.Declaration"; "extrakeywordsnamespace", "Keyword.Namespace";
  "extrakeywordspseudo", "Keyword.Pseudo"; "extrakeywordsreserved", "Keyword.Reserved"; "extrakeywordstype", "Keyword.Type";
]

let spaces_re = Js.re {|\s+|}
let special_re = Js.re ~flags:"g" {|[.*+?^${}()|[\]\\]|}

let contains s sub = Js.index_of s (v sub) >= 0

let filters tokens o =
  (* the extra keywords of minted: names made keywords *)
  let words = Js.Strings.create 16 in
  List.iter (fun (k, typ) ->
      let s = Option.value (opt o k) ~default:Jstr.empty in
      List.iter (fun w -> let w = Jstr.trim w in if not (Jstr.is_empty w) then Js.Strings.replace words (Jstr.to_string w) typ)
        (Jstr.cuts ~sep:(v (if contains s "," then "," else " ")) s))
    extra;
  let out = ref (List.map (fun (t, x) ->
      (if is_name t then Option.value (Js.Strings.find_opt words (Jstr.to_string x)) ~default:t else t), x) tokens) in
  (match opt o "keywordcase" with
   | Some c when not (Js.Str.equal c (v "none")) ->
     let f = match Jstr.to_string c with
       | "lower" -> Some Jstr.lowercased | "upper" -> Some Jstr.uppercased
       | "capitalize" -> Some (fun s -> Jstr.append (Jstr.uppercased (ch s 0)) (Jstr.lowercased (slice ~start:1 s)))
       | _ -> None in
     Option.iter (fun f -> out := List.map (fun (t, x) -> t, if is_keyword t then f x else x) !out) f
   | _ -> ());
  (* codetagify (Pygments' CodeTagFilter): the tags in comments and
     docstrings made Comment.Special *)
  (match opt o "codetagify" with
   | Some c ->
     let parts = if contains c "," then Jstr.cuts ~sep:(v ",") c else Array.to_list (Js.split spaces_re c) in
     let tags = List.filter_map (fun s -> let s = Jstr.trim s in
                                  if Jstr.is_empty s then None else Some (Js.replace special_re ~by:{|\$&|} s)) parts in
     let split = Brr.Regexp.create (Jstr.concat [ v {|\b(|}; Jstr.concat ~sep:(v "|") tags; v {|)\b|} ]) in
     out := List.concat_map (fun (t, x) ->
         if not (is_comment t && t <> "Comment.Preproc") && t <> "String.Doc" then [ (t, x) ]
         else
           (* (split with a group: the tags at the odd indices) *)
           List.filter (fun (_, p) -> not (Jstr.is_empty p))
             (List.mapi (fun i p -> (if i mod 2 = 1 then "Comment.Special" else t), p)
                (Array.to_list (Js.split split x))))
         !out
   | None -> ());
  if not (is o "tokenmerge" "false") then begin
    let merged = List.fold_left (fun acc (t, x) ->
        match acc with
        | (t', y) :: rest when t' = t -> (t, Jstr.append y x) :: rest
        | _ -> (t, x) :: acc)
        [] !out in
    out := List.rev merged
  end;
  !out

(* escapeinside: LatexEmbeddedLexer. The escapes are looked for outside the
   strings and comments; the rest is tokenized again without them, and they
   are put back as Escape tokens *)
let embed_escapes code lang left right =
  let first = tokenize code lang in
  let kept = List.rev (List.fold_left (fun acc (t, x) ->
      let prot = is_comment t || is_string t in
      match acc with
      | (false, y) :: rest when not prot -> (false, Jstr.append y x) :: rest
      | _ -> (prot, x) :: acc)
      [] first) in
  let buffered = ref [] and blen = ref 0 in
  let add s = buffered := s :: !buffered; blen := !blen + len s in
  let insertions = Dynarray.create () in (* (offset in buffered, (type, text)) *)
  List.iter (fun (prot, x) ->
      if prot then add x
      else begin
        let text = ref x in
        while not (Jstr.is_empty !text) do
          let a = Js.index_of !text left in
          if a = -1 then (add !text; text := Jstr.empty)
          else begin
            add (slice ~stop:a !text);
            let rest = slice ~start:(a + len left) !text in
            let b = Js.index_of rest right in
            if b = -1 then begin
              Dynarray.add_last insertions (!blen, ("Error", left));
              text := rest
            end else begin
              Dynarray.add_last insertions (!blen, ("Escape", slice ~stop:b rest));
              text := slice ~start:(b + len right) rest
            end
          end
        done
      end)
    kept;
  let tokens = tokenize (Jstr.concat (List.rev !buffered)) lang in
  let out = Dynarray.create () in
  let pos = ref 0 and k = ref 0 and n = Dynarray.length insertions in
  List.iter (fun (t, x) ->
      let start = ref 0 in
      while !k < n && fst (Dynarray.get insertions !k) <= !pos + len x do
        let cut = fst (Dynarray.get insertions !k) - !pos in
        if cut > !start then Dynarray.add_last out (t, slice ~start:!start ~stop:cut x);
        start := Int.max !start cut;
        Dynarray.add_last out (snd (Dynarray.get insertions !k));
        incr k
      done;
      if !start < len x then Dynarray.add_last out (t, slice ~start:!start x);
      pos := !pos + len x)
    tokens;
  for i = !k to n - 1 do Dynarray.add_last out (snd (Dynarray.get insertions i)) done;
  Dynarray.to_list out

(* ----------------------------------------------------------------
   LatexFormatter *)

let escapes = [
  '\\', "bs"; '{', "ob"; '}', "cb"; '^', "ca"; '_', "us"; '&', "am"; '<', "lt"; '>', "gt";
  '#', "sh"; '%', "pc"; '$', "dl"; '-', "hy"; '\'', "sq"; '"', "dq"; '~', "ti" ]

(* A character written: its text, its offset in the text of the tokens,
   exact if it is the character itself (else an escape, \PYGZob{} for {) *)
type char = { written : Jstr.t; at : int; exact : bool }

(* The characters of text (code points), from offset at of the text of the
   tokens; escaped with escape *)
let chars text at escape cp =
  let out = ref [] and k = ref 0 and n = len text in
  while !k < n do
    let c = Js.char_code text !k in
    let w = if c >= 0xD800 && c < 0xDC00 && !k + 1 < n
               && (let d = Js.char_code text (!k + 1) in d >= 0xDC00 && d < 0xE000) then 2 else 1 in
    let s = slice ~start:!k ~stop:(!k + w) text in
    let e = if escape && c < 128 then (let c = Char.chr c in List.find_map (fun (k, e) -> if Char.equal k c then Some e else None) escapes) else None in
    out := (match e with
        | Some e -> { written = v (Printf.sprintf "\\%sZ%s{}" cp e); at = at + !k; exact = false }
        | None -> { written = s; at = at + !k; exact = true }) :: !out;
    k := !k + w
  done;
  List.rev !out

(* The text written, with the places of the characters of the tokens in it:
   marks (offset, length, offset in the text of the tokens, exact) (an
   escape: its backslash) *)
type writer = { mutable parts : Jstr.t list; mutable length : int; marks : (int * int * int * bool) Dynarray.t }

let raw w s = w.parts <- s :: w.parts; w.length <- w.length + len s
let put w c =
  Dynarray.add_last w.marks (w.length, (if c.exact then len c.written else 1), c.at, c.exact);
  raw w c.written
let text w = Jstr.concat (List.rev w.parts)

let format tokens o =
  let cp = Jstr.to_string (Option.value (opt o "commandprefix") ~default:(v "PYG")) in
  let env = Jstr.to_string (Option.value (opt o "literalenvname") ~default:(v "Verbatim")) in
  let mathescape = is o "mathescape" "true" and texcomments = is o "texcomments" "true" || is o "texcl" "true" in
  let escapeinside = match get o "escapeinside" with Some s when len s = 2 -> Some s | _ -> None in
  let w = { parts = []; length = 0; marks = Dynarray.create () } in
  let raw' s = raw w (v s) in
  raw' (Printf.sprintf {|\begin{%s}[commandchars=\\\{\}|} env);
  if mathescape || texcomments || Option.is_some escapeinside then
    raw' {|,codes={\catcode`\$=3\catcode`\^=7\catcode`\_=8\relax}|};
  raw' "]\n";
  let pos = ref 0 in
  List.iter (fun (typ, value) ->
      let vlen = len value in
      let x =
        if is_comment typ then begin
          if texcomments then begin
            let n = ref 1 in
            while !n < vlen && Js.Str.equal (ch value !n) (ch value 0) do incr n done;
            chars (slice ~stop:!n value) !pos true cp @ chars (slice ~start:!n value) (!pos + !n) false cp
          end else if mathescape then begin
            let k = ref 0 in
            List.concat (List.mapi (fun i p ->
                let dollar = if i > 0 then (let c = { written = v "$"; at = !pos + !k; exact = true } in incr k; [ c ]) else [] in
                let cs = chars p (!pos + !k) (i mod 2 = 0) cp in
                k := !k + len p;
                dollar @ cs)
                (Jstr.cuts ~sep:(v "$") value))
          end else match escapeinside with
            | Some e ->
              let l = ch e 0 and r = ch e 1 in
              let text = ref value and k = ref 0 and out = ref [] and stop = ref false in
              while not !stop && not (Jstr.is_empty !text) do
                let a = Js.index_of !text l in
                let rest = if a = -1 then Jstr.empty else slice ~start:(a + 1) !text in
                let b = if a = -1 then -1 else Js.index_of rest r in
                if b = -1 then (out := !out @ chars !text (!pos + !k) true cp; stop := true)
                else begin
                  out := !out @ chars (slice ~stop:a !text) (!pos + !k) true cp
                         @ chars (slice ~stop:b rest) (!pos + !k + a + 1) false cp;
                  k := !k + a + b + 2;
                  text := slice ~start:(b + 1) rest
                end
              done;
              !out
            | None -> chars value !pos true cp
        end
        else chars value !pos (typ <> "Escape") cp in
      pos := !pos + vlen;
      let style = style_name typ in
      if style = "" then List.iter (put w) x
      else begin
        (* each line in \PYG{style}{...} *)
        let line = ref [] in
        let flush () =
          if not (List.is_empty !line) then begin
            raw' (Printf.sprintf {|\%s{%s}{|} cp style);
            List.iter (put w) (List.rev !line);
            raw' "}"
          end;
          line := [] in
        List.iter (fun c -> if Js.Str.equal c.written (v "\n") then (flush (); put w c) else line := c :: !line) x;
        flush ()
      end)
    tokens;
  raw' (Printf.sprintf {|\end{%s}|} env ^ "\n");
  w

(* The offsets in code of the characters of text, made of those of code by
   leaving some out (gobble, ranges, strip...): greedily, the first that
   matches (any case: keywordcase), -1 if none near *)
let align text code =
  let lower s = Array.init (len s) (fun i -> Jstr.lowercased (ch s i)) in
  let t = lower text and c = lower code in
  let m = Array.make (Array.length t) (-1) and j = ref 0 in
  let n = Array.length c in
  Array.iteri (fun i x ->
      let lim = if i = 0 then n else Int.min n (!j + 256) in
      let k = ref !j in
      while !k < lim && not (Js.Str.equal c.(!k) x) do incr k done;
      if !k < lim then (m.(i) <- !k; j := !k + 1))
    t;
  m

type highlight = { text : Jstr.t; marks : (int * int * int * bool) list }

let strip_nl_re = Js.re ~flags:"g" {|^\n+|\n+$|}

let highlight_code (r : request) read_file error warning =
  let d = r.d in
  let o = match field d "pyopt" with Some (Dict _ as o) -> o | _ -> Dict (new_dict ()) in
  let code = match get d "code" with
    | Some c -> Some c
    | None ->
      match read_file (str (field d "inputfilepath")) with
      | Some c -> Some c
      | None ->
        error (Printf.sprintf {|Cannot locate file \detokenize{"%s"}|} (Jstr.to_string (str (field d "inputfilepath"))));
        None
  in
  match Option.bind code (fun code -> preprocess error code o) with
  | None -> None
  | Some code ->
    let code =
      if is o "stripall" "true" then Jstr.append (Jstr.trim code) (v "\n")
      else if is o "stripnl" "true" then Jstr.append (Js.replace strip_nl_re ~by:"" code) (v "\n")
      else code in
    let lang = try language (Option.value (opt o "lexer") ~default:(v "text"))
      with Need _ as e -> raise e | e -> warn (exn_jv e); `Unknown in
    if (match lang with `Unknown -> true | `Lang _ | `Plain -> false) then
      warning (Printf.sprintf {|Pygments lexer \detokenize{"%s"} is not supported in the browser; the code is not highlighted|}
                         (Jstr.to_string (str (field o "lexer"))));
    let lang = match lang with `Lang l -> Some l | `Plain | `Unknown -> None in
    let tokens = filters (match get o "escapeinside" with
        | Some e when len e = 2 -> embed_escapes code lang (ch e 0) (ch e 1)
        | _ -> tokenize code lang) o in
    let w = format tokens o in
    (* the places of the characters of the code given (d.code), in the text
       written: (offset, length, offset in d.code, exact) *)
    let marks = match get d "code" with
      | Some given ->
        let m = align (Jstr.concat (List.map snd tokens)) given in
        List.filter_map (fun (at, n, c, exact) -> if m.(c) >= 0 then Some (at, n, m.(c), exact) else None)
          (Dynarray.to_list w.marks)
      | None -> [] in
    Some { text = text w; marks }

let chardef_re = Js.re ~flags:"g" {|\\def\\(PYGZ[a-z]+)\{\\char`(\\.)\}|}

let style_def d error =
  let styles = styles () in
  match Jv.find' styles (str (field d "style")) with
  | None ->
    error (Printf.sprintf {|Pygments style \detokenize{"%s"} was not found|} (Jstr.to_string (str (field d "style"))));
    None
  | Some s ->
    (* The escapes (\def\PYGZob{\char`\{}) made \chardef: the same
       character, typeset at the place of the escape in the highlight (that
       of the character in the code, see places), not in this file *)
    let t = Js.replace chardef_re ~by:{|\chardef\$1=`$2|} (Jv.to_jstr s) in
    match get d "commandprefix" with
    | Some p when not (Jstr.is_empty p) && not (Js.Str.equal p (v "PYG")) ->
      Some (Jv.to_jstr (Jv.call (Jv.of_jstr t) "replaceAll" [| Jv.of_string "PYG"; Jv.of_jstr p |]))
    | _ -> Some t

(* ----------------------------------------------------------------
   The commands *)

let quoted_re = Js.re {|^(["'])(.*)\1$|}

let context m messages =
  match messages.context with
  | Some d when truthy (field d "jobname") ->
    let path = ref (match field d "currentfilepath" with x when truthy x -> str x | _ -> v "./") in
    if not (Jstr.starts_with ~prefix:(v "/") !path) && not (Jstr.starts_with ~prefix:(v ".") !path) then
      path := Jstr.append (v "./") !path;
    if not (ends_with !path "/") then path := Jstr.append !path (v "/");
    let name = match field d "currentfile" with
      | x when truthy x -> str x
      | _ -> Js.replace quoted_re ~by:"$2" (str (field d "jobname")) in
    Jstr.concat [ v {|^^J => \detokenize{|}; !path; name; v ":"; str (field d "inputlineno"); v ":} "; m ]
  | _ -> m

let message_file messages =
  let lines = ref [] in
  if not (List.is_empty messages.warnings) then
    lines := !lines @ [ v {|\def\minted@exec@warning{%|} ]
             @ List.rev_map (fun m -> Jstr.concat [ v {|  \minted@warning{|}; m; v "}%" ]) messages.warnings @ [ v "}%" ];
  if not (List.is_empty messages.errors) then
    lines := !lines @ [ v {|\def\minted@exec@error{%|} ]
             @ List.rev_map (fun m -> Jstr.concat [ v {|  \minted@error{|}; m; v "}%" ]) messages.errors @ [ v "}%" ];
  Jstr.concat ~sep:(v "\n") !lines

(* The request of a highlight (JSON) → its highlight, or None *)
let cache : Jv.t = Jv.new' (Jv.get Jv.global "Map") [||]

(* The places of a highlight in bytes, for the engine (lio_latexminted): the
   characters of the code at their offsets in the data file, code: (offset
   in the code, length, offset in the data file), and those of the text
   written at the characters of the code, text: (offset, length, offset in
   the code, exact) (not exact: an escape, the length 1 of its backslash) *)
type places = { code : (int * int * int) list; text : (int * int * int * bool) list }

let places (r : request) (h : highlight) =
  match r.code_at, get r.d "code" with
  | Some code_at, Some code when not (List.is_empty h.marks) ->
    let cb = byte_offsets code and tb = byte_offsets h.text in
    let out = ref [] in
    for i = 0 to len code - 1 do
      let at = if i < Array.length code_at then code_at.(i) else -1 in
      let n = cb.(i + 1) - cb.(i) in
      if at >= 0 && n <> 0 then (* (not an escape, a low surrogate) *)
        out := (match !out with
            | (o, l, a) :: rest when o + l = cb.(i) && a + l = at -> (o, l + n, a) :: rest
            | out -> (cb.(i), n, at) :: out)
    done;
    let code = List.rev !out in
    let text = List.rev (List.fold_left (fun acc (at, n, c, exact) ->
        let o = tb.(at) and l = if exact then tb.(at + n) - tb.(at) else 1 and b = cb.(c) in
        match acc with
        | (o', l', b', true) :: rest when exact && o' + l' = o && b' + l' = b -> (o', l' + l, b', true) :: rest
        | _ -> (o, l, b, exact) :: acc)
        [] h.marks) in
    Some { code; text }
  | _ -> None

let index_file md5 d timestamp (files : Jv.t list) =
  let files = Jv.call (Jv.get Jv.global "Array") "from"
      [| Jv.new' (Jv.get Jv.global "Set") [| Jv.of_list Fun.id files |] |] in
  json ~indent:2 (Jv.obj [|
      "jobname", (match field d "jobname" with Some x -> to_jv x | None -> Jv.undefined);
      "md5", Jv.of_jstr md5;
      "timestamp", Js.nullable Jv.of_jstr timestamp;
      "cachefiles", Jv.call files "sort" [||] |])

(* The files latexminted removes cannot be removed in the engine: they are
   given a comment, which inputs as nothing (an empty file would be an empty
   line: \par) *)
let removed = v "%"

(* a + b of JavaScript (undefined + undefined: NaN) *)
let plus a b = match a, b with None, None -> v "NaN" | _ -> Jstr.append (str a) (str b)

let md5_re = Js.re ~flags:"i" "^[0-9A-F]{32}$"

(* args: the arguments of latexminted; data: the text of _MD5.data.minted
   (None if missing); read_file name: a file of the user, or None. Returns
   the status and the files to write (name, text, places: those of a
   highlight). *)
let run (args : Jstr.t array) (data : Jstr.t option) read_file =
  let n = Array.length args in
  let md5 = if n > 0 then args.(n - 1) else v "undefined" in
  let command = if n > 0 then Jstr.to_string args.(0) else "undefined" in
  let ts_at = let rec f i = if i >= n then -1 else if Js.Str.equal args.(i) (v "--timestamp") then i else f (i + 1) in f 0 in
  let timestamp = if ts_at >= 0 && ts_at + 1 < n then Some args.(ts_at + 1) else None in
  let files = ref [] in (* reversed *)
  let add f = files := f :: !files in
  let messages = { warnings = []; errors = []; context = None } in
  let error m = messages.errors <- context (v m) messages :: messages.errors in
  let warning m = messages.warnings <- context (v m) messages :: messages.warnings in
  let done_ status =
    add (Jstr.concat [ v "_"; md5; v ".message.minted" ],
         (let f = message_file messages in if Jstr.is_empty f then removed else f), None);
    status, List.rev !files in
  let name suffix = Jstr.concat [ v "_"; md5; v suffix ] in
  if not (Js.test md5_re md5) then 2, []
  else if command = "cleanconfig" then 0, [ name ".config.minted", removed, None ]
  else if command = "cleantemp" then 0, [ name ".data.minted", removed, None ]
  else begin
    let md5s = Jstr.to_string md5 in
    let d = match data with
      | None -> error (Printf.sprintf {|Failed to find file \detokenize{"_%s.data.minted"}|} md5s); None
      | Some data ->
        try Some (load_data data)
        with _ -> error (Printf.sprintf {|Failed to load data from file \detokenize{"_%s.data.minted"}|} md5s); None in
    (match d with
     | Some d ->
       let first, wrong, is_for = match d with
         | `Batch l -> List.nth_opt l 0, command <> "batch", v "batch"
         | `One r -> Some r, not (is r.d "command" command), str (field r.d "command") in
       if wrong then
         error (Printf.sprintf {|minted data file \detokenize{"_%s.data.minted"} is for "%s", but expected "%s"|}
                  md5s (Jstr.to_string is_for) command)
       else (match first with
           | Some r when not (match get r.d "timestamp", timestamp with
               | Some a, Some b -> Js.Str.equal a b | _ -> false) ->
             error (Printf.sprintf {|minted data file \detokenize{"_%s.data.minted"} has incorrect timestamp|} md5s)
           | _ -> ())
     | None -> ());
    if command = "config" then begin
      let ts = match timestamp with Some t -> t | None -> v "null" in
      let lines = ref [ Jstr.concat [ v {|\xdef\minted@executable@version{\detokenize{|}; v version; v "}}%" ];
                        Jstr.concat [ v {|\xdef\minted@executable@timestamp{\detokenize{|}; ts; v "}}%" ] ] in
      (match d with
       | Some (`One r) when List.is_empty messages.errors ->
         let d = r.d in
         let line s = lines := !lines @ [ s ] in
         line (Jstr.concat [ v {|\xdef\minted@config@timestamp{\detokenize{|}; str (field d "timestamp"); v "}}%" ]);
         (* (0.7.0 needs minted.sty 3.8.0; its version, from 3.8.0 on) *)
         (match get d "mintedversion" with
          | Some s ->
            let sty = Array.map Js.number (Array.of_list (Jstr.cuts ~sep:(v ".") s)) in
            let at i = if i < Array.length sty then sty.(i) else Float.nan in
            let ( ||| ) a b = if a = 0. || Float.is_nan a then b else a in
            if ((at 0 -. 3.) ||| (at 1 -. 8.) ||| 0.) < 0. then begin
              line (v {|\global\boolfalse{minted@canexec}%|});
              line (v {|\minted@error{minted Python executable requires minted.sty >= 3.8.0}%|})
            end
          | None -> ());
         let cachepath = ref (match field d "cachedir" with Some x -> to_string x | None -> Jstr.empty) in
         if not (Jstr.is_empty !cachepath) && not (ends_with !cachepath "/") then cachepath := Jstr.append !cachepath (v "/");
         line (Jstr.concat [ v {|\xdef\minted@config@cachepath{\detokenize{|}; !cachepath; v "}}%" ]);
         add (Jstr.concat [ !cachepath; name ".index.minted" ], index_file md5 d timestamp [], None)
       | _ -> ());
      files := !files @ [ name ".config.minted", Jstr.concat ~sep:(v "\n") !lines, None ];
      done_ (if List.is_empty messages.errors then 0 else 1)
    end
    else match d with
      | None -> done_ 1
      | Some _ when not (List.is_empty messages.errors) -> done_ 1
      | Some d ->
        List.iter (fun (r : request) ->
            messages.context <- Some r.d;
            match get r.d "command" with
            | Some c when Js.Str.equal c (v "styledef") ->
              Option.iter (fun s -> add (plus (field r.d "cachepath") (field r.d "styledeffilename"), s, None))
                (style_def r.d error)
            | Some c when Js.Str.equal c (v "highlight") ->
              let request = match r.d with
                | Dict d -> Dict { d with items = List.filter (fun (k, _) ->
                    not (List.exists (String.equal (Jstr.to_string k)) [ "jobname"; "timestamp"; "currentfilepath"; "currentfile"; "inputlineno" ])) d.items }
                | x -> x in
              let key = Jv.of_jstr (json (to_jv request)) in
              let h =
                if Jv.to_bool (Jv.call cache "has" [| key |]) then (Obj.magic (Jv.call cache "get" [| key |]) : highlight option)
                else begin
                  let before = List.length messages.errors + List.length messages.warnings in
                  let h =
                    try highlight_code r read_file error warning
                    with
                    | Need _ as e -> raise e
                    | e ->
                      warn (exn_jv e);
                      let message = match e with
                        | Jv.Error e -> Jv.Error.message e | Fail m -> v m | e -> v (Printexc.to_string e) in
                      error (Printf.sprintf {|Failed due to unexpected error: \detokenize{%s}|}
                               (Jstr.to_string (Js.replace (Js.re ~flags:"g" {|[{}\\]|}) ~by:"" message)));
                      None in
                  (* (not cached when it gave messages: they are given again) *)
                  if List.length messages.errors + List.length messages.warnings = before then
                    ignore (Jv.call cache "set" [| key; Jv.repr h |]);
                  h
                end in
              Option.iter (fun (h : highlight) -> add (plus (field r.d "cachepath") (field r.d "highlightfilename"), h.text, places r h)) h
            | Some c when Js.Str.equal c (v "clean") ->
              let cachepath = str (field r.d "cachepath") in
              let cached = match field r.d "cachefiles" with
                | Some (List l) -> List.map to_jv l
                | Some (Str s) -> List.init (len s) (fun i -> Jv.of_jstr (ch s i))
                | _ -> [] in
              let written = List.rev_map (fun (f, _, _) -> Jv.of_jstr (slice ~start:(len cachepath) f)) !files in
              add (Jstr.concat [ cachepath; name ".index.minted" ], index_file md5 r.d timestamp (cached @ written), None)
            | _ -> ())
          (match d with `Batch l -> l | `One r -> [ r ]);
        messages.context <- None;
        done_ (if List.is_empty messages.errors then 0 else 1)
  end
