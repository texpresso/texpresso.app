(* Pygments' token types, as the LatexFormatter of minted names them, and
   the scopes of highlight.js as such types (minted.ml highlights with
   highlight.js where Pygments would). Types are ASCII, in strings of
   OCaml; text in strings of JavaScript.

   The short names of a type and its parents, from the root (Keyword.Type:
   k+kt; Text: '', written as it is; Text.Whitespace: +w) *)

let v = Jstr.v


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
