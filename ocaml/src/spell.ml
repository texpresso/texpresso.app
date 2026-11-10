(* Spell checking in the editor, by the browser's spell checker: the text
   of the editor is checked (spellcheck="true"), except what is not prose
   in a LaTeX source (spellcheck="false" on it): commands, math, comments,
   labels, references, citations, file and package names, lengths, colors,
   verbatim... The languages are those of the browser; the one of the
   document (babel, polyglossia) is given as the lang of the text, which
   some browsers follow.

     spell_checking kind lang   (* an editor extension: kind 'latex' or 'prose' *)
     skip_ranges text           (* (from, to) not to check in a LaTeX source *)
     languages_of text          (* ['fr', 'en'...] from babel or polyglossia, the main one first *)
     language_of text           (* the main one, or None *)

   Or by TeXpresso's own (hunspell.ml, in spell-worker.js), with the
   dictionaries of vendor/dictionaries: misspelled words are underlined,
   in one language or several.

     let speller = Spell.speller on_change   (* on_change (): the words to check again *)
     use speller files                       (* the dictionaries ('en_US'...): those missing *)
     custom_spelling speller kind            (* an editor extension *)
     misspelled_at view pos                  (* { from, to, word } or None *)
     suggest speller word, add_word speller word

   Views, states and extensions are those of CodeMirror (Cm.get).
   Difference: the names of the properties of Object.prototype (an option
   constructor of babel) are no language, where JavaScript looks them up.

   (A port of ui/spell.js.) *)

open Brr

let v = Jstr.v
let code = Js.Str.code_at
let c ch = Char.code ch

(* The arguments of these commands are not prose: how many of the required
   ones (their optional ones neither) *)
let args = [
  "label", 1; "ref", 1; "eqref", 1; "pageref", 1; "autoref", 1; "cref", 1; "Cref", 1; "crefrange", 2; "nameref", 1; "vref", 1;
  "cite", 1; "citep", 1; "citet", 1; "citealp", 1; "citealt", 1; "citeauthor", 1; "citeyear", 1; "parencite", 1; "textcite", 1;
  "autocite", 1; "footcite", 1; "nocite", 1; "Cite", 1; "Parencite", 1; "Textcite", 1; "Autocite", 1; "smartcite", 1; "fullcite", 1;
  "includegraphics", 1; "input", 1; "include", 1; "includeonly", 1; "InputIfFileExists", 1; "includepdf", 1;
  "usepackage", 1; "RequirePackage", 1; "documentclass", 1; "LoadClass", 1; "PassOptionsToPackage", 2;
  "bibliography", 1; "bibliographystyle", 1; "addbibresource", 1; "graphicspath", 1;
  "url", 1; "href", 1; "hyperref", 0; "hypersetup", 1; "hypertarget", 1; "hyperlink", 1;
  "setlength", 2; "addtolength", 2; "settowidth", 2; "setcounter", 2; "addtocounter", 2; "stepcounter", 1;
  "refstepcounter", 1; "newcounter", 1; "value", 1; "arabic", 1; "roman", 1; "Roman", 1; "alph", 1; "Alph", 1;
  "vspace", 1; "hspace", 1; "vskip", 0; "hskip", 0; "rule", 2; "fontsize", 2; "linespread", 1; "kern", 0;
  "usetikzlibrary", 1; "tikzset", 1; "pgfplotsset", 1; "usepgfplotslibrary", 1; "tikz", 1;
  "definecolor", 3; "colorlet", 2; "color", 1; "textcolor", 1; "colorbox", 1; "fcolorbox", 2; "pagecolor", 1;
  "pagestyle", 1; "thispagestyle", 1; "pagenumbering", 1; "geometry", 1; "newgeometry", 1;
  "newcommand", 1; "renewcommand", 1; "providecommand", 1; "DeclareRobustCommand", 1; "newenvironment", 1;
  "renewenvironment", 1; "newtheorem", 1; "theoremstyle", 1; "DeclareMathOperator", 2; "NewDocumentCommand", 2;
  "RenewDocumentCommand", 2; "NewDocumentEnvironment", 2; "def", 0; "let", 0;
  "lstinputlisting", 1; "inputminted", 2; "lstset", 1; "setminted", 1; "usemintedstyle", 1;
  "usetheme", 1; "usecolortheme", 1; "usefonttheme", 1; "useinnertheme", 1; "useoutertheme", 1;
  "setbeamertemplate", 1; "setbeamercolor", 2; "setbeamerfont", 2; "setbeamercovered", 1;
  "setmainfont", 1; "setsansfont", 1; "setmonofont", 1; "setmathfont", 1; "newfontfamily", 2; "fontspec", 1;
  "setmainlanguage", 1; "setotherlanguage", 1; "setdefaultlanguage", 1; "selectlanguage", 1; "foreignlanguage", 1;
  "multicolumn", 2; "multirow", 2; "cline", 1; "cmidrule", 1; "parbox", 1; "resizebox", 2; "scalebox", 1; "rotatebox", 1;
  "raisebox", 1; "makebox", 0; "framebox", 0; "adjustbox", 1; "mbox", 0; "ensuremath", 1;
  "bibitem", 1; "cmd", 1; "texttt", 0; "verb", 0; "lstinline", 0; "mintinline", 1; "path", 1; "SI", 2; "si", 1; "num", 1;
  "qty", 2; "unit", 1; "ang", 1; "siunitx", 1; "sisetup", 1; "newacronym", 2; "gls", 1; "Gls", 1; "glspl", 1; "Glspl", 1;
  "acrshort", 1; "acrlong", 1; "acrfull", 1; "ac", 1; "acp", 1; "Ac", 1; "index", 1; "glossary", 1 ]
let args_table = let t = Hashtbl.create 256 in List.iter (fun (k, n) -> Hashtbl.replace t k n) args; t

(* Environments whose contents are not prose *)
let verbatim = [ "verbatim"; "verbatim*"; "Verbatim"; "BVerbatim"; "LVerbatim"; "lstlisting"; "minted";
                 "comment"; "filecontents"; "filecontents*"; "alltt"; "luacode"; "luacode*"; "pycode"; "Piton"; "tcblisting" ]
let math = [ "equation"; "equation*"; "align"; "align*"; "alignat"; "alignat*"; "gather"; "gather*";
             "multline"; "multline*"; "flalign"; "flalign*"; "eqnarray"; "eqnarray*"; "math"; "displaymath"; "dmath";
             "dmath*"; "tikzpicture"; "tikzcd"; "pspicture"; "picture"; "axis"; "circuitikz"; "forest"; "CD"; "xy" ]
(* Environments whose required arguments are not prose *)
let env_args = [ "tabular", 1; "tabular*", 2; "tabularx", 2; "tabulary", 2; "array", 1; "longtable", 1; "tblr", 1; "minipage", 1;
                 "wrapfigure", 2; "wraptable", 2; "multicols", 1; "multicols*", 1; "thebibliography", 1; "tcolorbox", 0;
                 "subfigure", 1; "otherlanguage", 1; "otherlanguage*", 1; "mdframed", 0; "columns", 0; "column", 1 ]

let is_letter ch = (ch >= c 'a' && ch <= c 'z') || (ch >= c 'A' && ch <= c 'Z') || ch = c '@'

(* The end of the group opened at text[i] (open), or -1 *)
let group_end text i open_ close =
  let n = Js.Str.length text in
  let rec go j depth =
    if j >= n then -1
    else
      let ch = code text j in
      if ch = c '\\' then go (j + 2) depth
      else if ch = open_ then go (j + 1) (depth + 1)
      else if ch = close then (if depth - 1 = 0 then j + 1 else go (j + 1) (depth - 1))
      else go (j + 1) depth in
  go i 0

let spaces text i =
  let n = Js.Str.length text in
  let i = ref i in
  while !i < n && (let ch = code text !i in ch = c ' ' || ch = c '\t' || ch = c '\n' || ch = c '\r') do incr i done;
  !i

(* The end of the optional arguments from i ([...], <...> for beamer) *)
let rec options_end text i =
  let j = spaces text i in
  let ch = code text j in
  let end_ = if ch = c '[' then group_end text j (c '[') (c ']') else if ch = c '<' then group_end text j (c '<') (c '>') else -1 in
  if end_ < 0 then i else options_end text end_

(* The end of n arguments from i, optional ones among them (a single token
   counts as one) *)
let args_end text i n =
  let len = Js.Str.length text in
  let rec go i k =
    if k = n then i
    else begin
      let j = spaces text i in
      let ch = code text j in
      if ch = c '{' then begin
        let end_ = group_end text j (c '{') (c '}') in
        if end_ < 0 then len else go (options_end text end_) (k + 1)
      end else if ch = c '\\' then begin
        let e = ref (j + 1) in
        if is_letter (code text !e) then (while !e < len && is_letter (code text !e) do incr e done)
        else incr e;
        go (options_end text !e) (k + 1)
      end else if j < len && ch <> c '}' then go (options_end text (j + 1)) (k + 1)
      else i
    end in
  go (options_end text i) 0

let skip_ranges text =
  let ranges = ref [] in (* the last first *)
  let skip from to_ =
    if to_ > from then
      match !ranges with
      | (a, b) :: rest when b >= from -> ranges := (a, max b to_) :: rest
      | r -> ranges := (from, to_) :: r in
  let index_of s i = Js.Str.index_of text s i in
  (* The end of \end{env} after i, or the end of the text *)
  let n = Js.Str.length text in
  let end_of env i =
    let k = index_of (Jstr.concat [ v "\\end{"; env; v "}" ]) i in
    if k < 0 then n else k + Js.Str.length env + 6 in
  let i = ref 0 in
  while !i < n do
    let ch = code text !i in
    if ch = c '%' then begin
      let e = index_of (v "\n") !i in
      skip !i (if e < 0 then n else e);
      i := if e < 0 then n else e
    end else if ch = c '$' then begin
      let display = code text (!i + 1) = c '$' in
      let j = ref (!i + if display then 2 else 1) in
      let stop = ref false in
      while not !stop && !j < n do
        let d = code text !j in
        if d = c '\\' then j := !j + 2
        else if d = c '$' then stop := true
        else incr j
      done;
      let end_ = min n (!j + if display then 2 else 1) in
      skip !i end_;
      i := end_
    end else if ch = c '\\' then begin
      let d = code text (!i + 1) in
      if d = c '(' || d = c '[' then begin
        let k = index_of (v (if d = c '(' then "\\)" else "\\]")) (!i + 2) in
        let end_ = if k < 0 then n else k + 2 in
        skip !i end_;
        i := end_
      end else if not (is_letter d) then begin
        skip !i (!i + 2);
        i := !i + 2
      end else begin
        let j = ref (!i + 1) in
        while !j < n && is_letter (code text !j) do incr j done;
        let name = Jstr.to_string (Js.Str.slice text (!i + 1) !j) in
        if code text !j = c '*' then incr j;
        if name = "begin" || name = "end" then begin
          let k = spaces text !j in
          let close = if code text k = c '{' then group_end text k (c '{') (c '}') else -1 in
          if close < 0 then begin
            skip !i !j;
            i := !j
          end else begin
            let env = Jstr.trim (Js.Str.slice text (k + 1) (close - 1)) in
            let env_name = Jstr.to_string env in
            let end_ =
              if name = "begin" then
                if List.mem env_name verbatim || List.mem env_name math then end_of env close
                else args_end text close (Option.value (List.assoc_opt env_name env_args) ~default:0)
              else close in
            skip !i end_;
            i := end_
          end
        end else if name = "verb" || name = "lstinline" || name = "mintinline" then begin
          (* \verb|...|, \lstinline[...]{...}, \mintinline{lang}|...| *)
          let k = args_end text !j (if name = "mintinline" then 1 else 0) in
          let delim = Js.Str.char_at text k in
          let end_ =
            if Jstr.equal delim (v "{") then group_end text k (c '{') (c '}')
            else if not (Jstr.is_empty delim) then begin
              let e = index_of delim (k + 1) and nl = index_of (v "\n") (k + 1) in
              if e < 0 || (nl >= 0 && nl < e) then (if nl < 0 then n else nl) else e + 1
            end else n in
          let end_ = if end_ < 0 then n else end_ in
          skip !i end_;
          i := end_
        end else begin
          let end_ = match Hashtbl.find_opt args_table name with Some k -> args_end text !j k | None -> !j in
          skip !i end_;
          i := end_
        end
      end
    end else incr i
  done;
  List.rev !ranges

(* babel's names of languages, and polyglossia's *)
let langs = [
  "english", "en"; "american", "en-US"; "USenglish", "en-US"; "british", "en-GB"; "UKenglish", "en-GB";
  "canadian", "en-CA"; "australian", "en-AU"; "newzealand", "en-NZ";
  "french", "fr"; "francais", "fr"; "acadian", "fr-CA"; "canadien", "fr-CA"; "german", "de"; "ngerman", "de";
  "austrian", "de-AT"; "naustrian", "de-AT"; "swissgerman", "de-CH"; "nswissgerman", "de-CH";
  "spanish", "es"; "italian", "it"; "portuguese", "pt"; "portuges", "pt"; "brazilian", "pt-BR"; "brazil", "pt-BR";
  "dutch", "nl"; "danish", "da"; "swedish", "sv"; "norwegian", "nb"; "norsk", "nb"; "nynorsk", "nn"; "finnish", "fi";
  "polish", "pl"; "czech", "cs"; "slovak", "sk"; "slovene", "sl"; "croatian", "hr"; "serbian", "sr"; "russian", "ru";
  "ukrainian", "uk"; "bulgarian", "bg"; "greek", "el"; "turkish", "tr"; "hungarian", "hu"; "magyar", "hu";
  "romanian", "ro"; "catalan", "ca"; "basque", "eu"; "galician", "gl"; "irish", "ga"; "welsh", "cy"; "icelandic", "is";
  "estonian", "et"; "latvian", "lv"; "lithuanian", "lt"; "hebrew", "he"; "arabic", "ar"; "persian", "fa";
  "indonesian", "id"; "bahasa", "id"; "malay", "ms"; "vietnamese", "vi"; "afrikaans", "af"; "latin", "la" ]
let lang name = List.assoc_opt (Jstr.to_string name) langs

let poly_re = Js.re {|\\set(?:default|main)language\s*(?:\[[^\]]*\])?\s*\{\s*([A-Za-z]+)\s*\}|}
let babel_re = Js.re {|\\usepackage\s*(?:\[([^\]]*)\])?\s*\{[^}]*\bbabel\b[^}]*\}|}
let class_options_re = Js.re {|\\documentclass\s*\[([^\]]*)\]|}

let split_trim s = List.map Jstr.trim (Jstr.cuts ~sep:(v ",") s)

(* The languages of a LaTeX source, the main one first: babel's (main=, or
   its last option, or the class's options it takes), polyglossia's *)
let languages_of text =
  let code = Jv.to_jstr (Jv.call (Jv.of_jstr text) "replace" [| Regexp.to_jv (Js.re ~flags:"gm" {|(^|[^\\])%.*$|});
                                                               Jv.of_string "$1" |]) in
  let names = ref [] in
  let push n = names := n :: !names in
  Option.iter (fun m -> push (Js.group m 1)) (Js.exec poly_re code);
  Array.iter (fun m -> List.iter (fun o -> push (Some o)) (split_trim (Option.get (Js.group m 1))))
    (Js.match_all (Js.re ~flags:"g" {|\\setotherlanguages?\s*(?:\[[^\]]*\])?\s*\{([^}]*)\}|}) code);
  Option.iter (fun babel ->
      let options = match Js.group babel 1 with
        | Some o when not (Jstr.is_empty o) -> List.filter (fun o -> not (Jstr.is_empty o)) (split_trim o)
        | _ -> [] in
      let options = match Js.exec class_options_re code with
        | Some cls -> split_trim (Option.get (Js.group cls 1)) @ options
        | None -> options in
      let main = List.find_opt (Jstr.starts_with ~prefix:(v "main=")) options
                 |> Option.map (fun o -> Jstr.trim (Jstr.slice ~start:5 o)) in
      let known = List.filter (fun o -> lang o <> None) options in
      push (match main, List.rev known with Some m, _ -> Some m | None, last :: _ -> Some last | None, [] -> None);
      List.iter (fun o -> push (Some o)) (List.rev known))
    (Js.exec babel_re code);
  let seen = ref [] in
  List.filter_map (fun n ->
      match Option.bind n lang with
      | Some l when not (List.mem l !seen) -> seen := l :: !seen; Some l
      | _ -> None)
    (List.rev !names)

let language_of text = match languages_of text with l :: _ -> Some l | [] -> None

let decoration () = Cm.get "Decoration"
let no_check = lazy (Jv.call (decoration ()) "mark" [| Jv.obj [| "attributes", Jv.obj [| "spellcheck", Jv.of_string "false" |] |] |])
(* (beyond this size, only the visible lines are read, and math or verbatim
   started above them is not known) *)
let whole = 300000

let doc_of view = Jv.get (Jv.get view "state") "doc"
let visible_ranges view = List.map (fun r -> Jv.to_int (Jv.get r "from"), Jv.to_int (Jv.get r "to"))
    (Jv.to_list Fun.id (Jv.get view "visibleRanges"))
let line_at doc pos = Jv.call doc "lineAt" [| Jv.of_int pos |]
let slice_string doc a b = Jv.to_jstr (Jv.call doc "sliceString" [| Jv.of_int a; Jv.of_int b |])
let doc_length doc = Jv.to_int (Jv.get doc "length")

let set ranges = Jv.call (decoration ()) "set" [| Jv.of_list Fun.id ranges; Jv.true' |]

let prose_marks view =
  let doc = doc_of view and marks = ref [] in
  let add offset ranges from to_ =
    List.iter (fun (a, b) ->
        let s = max (a + offset) from and e = min (b + offset) to_ in
        if s < e then marks := Jv.call (Lazy.force no_check) "range" [| Jv.of_int s; Jv.of_int e |] :: !marks)
      ranges in
  if doc_length doc <= whole then begin
    let ranges = skip_ranges (Jv.to_jstr (Jv.call doc "toString" [||])) in
    List.iter (fun (from, to_) -> add 0 ranges from to_) (visible_ranges view)
  end else
    List.iter (fun (from, to_) ->
        let a = Jv.to_int (Jv.get (line_at doc from) "from") and b = Jv.to_int (Jv.get (line_at doc to_) "to") in
        add a (skip_ranges (slice_string doc a b)) from to_)
      (visible_ranges view);
  set (List.rev !marks)

let latex_prose = lazy (
  Cm.View_plugin.with_decorations (Cm.get "ViewPlugin")
    ~create:(fun view -> ref (prose_marks view))
    ~update:(fun d u ->
        if Cm.Update.doc_changed u || Js.truthy (Jv.get u "viewportChanged") then d := prose_marks (Cm.Update.view u))
    ~decorations:(fun d -> !d))

let spell_checking kind lang =
  let attributes = Jv.obj (Array.append
                             [| "spellcheck", Jv.of_string "true"; "autocorrect", Jv.of_string "off";
                                "autocapitalize", Jv.of_string "off" |]
                             (if Js.truthy lang then [| "lang", lang |] else [||])) in
  Jv.of_list Fun.id
    [ Jv.call (Jv.get (Cm.get "EditorView") "contentAttributes") "of" [| attributes |];
      (if kind = "latex" then Lazy.force latex_prose else Jv.Jarray.create 0) ]

(* TeXpresso's spell checker *)

let words_key = "texpresso.spell.words" (* the words added, in this browser *)

type speller = {
  mutable worker : Jv.t; (* null: not started *)
  on_change : unit -> unit;
  results : bool Js.Tbl.t; (* word → right *)
  pending : (int, Jv.t -> unit) Hashtbl.t; (* id → resolve *)
  mutable id : int;
  mutable files : Jv.t; (* an array of names *)
  added : (Jstr.t, unit) Hashtbl.t;
  mutable added_order : Jstr.t list; (* the last first *)
}

let speller on_change =
  let t = { worker = Jv.null; on_change; results = Js.Tbl.create 1024; pending = Hashtbl.create 16; id = 0;
            files = Jv.Jarray.create 0; added = Hashtbl.create 64; added_order = [] } in
  (try
     let saved = Option.value (Dom.get_item words_key) ~default:(v "[]") in
     let words = Jv.call (Jv.get Jv.global "Array") "from" [| Jv.new' (Jv.get Jv.global "Set") [| Jv.call Dom.json "parse" [| Jv.of_jstr saved |] |] |] in
     List.iter (fun w -> let w = Jv.to_jstr w in Hashtbl.replace t.added w (); t.added_order <- w :: t.added_order)
       (Jv.to_list Fun.id words)
   with Jv.Error _ -> Hashtbl.reset t.added; t.added_order <- []);
  t

let request t (fields : (string * Jv.t) list) : Jv.t Fut.t =
  if Jv.is_null t.worker then begin
    let worker = Jv.new' (Jv.get Jv.global "Worker")
        [| Jv.of_string (Js.url "spell-worker.js"); Jv.obj [| "type", Jv.of_string "module" |] |] in
    Jv.set worker "onmessage" (Jv.callback ~arity:1 (fun e ->
        let data = Jv.get e "data" in
        let id = Jv.to_int (Jv.get data "id") in
        Option.iter (fun resolve -> Hashtbl.remove t.pending id; resolve data) (Hashtbl.find_opt t.pending id);
        Jv.undefined));
    t.worker <- worker
  end;
  t.id <- t.id + 1;
  let id = t.id in
  let fut, set = Fut.create () in
  Hashtbl.replace t.pending id set;
  ignore (Jv.call t.worker "postMessage" [| Jv.obj (Array.of_list (fields @ [ "id", Jv.of_int id ])) |]);
  fut

let join files = Jv.to_jstr (Jv.call files "join" [||])

(* The dictionaries in use (file names in vendor/dictionaries): those that
   could not be loaded *)
let use t files : Jv.t Fut.t =
  if Jstr.equal (join files) (join t.files) then Fut.return (Jv.Jarray.create 0)
  else begin
    t.files <- files;
    Fut.map (fun answer ->
        if not (Jv.strict_equal files t.files) then Jv.Jarray.create 0
        else begin
          Js.Tbl.reset t.results;
          t.on_change ();
          Jv.get answer "missing"
        end)
      (request t [ "type", Jv.of_string "use"; "files", files ])
  end

let check t words : unit Fut.t =
  let files = t.files in
  Fut.map (fun answer ->
      if Jv.strict_equal files t.files then begin
        let wrong = Js.Tbl.create 64 in
        List.iter (fun w -> Js.Tbl.replace wrong (Jv.to_jstr w) ()) (Jv.to_list Fun.id (Jv.get answer "bad"));
        List.iter (fun w -> Js.Tbl.replace t.results w (not (Js.Tbl.mem wrong w))) words
      end)
    (request t [ "type", Jv.of_string "check"; "words", Jv.of_list Jv.of_jstr words ])

let known t word = Js.Tbl.mem t.results word
let wrong t word = Js.Tbl.find_opt t.results word = Some false && not (Hashtbl.mem t.added word)
let suggest t word = Fut.map (fun answer -> Jv.get answer "words") (request t [ "type", Jv.of_string "suggest"; "word", Jv.of_jstr word ])

let add_word t word =
  if not (Hashtbl.mem t.added word) then begin
    Hashtbl.replace t.added word ();
    t.added_order <- word :: t.added_order
  end;
  (try Dom.set_item words_key (Jv.to_jstr (Jv.call Dom.json "stringify" [| Jv.of_list Jv.of_jstr (List.rev t.added_order) |]))
   with Jv.Error _ -> ());
  t.on_change ()

let recheck = lazy (Cm.Effect.define ())
let redraw = lazy (Cm.Effect.define ())
let misspelled = lazy (Cm.Decoration.mark (decoration ()) ~class_:"cm-misspelled")
let word_re = Js.re ~flags:"gu" {|[\p{L}\p{M}]+(?:['’][\p{L}\p{M}]+)*|}
let digit_re = Js.re ~flags:"u" {|[\p{N}_]|}

type word = { from : int; to_ : int; word : Jstr.t }

(* The words of the visible text to check *)
let words_of view kind =
  let doc = doc_of view and words = ref [] in
  let scan text offset from to_ =
    Array.iter (fun m ->
        let w = Option.get (Js.group m 0) and index = Jv.to_int (Jv.get (Regexp.Result.to_jv m) "index") in
        let a = index + offset in
        let b = a + Js.Str.length w in
        if not (b <= from || a >= to_) then begin
          let before = Js.Str.char_at text (index - 1) and after = Js.Str.char_at text (index + Js.Str.length w) in
          (* (not: one letter, capitals, a part of a name with digits or _) *)
          if not (Js.Str.length w < 2 || Jstr.equal w (Js.Str.upper w) || Js.test digit_re (Jstr.append before after)) then
            words := { from = a; to_ = b; word = w } :: !words
        end)
      (Js.match_all word_re text) in
  let prose text offset ranges from to_ =
    let pos = ref 0 in
    List.iter (fun (a, b) ->
        if a > !pos then scan (Js.Str.slice text !pos a) (offset + !pos) from to_;
        pos := max !pos b)
      (ranges @ [ Js.Str.length text, Js.Str.length text ]) in
  let whole_text = if doc_length doc <= whole then Some (Jv.to_jstr (Jv.call doc "toString" [||])) else None in
  let ranges = match whole_text with Some t when kind = "latex" -> Some (skip_ranges t) | _ -> None in
  List.iter (fun (from, to_) ->
      let a = Jv.to_int (Jv.get (line_at doc from) "from") and b = Jv.to_int (Jv.get (line_at doc to_) "to") in
      if kind <> "latex" then scan (slice_string doc a b) a from to_
      else match ranges, whole_text with
        | Some ranges, Some w -> prose w 0 (List.filter (fun (x, y) -> y > a && x < b) ranges) a b
        | _ ->
          let text = slice_string doc a b in
          prose text a (skip_ranges text) a b)
    (visible_ranges view);
  List.filter (fun w -> w.from >= 0) (List.rev !words)

let delay = 150 (* ms after an edit or a scroll *)
let instances = lazy (Jv.new' (Jv.get Jv.global "WeakMap") [||]) (* view → its plugin *)

type plugin = {
  pview : Jv.t;
  mutable decorations : Jv.t;
  mutable timer : int;
  mutable destroyed : bool;
  js : Jv.t; (* the plugin's object *)
}

let custom_spelling t kind =
  let rec schedule p ms =
    G.stop_timer p.timer;
    p.timer <- G.set_timeout ~ms (fun () -> run p)
  and run p =
    let view = p.pview in
    let doc = doc_of view in
    let words = words_of view kind in
    let unknown =
      let seen = Js.Tbl.create 64 in
      List.filter (fun w -> if Js.Tbl.mem seen w.word then false else (Js.Tbl.replace seen w.word (); not (known t w.word))) words
      |> List.map (fun w -> w.word) in
    Fut.await (if unknown <> [] then check t unknown else Fut.return ()) (fun () ->
        if Jv.strict_equal (doc_of view) doc && not p.destroyed then begin
          p.decorations <- set (List.filter_map (fun w ->
              if wrong t w.word then Some (Jv.call (Lazy.force misspelled) "range" [| Jv.of_int w.from; Jv.of_int w.to_ |]) else None)
              words);
          Cm.View.dispatch_effects view [ Cm.Effect.of_ (Lazy.force redraw) Jv.null ]
        end) in
  let cls = Jv.callback ~arity:1 (fun view ->
      let o = Jv.obj [||] in
      let p = { pview = view; decorations = Cm.Decoration.none (decoration ()); timer = 0; destroyed = false; js = o } in
      Jv.set o "_ml" (Jv.repr p);
      ignore (Jv.call (Lazy.force instances) "set" [| view; o |]);
      Jv.set o "update" (Jv.callback ~arity:1 (fun u ->
          if Cm.Update.doc_changed u then p.decorations <- Cm.Decoration.map p.decorations (Cm.Update.changes u);
          if Cm.Update.doc_changed u || Js.truthy (Jv.get u "viewportChanged")
             || List.exists (fun tr -> List.exists (fun e -> Cm.Effect.is e (Lazy.force recheck)) (Cm.Transaction.effects tr))
               (Cm.Update.transactions u) then
            schedule p delay;
          Jv.undefined));
      Jv.set o "destroy" (Jv.callback ~arity:1 (fun _ ->
          if Jv.strict_equal (Jv.call (Lazy.force instances) "get" [| view |]) o then
            ignore (Jv.call (Lazy.force instances) "delete" [| view |]);
          p.destroyed <- true;
          G.stop_timer p.timer;
          Jv.undefined));
      schedule p 0;
      o) in
  let theme = Jv.obj [| ".cm-misspelled", Jv.obj [| "textDecoration", Jv.of_string "underline wavy #e5484d";
                                                     "textDecorationSkipInk", Jv.of_string "none";
                                                     "textUnderlineOffset", Jv.of_string "2px" |] |] in
  Jv.call (Cm.get "ViewPlugin") "fromClass" [| cls; Jv.obj [|
      "decorations", Jv.callback ~arity:1 (fun o -> (Obj.magic (Jv.get o "_ml") : plugin).decorations);
      "provide", Jv.callback ~arity:1 (fun _ -> Jv.call (Cm.get "EditorView") "baseTheme" [| theme |]) |] |]

let misspelled_at view pos =
  let o = Jv.call (Lazy.force instances) "get" [| view |] in
  if Jv.is_none o then None
  else begin
    let p : plugin = Obj.magic (Jv.get o "_ml") in
    let found = ref None in
    ignore (Jv.call p.decorations "between" [| Jv.of_int pos; Jv.of_int pos; Jv.callback ~arity:2 (fun from to_ ->
        let from = Jv.to_int from and to_ = Jv.to_int to_ in
        found := Some { from; to_; word = slice_string (doc_of view) from to_ };
        Jv.undefined) |]);
    !found
  end

let exports =
  let promise f = Fut.to_promise ~ok:Fun.id (Fut.map (fun x -> Ok x) f) in
  let o = Jv.obj [|
      "spellChecking", Jv.callback ~arity:2 (fun kind lang -> spell_checking (Jv.to_string kind) lang);
      "skipRanges", Jv.callback ~arity:1 (fun text ->
          Jv.of_list (fun (a, b) -> Jv.of_list Jv.of_int [ a; b ]) (skip_ranges (Jv.to_jstr text)));
      "languagesOf", Jv.callback ~arity:1 (fun text -> Jv.of_list Jv.of_string (languages_of (Jv.to_jstr text)));
      "languageOf", Jv.callback ~arity:1 (fun text -> Js.nullable Jv.of_string (language_of (Jv.to_jstr text)));
      "Speller", Jv.callback ~arity:1 (fun on_change ->
          let t = speller (fun () -> ignore (Jv.apply on_change [||])) in
          Jv.obj [| "_ml", Jv.repr t;
                    "use", Jv.callback ~arity:1 (fun files -> promise (use t files));
                    "check", Jv.callback ~arity:1 (fun words -> promise (Fut.map (fun () -> Jv.undefined) (check t (Jv.to_list Jv.to_jstr words))));
                    "known", Jv.callback ~arity:1 (fun w -> Jv.of_bool (known t (Jv.to_jstr w)));
                    "wrong", Jv.callback ~arity:1 (fun w -> Jv.of_bool (wrong t (Jv.to_jstr w)));
                    "suggest", Jv.callback ~arity:1 (fun w -> promise (suggest t (Jv.to_jstr w)));
                    "addWord", Jv.callback ~arity:1 (fun w -> add_word t (Jv.to_jstr w); Jv.undefined) |]);
      "customSpelling", Jv.callback ~arity:2 (fun s kind ->
          custom_spelling (Obj.magic (Jv.get s "_ml") : speller) (Jv.to_string kind));
      "misspelledAt", Jv.callback ~arity:2 (fun view pos ->
          match misspelled_at view (Jv.to_int pos) with
          | Some w -> Jv.obj [| "from", Jv.of_int w.from; "to", Jv.of_int w.to_; "word", Jv.of_jstr w.word |]
          | None -> Jv.null);
    |] in
  (* (a StateEffect of the bundle, which the shim gives first) *)
  Js.getter o "recheck" (fun () -> Lazy.force recheck);
  o
