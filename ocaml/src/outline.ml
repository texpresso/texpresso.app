(* The outline of the document: its parts, chapters, sections... and the
   frames of a beamer presentation, as TeX ran them, from the macro calls
   of the input clock (tags.ml: the calls, (parent, tag)). Each call of a
   sectioning command made in a file of the project is there, in the order
   TeX made them: not those in comments, \iffalse... or files not read; the
   files read with \input or \include where they are read.

   A call made in the body of a macro of the project (\section in the
   definition of \mysection) is shown at the call of that macro: its tag,
   the place of its definition, is before that of the call, while a call
   read in the text (of a file \input) comes after the call of its parent.
   The commands of the distribution have no calls in the project: a
   \section* of \tableofcontents is not there.

     let outline = Outline.create ()
     Outline.entries outline tags text_of  (* → [{ level; kind; file; line; column; title }] *)
                                           (* (line from 1, column in code points from 0) *)
   kind is the name of the sectioning command, or "frame"; level, its depth
   (part 0, chapter 1... frame 7). text_of path: the bytes of a file of the
   project as the engine read them, or None (see tags.ml).

   (A port of ui/outline.js.) *)

let levels = [
  "part", 0; "addpart", 0; "chapter", 1; "addchap", 1; "section", 2; "addsec", 2; "subsection", 3;
  "subsubsection", 4; "paragraph", 5; "subparagraph", 6; "frame", 7; "frametitle", 7;
]

let nl = 10 and cr = 13

type found = { call : int; shown : int; kind : string }

type entry = {
  level : int; kind : string; file : Jstr.t; line : int; column : int; mutable title : Jstr.t;
}

type t = {
  mutable calls : Tags.call array option; (* the calls scanned *)
  mutable log : Tags.entry array option;  (* the log of the clock then *)
  mutable scanned : int;                  (* how many *)
  mutable found : found list;             (* in order: shown, the call at which it is shown *)
  lines : Jv.t;                           (* WeakMap: bytes → the offsets of their lines *)
}

let create () =
  { calls = None; log = None; scanned = 0; found = [];
    lines = Jv.new' (Jv.get Jv.global "WeakMap") [||] }

(* The line of tag in a file of the project *)
type at = { file : Jstr.t; data : Brr.Tarray.uint8; start : int; end_ : int; column : int }

let get = Js.byte

(* The bytes of the line of tag in a file of the project, with the offset
   of the line start and the column of tag (code points), or None *)
let at (tags : Tags.t) tag text_of =
  if tag = 0 then None
  else
    let i = Tags.entry_of tags tag in
    if i < 0 then None
    else
      match Tags.file_of tags tags.log.(i) with
      | None -> None
      | Some file ->
        match text_of file with
        | None -> None
        | Some data ->
          let b = Tags.offset_of tags i tag in
          if b < 0 then None
          else begin
            let n = Brr.Tarray.length data in
            let start = ref (min b n) in
            while !start > 0 && get data (!start - 1) <> nl && get data (!start - 1) <> cr do decr start done;
            let end_ = ref (min b n) in
            while !end_ < n && get data !end_ <> nl && get data !end_ <> cr do incr end_ done;
            (* (column in code points) *)
            let column = ref 0 in
            for k = !start to b - 1 do if get data k land 0xc0 <> 0x80 then incr column done;
            Some { file; data; start = !start; end_ = !end_; column = !column }
          end

let name_letter = Js.re "[A-Za-z@]"
let call_name = Js.re {|^\\([A-Za-z@]+)\s*(?:\{\s*([A-Za-z]+)\s*\})?|}

(* The sectioning command called at tag: its name, or None *)
let name_at tags tag text_of =
  match at tags tag text_of with
  | None -> None
  | Some p ->
    let chars = Js.chars (Js.decode (Brr.Tarray.sub ~start:p.start ~stop:p.end_ p.data)) in
    let n = Array.length chars in
    let is i s = i >= 0 && i < n && Jstr.equal chars.(i) (Jstr.v s) in
    (* (on the name or its backslash) *)
    let c = ref (min p.column (n - 1)) in
    while !c > 0 && Js.test name_letter chars.(!c) && not (is (!c - 1) "\\") do decr c done;
    if not (is !c "\\") && is (!c - 1) "\\" then decr c;
    (* (chars.slice(c, c + 40), c -1 for an empty line: from the end) *)
    let from = if !c < 0 then max 0 (n + !c) else !c in
    let slice = Array.sub chars from (max 0 (min n (!c + 40) - from)) in
    match Js.exec call_name (Jstr.concat (Array.to_list slice)) with
    | None -> None
    | Some m ->
      let name = Jstr.to_string (Option.get (Js.group m 1)) in
      if name = "begin" then
        (if Option.map Jstr.to_string (Js.group m 2) = Some "frame" then Some "frame" else None)
      else if List.mem_assoc name levels && name <> "frame" then Some name
      else None

(* The first position of the clock whose text may have changed since the
   last scan: that of the first entry of the log that differs (read again
   after a backtrack), or inf *)
let changed_from t (log : Tags.entry array) =
  match t.log with
  | None -> Tags.inf
  | Some old when old == log -> Tags.inf
  | Some old ->
    let same (a : Tags.entry) (b : Tags.entry) =
      a.clock = b.clock && a.file = b.file && a.offset = b.offset && a.version = b.version in
    let k = ref 0 in
    while !k < Array.length log && !k < Array.length old && same log.(!k) old.(!k) do incr k done;
    let clock (a : Tags.entry array) = if !k < Array.length a then a.(!k).clock else Tags.inf in
    min (clock log) (clock old)

(* The calls new since the last scan (all of them, after a backtrack) *)
let scan t (tags : Tags.t) text_of =
  let calls = tags.calls in
  (* After a backtrack: the calls before it are the same (a prefix), the
     scan goes on from the first that changed. A position of the clock read
     again names other text: a call there is another one (\par of a line
     inserted before \section has its tag) *)
  let changed = changed_from t tags.log in
  let n = ref (match t.calls with Some _ -> min t.scanned (Array.length calls) | None -> 0) in
  (match t.calls with
   | Some old ->
     let same i = calls.(i).parent = old.(i).parent && calls.(i).tag = old.(i).tag in
     if !n > 1 && not (same (!n - 1)) then begin
       let lo = ref 1 and hi = ref (!n - 1) in
       while !lo < !hi do
         let mid = (!lo + !hi) lsr 1 in
         if same mid then lo := mid + 1 else hi := mid
       done;
       n := !lo
     end
   | None -> ());
  if changed <> Tags.inf then begin
    let i = ref 1 in
    while !i < !n do
      if calls.(!i).tag >= changed then n := !i else incr i
    done
  end;
  if !n < t.scanned then begin
    t.scanned <- !n;
    let n = !n in
    t.found <- List.filter (fun f -> f.call < n) t.found
  end;
  t.calls <- Some calls;
  t.log <- Some tags.log;
  let added = ref [] in
  for i = max 1 t.scanned to Array.length calls - 1 do
    match name_at tags calls.(i).tag text_of with
    | None -> ()
    | Some kind ->
      (* In the body of a macro of the project: shown at its call *)
      let shown = ref i in
      let p = ref calls.(!shown).parent in
      while !p > 0 && !p < !shown && calls.(!shown).tag < calls.(!p).tag
            && Option.is_some (at tags calls.(!p).tag text_of) do
        shown := !p;
        p := calls.(!shown).parent
      done;
      added := { call = i; shown = !shown; kind } :: !added
  done;
  t.found <- t.found @ List.rev !added;
  t.scanned <- Array.length calls

(* The line (from 1) of the byte offset of data *)
let line_of t data offset =
  let cached = Jv.call t.lines "get" [| Brr.Tarray.to_jv data |] in
  let starts : int array =
    if not (Jv.is_undefined cached) then Obj.magic cached
    else begin
      let starts = ref [0] in
      for i = 0 to Brr.Tarray.length data - 1 do if get data i = nl then starts := (i + 1) :: !starts done;
      let a = Array.of_list (List.rev !starts) in
      ignore (Jv.call t.lines "set" [| Brr.Tarray.to_jv data; Jv.repr a |]);
      a
    end in
  let lo = ref 0 and hi = ref (Array.length starts) in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if starts.(mid) <= offset then lo := mid + 1 else hi := mid
  done;
  !lo

let ch = Js.char_at
let is c s = Jstr.equal c (Jstr.v s)
let space = Js.re {|\s|}

(* TeX as plain text, roughly: the arguments of the commands kept, the
   commands, braces and labels left out *)
let plain tex =
  let r ?(flags = "g") source by s = Js.replace (Js.re ~flags source) ~by s in
  tex
  |> r "%[^\n]*" ""
  |> r {|\\(?:label|index|footnote|thanks|protect|nolinebreak|linebreak)\b\s*(?:\[[^\]]*\])?(?:\{[^{}]*\})?|} ""
  |> r {|\\\\|~|\\[ ,;:!]|} " "
  |> r {|\\([&%$#_{}])|} "$1"
  |> r {|\\[A-Za-z@]+\*?\s*|} ""
  |> r "[{}]" ""
  |> r {|\s+|} " "
  |> Jstr.trim

(* The title of the call at the start of text (\section*[short]{Title},
   \begin{frame}<2->[options]{Title}, \mysection{Title}): its first
   argument in braces, as plain text; "" if none *)
let title_of text kind =
  let n = Jstr.length text in
  let i = ref ((match Jstr.find_sub ~sub:(Jstr.v "\\") text with Some k -> k | None -> -1) + 1) in
  while !i < n && Js.test name_letter (ch text !i) do incr i done;
  let skip () = while !i < n && Js.test space (ch text !i) do incr i done in
  let group open_ close =
    let depth = ref 0 and j = ref !i and stop = ref false in
    while not !stop && !j < n do
      let c = ch text !j in
      if is c "\\" then j := !j + 2
      else if is c "%" then begin
        while !j < n && not (is (ch text !j) "\n") do incr j done;
        incr j
      end else begin
        if is c open_ then incr depth
        else if is c close then (decr depth; if !depth = 0 then stop := true);
        if not !stop then incr j
      end
    done;
    let inner = Jstr.slice ~start:(!i + 1) ~stop:!j text in
    i := !j + 1;
    inner in
  skip ();
  if kind = "frame" && is (ch text !i) "{" then ignore (group "{" "}"); (* {frame} *)
  skip ();
  if is (ch text !i) "*" then (incr i; skip ());
  let continue = ref true in
  while !continue do
    if is (ch text !i) "<" then ignore (group "<" ">")
    else if is (ch text !i) "[" then ignore (group "[" "]")
    else continue := false;
    if !continue then skip ()
  done;
  if is (ch text !i) "{" then plain (group "{" "}") else Jstr.empty

let entries t tags text_of =
  scan t tags text_of;
  let calls = Option.get t.calls in
  let out = ref [] and seen = Hashtbl.create 16 in
  List.iter (fun { shown; kind; _ } ->
      (* (a macro making two sections: shown once, the first) *)
      if not (Hashtbl.mem seen shown) then begin
        Hashtbl.add seen shown ();
        match at tags calls.(shown).tag text_of with
        | None -> ()
        | Some p ->
          let text = Js.decode (Brr.Tarray.sub ~start:p.start
                                  ~stop:(min (Brr.Tarray.length p.data) (p.end_ + 2000)) p.data) in
          let chars = Js.chars text in
          let from = Jstr.length (Jstr.concat (Array.to_list (Array.sub chars 0 (min p.column (Array.length chars))))) in
          let title = title_of (Jstr.slice ~start:from text) kind in
          let entry = { level = List.assoc kind levels; kind = (if kind = "frametitle" then "frame" else kind);
                        file = p.file; line = line_of t p.data p.start; column = p.column; title } in
          (* \frametitle names the frame before it, if it had no title *)
          match !out with
          | prev :: _ when kind = "frametitle" && prev.kind = "frame" && Jstr.is_empty prev.title
                           && Jstr.equal prev.file entry.file ->
            prev.title <- title
          | _ -> out := entry :: !out
      end)
    t.found;
  List.rev !out

let exports =
  let constructor = Jv.callback ~arity:1 (fun _ ->
      let t = create () in
      Jv.obj [|
        "_ml", Jv.repr t;
        "entries", Jv.callback ~arity:2 (fun tags text_of ->
            Jv.of_list (fun e ->
                Jv.obj [| "level", Jv.of_int e.level; "kind", Jv.of_string e.kind; "file", Jv.of_jstr e.file;
                          "line", Jv.of_int e.line; "column", Jv.of_int e.column; "title", Jv.of_jstr e.title |])
              (entries t (Tags.of_js tags) (Tags.text_of_js text_of)));
      |]) in
  Jv.obj [|
    "Outline", constructor;
    "LEVELS", Jv.obj (Array.of_list (List.map (fun (k, v) -> k, Jv.of_int v) levels));
    "titleOf", Jv.callback ~arity:2 (fun text kind -> Jv.of_jstr (title_of (Jv.to_jstr text) (Jv.to_string kind)));
  |]
