(* (A port of ui/outline.js.) *)

let levels = [
  "part", 0; "addpart", 0; "chapter", 1; "addchap", 1; "section", 2; "addsec", 2; "subsection", 3;
  "subsubsection", 4; "paragraph", 5; "subparagraph", 6; "frame", 7; "frametitle", 7;
]
let level name = List.find_map (fun (k, l) -> if String.equal k name then Some l else None) levels

let nl = 10 and cr = 13

type found = { call : int; shown : int; kind : string }

type entry = {
  level : int; kind : string; file : Jstr.t; line : int; column : int; mutable title : Jstr.t;
}

type t = {
  mutable seen : (Tags.t * int) option;  (* the tags scanned, their serial then *)
  mutable scanned : int;                  (* how many *)
  mutable found : found list;             (* in order: shown, the call at which it is shown *)
}

let create () =
  { seen = None; scanned = 0; found = [] }

(* The line of tag in a file of the project *)
type at = { file : Jstr.t; data : Source_text.t; start : int; end_ : int; column : int }

let get (d : Source_text.t) i = d.get i

(* The bytes of the line of tag in a file of the project, with the offset
   of the line start and the column of tag (code points), or None. hint:
   the entry of the tag looked up before, set to that of this one (see
   Tags.entry_of) *)
let at ?(hint = ref (-1)) (tags : Tags.t) tag text_of =
  if tag = 0 then None
  else
    let i = Tags.entry_of ~hint:!hint tags tag in
    hint := i;
    if i < 0 then None
    else
      match Tags.file_of tags (Tags.entry tags i) with
      | None -> None
      | Some file ->
        match text_of file with
        | None -> None
        | Some data ->
          let b = Tags.offset_of tags i tag in
          if b < 0 then None
          else begin
            let n = data.Source_text.length in
            let start = ref (Int.min b n) in
            while !start > 0 && get data (!start - 1) <> nl && get data (!start - 1) <> cr do decr start done;
            let end_ = ref (Int.min b n) in
            while !end_ < n && get data !end_ <> nl && get data !end_ <> cr do incr end_ done;
            (* (column in code points) *)
            let column = ref 0 in
            for k = !start to b - 1 do if get data k land 0xc0 <> 0x80 then incr column done;
            Some { file; data; start = !start; end_ = !end_; column = !column }
          end

let name_letter = Js.re "[A-Za-z@]"
let call_name = Js.re {|^\\([A-Za-z@]+)\s*(?:\{\s*([A-Za-z]+)\s*\})?|}

(* The sectioning command called at tag: its name, or None *)
let name_at ?hint tags tag text_of =
  match at ?hint tags tag text_of with
  | None -> None
  | Some p ->
    let chars = Js.chars (Js.decode (p.data.sub p.start p.end_)) in
    let n = Array.length chars in
    let is i s = i >= 0 && i < n && Js.Str.equal chars.(i) (Jstr.v s) in
    (* (on the name or its backslash) *)
    let c = ref (Int.min p.column (n - 1)) in
    while !c > 0 && Js.test name_letter chars.(!c) && not (is (!c - 1) "\\") do decr c done;
    if not (is !c "\\") && is (!c - 1) "\\" then decr c;
    (* (chars.slice(c, c + 40), c -1 for an empty line: from the end) *)
    let from = if !c < 0 then Int.max 0 (n + !c) else !c in
    let slice = Array.sub chars from (Int.max 0 (Int.min n (!c + 40) - from)) in
    match Js.exec call_name (Jstr.concat (Array.to_list slice)) with
    | None -> None
    | Some m ->
      let name = Jstr.to_string (Option.get (Js.group m 1)) in
      if name = "begin" then
        (match Js.group m 2 with Some s when String.equal (Jstr.to_string s) "frame" -> Some "frame" | _ -> None)
      else if Option.is_some (level name) && name <> "frame" then Some name
      else None

(* The calls new since the last scan (all of them, after a backtrack);
   false if stopped (stop (), asked every 4096 calls): the next scan goes
   on from there *)
let scan ?(stop = fun () -> false) t (tags : Tags.t) text_of =
  (* After a backtrack: the calls before it are the same (a prefix), the
     scan goes on from the first that changed. A position of the clock read
     again names other text: a call there is another one (\par of a line
     inserted before \section has its tag), from the entry before the first
     one read again *)
  let n = ref 0 and changed = ref Tags.inf in
  (match t.seen with
   (* (another view of the same log, made after a later run: its changes
      since, Clock_log.record_change) *)
   | Some (seen, serial) when seen.log == tags.log ->
     let entry, call = Tags.changed_since tags serial in
     n := Int.min t.scanned (Int.min call tags.n_calls);
     if entry < max_int then
       changed := (let k = Int.min entry tags.n_log - 1 in if k < 0 then 0 else (Tags.entry tags k).clock)
   | _ -> ());
  (* (the calls in the order of their tags: from the end) *)
  while !n > 1 && (Tags.call tags (!n - 1)).tag >= !changed do decr n done;
  if !n < t.scanned then begin
    t.scanned <- !n;
    let n = !n in
    t.found <- List.filter (fun f -> f.call < n) t.found
  end;
  t.seen <- Some (tags, tags.serial);
  let added = ref [] and hint = ref (-1) in
  let visit i =
    match name_at ~hint tags (Tags.call tags i).tag text_of with
    | None -> ()
    | Some kind ->
      (* In the body of a macro of the project: shown at its call *)
      let shown = ref i in
      let p = ref (Tags.call tags !shown).parent in
      while !p > 0 && !p < !shown && (Tags.call tags !shown).tag < (Tags.call tags !p).tag
            && Option.is_some (at tags (Tags.call tags !p).tag text_of) do
        shown := !p;
        p := (Tags.call tags !shown).parent
      done;
      added := { call = i; shown = !shown; kind } :: !added in
  let i = ref (Int.max 1 t.scanned) and stopped = ref false in
  while !i < tags.n_calls && not !stopped do
    if !i land 4095 = 0 && !i > t.scanned && stop () then stopped := true
    else (visit !i; incr i)
  done;
  t.found <- t.found @ List.rev !added;
  t.scanned <- !i;
  not !stopped



let ch = Js.char_at
let is c s = Js.Str.equal c (Jstr.v s)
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
  let scan = { Latex_scan.code = Js.Str.code_at text; length = n } in
  (* (unclosed: to the end) *)
  let group open_ close =
    let e = Option.value ~default:(n + 1) (Latex_scan.group_end scan !i ~open_ ~close) in
    let inner = Jstr.slice ~start:(!i + 1) ~stop:(e - 1) text in
    i := e;
    inner in
  skip ();
  if kind = "frame" && is (ch text !i) "{" then ignore (group '{' '}'); (* {frame} *)
  skip ();
  if is (ch text !i) "*" then (incr i; skip ());
  let continue = ref true in
  while !continue do
    if is (ch text !i) "<" then ignore (group '<' '>')
    else if is (ch text !i) "[" then ignore (group '[' ']')
    else continue := false;
    if !continue then skip ()
  done;
  if is (ch text !i) "{" then plain (group '{' '}') else Jstr.empty

let entries_of t tags text_of =
  let out = ref [] and seen = Js.Ints.create 16 in
  List.iter (fun { shown; kind; _ } ->
      (* (a macro making two sections: shown once, the first) *)
      if not (Js.Ints.mem seen shown) then begin
        Js.Ints.add seen shown ();
        match at tags (Tags.call tags shown).tag text_of with
        | None -> ()
        | Some p ->
          let text = Js.decode (p.data.sub p.start (Int.min p.data.length (p.end_ + 2000))) in
          let chars = Js.chars text in
          let from = Jstr.length (Jstr.concat (Array.to_list (Array.sub chars 0 (Int.min p.column (Array.length chars))))) in
          let title = title_of (Jstr.slice ~start:from text) kind in
          let entry = { level = (match level kind with Some l -> l | None -> raise Not_found); kind = (if kind = "frametitle" then "frame" else kind);
                        file = p.file; line = p.data.line_of p.start; column = p.column; title } in
          (* \frametitle names the frame before it, if it had no title *)
          match !out with
          | prev :: _ when kind = "frametitle" && prev.kind = "frame" && Jstr.is_empty prev.title
                           && Js.Str.equal prev.file entry.file ->
            prev.title <- title
          | _ -> out := entry :: !out
      end)
    t.found;
  List.rev !out

let entries t tags text_of =
  ignore (scan t tags text_of);
  entries_of t tags text_of

let entries_within t tags text_of ~stop =
  if scan ~stop t tags text_of then Some (entries_of t tags text_of) else None
