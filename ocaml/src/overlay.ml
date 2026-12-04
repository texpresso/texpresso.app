(* In TFM fonts, and the OpenType fonts of LuaTeX, a character is an
   operation set_char (its code, or its glyph); in the native fonts of
   XeTeX, the words are an operation of glyphs. The glyphs of characters
   come from the cmap of the font.

   The words are found by the tags of the glyphs (tags.ml, xdv.ml): their
   places in the text of the version.

   (A port of ui/overlay.js.) *)


open Overlay_types
open Dvi_patch
open Overlay_space

let v = Jstr.v
let versions_kept = 32 (* the versions of a text kept *)
let max_words = 400 (* characters of the words of an edit *)
let min_agreement = 0.85
(* Characters with a meaning for TeX: not in the words edited *)
let special_codes = List.map Char.code [ '\\'; '{'; '}'; '$'; '%'; '&'; '#'; '^'; '_'; '~'; '\n'; '\r'; '\t' ]
let rec mem_int (x : int) = function [] -> false | y :: rest -> x = y || mem_int x rest
let special ch = mem_int ch special_codes
let has_special s = let n = Js.Str.length s in let rec go i = i < n && (special (Js.Str.code_at s i) || go (i + 1)) in go 0
(* The characters of the words an edit is widened to (the words of the
   engine: punctuation in them); narrow: letters, digits, apostrophes and
   hyphens, tried when the words do not do, as with the delimiters of
   verbatim text (\verb|...|, minted's \mintinline{coq}|...|: the word
   would start at the delimiter, or reach the command) *)
let word_char ?(narrow = false) ch =
  if narrow then ch >= 128 || (ch >= 48 && ch <= 57) || (ch >= 65 && ch <= 90) || (ch >= 97 && ch <= 122)
                 || ch = Char.code '\'' || ch = Char.code '-'
  else ch >= 0 && ch <> 32 && not (special ch)
let checkable code = (code >= 48 && code <= 57) || (code >= 65 && code <= 90) || (code >= 97 && code <= 122)

(* [c.codePointAt(0)] *)
let code_point c = Utf.code_point_at c 0





(* A file: the versions sent, and the edits since the text first (each one
   changes the text before it into its doc) *)
type file = {
  mutable versions : (int * Cm.Text.t) list; (* (version, doc), the oldest first *)
  mutable first : Cm.Text.t;
  mutable log : (Cm.Changes.t * Cm.Text.t) list; (* (changes, doc) *)
}

(* The override shown, the layout drawn of it, and the caret placed in a
   layout of it *)
type shown = { override : Preview.override; mutable layout : Xdv.result option; place_caret : Xdv.result -> bool }

type t = {
  preview : Preview.t;
  viewer : Render.viewer;
  tags : int -> Tags.t option; (* the view of the clock log of a page shown *)
  path : unit -> Jstr.t option; (* the file in the editor *)
  doc : unit -> Cm.Text.t option; (* its text *)
  head : unit -> int; (* the place of the caret *)
  version_of : Brr.Tarray.uint8 -> int option; (* the version of the texts of an output *)
  enabled : unit -> bool; (* whether to show the edits (the settings) *)
  justify : unit -> bool; (* whether a line edited keeps its width *)
  files : file Js.Tbl.t;
  records : record Js.Ints.t; (* page index → *)
  mutable shown : shown option; (* the override shown, as drawn *)
  mutable why : string; (* why the last edit is not shown (state) *)
  last : Xdv.result Js.Ints.t; (* page index → its layout drawn last, of the output *)
}

let create preview viewer ~tags ~path ~doc ~head ~version_of ~enabled ~justify =
  { preview; viewer; tags; path; doc; head; version_of; enabled; justify; files = Js.Tbl.create 16; records = Js.Ints.create 16;
    shown = None; why = ""; last = Js.Ints.create 4 }

let file t path doc =
  match Js.Tbl.find_opt t.files path with
  | Some f -> f
  | None -> let f = { versions = []; first = doc; log = [] } in Js.Tbl.replace t.files path f; f

let edited t path changes before after =
  let f = file t path before in
  if List.is_empty f.log then f.first <- before;
  f.log <- f.log @ [ changes, after ]

let sent t path doc version =
  let f = file t path doc in
  f.versions <- f.versions @ [ version, doc ];
  if List.length f.versions > versions_kept then f.versions <- List.tl f.versions;
  (* the edits before the oldest version kept are no longer needed *)
  let oldest = snd (List.hd f.versions) in
  let rec find k = function
    | [] -> None
    | (_, d) :: rest -> if d == oldest then Some k else find (k + 1) rest in
  match find 0 f.log with
  | Some k ->
    f.first <- oldest;
    f.log <- List.filteri (fun i _ -> i > k) f.log
  | None -> ()

(* The text of path in a version (the last one sent before), or None *)
let doc_at t path version =
  match Js.Tbl.find_opt t.files path with
  | None -> None
  | Some f ->
    match List.find_opt (fun (ver, _) -> ver <= version) (List.rev f.versions) with
    | Some (_, d) -> Some d
    | None -> None

(* The changes of the editor from doc to its text now, or None *)
let changes_since t path doc =
  match Js.Tbl.find_opt t.files path with
  | None -> None
  | Some f ->
    let rec find k = function
      | [] -> -1
      | (_, d) :: rest -> if d == doc then k else find (k + 1) rest in
    let k = if doc == f.first then 0 else find 0 f.log + 1 in
    if k = 0 && not (doc == f.first) then None
    else
      List.fold_left (fun acc (changes, _) ->
          match acc with Some c -> Some (Cm.Changes.compose c changes) | None -> Some changes)
        None (List.filteri (fun i _ -> i >= k) f.log)

(* What the overlay needs of a font: None if not known (a native font not
   loaded yet) *)
let font t (def : Fonts.def option) : font option = Option.bind def (Fonts.text_font t.viewer.fonts)

let text doc : text =
  { doc; ascii = Cm.Text_chunks.utf8_length doc = Cm.Text.length doc; read = Cm.Text_chunks.byte_reader doc }

let byte_offset x index = if x.ascii then index else Cm.Text_chunks.utf8_offset x.doc index

(* The units of a text, read in windows of it (near the edits) *)
let unit_reader doc =
  let len = Cm.Text.length doc and lo = ref 0 and s = ref Jstr.empty in
  fun i ->
    if i < !lo || i >= !lo + Jstr.length !s then begin
      lo := Int.max 0 (i - 512);
      s := Cm.Text.slice_string doc !lo (Int.min len (i + 512))
    end;
    Js.Str.code_at !s (i - !lo)

(* The page index of the output drawn: its glyphs, with their places in the
   file of the editor (byte offsets in the text of its version) *)
let drawn ?source t index (page : Xdv.result) =
  if Option.is_none source then Js.Ints.replace t.last index page;
  let source_bytes, source_doc = match source with
    | Some s -> s
    | None -> t.viewer.bytes, t.viewer.doc in
  match t.tags index, t.path (), t.version_of source_bytes with
  | Some tags, Some path, Some version when not (Tags.empty tags) ->
    let glyphs = ref [] and n = ref 0 in
    Array.iter (fun (g : Xdv.tagged) ->
        let tag = g.tag in
        let i = Tags.entry_of tags tag in
        let off =
          if i >= 0 && (let e = Tags.entry tags i in e.file >= 0 && e.file < Array.length tags.files && Js.Str.equal tags.files.(e.file) path)
             && tag < Tags.entry_end tags i
          then Tags.offset_of ~target:version tags i tag
          else -1 in
        let dfont = g.dfont in
        let ch = match font t dfont with Some f -> f.char g.code | None -> -1 in
        glyphs := { tagged = g; dfont; pos = g.pos; dend = g.dend;
                    x0 = g.tx0; x1 = g.tx1; y0 = g.ty0; y1 = g.ty1; baseline = g.baseline;
                    n = !n; off; ch } :: !glyphs;
        incr n)
      page.ptagged;
    (* (the bytes of the page, see Xdv.page) *)
    let bytes, rbase = if index < Array.length source_doc.pages then source_doc.pages.(index).data, source_doc.pages.(index).base else source_bytes, 0 in
    Js.Ints.replace t.records index
      { bytes; rbase; rdoc = source_doc; glyphs = Array.of_list (List.rev !glyphs); rpath = path; version }
  | _ -> Js.Ints.remove t.records index

(* How much the glyphs of a page are the characters of the text at their
   places (letters and digits): the fraction of them. Not all are (in math,
   the tags are those of the characters around) *)
let agreement glyphs base =
  let checked = ref 0 and same = ref 0 in
  Array.iter (fun g ->
      if g.off >= 0 && checkable g.ch then begin
        incr checked;
        if byte base g.off = g.ch then incr same
      end)
    glyphs;
  if !checked >= 8 then float !same /. float !checked else 0.







type edit = Not_here | Cannot | Override of shown


exception Cannot_edit of string

let rec make ?only t : shown option =
  let now = t.doc () in
  match t.path (), now with
  | Some path, Some now when t.enabled () ->
    t.why <- "";
    let mark = match Preview.mark_index t.preview with Some m -> m | None -> Preview.current t.preview in
    let pages = match only with Some i -> [ i ] | None -> [ mark; mark - 1; mark + 1 ] in
    let rec go = function
      | [] -> t.why <- "the edits are on no page near the caret (of their version)"; None
      | index :: rest ->
        match Js.Ints.find_opt t.records index with
        | Some r when Js.Str.equal r.rpath path ->
          (match doc_at t path r.version with
           | None -> go rest
           | Some base when base == now -> None
           | Some base ->
            match changes_since t path base with
            | Some changes when Cm.Changes.length changes = Cm.Text.length base
                                (* (the version is that of the page) *)
                                && agreement r.glyphs (text base) >= min_agreement ->
              (match edit t index r base changes now with
               | Not_here -> go rest
               | Override o -> Some o
               | Cannot ->
                 (* (the narrow words; the reason of the words otherwise) *)
                 let why = t.why in
                 match edit ~narrow:true t index r base changes now with
                 | Override o -> t.why <- ""; Some o
                 | _ -> t.why <- why; None)
            | _ -> go rest)
        | _ -> go rest in
    go pages
  | _ -> None

(* The page rec (of the text base) with changes (to the text now): the
   override, Cannot if it cannot be shown, Not_here if they are not on it *)
and edit ?narrow t index record base_doc changes now =
  let base = text base_doc in
  let len = Cm.Text.length base_doc in
  let at = unit_reader base_doc in
  let offs = List.filter_map (fun g -> if g.off >= 0 then Some g.off else None) (Array.to_list record.glyphs) in
  if List.is_empty offs then Not_here
  else try
    let lo = List.fold_left Int.min max_int offs and hi = List.fold_left Int.max min_int offs in
    (* The places changed, widened to their words, merged *)
    let places = ref [] in
    Cm.Changes.iter_changed_ranges changes (fun from_a to_a _ _ ->
        let a = ref from_a and b = ref to_a in
        while !a > 0 && word_char ?narrow (at (!a - 1)) do decr a done;
        while !b < len && word_char ?narrow (at !b) do incr b done;
        (* no word there (typed after a space): the word before too *)
        let blank = let rec go i = i >= !b || (at i = 32 && go (i + 1)) in go !a in
        if blank then begin
          while !a > 0 && at (!a - 1) = 32 do decr a done;
          while !a > 0 && word_char ?narrow (at (!a - 1)) do decr a done
        end;
        match !places with
        | last :: _ when !a <= last.b -> last.b <- Int.max last.b !b
        | _ -> places := { a = !a; b = !b; na = 0; nb = 0; glyphs = [||]; chars = [||]; word = false;
                           starts = [||]; nops = 0; glyph = [||]; kept = [||]; ins = 0; delta = 0 } :: !places);
    let places = List.rev !places in
    let s = Xdv.unit_in_bp record.rdoc in
    let cuts = ref [] and edited = ref [] in
    let all = record.glyphs in
    List.iter (fun p ->
        let ba = byte_offset base p.a and bb = byte_offset base p.b in
        if not (bb <= lo || ba > hi) then begin
          (* (another page otherwise) *)
          p.na <- Cm.Changes.map_pos changes p.a (-1);
          p.nb <- Cm.Changes.map_pos changes p.b 1;
          let old = Cm.Text.slice_string base_doc p.a p.b in
          let text = Cm.Text.slice_string now p.na p.nb in
          if Js.Str.length old > max_words || Js.Str.length text > max_words || has_special old || has_special text then raise (Cannot_edit "too long, or a special character (\\ { } $ ...)");
          if at (p.a - 1) = Char.code '\\' then raise (Cannot_edit "after a backslash");
          (* its glyphs: consecutive, on a line, from the first character;
             with the ligatures among and next to them (their tags are not
             those of their characters) *)
          let in_place g = g.off >= ba && g.off < bb in
          let get i = if i >= 0 && i < Array.length all then Some all.(i) else None in
          let ligature = function Some g -> not (in_place g) && (g.ch < 33 || g.ch > 126) | None -> false in
          let abut u w = Float.abs (w.x0 -. u.x1) < 0.5 && Float.abs (w.baseline -. u.baseline) < 0.5 in
          let tagged = List.filter in_place (Array.to_list all) in
          if List.is_empty tagged then raise (Cannot_edit "no glyph of the words edited");
          (* A macro may set the text more than once (#1#1): a copy starts
             again where the offsets go back; each is edited (the caret in
             the first) *)
          let copies =
            List.rev_map List.rev
              (List.fold_left (fun acc x -> match acc with
                   | (y :: _ as c) :: rest when x.off > y.off -> (x :: c) :: rest
                   | _ -> [ x ] :: acc) [] tagged) in
          (* (copies next to each other, #1#1: one word, its text repeated) *)
          let last_of c = List.nth c (List.length c - 1) in
          let groups =
            List.rev_map List.rev
              (List.fold_left (fun acc c -> match acc with
                   | (d :: _ as group) :: rest when abut (last_of d) (List.hd c) -> (c :: group) :: rest
                   | _ -> [ c ] :: acc) [] copies) in
          let lo1 = Array.length (Js.chars old) in
          List.iteri (fun gi group ->
            let p = if gi = 0 then p else { p with glyphs = [||]; chars = [||]; starts = [||]; nops = 0; glyph = [||];
                                                   kept = [||]; ins = 0; delta = 0 } in
            let r = List.length group in
            let repeat x = if r = 1 then x else Jstr.concat (List.init r (fun _ -> x)) in
            let old = repeat old and text = repeat text in
            let tagged = List.concat group in
            (* the copy of a glyph of the group, by its number *)
            let copy_of = Js.Ints.create 16 in
            List.iteri (fun i c -> List.iter (fun x -> Js.Ints.replace copy_of x.n i) c) group;
            let copy x = Option.value (Js.Ints.find_opt copy_of x.n) ~default:0 in
            let first = ref (List.hd tagged).n and last = ref (List.nth tagged (List.length tagged - 1)).n in
            while ligature (get (!first - 1)) && abut all.(!first - 1) all.(!first) do decr first done;
            while ligature (get (!last + 1)) && abut all.(!last) all.(!last + 1) do incr last done;
            let g = Array.sub all !first (!last - !first + 1) in
            let g0 = g.(0) in
            if g0.off <> ba && not (ligature (Some g0)) then raise (Cannot_edit "the first glyph is not at the start of the word");
            if Array.exists (fun x -> (not (in_place x) && not (ligature (Some x))) || Float.abs (x.baseline -. g0.baseline) > 0.5) g then
              raise (Cannot_edit "glyphs of other text among them, or not on one line");
            let word = g0.tagged.word in
            let font = match font t g0.dfont with Some f -> f | None -> raise (Cannot_edit "a font not known") in
            if Array.exists (fun x -> not (Option.equal Fonts.equal_def x.dfont g0.dfont) || x.tagged.word <> word) g then
              raise (Cannot_edit "glyphs in other fonts, or not all native or TFM");
            (* the characters: their codes and advances, spaces as advances *)
            let chars = Array.of_list (List.map (fun c ->
                let cp = code_point c in
                if cp = 32 then { space = true; ccode = 0; cadvance = int_of_float (round font.space); units = 1 }
                else begin
                  let code = font.code cp in
                  if code = 0 then raise (Cannot_edit "a character not in the font");
                  { space = false; ccode = code; cadvance = int_of_float (round (font.advance code)); units = Js.Str.length c }
                end)
                (Array.to_list (Js.chars text))) in
            (* In text, TeX makes one space of a run of them, none at the
               start or the end of a line: the spaces after the first of a
               run take no room, nor those of a run next to a space kept
               outside the place (verbatim keeps them all) *)
            if not (literal_spaces record base g0 p.a) then begin
              let outside ch = ch < 0 || ch = 32 || ch = 10 || ch = 13 || ch = 9 in
              let n = Array.length chars in
              let i = ref 0 in
              while !i < n do
                if chars.(!i).space then begin
                  let j = ref !i in
                  while !j < n && chars.(!j).space do incr j done;
                  let touches = (!i = 0 && outside (at (p.a - 1))) || (!j = n && outside (at p.b)) in
                  for k = (if touches then !i else !i + 1) to !j - 1 do chars.(k).cadvance <- 0 done;
                  i := !j
                end;
                incr i
              done
            end;
            p.glyphs <- g;
            p.chars <- chars;
            p.word <- word;
            (* The characters before and after the change, the same in the
               text before and now: their glyphs stay where TeX set them, with
               the kerns and the glue between them; only those of the change
               are set again. A glyph covers its character and the spaces
               after it (to the next glyph); a ligature is always set again *)
            let olds = Js.chars old and news = Js.chars text in
            let lo = Array.length olds and ln = Array.length news in
            let k = let rec go i = if i < lo && i < ln && Js.Str.equal olds.(i) news.(i) then go (i + 1) else i in go 0 in
            let m = let rec go i = if i < lo - k && i < ln - k && Js.Str.equal olds.(lo - 1 - i) news.(ln - 1 - i)
                      then go (i + 1) else i in go 0 in
            let byte_of = Array.make (lo + 1) ba in
            Array.iteri (fun i c -> byte_of.(i + 1) <- byte_of.(i) + (if base.ascii then 1 else Brr.Tarray.length (Js.encode c))) olds;
            let char_of off = let rec go i = if i > lo then -1 else if byte_of.(i) = off then i else go (i + 1) in go 0 in
            let n = Array.length g in
            let ci = Array.map (fun x -> if in_place x then (match char_of x.off with -1 -> -1 | c -> c + copy x * lo1) else -1) g in
            let end_ i = if i + 1 >= n then lo else if ci.(i + 1) > ci.(i) then ci.(i + 1) else ci.(i) + 1 in
            let np = let rec go i =
                       if i < n && ci.(i) >= 0 && (if i = 0 then ci.(0) = 0 else ci.(i) > ci.(i - 1)) && end_ i <= k
                       then go (i + 1) else i in go 0 in
            let ns = let rec go j = let i = n - 1 - j in
                       if i >= np && ci.(i) >= 0 && ci.(i) >= lo - m && (i = n - 1 || ci.(i + 1) > ci.(i)) then go (j + 1) else j in
              go 0 in
            let kp = if np > 0 then end_ (np - 1) else 0 and ks = if ns > 0 then ci.(n - ns) else lo in
            let mid_end = ln - (lo - ks) in
            let extent = (g.(Array.length g - 1).x1 -. g0.x0) /. s in
            if (np = 0 && ns = 0) || ks < kp || mid_end < kp then begin
              (* the moves between the glyphs replaced (glue, kerns): undone *)
              if not word then begin
                let widths = Array.fold_left (fun w x -> w +. x.tagged.dwidth) 0. g in
                let rest = round (extent -. widths) in
                let ops = ref [] and count = ref 0 and last = ref None and kerns = ref 0 in
                p.starts <- Array.map (fun ch ->
                    (match !last with
                     | Some l when not ch.space ->
                       let k = int_of_float (round (font.kern l ch.ccode)) in
                       if k <> 0 then begin
                         let op = right4 :: s32 k in
                         ops := List.rev_append op !ops; count := !count + List.length op; kerns := !kerns + k
                       end
                     | _ -> ());
                    last := if ch.space then None else Some ch.ccode;
                    let start = !count in
                    let op = if ch.space then right4 :: s32 ch.cadvance else set_char ch.ccode in
                    ops := List.rev_append op !ops;
                    count := !count + List.length op;
                    start)
                    chars;
                if rest <> 0. && not (Float.is_nan rest) then begin
                  let op = right4 :: s32 (- (int_of_float rest)) in
                  ops := List.rev_append op !ops;
                  count := !count + List.length op
                end;
                Array.iter (fun x -> cuts := (x.pos, x.dend, []) :: !cuts) g;
                cuts := (g0.pos, g0.pos, List.rev !ops) :: !cuts;
                p.ins <- g0.pos;
                p.nops <- !count;
                p.delta <- Array.fold_left (fun w ch -> w + ch.cadvance) !kerns chars - int_of_float (round extent)
              end else begin
                (* the operations of the words: all their glyphs replaced *)
                let positions = List.fold_left (fun acc x -> if mem_int x.pos acc then acc else acc @ [ x.pos ]) [] (Array.to_list g) in
                let words = List.map (Xdv.read_glyphs ~base:record.rbase record.bytes) positions in
                if List.exists Option.is_none words then raise (Cannot_edit "a word not shaped");
                let words = List.map Option.get words in
                if List.fold_left (fun n (w : Xdv.glyphs) -> n + Array.length w.ids) 0 words <> Array.length g then raise (Cannot_edit "not as many glyphs as shaped");
                let rest = round (extent -. float (List.fold_left (fun w (op : Xdv.glyphs) -> w + op.width) 0 words)) in
                let dx = ref [] and ids = ref [] and x = ref 0 and count = ref 0 and last = ref None in
                p.glyph <- Array.map (fun ch ->
                    let i = if ch.space then -1 else !count in
                    (match !last with
                     | Some l when not ch.space -> x := !x + int_of_float (round (font.kern l ch.ccode))
                     | _ -> ());
                    last := if ch.space then None else Some ch.ccode;
                    if not ch.space then begin dx := !x :: !dx; ids := ch.ccode :: !ids; incr count end;
                    x := !x + ch.cadvance;
                    i)
                    chars;
                let dx = List.rev !dx in
                let bytes = write_glyphs !x dx (List.map (fun _ -> 0) dx) (List.rev !ids) in
                let bytes = if rest <> 0. && not (Float.is_nan rest) then bytes @ (right4 :: s32 (- (int_of_float rest))) else bytes in
                List.iteri (fun i (w : Xdv.glyphs) -> cuts := (w.gpos, w.gend, if i > 0 then [] else bytes) :: !cuts) words;
                p.delta <- !x - int_of_float (round extent)
              end;
            end else begin
              (* where things are, in DVI units from the first glyph *)
              let ix x = int_of_float (round x) in
              let rel x = ix ((x.x0 -. g0.x0) /. s) in
              let advance x = if word then ix ((x.x1 -. x.x0) /. s) else ix x.tagged.dwidth in
              let extent_i = ix extent in
              let space = ix (line_space record base g0 font s) in
              (* the kerning of a pair of codes; whether glyphs i < j were
                 of one word (no space between them in the text before) *)
              let kern a b = ix (font.kern a b) in
              let joined i j = ci.(i) >= 0 && ci.(j) >= 0
                               && (let rec go c = c >= ci.(j) || (not (Js.Str.equal olds.(c) (v " ")) && go (c + 1)) in go ci.(i)) in
              let first_new = if kp < mid_end && not chars.(kp).space then Some chars.(kp).ccode else None in
              (* the change starts where its first character was, kerned
                 with the glyph before rather than the one it replaces *)
              let x_mid = if np < n && ci.(np) = kp then rel g.(np)
                else if np > 0 then
                  (* and the spaces it covers before the change: TeX set none
                     after it when they ended the text (typed last) *)
                  let spaces = ref 0 in
                  if ci.(np - 1) >= 0 then
                    for c = ci.(np - 1) + 1 to kp - 1 do
                      if chars.(c).space && chars.(c).cadvance > 0 then spaces := !spaces + space
                    done;
                  rel g.(np - 1) + advance g.(np - 1) + !spaces
                else 0 in
              let x_mid = match first_new with
                | Some c when np > 0 ->
                  let prev = g.(np - 1) in
                  x_mid + kern prev.tagged.code c - (if np < n && joined (np - 1) np then kern prev.tagged.code g.(np).tagged.code else 0)
                | _ -> x_mid in
              (* the kerning after the last character of the change *)
              let kern_after last = match last with
                | Some l when ns > 0 -> kern l g.(n - ns).tagged.code
                | _ -> 0 in
              let x_suffix = if ns > 0 then rel g.(n - ns) else extent_i in
              let shift = ln - lo in
              (* the characters a glyph kept covers (but spaces) *)
              let cover j f = let c0 = ci.(j) in
                for c = c0 to end_ j - 1 do
                  let c' = if j >= n - ns then c + shift else c in
                  if c = c0 || not chars.(c').space then f c' done in
              if word then begin
                (* one operation of glyphs, as before, its glyphs kept at their
                   places (and heights), the suffix's moved by the change *)
                let positions = List.fold_left (fun acc x -> if mem_int x.pos acc then acc else acc @ [ x.pos ]) [] (Array.to_list g) in
                let words = List.map (Xdv.read_glyphs ~base:record.rbase record.bytes) positions in
                if List.exists Option.is_none words then raise (Cannot_edit "a word not shaped");
                let words = List.map Option.get words in
                if List.fold_left (fun n (w : Xdv.glyphs) -> n + Array.length w.ids) 0 words <> Array.length g then raise (Cannot_edit "not as many glyphs as shaped");
                let dy_of x = match List.find_opt (fun (w : Xdv.glyphs) -> w.gpos = x.pos) words with
                  | Some w when x.tagged.index < Array.length w.dy -> w.dy.(x.tagged.index)
                  | _ -> 0 in
                let dx = ref [] and dy = ref [] and ids = ref [] and count = ref 0 in
                let glyph = Array.make ln (-1) in
                let add xx yy id = dx := xx :: !dx; dy := yy :: !dy; ids := id :: !ids; incr count in
                for j = 0 to np - 1 do
                  let x = g.(j) in
                  cover j (fun c -> glyph.(c) <- !count);
                  add (rel x) (dy_of x) x.tagged.code
                done;
                let x = ref x_mid and last = ref None in
                for i = kp to mid_end - 1 do
                  let ch = chars.(i) in
                  if ch.space then begin x := !x + (if ch.cadvance > 0 then space else 0); last := None end
                  else begin
                    Option.iter (fun l -> x := !x + kern l ch.ccode) !last;
                    glyph.(i) <- !count; add !x 0 ch.ccode; x := !x + ch.cadvance; last := Some ch.ccode
                  end
                done;
                x := !x + kern_after !last;
                let delta = !x - x_suffix in
                for j = n - ns to n - 1 do
                  let x = g.(j) in
                  cover j (fun c -> glyph.(c) <- !count);
                  add (rel x + delta) (dy_of x) x.tagged.code
                done;
                p.glyph <- glyph;
                p.delta <- delta;
                let bytes = write_glyphs (extent_i + delta) (List.rev !dx) (List.rev !dy) (List.rev !ids) in
                let rest = round (extent -. float (List.fold_left (fun w (op : Xdv.glyphs) -> w + op.width) 0 words)) in
                let bytes = if rest <> 0. && not (Float.is_nan rest) then bytes @ (right4 :: s32 (- (int_of_float rest))) else bytes in
                List.iteri (fun i (w : Xdv.glyphs) -> cuts := (w.gpos, w.gend, if i > 0 then [] else bytes) :: !cuts) words
              end else begin
                (* the prefix and the suffix as they are (their bytes); the
                   glyphs of the change cut, its characters where the first
                   was, then a move undoing those kept among the glyphs cut *)
                let mid = Array.sub g np (n - ns - np) in
                let ins, x_ins =
                  if Array.length mid > 0 then mid.(0).pos, rel mid.(0)
                  else if ns > 0 then g.(n - ns).pos, x_suffix
                  else let l = g.(n - 1) in l.dend, rel l + advance l in
                let kept_moves = x_suffix - x_ins - Array.fold_left (fun w x -> w + advance x) 0 mid in
                let kept = Array.make ln (-1) in
                for j = 0 to np - 1 do cover j (fun c -> kept.(c) <- g.(j).pos) done;
                for j = n - ns to n - 1 do cover j (fun c -> kept.(c) <- g.(j).pos) done;
                let ops = ref [] and count = ref 0 in
                let emit op = ops := List.rev_append op !ops; count := !count + List.length op in
                if x_mid <> x_ins then emit (right4 :: s32 (x_mid - x_ins));
                let starts = Array.make ln 0 and w = ref 0 and last = ref None in
                for i = kp to mid_end - 1 do
                  let ch = chars.(i) in
                  if ch.space then begin
                    starts.(i) <- !count;
                    let a = if ch.cadvance > 0 then space else 0 in
                    emit (right4 :: s32 a); w := !w + a; last := None
                  end else begin
                    (match !last with
                     | Some l -> let k = kern l ch.ccode in if k <> 0 then begin emit (right4 :: s32 k); w := !w + k end
                     | None -> ());
                    starts.(i) <- !count;
                    emit (set_char ch.ccode); w := !w + ch.cadvance; last := Some ch.ccode
                  end
                done;
                let k = kern_after !last in
                if k <> 0 then begin emit (right4 :: s32 k); w := !w + k end;
                (* (after: the suffix where the change ends, past the moves
                   kept among the glyphs cut) *)
                let back = if Array.length mid > 0 then - kept_moves else 0 in
                if back <> 0 then emit (right4 :: s32 back);
                Array.iter (fun x -> cuts := (x.pos, x.dend, []) :: !cuts) mid;
                cuts := (ins, ins, List.rev !ops) :: !cuts;
                p.starts <- starts;
                p.kept <- kept;
                p.ins <- ins;
                p.nops <- !count;
                p.delta <- x_mid + !w - x_suffix
              end
            end;
            edited := p :: !edited)
            groups
        end)
      places;
    let edited = List.rev !edited in
    if t.justify () then justify ~font:(font t) record base s edited cuts;
    if List.is_empty edited then Not_here
    else begin
      (* The page edited *)
      let pages = record.rdoc.pages in
      if index >= Array.length pages then raise (Cannot_edit "no such page");
      let page = pages.(index) in
      let start = page.start and end_ = page.end_ in
      (* (in the order applied; the cuts as JavaScript keeps them: in place) *)
      let cuts = sort_cuts (List.rev !cuts) in
      (* (applied from the end, each on the bytes of those after: in one
         pass from the start, the same) *)
      let of_list l = let a = Brr.Tarray.create Brr.Tarray.Uint8 (List.length l) in List.iteri (Uint8.set a) l; a in
      let edits = List.rev_map (fun (from, to_, add) ->
          if from < start || to_ > end_ then raise (Cannot_edit "the edit is out of the page");
          from - start, to_ - start, of_list add) cuts in
      let page_bytes =
        try Uint8.splice (Brr.Tarray.sub ~start:(start - record.rbase) ~stop:(end_ - record.rbase) record.bytes) edits
        with Invalid_argument _ -> raise (Cannot_edit "the edit of the page failed") in
      (* (the page alone, its bytes from its offset: those before read from theirs) *)
      let doc = { record.rdoc with pages = Array.init (index + 1) (fun i ->
          if i = index then { page with end_ = start + Brr.Tarray.length page_bytes; data = page_bytes; base = start }
          else pages.(i)) } in
      (* The caret at head (in the text now): (pos, index, after), a glyph
         of the page edited and the side of it, or None *)
      let inverse = Cm.Changes.invert changes base_doc in
      let glyph_of p i after =
        if p.chars.(i).space then None
        else if p.word then Some (moved cuts p.glyphs.(0).pos, p.glyph.(i), after)
        else if i < Array.length p.kept && p.kept.(i) >= 0 then Some (moved cuts p.kept.(i), 0, after)
        else Some (moved cuts p.ins - p.nops + p.starts.(i), 0, after) in
      let removed x = List.exists (fun p -> Array.exists (fun y -> y == x) p.glyphs) edited in
      let caret_of head =
        let rec places = function
          | [] -> None
          | p :: rest ->
            if head < p.na || head > p.nb then places rest
            else begin
              (* k: the characters of the words before head *)
              let n = Array.length p.chars in
              let k = ref 0 and u = ref p.na in
              while !u < head && !k < n do u := !u + p.chars.(!k).units; incr k done;
              if !k < n && not p.chars.(!k).space then glyph_of p !k false
              else if !k > 0 && not p.chars.(!k - 1).space then glyph_of p (!k - 1) true
              else places rest
            end in
        match places edited with
        | Some c -> Some c
        | None ->
          (* elsewhere (or between spaces): at the glyph of its place in
             the text of the page, after the one before, before the one
             after *)
          let h = byte_offset base (Cm.Changes.map_pos inverse head 1) in
          let at off = Array.find_opt (fun g -> g.off = off && not (removed g)) record.glyphs in
          List.find_map (fun (g, after) ->
              Option.map (fun g -> (moved cuts g.pos, g.tagged.index, after)) g)
            [ at h, false; at (h - 1), true; at (h + 1), false ] in
      let override = { Preview.index; obytes = page_bytes; odoc = doc; page_bytes;
                       base = Some (Brr.Tarray.sub ~start:(start - record.rbase) ~stop:(end_ - record.rbase) record.bytes); on_drawn = None; rebase = None } in
      (* (whether it is: its glyph found in the layout) *)
      let place_caret (layout : Xdv.result) =
        match caret_of (t.head ()) with
        | None -> false
        | Some (pos, index_, after) ->
          match Array.find_opt (fun (x : Xdv.tagged) -> x.pos = pos && x.index = index_) layout.ptagged with
          | None -> false
          | Some g ->
            let x = if after then g.tx1 else g.tx0 in
            Preview.mark ~kind:"caret" t.preview (Some index) [ { Xdv.x0 = x; x1 = x; y0 = g.ty0; y1 = g.ty1 } ];
            true in
      let shown = { override; layout = None; place_caret } in
      override.on_drawn <- Some (fun layout ->
          (match t.shown with Some s when s.override == override -> s.layout <- Some layout | _ -> ());
          ignore (place_caret layout));
      override.rebase <- Some (fun i layout source ->
          drawn ~source t i layout;
          let next = make ~only:i t in
          t.shown <- next;
          Option.map (fun (s : shown) -> s.override) next);
      Override shown
    end
  with Cannot_edit why -> t.why <- why; Cannot

let update t =
  let shown = make t in
  t.shown <- shown;
  ignore (Preview.set_override t.preview (Option.map (fun s -> s.override) shown))

(* The caret placed in the overlay shown (true); false if none is shown,
   or not drawn yet, or the caret is not in it: the caret of the output
   then (else it was never drawn again while the overlay stayed) *)
let move_caret t =
  match t.shown, Preview.override t.preview with
  | Some shown, Some o when o == shown.override ->
    (match shown.layout with Some l -> shown.place_caret l | None -> false)
  | _ -> false

let state t =
  match t.shown, Preview.override t.preview with
  | Some shown, Some o when o == shown.override ->
    (match shown.layout with
     | None -> Printf.sprintf "shown on page %d, not drawn" (o.index + 1)
     | Some l -> Printf.sprintf "shown on page %d, caret %s" (o.index + 1)
                   (if shown.place_caret l then "placed" else "not found in it"))
  | Some _, _ -> "made, not the preview's"
  | None, Some _ -> "none, the preview has another"
  | None, None -> if t.why = "" then "none" else "none: " ^ t.why

let layout t index =
  match t.shown, Preview.override t.preview with
  | Some shown, Some o when o == shown.override && (index < 0 || index = o.index) ->
    Option.map (fun l -> o.index, l) shown.layout
  | _ -> if index < 0 then None else Option.map (fun l -> index, l) (Js.Ints.find_opt t.last index)
