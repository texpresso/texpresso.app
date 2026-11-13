(* In TFM fonts, and the OpenType fonts of LuaTeX, a character is an
   operation set_char (its code, or its glyph); in the native fonts of
   XeTeX, the words are an operation of glyphs. The glyphs of characters
   come from the cmap of the font.

   The words are found by the tags of the glyphs (tags.ml, xdv.ml): their
   places in the text of the version.

   (A port of ui/overlay.js.) *)

let v = Jstr.v

let set1 = 128 and right4 = 146 and xdv_glyphs = 253 and xdv_text_glyphs = 254
let versions_kept = 32 (* the versions of a text kept *)
let max_words = 400 (* characters of the words of an edit *)
let min_agreement = 0.85
(* Characters with a meaning for TeX: not in the words edited *)
let special_codes = List.map Char.code [ '\\'; '{'; '}'; '$'; '%'; '&'; '#'; '^'; '_'; '~'; '\n'; '\r'; '\t' ]
let rec mem_int (x : int) = function [] -> false | y :: rest -> x = y || mem_int x rest
let special ch = mem_int ch special_codes
let has_special s = let n = Js.Str.length s in let rec go i = i < n && (special (Js.Str.code_at s i) || go (i + 1)) in go 0
let word_char ch = ch >= 0 && ch <> 32 && not (special ch)
(* The environments whose spaces TeX keeps (when the page does not tell)
   (flag g: for matchAll, which leaves its lastIndex alone) *)
let verbatim_re = Js.re ~flags:"g" {|\\(begin|end)\{(verbatim\*?|Verbatim\*?|BVerbatim|LVerbatim|lstlisting|minted|alltt)\}|}
let lookback = 20000 (* characters of the text searched for them *)
let max_lines = 12 (* lines of the page searched for spaces kept or not *)
let checkable code = (code >= 48 && code <= 57) || (code >= 65 && code <= 90) || (code >= 97 && code <= 122)

(* [c.codePointAt(0)] *)
let code_point c =
  let hi = Js.Str.code_at c 0 in
  if hi >= 0xd800 && hi <= 0xdbff then
    let lo = Js.Str.code_at c 1 in
    if lo >= 0xdc00 && lo <= 0xdfff then (hi - 0xd800) * 0x400 + (lo - 0xdc00) + 0x10000 else hi
  else hi

(* What the overlay needs of a font, in DVI units *)
type font = {
  code : int -> int; (* the code of the glyph of a code point, or 0 *)
  char : int -> int; (* the code point of a code, or -1 *)
  advance : int -> float;
  space : float;
  glue : float * float * float * float; (* interword: space, stretch, shrink, extra space *)
  kern : int -> int -> float; (* of a pair of codes *)
}

(* A glyph of a page drawn, with its place in the text of the file (off: a
   byte offset, or -1), the character of its code (ch) and its rank (n) *)
type glyph = {
  tagged : Xdv.tagged;
  dfont : Fonts.def option;
  pos : int;
  dend : int;
  x0 : float; x1 : float; y0 : float; y1 : float; baseline : float;
  n : int;
  off : int;
  ch : int;
}

type record = { bytes : Brr.Tarray.uint8; rdoc : Xdv.doc; glyphs : glyph array; rpath : Jstr.t; version : int }

(* A text (CodeMirror's Text) as a string and its UTF-8 bytes *)
type text = { string : Jstr.t; tbytes : Brr.Tarray.uint8; ascii : bool }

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
  tags : unit -> Tags.t option;
  path : unit -> Jstr.t option; (* the file in the editor *)
  doc : unit -> Cm.Text.t option; (* its text *)
  head : unit -> int; (* the place of the caret *)
  version_of : Brr.Tarray.uint8 -> int option; (* the version of the texts of an output *)
  enabled : unit -> bool; (* whether to show the edits (the settings) *)
  justify : unit -> bool; (* whether a line edited keeps its width *)
  files : file Js.Tbl.t;
  records : record Js.Ints.t; (* page index → *)
  texts : (Cm.Text.t, text) Weak_map.t; (* Text → text *)
  fonts : font option Fonts.Defs.t;
  mutable shown : shown option; (* the override shown, as drawn *)
  last : Xdv.result Js.Ints.t; (* page index → its layout drawn last, of the output *)
}

let create preview viewer ~tags ~path ~doc ~head ~version_of ~enabled ~justify =
  { preview; viewer; tags; path; doc; head; version_of; enabled; justify; files = Js.Tbl.create 16; records = Js.Ints.create 16;
    texts = Weak_map.create (); fonts = Fonts.Defs.create 16; shown = None; last = Js.Ints.create 4 }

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
let font t (def : Fonts.def option) : font option =
  match def with
  | None -> None
  | Some def ->
    match Fonts.Defs.find_opt t.fonts def with
    | Some (Some f) -> Some f
    | _ ->
      let fonts = t.viewer.fonts in
      let info = match def with
        | Tfm d when not d.opentype ->
          (match Fonts.metrics fonts def with
           | None -> None
           | Some m ->
             let scale = float d.scale in
             let width ch = if ch < 256 then m.width ch scale else 0. in
             let (space, _, _, _) as glue = m.glue scale in
             let glue, space = if space > 0. then glue, space else (0.3 *. scale, 0., 0., 0.), 0.3 *. scale in
             Some { code = (fun ch -> if ch >= 32 && ch < 127 && width ch > 0. then ch else 0); char = Fun.id;
                    advance = width; space; glue; kern = (fun l r -> m.kern l r scale) })
        | _ ->
          match Fonts.cmap fonts (Fonts.def_name def) with
          | None -> None
          | Some cmap ->
            let units = cmap.cmap_units_per_em in
            let extend, size = match def with
              | Tfm d -> 65536., float d.scale
              | Native n -> float n.extend, float n.size in
            let size = size *. extend /. 65536. /. units in
            let advance id = cmap.advance id *. size in
            let space = let s = advance (cmap.glyph 32) in if s <> 0. && not (Float.is_nan s) then s else 0.25 *. size *. units in
            (* (XeTeX's: half the space, a third, a third) *)
            Some { code = cmap.glyph; char = cmap.char; advance; space; glue = space, space /. 2., space /. 3., space /. 3.;
                   kern = (fun l r -> cmap.kern l r *. size) } in
      if Option.is_some info then Fonts.Defs.replace t.fonts def info;
      info

let text t doc : text =
  Weak_map.find_or_add t.texts doc (fun doc ->
      let string = Cm.Text.to_string doc in
      let tbytes = Js.encode string in
      { string; tbytes; ascii = Brr.Tarray.length tbytes = Js.Str.length string })

let byte_offset x index = if x.ascii then index else Brr.Tarray.length (Js.encode (Js.Str.slice x.string 0 index))

(* The page index of the output drawn: its glyphs, with their places in the
   file of the editor (byte offsets in the text of its version) *)
let drawn ?source t index (page : Xdv.result) =
  if source = None then Js.Ints.replace t.last index page;
  let source_bytes, source_doc = match source with
    | Some s -> s
    | None -> t.viewer.bytes, t.viewer.doc in
  match t.tags (), t.path (), t.version_of source_bytes with
  | Some tags, Some path, Some version when not (Tags.empty tags) ->
    let glyphs = ref [] and n = ref 0 in
    Array.iter (fun (g : Xdv.tagged) ->
        let tag = g.tag in
        let i = Tags.entry_of tags tag in
        let off =
          if i >= 0 && (let e = tags.log.(i) in e.file >= 0 && e.file < Array.length tags.files && Js.Str.equal tags.files.(e.file) path)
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
    Js.Ints.replace t.records index
      { bytes = source_bytes; rdoc = source_doc; glyphs = Array.of_list (List.rev !glyphs); rpath = path; version }
  | _ -> Js.Ints.remove t.records index

(* How much the glyphs of a page are the characters of the text at their
   places (letters and digits): the fraction of them. Not all are (in math,
   the tags are those of the characters around) *)
let agreement glyphs bytes =
  let checked = ref 0 and same = ref 0 in
  Array.iter (fun g ->
      if g.off >= 0 && checkable g.ch then begin
        incr checked;
        if Js.byte bytes g.off = g.ch then incr same
      end)
    glyphs;
  if !checked >= 8 then float !same /. float !checked else 0.

(* Cuts (from, to, bytes) in the order to apply them: from the end, a
   removal before an insertion at the same offset (it is not removed) *)
let sort_cuts cuts =
  List.stable_sort (fun (f1, t1, _) (f2, t2, _) -> let d = f2 - f1 in if d <> 0 then d else (t2 - f2) - (t1 - f1)) cuts

(* The offset after the cuts of a byte not cut at old *)
let moved cuts old =
  old + List.fold_left (fun d (from, to_, add) -> if to_ <= old then d + List.length add - (to_ - from) else d) 0 cuts

let set_char code = if code < set1 then [ code ] else if code < 256 then [ set1; code ] else [ set1 + 1; code asr 8; code land 255 ]

let s32 x = [ (x lsr 24) land 255; (x lsr 16) land 255; (x lsr 8) land 255; x land 255 ]

(* An operation of glyphs at pos: its glyphs' ids and places *)
type glyphs_op = { gpos : int; gend : int; gwidth : int; ids : int list; gdx : int array; gdy : int array }

let read_glyphs b pos =
  let r = ref pos in
  let byte i = Js.byte b i in
  let u16 () = let x = (byte !r lsl 8) lor byte (!r + 1) in r := !r + 2; x in
  (* (signed: the ints of js_of_ocaml are of 32 bits) *)
  let i32 () = let x = (byte !r lsl 24) lor (byte (!r + 1) lsl 16) lor (byte (!r + 2) lsl 8) lor byte (!r + 3) in r := !r + 4; x in
  let op = byte !r in
  incr r;
  let ok = if op = xdv_text_glyphs then (r := !r + 2 * u16 (); true) else op = xdv_glyphs in
  if not ok then None
  else begin
    let width = i32 () in
    let n = u16 () in
    let gdx = Array.make n 0 and gdy = Array.make n 0 in
    for i = 0 to n - 1 do gdx.(i) <- i32 (); gdy.(i) <- i32 () done;
    let ids = List.init n (fun _ -> u16 ()) in
    Some { gpos = pos; gend = !r; gwidth = width; ids; gdx; gdy }
  end

let write_glyphs width dx dy ids =
  let n = List.length ids in
  [ xdv_glyphs ] @ s32 width @ [ n asr 8; n land 255 ]
  @ List.concat (List.map2 (fun x y -> s32 x @ s32 y) dx dy)
  @ List.concat_map (fun id -> [ id asr 8; id land 255 ]) ids

let round = Js.round

(* Tables keyed by floats (equal as by compare) *)
module Floats = Hashtbl.Make (struct
    type t = float
    let equal = Float.equal
    let hash x = int_of_float x land max_int
  end)

(* Whether TeX keeps the spaces of the text at the line of glyph g0
   (verbatim, listings) rather than making one of each run, from the
   nearest lines of the page with glyphs of its font two spaces or more
   apart in the text (base, of the page rec): kept, they are as far apart
   as their columns. Else from the environment at offset at. *)
let literal_spaces record base g0 at =
  let lines = Floats.create 16 and keys = ref [] in
  Array.iter (fun g ->
      if g.off >= 0 && Option.equal Fonts.equal_def g.dfont g0.dfont then begin
        let key = round (g.baseline *. 2.) in
        if not (Floats.mem lines key) then begin Floats.replace lines key []; keys := key :: !keys end;
        Floats.replace lines key (Floats.find lines key @ [ g ])
      end)
    record.glyphs;
  let order = List.stable_sort (fun a b -> compare (Float.abs (a -. g0.baseline *. 2.)) (Float.abs (b -. g0.baseline *. 2.)))
      (List.rev !keys) in
  let bytes = base.tbytes in
  let rec lines_from i = function
    | [] -> None
    | _ when i >= max_lines -> None
    | key :: rest ->
      let glyphs = Array.of_list (List.stable_sort (fun u w -> compare u.x0 w.x0) (Floats.find lines key)) in
      let kept = ref 0 and made = ref 0 in
      for i = 0 to Array.length glyphs - 2 do
        let u = glyphs.(i) and w = glyphs.(i + 1) in
        let k = w.off - u.off in
        if k >= 3 then begin
          let spaces = ref true and b = ref (u.off + 1) in
          while !b < w.off && !spaces do spaces := Js.byte bytes !b = 32; incr b done;
          if !spaces then begin
            let width = u.x1 -. u.x0 in
            if Float.abs (w.x0 -. u.x0 -. float k *. width) < 0.15 *. width then incr kept else incr made
          end
        end
      done;
      if !kept > 0 || !made > 0 then Some (!kept > 0 && !made = 0) else lines_from (i + 1) rest in
  match lines_from 0 order with
  | Some kept -> kept
  | None ->
    let text = Js.Str.slice base.string (Int.max 0 (at - lookback)) at in
    Array.fold_left (fun _ m -> match Js.group m 1 with Some b -> Js.Str.equal b (v "begin") | None -> false)
      false (Js.match_all verbatim_re text)

type char_ = { space : bool; ccode : int; mutable cadvance : int; units : int }

(* The width of a space on the line of g0, in DVI units, as TeX set it
   (its glue stretched or shrunk): the mean of the gaps between glyphs of
   its font one space apart in the text (base), else the font's *)
let line_space record base g0 (font : font) s =
  let bytes = base.tbytes in
  let len = Brr.Tarray.length bytes in
  let sum = ref 0. and count = ref 0 in
  let glyphs = record.glyphs in
  for i = 0 to Array.length glyphs - 2 do
    let u = glyphs.(i) and w = glyphs.(i + 1) in
    if u.off >= 0 && u.ch >= 33 && u.ch < 127 && w.off = u.off + 2 && u.off + 1 < len
       && Js.byte bytes u.off = u.ch && Js.byte bytes (u.off + 1) = 32
       && Float.abs (u.baseline -. g0.baseline) < 0.5 && Float.abs (w.baseline -. g0.baseline) < 0.5
       && Option.equal Fonts.equal_def u.dfont g0.dfont && w.x0 > u.x1 then begin
      sum := !sum +. (w.x0 -. u.x1) /. s;
      incr count
    end
  done;
  if !count > 0 then !sum /. float !count else font.space

(* A place changed: its range in the text before (a, b) and now (na, nb),
   its glyphs and the characters replacing them *)
type place = {
  a : int; mutable b : int;
  mutable na : int; mutable nb : int;
  mutable glyphs : glyph array;
  mutable chars : char_ array;
  mutable word : bool;
  mutable starts : int array; (* (not word) where the operations of each character start *)
  mutable nops : int;
  mutable glyph : int array; (* (word) the glyph of each character, or -1 *)
  mutable kept : int array; (* (not word) the glyph kept of each character (its pos), or -1 *)
  mutable ins : int; (* (not word) where the operations of the characters go *)
  mutable delta : int; (* how much wider the place is now, in DVI units *)
}

type edit = Not_here | Cannot | Override of shown

(* The space factor of TeX after the glyphs of a line up to i (LaTeX's
   \nonfrenchspacing: 3000 after . ? !, 2000 after :, 1500 after ;, 1250
   after ,; 999 after a capital, which keeps the next one at 1000; none
   for ) ] ') *)
let space_factor line i =
  let sfcode ch =
    if ch = 46 || ch = 63 || ch = 33 then 3000 else if ch = 58 then 2000 else if ch = 59 then 1500
    else if ch = 44 then 1250 else if ch >= 65 && ch <= 90 then 999
    else if ch = 41 || ch = 93 || ch = 39 then 0 else 1000 in
  let rec last j = if j < 0 then -1 else if sfcode line.(j).ch = 0 then last (j - 1) else j in
  let j = last i in
  if j < 0 then 1000
  else
    let c = sfcode line.(j).ch in
    if c > 1000 then (let k = last (j - 1) in if k >= 0 && sfcode line.(k).ch = 999 then 1000 else c) else c

(* The lines of the places edited kept as wide as they were, as if TeX
   broke the lines at the same places: the spaces between the words of
   the line (glyphs with a space between them in the text, base) set
   again, by moves before the words after them (cuts). A line is
   justified if others of the page end where it ends (not the last of a
   paragraph, nor ragged).

   As TeX sets them: a space is the font's, more after a sentence
   (extra), its stretch and shrink by the space factor; the line, the
   spaces stretched or shrunk by one ratio, at most their shrink (then
   the line overflows). The ratio of the line found from its spaces, as
   \nonfrenchspacing or \frenchspacing sets them, whichever fits; if
   none does (other glue: \hspace, math), the spaces change as much as
   they are wide, and shrink to two thirds at most. *)
let justify t (record : record) base s (edited : place list) cuts =
  let bytes = base.tbytes in
  let len = Brr.Tarray.length bytes in
  let glyphs = record.glyphs in
  let on y g = Float.abs (g.baseline -. y) < 0.5 in
  let ends = Floats.create 64 in
  Array.iter (fun g ->
      let key = round (g.baseline *. 2.) in
      Floats.replace ends key (Float.max g.x1 (Option.value ~default:neg_infinity (Floats.find_opt ends key))))
    glyphs;
  let blank c = c = 32 || c = 10 || c = 13 || c = 9 in
  let rec lines = function
    | [] -> ()
    | p :: _ as ps ->
      let y = p.glyphs.(0).baseline in
      let here, rest = List.partition (fun q -> on y q.glyphs.(0)) ps in
      let d = float (List.fold_left (fun d q -> d + q.delta) 0 here) in
      let line = Array.of_list (List.filter (on y) (Array.to_list glyphs)) in
      let line_end = Array.fold_left (fun e g -> Float.max e g.x1) neg_infinity line in
      let others = Floats.fold (fun key e n ->
          if Float.abs (key /. 2. -. y) >= 0.5 && Float.abs (e -. line_end) < 0.5 then n + 1 else n) ends 0 in
      let place_of g = List.find_opt (fun q -> Array.exists (fun x -> x == g) q.glyphs) here in
      (* the spaces: (glyph after, width, natural, stretch, shrink) for
         \nonfrenchspacing and \frenchspacing *)
      let gaps = ref [] in
      (* the font of a space: of the glyphs around it, that of the line
         (of most of its glyphs) if they differ (a group: \verb, \emph) *)
      let main =
        let counts = Fonts.Defs.create 4 in
        Array.iter (fun g -> Option.iter (fun d ->
            Fonts.Defs.replace counts d (1 + Option.value ~default:0 (Fonts.Defs.find_opt counts d))) g.dfont) line;
        Fonts.Defs.fold (fun d n (best, m) -> if n > m then Some d, n else best, m) counts (None, 0) |> fst in
      let space_font u w =
        let same a b = Option.equal Fonts.equal_def a b in
        if same u.dfont w.dfont || not (same w.dfont main) then u.dfont else w.dfont in
      for i = 0 to Array.length line - 2 do
        let u = line.(i) and w = line.(i + 1) in
        let space = u.off >= 0 && w.off > u.off && w.off <= len
                    && (let rec go b = b > u.off && (blank (Js.byte bytes b) || go (b - 1)) in go (w.off - 1)) in
        let start = not w.tagged.word || w.tagged.index = 0 in
        let free = match place_of w with
          | None -> true
          | Some q -> q.glyphs.(0) == w && not (match place_of u with Some q' -> q' == q | None -> false) in
        let gap = (w.x0 -. u.x1) /. s in
        if space && start && free && gap > 0. then begin
          let f = font t (space_font u w) in
          let sf = float (space_factor line i) in
          let model = Option.map (fun f ->
              let sp, st, sh, ex = f.glue in
              (sp +. (if sf >= 2000. then ex else 0.), st *. sf /. 1000., sh *. 1000. /. sf), (sp, st, sh)) f in
          gaps := (w, gap, model) :: !gaps
        end
      done;
      let gaps = List.rev !gaps in
      if d <> 0. && others >= 2 && gaps <> [] then begin
        let total = List.fold_left (fun a (_, g, _) -> a +. g) 0. gaps in
        (* a model of the spaces: their widths now, set again *)
        let set pick target =
          let n = List.fold_left (fun a (_, _, m) -> a +. let nat, _, _ = pick m in nat) 0. gaps
          and st = List.fold_left (fun a (_, _, m) -> a +. let _, st, _ = pick m in st) 0. gaps
          and sh = List.fold_left (fun a (_, _, m) -> a +. let _, _, sh = pick m in sh) 0. gaps in
          List.map (fun (_, _, m) ->
              let nat, st', sh' = pick m in
              if target >= n then (if st > 0. then nat +. (target -. n) *. st' /. st else nat)
              else nat -. Float.min 1. (if sh > 0. then (n -. target) /. sh else 0.) *. sh') gaps in
        let models = if List.for_all (fun (_, _, m) -> Option.is_some m) gaps
          then [ (fun m -> fst (Option.get m)); (fun m -> snd (Option.get m)) ] else [] in
        let fits = List.filter_map (fun pick ->
            let now = set pick total in
            let err = List.fold_left2 (fun e (_, g, _) x -> Float.max e (Float.abs (g -. x))) 0. gaps now in
            (* (half a point, a hundredth of the line) *)
            if err *. s < 0.5 then Some (err, pick) else None) models in
        let widths = match List.sort (fun (a, _) (b, _) -> compare a b) fits with
          | (_, pick) :: _ ->
            (* the old widths, plus the change of the model's *)
            let now = set pick total and next = set pick (total -. d) in
            List.map2 (fun (_, g, _) (a, b) -> g +. b -. a) gaps (List.combine now next)
          | [] ->
            let room (_, gap, m) =
              if d < 0. then gap
              else match m with Some (_, (sp, _, _)) -> Float.max 0. (gap -. sp *. 2. /. 3.) | None -> 0. in
            let rooms = List.fold_left (fun a x -> a +. room x) 0. gaps in
            let take = if d < 0. || rooms <= 0. then (if d < 0. then d else 0.) else Float.min d rooms in
            List.map (fun ((_, g, _) as x) -> if rooms > 0. then g -. take *. room x /. rooms else g) gaps in
        let sum = ref 0. and emitted = ref 0 in
        List.iter2 (fun (w, g, _) g' ->
            sum := !sum +. g' -. g;
            let k = int_of_float (round !sum) - !emitted in
            if k <> 0 then begin
              cuts := (w.pos, w.pos, right4 :: s32 k) :: !cuts;
              emitted := !emitted + k
            end)
          gaps widths
      end;
      lines rest in
  lines edited

exception Cannot_edit

let rec make ?only t : shown option =
  let now = t.doc () in
  match t.path (), now with
  | Some path, Some now when t.enabled () ->
    let mark = match t.preview.mark_index with Some m -> m | None -> t.preview.current in
    let pages = match only with Some i -> [ i ] | None -> [ mark; mark - 1; mark + 1 ] in
    let rec go = function
      | [] -> None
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
                                && agreement r.glyphs (text t base).tbytes >= min_agreement ->
              (match edit t index r base changes now with
               | Not_here -> go rest
               | Cannot -> None
               | Override o -> Some o)
            | _ -> go rest)
        | _ -> go rest in
    go pages
  | _ -> None

(* The page rec (of the text base) with changes (to the text now): the
   override, Cannot if it cannot be shown, Not_here if they are not on it *)
and edit t index record base_doc changes now =
  let base = text t base_doc in
  let str = base.string in
  let len = Js.Str.length str in
  let at i = Js.Str.code_at str i in
  let offs = List.filter_map (fun g -> if g.off >= 0 then Some g.off else None) (Array.to_list record.glyphs) in
  if List.is_empty offs then Not_here
  else try
    let lo = List.fold_left Int.min max_int offs and hi = List.fold_left Int.max min_int offs in
    (* The places changed, widened to their words, merged *)
    let places = ref [] in
    Cm.Changes.iter_changed_ranges changes (fun from_a to_a _ _ ->
        let a = ref from_a and b = ref to_a in
        while !a > 0 && word_char (at (!a - 1)) do decr a done;
        while !b < len && word_char (at !b) do incr b done;
        (* no word there (typed after a space): the word before too *)
        let blank = let rec go i = i >= !b || (at i = 32 && go (i + 1)) in go !a in
        if blank then begin
          while !a > 0 && at (!a - 1) = 32 do decr a done;
          while !a > 0 && word_char (at (!a - 1)) do decr a done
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
          let old = Js.Str.slice str p.a p.b in
          let text = Cm.Text.slice_string now p.na p.nb in
          if Js.Str.length old > max_words || Js.Str.length text > max_words || has_special old || has_special text then raise Cannot_edit;
          if at (p.a - 1) = Char.code '\\' then raise Cannot_edit;
          (* its glyphs: consecutive, on a line, from the first character;
             with the ligatures among and next to them (their tags are not
             those of their characters) *)
          let in_place g = g.off >= ba && g.off < bb in
          let get i = if i >= 0 && i < Array.length all then Some all.(i) else None in
          let ligature = function Some g -> not (in_place g) && (g.ch < 33 || g.ch > 126) | None -> false in
          let abut u w = Float.abs (w.x0 -. u.x1) < 0.5 && Float.abs (w.baseline -. u.baseline) < 0.5 in
          let tagged = List.filter in_place (Array.to_list all) in
          if List.is_empty tagged then raise Cannot_edit;
          let first = ref (List.hd tagged).n and last = ref (List.nth tagged (List.length tagged - 1)).n in
          while ligature (get (!first - 1)) && abut all.(!first - 1) all.(!first) do decr first done;
          while ligature (get (!last + 1)) && abut all.(!last) all.(!last + 1) do incr last done;
          let g = Array.sub all !first (!last - !first + 1) in
          let g0 = g.(0) in
          if g0.off <> ba && not (ligature (Some g0)) then raise Cannot_edit;
          if Array.exists (fun x -> (not (in_place x) && not (ligature (Some x))) || Float.abs (x.baseline -. g0.baseline) > 0.5) g then
            raise Cannot_edit;
          let word = g0.tagged.word in
          let font = match font t g0.dfont with Some f -> f | None -> raise Cannot_edit in
          if Array.exists (fun x -> not (Option.equal Fonts.equal_def x.dfont g0.dfont) || x.tagged.word <> word) g then
            raise Cannot_edit;
          (* the characters: their codes and advances, spaces as advances *)
          let chars = Array.of_list (List.map (fun c ->
              let cp = code_point c in
              if cp = 32 then { space = true; ccode = 0; cadvance = int_of_float (round font.space); units = 1 }
              else begin
                let code = font.code cp in
                if code = 0 then raise Cannot_edit;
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
          let ci = Array.map (fun x -> if in_place x then char_of x.off else -1) g in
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
              let words = List.map (read_glyphs record.bytes) positions in
              if List.exists Option.is_none words then raise Cannot_edit;
              let words = List.map Option.get words in
              if List.fold_left (fun n w -> n + List.length w.ids) 0 words <> Array.length g then raise Cannot_edit;
              let rest = round (extent -. float (List.fold_left (fun w op -> w + op.gwidth) 0 words)) in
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
              List.iteri (fun i w -> cuts := (w.gpos, w.gend, if i > 0 then [] else bytes) :: !cuts) words;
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
              else if np > 0 then rel g.(np - 1) + advance g.(np - 1) else 0 in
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
              let words = List.map (read_glyphs record.bytes) positions in
              if List.exists Option.is_none words then raise Cannot_edit;
              let words = List.map Option.get words in
              if List.fold_left (fun n w -> n + List.length w.ids) 0 words <> Array.length g then raise Cannot_edit;
              let dy_of x = match List.find_opt (fun w -> w.gpos = x.pos) words with
                | Some w when x.tagged.index < Array.length w.gdy -> w.gdy.(x.tagged.index)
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
              let rest = round (extent -. float (List.fold_left (fun w op -> w + op.gwidth) 0 words)) in
              let bytes = if rest <> 0. && not (Float.is_nan rest) then bytes @ (right4 :: s32 (- (int_of_float rest))) else bytes in
              List.iteri (fun i w -> cuts := (w.gpos, w.gend, if i > 0 then [] else bytes) :: !cuts) words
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
          edited := p :: !edited
        end)
      places;
    let edited = List.rev !edited in
    if t.justify () then justify t record base s edited cuts;
    if List.is_empty edited then Not_here
    else begin
      (* The page edited *)
      let pages = record.rdoc.pages in
      if index >= Array.length pages then raise Cannot_edit;
      let page = pages.(index) in
      let start = page.start and end_ = page.end_ in
      (* (in the order applied; the cuts as JavaScript keeps them: in place) *)
      let cuts = sort_cuts (List.rev !cuts) in
      let out = ref (Array.init (end_ - start) (fun i -> Js.byte record.bytes (start + i))) in
      List.iter (fun (from, to_, add) ->
          if from < start || to_ > end_ then raise Cannot_edit;
          let o = !out and at = from - start in
          out := Array.concat [ Array.sub o 0 at; Array.of_list add; Array.sub o (to_ - start) (Array.length o - (to_ - start)) ])
        cuts;
      let page_bytes = Brr.Tarray.create Brr.Tarray.Uint8 (Array.length !out) in
      Array.iteri (fun i x -> Uint8.set page_bytes i x) !out;
      let bytes = Brr.Tarray.create Brr.Tarray.Uint8 (start + Array.length !out) in
      Brr.Tarray.set_tarray bytes ~dst:0 (Brr.Tarray.sub ~stop:start record.bytes);
      Brr.Tarray.set_tarray bytes ~dst:start page_bytes;
      let doc = { record.rdoc with pages = Array.init (index + 1) (fun i ->
          if i = index then { page with end_ = start + Array.length !out } else pages.(i)) } in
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
      let override = { Preview.index; obytes = bytes; odoc = doc; page_bytes;
                       base = Some (Brr.Tarray.sub ~start ~stop:end_ record.bytes); on_drawn = None; rebase = None } in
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
  with Cannot_edit -> Cannot

let update t =
  let shown = make t in
  t.shown <- shown;
  ignore (Preview.set_override t.preview (Option.map (fun s -> s.override) shown))

(* The caret placed in the overlay shown (true); false if none is shown,
   or not drawn yet, or the caret is not in it: the caret of the output
   then (else it was never drawn again while the overlay stayed) *)
let move_caret t =
  match t.shown, t.preview.override with
  | Some shown, Some o when o == shown.override ->
    (match shown.layout with Some l -> shown.place_caret l | None -> false)
  | _ -> false

let state t =
  match t.shown, t.preview.override with
  | Some shown, Some o when o == shown.override ->
    (match shown.layout with
     | None -> Printf.sprintf "shown on page %d, not drawn" (o.index + 1)
     | Some l -> Printf.sprintf "shown on page %d, caret %s" (o.index + 1)
                   (if shown.place_caret l then "placed" else "not found in it"))
  | Some _, _ -> "made, not the preview's"
  | None, Some _ -> "none, the preview has another"
  | None, None -> "none"

let layout t index =
  match t.shown, t.preview.override with
  | Some shown, Some o when o == shown.override && (index < 0 || index = o.index) ->
    Option.map (fun l -> o.index, l) shown.layout
  | _ -> if index < 0 then None else Option.map (fun l -> index, l) (Js.Ints.find_opt t.last index)
