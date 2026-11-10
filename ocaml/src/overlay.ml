(* The overlay of the edits: the text typed shown in the preview at once,
   before the engine has typeset it.

   Each page of the output is made of a version of the texts: those sent to
   the engine are numbered (textVersion, index.html), and the engine says
   which it has with its output (rmain.c: post_output). The page of the
   caret is drawn with the edits made in the editor since its version (the
   change log of the editor, composed): its DVI edited, word by word. Each
   version of the page that the output gets (the engine lags behind the
   typing, and holds edits in bursts) is edited again with the changes
   since its own version, until it has the text of the editor.

   A changed place is widened to the words around it; their glyphs are
   replaced by the characters of the words in the editor (without ligatures
   or kerns, for the moment the engine takes), and a move keeps the rest of
   the line after them where the new words end. In TFM fonts, and the
   OpenType fonts of LuaTeX, a character is an operation set_char (its
   code, or its glyph); in the native fonts of XeTeX, the words are an
   operation of glyphs. The glyphs of characters come from the cmap of the
   font.

   The words are found by the tags of the glyphs (tags.ml, xdv.ml): their
   places in the text of the version. Words with a command, a group, math
   or a comment, on two lines, or whose characters the font does not have
   are not shown before the engine: nor are the other edits of the page,
   then.

     let t = Overlay.create preview viewer ~tags ~path ~doc ~head ~version_of ~enabled
     edited t path changes before after   (* an edit of the editor *)
     sent t path doc version              (* a version of a file sent to the engine *)
     drawn t index page                   (* a page of the output drawn (its layout) *)
     update t                             (* after an edit, or a page drawn *)
     move_caret t                         (* the caret, if the overlay is shown *)

   The preview, the viewer (its documents, fonts, layouts), the tags, the
   texts and changes of CodeMirror and the overrides given to the preview
   are values of JavaScript, used as ui/overlay.js does.

   (A port of ui/overlay.js.) *)

let v = Jstr.v

let set1 = 128 and right4 = 146 and xdv_glyphs = 253 and xdv_text_glyphs = 254
let versions_kept = 32 (* the versions of a text kept *)
let max_words = 400 (* characters of the words of an edit *)
let min_agreement = 0.85
(* Characters with a meaning for TeX: not in the words edited *)
let special_codes = List.map Char.code [ '\\'; '{'; '}'; '$'; '%'; '&'; '#'; '^'; '_'; '~'; '\n'; '\r'; '\t' ]
let special ch = List.mem ch special_codes
let has_special s = let n = Js.Str.length s in let rec go i = i < n && (special (Js.Str.code_at s i) || go (i + 1)) in go 0
let word_char ch = ch >= 0 && ch <> 32 && not (special ch)
(* The environments whose spaces TeX keeps (when the page does not tell)
   (flag g: for matchAll, which leaves its lastIndex alone) *)
let verbatim_re = Js.re ~flags:"g" {|\\(begin|end)\{(verbatim\*?|Verbatim\*?|BVerbatim|LVerbatim|lstlisting|minted|alltt)\}|}
let lookback = 20000 (* characters of the text searched for them *)
let max_lines = 12 (* lines of the page searched for spaces kept or not *)
let checkable code = (code >= 48 && code <= 57) || (code >= 65 && code <= 90) || (code >= 97 && code <= 122)

let num x = Jv.to_float x
let int x = Jv.to_int x
let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k

(* What the overlay needs of a font, in DVI units *)
type font = {
  code : int -> int; (* the code of the glyph of a code point, or 0 *)
  char : int -> int; (* the code point of a code, or -1 *)
  advance : int -> float;
  space : float;
}

(* A glyph of a page drawn, with its place in the text of the file (off: a
   byte offset, or -1), the character of its code (ch) and its rank (n) *)
type glyph = {
  g : Jv.t; (* as drawn (tagged of the layout) *)
  dvi : Jv.t;
  dfont : Jv.t;
  pos : int;
  dend : int;
  x0 : float; x1 : float; y0 : float; y1 : float; baseline : float;
  n : int;
  off : int;
  ch : int;
}

type record = { bytes : Brr.Tarray.uint8; rdoc : Jv.t; glyphs : glyph array; rpath : Jstr.t; version : Jv.t }

(* A text (CodeMirror's Text) as a string and its UTF-8 bytes *)
type text = { string : Jstr.t; tbytes : Brr.Tarray.uint8; ascii : bool }

(* A file: the versions sent, and the edits since the text first (each one
   changes the text before it into its doc) *)
type file = {
  mutable versions : (Jv.t * Jv.t) list; (* (version, doc), the oldest first *)
  mutable first : Jv.t;
  mutable log : (Jv.t * Jv.t) list; (* (changes, doc) *)
}

type shown = { override : Jv.t; mutable layout : Jv.t option }

type t = {
  preview : Jv.t;
  viewer : Jv.t;
  tags : unit -> Jv.t; (* the tags (tags.ml), or null *)
  path : unit -> Jv.t; (* the file in the editor *)
  doc : unit -> Jv.t; (* its text (a CodeMirror Text), or null *)
  head : unit -> int; (* the place of the caret *)
  version_of : Jv.t -> Jv.t; (* the version of the texts of an output, or undefined *)
  enabled : unit -> bool; (* whether to show the edits (the settings) *)
  files : file Js.Tbl.t;
  records : (int, record) Hashtbl.t; (* page index → *)
  texts : Jv.t; (* WeakMap: Text → text *)
  fonts : Jv.t; (* Map: font definition → font *)
  mutable shown : shown option; (* the override shown, as drawn *)
}

let create preview viewer ~tags ~path ~doc ~head ~version_of ~enabled =
  { preview; viewer; tags; path; doc; head; version_of; enabled; files = Js.Tbl.create 16; records = Hashtbl.create 16;
    texts = Jv.new' (Jv.get Jv.global "WeakMap") [||]; fonts = Jv.new' (Jv.get Jv.global "Map") [||]; shown = None }

let file t path doc =
  match Js.Tbl.find_opt t.files path with
  | Some f -> f
  | None -> let f = { versions = []; first = doc; log = [] } in Js.Tbl.replace t.files path f; f

let edited t path changes before after =
  let f = file t path before in
  if f.log = [] then f.first <- before;
  f.log <- f.log @ [ changes, after ]

let sent t path doc version =
  let f = file t path doc in
  f.versions <- f.versions @ [ version, doc ];
  if List.length f.versions > versions_kept then f.versions <- List.tl f.versions;
  (* the edits before the oldest version kept are no longer needed *)
  let oldest = snd (List.hd f.versions) in
  let rec find k = function
    | [] -> None
    | (_, d) :: rest -> if Jv.strict_equal d oldest then Some k else find (k + 1) rest in
  match find 0 f.log with
  | Some k ->
    f.first <- oldest;
    f.log <- List.filteri (fun i _ -> i > k) f.log
  | None -> ()

(* The text of path in a version (the last one sent before), or null *)
let doc_at t path version =
  match Js.Tbl.find_opt t.files path with
  | None -> Jv.null
  | Some f ->
    match List.find_opt (fun (ver, _) -> num ver <= num version) (List.rev f.versions) with
    | Some (_, d) when not (Jv.is_none d) -> d
    | _ -> Jv.null

(* The changes of the editor from doc to its text now, or None *)
let changes_since t path doc =
  match Js.Tbl.find_opt t.files path with
  | None -> None
  | Some f ->
    let rec find k = function
      | [] -> -1
      | (_, d) :: rest -> if Jv.strict_equal d doc then k else find (k + 1) rest in
    let k = if Jv.strict_equal doc f.first then 0 else find 0 f.log + 1 in
    if k = 0 && not (Jv.strict_equal doc f.first) then None
    else
      List.fold_left (fun acc (changes, _) ->
          match acc with Some c -> Some (Jv.call c "compose" [| changes |]) | None -> Some changes)
        None (List.filteri (fun i _ -> i >= k) f.log)

(* What the overlay needs of a font: None if not known (a native font not
   loaded yet) *)
let font t def : font option =
  if not (Js.truthy def) then None
  else begin
    let cached = Jv.call t.fonts "get" [| def |] in
    if not (Jv.is_undefined cached) then Some (Obj.magic cached : font)
    else begin
      let fonts = Jv.get t.viewer "fonts" in
      let info =
        if Jv.strict_equal (Jv.get def "kind") (Jv.of_string "tfm") && not (Js.truthy (Jv.get def "opentype")) then begin
          let m = Jv.call fonts "metrics" [| def |] in
          if not (Js.truthy m) then None
          else begin
            let scale = Jv.get def "scale" in
            let width ch = if ch < 256 then num (Jv.call m "width" [| Jv.of_int ch; scale |]) else 0. in
            let space =
              let s = if Jv.is_none (Jv.get m "space") then Jv.undefined else Jv.call m "space" [| scale |] in
              if Js.truthy s then num s else 0.3 *. num scale in
            Some { code = (fun ch -> if ch >= 32 && ch < 127 && width ch > 0. then ch else 0); char = Fun.id;
                   advance = width; space }
          end
        end else begin
          let cmap = Jv.call fonts "cmap" [| Jv.get def "name" |] in
          if not (Js.truthy cmap) then None
          else begin
            let units = num (Jv.get cmap "unitsPerEm") in
            let extend = let e = Jv.get def "extend" in if Jv.is_none e then 65536. else num e in
            let size = num (Jv.get def (if Js.truthy (Jv.get def "opentype") then "scale" else "size")) *. extend /. 65536. /. units in
            let glyph ch = int (Jv.call cmap "glyph" [| Jv.of_int ch |]) in
            let advance id = num (Jv.call cmap "advance" [| Jv.of_int id |]) *. size in
            let space = let s = advance (glyph 32) in if s <> 0. && not (Float.is_nan s) then s else 0.25 *. size *. units in
            Some { code = glyph; char = (fun ch -> int (Jv.call cmap "char" [| Jv.of_int ch |])); advance; space }
          end
        end in
      Option.iter (fun info -> ignore (Jv.call t.fonts "set" [| def; Jv.repr info |])) info;
      info
    end
  end

let text t doc : text =
  let cached = Jv.call t.texts "get" [| doc |] in
  if not (Jv.is_undefined cached) then Obj.magic cached
  else begin
    let string = Jv.to_jstr (Jv.call doc "toString" [||]) in
    let tbytes = Js.encode string in
    let x = { string; tbytes; ascii = Brr.Tarray.length tbytes = Js.Str.length string } in
    ignore (Jv.call t.texts "set" [| doc; Jv.repr x |]);
    x
  end

let byte_offset x index = if x.ascii then index else Brr.Tarray.length (Js.encode (Js.Str.slice x.string 0 index))

(* The page index of the output drawn: its glyphs, with their places in the
   file of the editor (byte offsets in the text of its version) *)
let drawn ?source t index page =
  let source_bytes, source_doc = match source with
    | Some s -> Jv.get s "bytes", Jv.get s "doc"
    | None -> Jv.get t.viewer "bytes", Jv.get t.viewer "doc" in
  let tags = t.tags () and path = t.path () in
  let version = t.version_of source_bytes in
  if not (Js.truthy tags) || Js.truthy (Jv.get tags "empty") || not (Js.truthy path) || Jv.is_undefined version then
    Hashtbl.remove t.records index
  else begin
    let path = Jv.to_jstr path in
    let tagged = let x = opt page "tagged" in if Jv.is_none x then [] else Jv.to_list Fun.id x in
    let glyphs = ref [] and n = ref 0 in
    List.iter (fun g ->
        let dvi = Jv.get g "dvi" in
        if Js.truthy dvi then begin
          let tag = Jv.get g "tag" in
          let i = int (Jv.call tags "entryOf" [| tag |]) in
          let e = if i >= 0 then Jv.Jarray.get (Jv.get tags "log") i else Jv.null in
          let off =
            if Js.truthy e
               && Jv.strict_equal (Jv.Jarray.get (Jv.get tags "files") (int (Jv.get e "file"))) (Jv.of_jstr path)
               && num tag < num (Jv.call tags "entryEnd" [| Jv.of_int i |])
            then int (Jv.call tags "offsetOf" [| Jv.of_int i; tag; version |])
            else -1 in
          let dfont = Jv.get dvi "font" in
          let ch = match font t dfont with Some f -> f.char (int (Jv.get dvi "code")) | None -> -1 in
          let f k = num (Jv.get g k) in
          glyphs := { g; dvi; dfont; pos = int (Jv.get dvi "pos"); dend = int (Jv.get dvi "end");
                      x0 = f "x0"; x1 = f "x1"; y0 = f "y0"; y1 = f "y1"; baseline = f "baseline";
                      n = !n; off; ch } :: !glyphs;
          incr n
        end)
      tagged;
    Hashtbl.replace t.records index
      { bytes = Brr.Tarray.of_jv source_bytes; rdoc = source_doc; glyphs = Array.of_list (List.rev !glyphs); rpath = path; version }
  end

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

(* An operation of glyphs at pos *)
type glyphs_op = { gpos : int; gend : int; gwidth : int; ids : int list }

let read_glyphs b pos =
  let r = ref pos in
  let byte i = Js.byte b i in
  let u16 () = let x = (byte !r lsl 8) lor byte (!r + 1) in r := !r + 2; x in
  let i32 () = let x = (byte !r lsl 24) lor (byte (!r + 1) lsl 16) lor (byte (!r + 2) lsl 8) lor byte (!r + 3) in r := !r + 4; x in
  let op = byte !r in
  incr r;
  let ok = if op = xdv_text_glyphs then (r := !r + 2 * u16 (); true) else op = xdv_glyphs in
  if not ok then None
  else begin
    let width = i32 () in
    let n = u16 () in
    for _ = 1 to n do ignore (i32 ()); ignore (i32 ()) done;
    let ids = List.init n (fun _ -> u16 ()) in
    Some { gpos = pos; gend = !r; gwidth = width; ids }
  end

let write_glyphs width dx dy ids =
  let n = List.length ids in
  [ xdv_glyphs ] @ s32 width @ [ n asr 8; n land 255 ]
  @ List.concat (List.map2 (fun x y -> s32 x @ s32 y) dx dy)
  @ List.concat_map (fun id -> [ id asr 8; id land 255 ]) ids

let round = Js.round

(* Whether TeX keeps the spaces of the text at the line of glyph g0
   (verbatim, listings) rather than making one of each run, from the
   nearest lines of the page with glyphs of its font two spaces or more
   apart in the text (base, of the page rec): kept, they are as far apart
   as their columns. Else from the environment at offset at. *)
let literal_spaces record base g0 at =
  let lines = Hashtbl.create 16 and keys = ref [] in
  Array.iter (fun g ->
      if g.off >= 0 && Jv.strict_equal g.dfont g0.dfont then begin
        let key = round (g.baseline *. 2.) in
        if not (Hashtbl.mem lines key) then begin Hashtbl.replace lines key []; keys := key :: !keys end;
        Hashtbl.replace lines key (Hashtbl.find lines key @ [ g ])
      end)
    record.glyphs;
  let order = List.stable_sort (fun a b -> compare (Float.abs (a -. g0.baseline *. 2.)) (Float.abs (b -. g0.baseline *. 2.)))
      (List.rev !keys) in
  let bytes = base.tbytes in
  let rec lines_from i = function
    | [] -> None
    | _ when i >= max_lines -> None
    | key :: rest ->
      let glyphs = Array.of_list (List.stable_sort (fun u w -> compare u.x0 w.x0) (Hashtbl.find lines key)) in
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
    let text = Js.Str.slice base.string (max 0 (at - lookback)) at in
    Array.fold_left (fun _ m -> match Js.group m 1 with Some b -> Jstr.equal b (v "begin") | None -> false)
      false (Js.match_all verbatim_re text)

type char_ = { space : bool; ccode : int; mutable cadvance : int; units : int }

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
}

type edit = Not_here | Cannot | Override of Jv.t

exception Cannot_edit

let rec make ?only t : Jv.t =
  let path = t.path () and now = t.doc () in
  if not (Js.truthy path) || not (Js.truthy now) || not (t.enabled ()) then Jv.null
  else begin
    let path = Jv.to_jstr path in
    let mark = let m = Jv.get t.preview "markIndex" in if Jv.is_none m then Jv.get t.preview "current" else m in
    let mark = int mark in
    let pages = match only with Some i -> [ i ] | None -> [ mark; mark - 1; mark + 1 ] in
    let rec go = function
      | [] -> Jv.null
      | index :: rest ->
        match Hashtbl.find_opt t.records index with
        | Some r when Jstr.equal r.rpath path ->
          let base = doc_at t path r.version in
          if not (Js.truthy base) then go rest
          else if Jv.strict_equal base now then Jv.null
          else begin
            match changes_since t path base with
            | Some changes when int (Jv.get changes "length") = int (Jv.get base "length")
                                (* (the version is that of the page) *)
                                && agreement r.glyphs (text t base).tbytes >= min_agreement ->
              (match edit t index r base changes now with
               | Not_here -> go rest
               | Cannot -> Jv.null
               | Override o -> o)
            | _ -> go rest
          end
        | _ -> go rest in
    go pages
  end

(* The page rec (of the text base) with changes (to the text now): the
   override, Cannot if it cannot be shown, Not_here if they are not on it *)
and edit t index record base_doc changes now =
  let base = text t base_doc in
  let str = base.string in
  let len = Js.Str.length str in
  let at i = Js.Str.code_at str i in
  let offs = List.filter_map (fun g -> if g.off >= 0 then Some g.off else None) (Array.to_list record.glyphs) in
  if offs = [] then Not_here
  else try
    let lo = List.fold_left min max_int offs and hi = List.fold_left max min_int offs in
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
        | last :: _ when !a <= last.b -> last.b <- max last.b !b
        | _ -> places := { a = !a; b = !b; na = 0; nb = 0; glyphs = [||]; chars = [||]; word = false;
                           starts = [||]; nops = 0; glyph = [||] } :: !places);
    let places = List.rev !places in
    let s = num (Jv.call (Jv.get (Jv.get Jv.global "texpresso_ocaml") "xdv") "unitInBp" [| record.rdoc |]) in
    let cuts = ref [] and edited = ref [] in
    let all = record.glyphs in
    List.iter (fun p ->
        let ba = byte_offset base p.a and bb = byte_offset base p.b in
        if not (bb <= lo || ba > hi) then begin
          (* (another page otherwise) *)
          p.na <- Cm.Changes.map_pos changes p.a (-1);
          p.nb <- Cm.Changes.map_pos changes p.b 1;
          let old = Js.Str.slice str p.a p.b in
          let text = Jv.to_jstr (Jv.call now "sliceString" [| Jv.of_int p.na; Jv.of_int p.nb |]) in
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
          if tagged = [] then raise Cannot_edit;
          let first = ref (List.hd tagged).n and last = ref (List.nth tagged (List.length tagged - 1)).n in
          while ligature (get (!first - 1)) && abut all.(!first - 1) all.(!first) do decr first done;
          while ligature (get (!last + 1)) && abut all.(!last) all.(!last + 1) do incr last done;
          let g = Array.sub all !first (!last - !first + 1) in
          let g0 = g.(0) in
          if g0.off <> ba && not (ligature (Some g0)) then raise Cannot_edit;
          if Array.exists (fun x -> (not (in_place x) && not (ligature (Some x))) || Float.abs (x.baseline -. g0.baseline) > 0.5) g then
            raise Cannot_edit;
          let word = Js.truthy (Jv.get g0.dvi "word") in
          let font = match font t g0.dfont with Some f -> f | None -> raise Cannot_edit in
          if Array.exists (fun x -> not (Jv.strict_equal x.dfont g0.dfont) || Js.truthy (Jv.get x.dvi "word") <> word) g then
            raise Cannot_edit;
          (* the characters: their codes and advances, spaces as advances *)
          let chars = Array.of_list (List.map (fun c ->
              let c = Jv.to_jstr c in
              let cp = int (Jv.call (Jv.of_jstr c) "codePointAt" [| Jv.of_int 0 |]) in
              if cp = 32 then { space = true; ccode = 0; cadvance = int_of_float (round font.space); units = 1 }
              else begin
                let code = font.code cp in
                if code = 0 then raise Cannot_edit;
                { space = false; ccode = code; cadvance = int_of_float (round (font.advance code)); units = Js.Str.length c }
              end)
              (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.of_jstr text |]))) in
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
          (* the moves between the glyphs replaced (glue, kerns): undone *)
          let extent = (g.(Array.length g - 1).x1 -. g0.x0) /. s in
          if not word then begin
            let widths = Array.fold_left (fun w x -> w +. num (Jv.get x.dvi "width")) 0. g in
            let rest = round (extent -. widths) in
            let ops = ref [] and count = ref 0 in
            p.starts <- Array.map (fun ch ->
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
            p.nops <- !count
          end else begin
            (* the operations of the words: all their glyphs replaced *)
            let positions = List.fold_left (fun acc x -> if List.mem x.pos acc then acc else acc @ [ x.pos ]) [] (Array.to_list g) in
            let words = List.map (read_glyphs record.bytes) positions in
            if List.exists Option.is_none words then raise Cannot_edit;
            let words = List.map Option.get words in
            if List.fold_left (fun n w -> n + List.length w.ids) 0 words <> Array.length g then raise Cannot_edit;
            let rest = round (extent -. float (List.fold_left (fun w op -> w + op.gwidth) 0 words)) in
            let dx = ref [] and ids = ref [] and x = ref 0 and count = ref 0 in
            p.glyph <- Array.map (fun ch ->
                let i = if ch.space then -1 else !count in
                if not ch.space then begin dx := !x :: !dx; ids := ch.ccode :: !ids; incr count end;
                x := !x + ch.cadvance;
                i)
                chars;
            let dx = List.rev !dx in
            let bytes = write_glyphs !x dx (List.map (fun _ -> 0) dx) (List.rev !ids) in
            let bytes = if rest <> 0. && not (Float.is_nan rest) then bytes @ (right4 :: s32 (- (int_of_float rest))) else bytes in
            List.iteri (fun i w -> cuts := (w.gpos, w.gend, if i > 0 then [] else bytes) :: !cuts) words
          end;
          edited := p :: !edited
        end)
      places;
    let edited = List.rev !edited in
    if edited = [] then Not_here
    else begin
      (* The page edited *)
      let pages = Jv.get record.rdoc "pages" in
      let page = Jv.Jarray.get pages index in
      if not (Js.truthy page) then raise Cannot_edit;
      let start = int (Jv.get page "start") and end_ = int (Jv.get page "end") in
      (* (in the order applied; the cuts as JavaScript keeps them: in place) *)
      let cuts = sort_cuts (List.rev !cuts) in
      let out = ref (Array.init (end_ - start) (fun i -> Js.byte record.bytes (start + i))) in
      List.iter (fun (from, to_, add) ->
          if from < start || to_ > end_ then raise Cannot_edit;
          let o = !out and at = from - start in
          out := Array.concat [ Array.sub o 0 at; Array.of_list add; Array.sub o (to_ - start) (Array.length o - (to_ - start)) ])
        cuts;
      let page_bytes = Brr.Tarray.create Brr.Tarray.Uint8 (Array.length !out) in
      Array.iteri (fun i x -> Jv.Jarray.set (Brr.Tarray.to_jv page_bytes) i (Jv.of_int x)) !out;
      let bytes = Brr.Tarray.create Brr.Tarray.Uint8 (start + Array.length !out) in
      Brr.Tarray.set_tarray bytes ~dst:0 (Brr.Tarray.sub ~stop:start record.bytes);
      Brr.Tarray.set_tarray bytes ~dst:start page_bytes;
      let doc = Js.merge record.rdoc (Jv.obj [| "pages", Jv.call pages "slice" [| Jv.of_int 0; Jv.of_int (index + 1) |] |]) in
      Jv.Jarray.set (Jv.get doc "pages") index
        (Js.merge page (Jv.obj [| "end", Jv.of_int (start + Array.length !out) |]));
      (* The caret at head (in the text now): (pos, index, after), a glyph
         of the page edited and the side of it, or None *)
      let inverse = Jv.call changes "invert" [| base_doc |] in
      let glyph_of p i after =
        if p.chars.(i).space then None
        else if p.word then Some (moved cuts p.glyphs.(0).pos, p.glyph.(i), after)
        else Some (moved cuts p.glyphs.(0).pos - p.nops + p.starts.(i), 0, after) in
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
              Option.map (fun g ->
                  let i = Jv.get g.dvi "index" in
                  (moved cuts g.pos, (if Jv.is_none i then 0 else int i), after)) g)
            [ at h, false; at (h - 1), true; at (h + 1), false ] in
      let override = Jv.obj [|
          "index", Jv.of_int index; "bytes", Brr.Tarray.to_jv bytes; "doc", doc; "pageBytes", Brr.Tarray.to_jv page_bytes;
          "base", Brr.Tarray.to_jv (Brr.Tarray.sub ~start ~stop:end_ record.bytes) |] in
      let place_caret layout =
        match caret_of (t.head ()) with
        | None -> ()
        | Some (pos, index_, after) ->
          let tagged = opt layout "tagged" in
          let found = if Jv.is_none tagged then None else List.find_opt (fun x ->
              let dvi = Jv.get x "dvi" in
              not (Jv.is_none dvi) && Jv.strict_equal (Jv.get dvi "pos") (Jv.of_int pos)
              && (let i = Jv.get dvi "index" in (if Jv.is_none i then 0 else int i) = index_))
              (Jv.to_list Fun.id tagged) in
          Option.iter (fun g ->
              let x = Jv.get g (if after then "x1" else "x0") in
              ignore (Jv.call t.preview "mark" [| Jv.of_int index;
                                                  Jv.of_list Fun.id [ Jv.obj [| "x0", x; "x1", x; "y0", Jv.get g "y0"; "y1", Jv.get g "y1" |] ];
                                                  Jv.obj [| "kind", Jv.of_string "caret" |] |]))
            found in
      Jv.set override "placeCaret" (Jv.callback ~arity:1 (fun layout -> place_caret layout; Jv.undefined));
      Jv.set override "onDrawn" (Jv.callback ~arity:1 (fun layout ->
          (match t.shown with Some s when Jv.strict_equal s.override override -> s.layout <- Some layout | _ -> ());
          place_caret layout;
          Jv.undefined));
      Jv.set override "rebase" (Jv.callback ~arity:3 (fun i layout source ->
          let i = int i in
          drawn ~source t i layout;
          let next = make ~only:i t in
          t.shown <- (if Js.truthy next then Some { override = next; layout = None } else None);
          next));
      Override override
    end
  with Cannot_edit -> Cannot

let update t =
  let override = make t in
  t.shown <- (if Js.truthy override then Some { override; layout = None } else None);
  ignore (Jv.call t.preview "setOverride" [| override |])

(* The caret placed in the overlay shown (true), or none is shown *)
let move_caret t =
  match t.shown with
  | Some shown when Jv.strict_equal (Jv.get t.preview "override") shown.override ->
    Option.iter (fun layout -> ignore (Jv.call shown.override "placeCaret" [| layout |])) shown.layout;
    true
  | _ -> false

let exports =
  Jv.obj [|
    "Overlay", Jv.callback ~arity:3 (fun preview viewer o ->
        let f k = Jv.get o k in
        let enabled = f "enabled" in
        let t = create preview viewer
            ~tags:(fun () -> Jv.apply (f "tags") [||]) ~path:(fun () -> Jv.apply (f "path") [||])
            ~doc:(fun () -> Jv.apply (f "doc") [||]) ~head:(fun () -> int (Jv.apply (f "head") [||]))
            ~version_of:(fun bytes -> Jv.apply (f "versionOf") [| bytes |])
            ~enabled:(fun () -> if Jv.is_undefined enabled then true else Js.truthy (Jv.apply enabled [||])) in
        Jv.obj [|
          "_ml", Jv.repr t;
          "edited", Jv.callback ~arity:4 (fun path changes before after ->
              edited t (Jv.to_jstr path) changes before after; Jv.undefined);
          "sent", Jv.callback ~arity:3 (fun path doc version -> sent t (Jv.to_jstr path) doc version; Jv.undefined);
          "drawn", Jv.callback ~arity:3 (fun index page source ->
              (if Jv.is_undefined source then drawn t (int index) page else drawn ~source t (int index) page); Jv.undefined);
          "update", Jv.callback ~arity:1 (fun _ -> update t; Jv.undefined);
          "moveCaret", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (move_caret t));
        |]);
  |]
