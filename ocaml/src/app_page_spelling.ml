(* The misspelled words underlined on the pages of the preview.

   The words are those of the sources, checked as in the editor (spell.ml:
   the prose, not commands, math, labels...), mapped to the glyphs by their
   tags: a glyph is underlined when the byte of the source it was read from
   is in a misspelled word. The text is that the engine read (App_index.
   text_of), the offsets of the tags moved to it (Tags.offset_of): both
   are of the text last sent, whatever was typed since.

   Only pages drawn, once the typing has stopped (App_outline.when_idle),
   one at a time, nearest the page shown first; a page drawn again with
   the same glyphs keeps its marks, with others they go until it is checked
   again. With TeXpresso's spell checker only (the browser's cannot be
   asked about words). *)

open Brr

let preview = App.preview
let index = App_index.index

(* (as Spell.whole: beyond, a file is read by the lines of a page only, and
   math or verbatim started above them is not known) *)
let whole = 300000

(* A window of the bytes of a file, decoded: the offset of the byte of
   each UTF-16 unit of the text (b.(i)), and one past the end *)
type window = { text : Jstr.t; bytes_of : int array; ranges : (int * int) list option }

let window_of (data : Tarray.uint8) a b kind =
  let units = Dynarray.create () in
  let pos = ref a in
  while !pos < b do
    let c = Js.byte data !pos in
    let len = if c < 0x80 then 1 else if c >= 0xf0 then 4 else if c >= 0xe0 then 3 else if c >= 0xc0 then 2 else 1 in
    Dynarray.add_last units !pos;
    if len = 4 then Dynarray.add_last units !pos; (* (a surrogate pair) *)
    pos := Int.min b (!pos + len)
  done;
  Dynarray.add_last units b;
  let text = Js.decode (Tarray.sub ~start:a ~stop:b data) in
  let bytes_of = Dynarray.to_array units in
  (* (not UTF-8: the units do not match) *)
  if Js.Str.length text <> Array.length bytes_of - 1 then None
  else Some { text; bytes_of; ranges = (if kind = "latex" then Some (Spell.skip_ranges text) else None) }

(* The whole text of the small files, by version of their bytes *)
let wholes : (Tarray.uint8 * window option) Js.Tbl.t = Js.Tbl.create 16

let whole_window path data kind =
  match Js.Tbl.find_opt wholes path with
  | Some (d, w) when d == data -> w
  | _ ->
    let w = window_of data 0 (Tarray.length data) kind in
    Js.Tbl.replace wholes path (data, w);
    w

(* The UTF-16 unit of a byte offset in a window (the first from it on) *)
let unit_of w offset =
  let lo = ref 0 and hi = ref (Array.length w.bytes_of - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if w.bytes_of.(mid) < offset then lo := mid + 1 else hi := mid
  done;
  !lo

let nl = Char.code '\n'

(* The misspelled words of the bytes lo..hi of a file (with their lines):
   their byte ranges, in order, once the words are checked *)
let misspelled speller path (data : Tarray.uint8) kind lo hi : (int * int) array Fut.t =
  let n = Tarray.length data in
  let lo = Int.max 0 (Int.min lo n) and hi = Int.max 0 (Int.min hi n) in
  let w =
    if n <= whole then whole_window path data kind
    else begin
      let a = ref lo and b = ref hi in
      while !a > 0 && Js.byte data (!a - 1) <> nl do decr a done;
      while !b < n && Js.byte data !b <> nl do incr b done;
      window_of data !a !b kind
    end in
  match w with
  | None -> Fut.return [||]
  | Some w ->
    let words = Spell.words_in ?ranges:w.ranges kind w.text (unit_of w lo) (unit_of w hi) in
    let unknown =
      let seen = Js.Tbl.create 64 in
      List.filter_map (fun (x : Spell.word) ->
          if Js.Tbl.mem seen x.word || Spell.known speller x.word then None
          else (Js.Tbl.replace seen x.word (); Some x.word))
        words in
    Fut.map (fun () ->
        Array.of_list (List.filter_map (fun (x : Spell.word) ->
            if Spell.wrong speller x.word then Some (w.bytes_of.(x.from), w.bytes_of.(x.to_)) else None)
            words))
      (if List.is_empty unknown then Fut.return () else Spell.check speller unknown)

(* The range of a word containing offset, its index in words, or -1 *)
let word_at (words : (int * int) array) offset =
  let lo = ref 0 and hi = ref (Array.length words) in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if snd words.(mid) <= offset then lo := mid + 1 else hi := mid
  done;
  if !lo < Array.length words && fst words.(!lo) <= offset then !lo else -1

(* The source of each glyph: its file (an index in files, -1: none of the
   project), its byte offset there *)
let sources tags (glyphs : Tags.glyph array) =
  let n = Array.length glyphs in
  let file = Array.make n (-1) and offset = Array.make n (-1) in
  let files = Dynarray.create () and numbers = Js.Tbl.create 8 in
  (* (the entry of the last tag, while the next ones are in it) *)
  let entry = ref (-1) and from = ref 0 and until = ref 0 and entry_file = ref (-1) in
  Array.iteri (fun k (g : Tags.glyph) ->
      if g.tag > 0 then begin
        if not (g.tag >= !from && g.tag < !until) then begin
          let i = Tags.entry_of tags g.tag in
          entry := i;
          if i >= 0 then begin
            let e = Tags.entry tags i in
            from := e.clock;
            until := Tags.entry_end tags i;
            entry_file := (match Tags.file_of tags e with
                | None -> -1
                | Some path ->
                  match Js.Tbl.find_opt numbers path with
                  | Some f -> f
                  | None ->
                    let f = Dynarray.length files in
                    Dynarray.add_last files path;
                    Js.Tbl.replace numbers path f;
                    f)
          end else begin from := 0; until := 0; entry_file := -1 end
        end;
        if !entry >= 0 && !entry_file >= 0 then begin
          let o = Tags.offset_of tags !entry g.tag in
          if o >= 0 then begin file.(k) <- !entry_file; offset.(k) <- o end
        end
      end)
    glyphs;
  Dynarray.to_array files, file, offset

(* The rectangles under the glyphs of the misspelled words: one by word on
   a line *)
let underlines (glyphs : Tags.glyph array) file offset (words : (int * int) array array) =
  let rects = ref [] and last = ref None in
  let flush () = Option.iter (fun (_, r) -> rects := r :: !rects) !last; last := None in
  Array.iteri (fun k (g : Tags.glyph) ->
      let f = file.(k) in
      let hit = if f >= 0 then word_at words.(f) offset.(k) else -1 in
      if hit < 0 then flush ()
      else
        match !last with
        | Some ((f', hit', baseline), (r : Xdv.rect)) when f' = f && hit' = hit && Float.abs (baseline -. g.baseline) < 1. ->
          last := Some ((f, hit, baseline), { r with x0 = Float.min r.x0 g.x0; x1 = Float.max r.x1 g.x1 })
        | _ ->
          flush ();
          last := Some ((f, hit, g.baseline), { Xdv.x0 = g.x0; x1 = g.x1; y0 = g.baseline +. 0.6; y1 = g.baseline +. 2.6 }))
    glyphs;
  flush ();
  List.rev !rects

(* The offsets of the glyphs of file f, by runs without a gap of more than
   gap bytes (a page reads a few places far apart: its text, a running
   head...): their ranges *)
let gap = 2048
let clusters file offset f =
  let l = ref [] in
  Array.iteri (fun k g -> if g = f then l := offset.(k) :: !l) file;
  match List.sort Int.compare !l with
  | [] -> []
  | o :: rest ->
    let ranges, lo, hi = List.fold_left (fun (acc, lo, hi) o ->
        if o > hi + gap then ((lo, hi) :: acc, o, o + 1) else (acc, lo, Int.max hi (o + 1)))
        ([], o, o + 1) rest in
    List.rev ((lo, hi) :: ranges)

(* Word ranges of several windows (which may overlap) in order, once each *)
let merge (words : (int * int) array) =
  Array.sort compare words;
  let out = Dynarray.create () in
  Array.iter (fun (a, b) ->
      if Dynarray.is_empty out || fst (Dynarray.get_last out) <> a then Dynarray.add_last out (a, b))
    words;
  Dynarray.to_array out

(* The pages: the glyphs underlined, those checked *)
type page = { mutable glyphs : Tags.glyph array option; mutable checked : Tags.glyph array option }
let pages : page Dynarray.t = Dynarray.create ()
let pending : int list ref = ref []

let page_state i =
  while Dynarray.length pages <= i do Dynarray.add_last pages { glyphs = None; checked = None } done;
  Dynarray.get pages i

let active () = String.equal (App_spelling.spell_mode ()) "custom"

let same_glyphs (a : Tags.glyph array) (b : Tags.glyph array) =
  a == b
  || Array.length a = Array.length b
     && (let same = ref true and k = ref 0 in
         while !same && !k < Array.length a do
           let x = a.(!k) and y = b.(!k) in
           if not (x.tag = y.tag && x.x0 = y.x0 && x.baseline = y.baseline) then same := false;
           incr k
         done;
         !same)

let languages_set = ref false

let check_page i =
  let st = page_state i in
  match Page_index.glyphs_now index i, Page_index.tags_of index i with
  | Some glyphs, Some tags when not (match st.checked with Some c -> c == glyphs | None -> false) ->
    if not !languages_set then begin languages_set := true; App_spelling.use_spell_languages () end;
    let speller = Lazy.force App_spelling.speller in
    let files, file, offset = sources tags glyphs in
    let words = Array.mapi (fun f path ->
        match App_spelling.kind_of path, App_index.text_of path with
        | Some kind, Some data ->
          Fut.map (fun l -> merge (Array.concat l))
            (Fut.of_list (List.map (fun (lo, hi) -> misspelled speller path data kind lo hi) (clusters file offset f)))
        | _ -> Fut.return [||])
        files in
    Fut.map (fun words ->
        let words = Array.of_list words in
        (* (the page still has those glyphs) *)
        if active () && (match Page_index.glyphs_now index i with Some g -> g == glyphs | None -> false) then begin
          st.checked <- Some glyphs;
          st.glyphs <- Some glyphs;
          Preview.underline (preview ()) i (underlines glyphs file offset words)
        end)
      (Fut.of_list (Array.to_list words))
  | _ -> Fut.return ()

let rec run () =
  match !pending with
  | [] -> ()
  | l ->
    (* (the page nearest the one shown first) *)
    let current = Preview.current (preview ()) in
    let i = List.fold_left (fun b i -> if abs (i - current) < abs (b - current) then i else b) (List.hd l) l in
    pending := List.filter (( <> ) i) l;
    Fut.await (check_page i) (fun () -> if not (List.is_empty !pending) then App_outline.when_idle "preview-spelling" run)

let schedule i =
  if not (List.mem i !pending) then pending := i :: !pending;
  App_outline.when_idle "preview-spelling" run

(* A page drawn (its glyphs: Page_index.drawn_glyphs) *)
let drawn i =
  if active () then
    match Page_index.glyphs_now index i with
    | None -> ()
    | Some glyphs ->
      let st = page_state i in
      (match st.glyphs with
       | Some g when same_glyphs g glyphs -> st.glyphs <- Some glyphs; st.checked <- (if Option.is_some st.checked then Some glyphs else None)
       | Some _ -> st.glyphs <- None; st.checked <- None; Preview.underline (preview ()) i []
       | None -> ());
      if not (match st.checked with Some c -> c == glyphs | None -> false) then schedule i

(* The words to check again (dictionaries, a word added, the mode) *)
let recheck () =
  Dynarray.iteri (fun i st ->
      st.checked <- None;
      if not (active ()) && Option.is_some st.glyphs then begin
        st.glyphs <- None;
        Preview.underline (preview ()) i []
      end)
    pages;
  if not (active ()) then pending := []
  else
    (* (the pages drawn, also before the mode was this one) *)
    for i = 0 to Preview.count (preview ()) - 1 do
      if Option.is_some (Page_index.glyphs_now index i) then schedule i
    done

let setup () =
  App_spelling.on_recheck := recheck :: !App_spelling.on_recheck;
  App_preview.on_drawn := drawn :: !App_preview.on_drawn
