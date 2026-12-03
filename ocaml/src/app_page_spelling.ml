(* The misspelled words underlined on the pages of the preview.

   The words are those of the sources, checked as in the editor (spell.ml:
   the prose, not commands, math, labels...), mapped to the glyphs by their
   tags: a glyph is underlined when the byte of the source it was read from
   is in a misspelled word. The text is that the engine read (App_index.
   text_of), the offsets of the tags moved to it (Tags.offset_of): both
   are of the text last sent, whatever was typed since.

   Only pages drawn. A page drawn is marked at once with the words checked
   before (the speller keeps them), its marks kept until then: no flicker
   while typing; the words not checked yet are, by the speller's worker,
   once the typing has stopped (App_outline.when_idle), one page at a time,
   nearest the page shown first. A right click on a word underlined: its
   suggestions, one taken replaces it in its file (opened in the editor).
   With TeXpresso's spell checker only (the browser's cannot be asked about
   words). *)

open Brr

let preview = App.preview
let index = App_index.index

(* (as Spell.whole: beyond, a file is read by the lines of a page only, and
   math or verbatim started above them is not known) *)
let whole = 300000

(* The text of a file as the engine read it: its bytes, or (ASCII: an
   offset in bytes is one in the text) the text sent itself. App_index.
   text_of encodes the text sent again when it changed: in a long file, a
   cost at each keystroke. So, with fresh false (while typing), the bytes
   of an earlier version, kept, and that version (the offsets of the tags
   are moved to it, those of the text edited since are none: the word
   typed); else the text sent last (Tags.inf) *)
type source = Bytes of Tarray.uint8 | Ascii of Cm.Text.t

let kept : (Tarray.uint8 * int) Js.Tbl.t = Js.Tbl.create 8

let source_of ~fresh path =
  match Js.Tbl.find_opt App.sent_texts path with
  | Some { ascii = true; doc; _ } -> Some (Ascii doc, Tags.inf)
  | Some _ when not fresh && Js.Tbl.mem kept path ->
    let b, version = Js.Tbl.find kept path in
    Some (Bytes b, version)
  | sent ->
    Option.map (fun b ->
        if Option.is_some sent then Js.Tbl.replace kept path (b, !App.text_version);
        Bytes b, Tags.inf)
      (App_index.text_of path)

let same_source a b = match a, b with Bytes x, Bytes y -> x == y | Ascii x, Ascii y -> x == y | _ -> false
let source_length = function Bytes b -> Tarray.length b | Ascii t -> Cm.Text.length t

(* A window of a text, decoded: the byte offset of each UTF-16 unit of it
   (and one past the end): base + i in ASCII *)
type window = { text : Jstr.t; base : int; bytes : int array option; ranges : (int * int) list option }

let byte_of w i = match w.bytes with Some b -> b.(i) | None -> w.base + i

let ranges_of kind text = if kind = "latex" then Some (Spell.skip_ranges text) else None

let window_of source a b kind =
  match source with
  | Ascii doc ->
    let text = Cm.Text.slice_string doc a b in
    Some { text; base = a; bytes = None; ranges = ranges_of kind text }
  | Bytes data ->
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
    let bytes = Dynarray.to_array units in
    (* (not UTF-8: the units do not match) *)
    if Js.Str.length text <> Array.length bytes - 1 then None
    else Some { text; base = a; bytes = Some bytes; ranges = ranges_of kind text }

(* The whole text of the small files, by version *)
let wholes : (source * window option) Js.Tbl.t = Js.Tbl.create 16

let whole_window path source kind =
  match Js.Tbl.find_opt wholes path with
  | Some (s, w) when same_source s source -> w
  | _ ->
    let w = window_of source 0 (source_length source) kind in
    Js.Tbl.replace wholes path (source, w);
    w

(* The UTF-16 unit of a byte offset in a window (the first from it on) *)
let unit_of w offset =
  match w.bytes with
  | None -> Int.max 0 (Int.min (Js.Str.length w.text) (offset - w.base))
  | Some bytes ->
    let lo = ref 0 and hi = ref (Array.length bytes - 1) in
    while !lo < !hi do
      let mid = (!lo + !hi) / 2 in
      if bytes.(mid) < offset then lo := mid + 1 else hi := mid
    done;
    !lo

let nl = Char.code '\n'

(* The misspelled words of the bytes lo..hi of a file (with their lines),
   in order, once the words are checked: from, to_ are byte offsets. With
   ask false, of the words checked before only (at once, without the
   worker): and whether that was all of them *)
let misspelled ~ask speller path source kind lo hi : (Spell.word array * bool) Fut.t =
  let n = source_length source in
  let lo = Int.max 0 (Int.min lo n) and hi = Int.max 0 (Int.min hi n) in
  let w =
    if n <= whole then whole_window path source kind
    else
      match source with
      | Ascii doc -> window_of source (Cm.Text.line_at doc lo).from (Cm.Text.line_at doc hi).to_ kind
      | Bytes data ->
        let a = ref lo and b = ref hi in
        while !a > 0 && Js.byte data (!a - 1) <> nl do decr a done;
        while !b < n && Js.byte data !b <> nl do incr b done;
        window_of source !a !b kind in
  match w with
  | None -> Fut.return ([||], true)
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
            if Spell.wrong speller x.word then Some { x with from = byte_of w x.from; to_ = byte_of w x.to_ } else None)
            words),
        ask || List.is_empty unknown)
      (if List.is_empty unknown || not ask then Fut.return () else Spell.check speller unknown)

(* The range of a word containing offset, its index in words, or -1 *)
let word_at (words : Spell.word array) offset =
  let lo = ref 0 and hi = ref (Array.length words) in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if words.(mid).to_ <= offset then lo := mid + 1 else hi := mid
  done;
  if !lo < Array.length words && words.(!lo).from <= offset then !lo else -1

(* The source of each glyph: its file (an index in files, -1: none of the
   project), its byte offset there, in the version of the text given by
   target (path → version); and how many have none in that version (text
   edited since) *)
let sources ~target tags (glyphs : Tags.glyph array) =
  let n = Array.length glyphs in
  let file = Array.make n (-1) and offset = Array.make n (-1) in
  let files = Dynarray.create () and numbers = Js.Tbl.create 8 in
  (* (the entry of the last tag, while the next ones are in it) *)
  let entry = ref (-1) and from = ref 0 and until = ref 0 and entry_file = ref (-1) in
  let targets = Dynarray.create () and lost = ref 0 in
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
                    Dynarray.add_last targets (target path);
                    Js.Tbl.replace numbers path f;
                    f)
          end else begin from := 0; until := 0; entry_file := -1 end
        end;
        if !entry >= 0 && !entry_file >= 0 then begin
          let o = Tags.offset_of tags !entry g.tag in
          (* (in an earlier version: back from the last; text edited since,
             with no place there, none) *)
          let version = Dynarray.get targets !entry_file in
          let o =
            if o < 0 || version = Tags.inf then o
            else
              let path = Dynarray.get files !entry_file in
              let b = Edits.backward App.sent_edits path version o in
              if Edits.forward App.sent_edits path version b = o then b else (incr lost; -1) in
          if o >= 0 then begin file.(k) <- !entry_file; offset.(k) <- o end
        end
      end)
    glyphs;
  Dynarray.to_array files, file, offset, !lost

(* A misspelled word on a page: where it is (its glyphs and the line under
   them, in bp), its source (byte offsets in the text the engine read) *)
type hit = { box : Xdv.rect; path : Jstr.t; source : Spell.word; version : int (* of the offsets of source *) }

(* The words underlined, one by word on a line (a word cut at a line end:
   two) *)
let underlines (glyphs : Tags.glyph array) files versions file offset (words : Spell.word array array) =
  let hits = ref [] and last = ref None in
  let flush () = Option.iter (fun (_, h) -> hits := h :: !hits) !last; last := None in
  Array.iteri (fun k (g : Tags.glyph) ->
      let f = file.(k) in
      let i = if f >= 0 then word_at words.(f) offset.(k) else -1 in
      if i < 0 then flush ()
      else
        match !last with
        | Some ((f', i', baseline), h) when f' = f && i' = i && Float.abs (baseline -. g.baseline) < 1. ->
          last := Some ((f, i, baseline), { h with box = { h.box with x0 = Float.min h.box.x0 g.x0; x1 = Float.max h.box.x1 g.x1;
                                                                       y0 = Float.min h.box.y0 g.y0 } })
        | _ ->
          flush ();
          last := Some ((f, i, g.baseline), { box = { Xdv.x0 = g.x0; x1 = g.x1; y0 = Float.min g.y0 (g.baseline -. 4.); y1 = g.baseline +. 2.6 };
                                              path = files.(f); source = words.(f).(i); version = versions.(f) }))
    glyphs;
  flush ();
  List.rev !hits

(* The line under a word *)
let under (h : hit) = { h.box with y0 = h.box.y1 -. 2. }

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
let merge (words : Spell.word array) =
  Array.sort (fun (a : Spell.word) b -> Int.compare a.from b.from) words;
  let out = Dynarray.create () in
  Array.iter (fun (w : Spell.word) ->
      if Dynarray.is_empty out || (Dynarray.get_last out).Spell.from <> w.from then Dynarray.add_last out w)
    words;
  Dynarray.to_array out

(* The pages: the glyphs underlined, those checked, the words underlined *)
type page = { mutable glyphs : Tags.glyph array option; mutable checked : Tags.glyph array option; mutable hits : hit list }
let pages : page Dynarray.t = Dynarray.create ()
let pending : int list ref = ref []

let page_state i =
  while Dynarray.length pages <= i do Dynarray.add_last pages { glyphs = None; checked = None; hits = [] } done;
  Dynarray.get pages i

let active () =
  String.equal (App_spelling.spell_mode ()) "custom" && Settings.get (App.settings ()) Settings.spell_pages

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

let check_page ?(ask = true) i : bool Fut.t =
  let st = page_state i in
  match Page_index.glyphs_now index i, Page_index.tags_of index i with
  | Some glyphs, Some tags when not (match st.checked with Some c -> c == glyphs | None -> false) ->
    if not !languages_set then begin languages_set := true; App_spelling.use_spell_languages () end;
    let speller = Lazy.force App_spelling.speller in
    (* (the texts of the files, and their versions) *)
    let texts = Js.Tbl.create 8 in
    let target path =
      let s = source_of ~fresh:ask path in
      Js.Tbl.replace texts path s;
      match s with Some (_, version) -> version | None -> Tags.inf in
    let files, file, offset, lost = sources ~target tags glyphs in
    let versions = Array.map (fun path -> match Js.Tbl.find_opt texts path with Some (Some (_, v)) -> v | _ -> Tags.inf) files in
    let words = Array.mapi (fun f path ->
        match App_spelling.kind_of path, Option.join (Js.Tbl.find_opt texts path) with
        | Some kind, Some (data, _) ->
          Fut.map (fun l -> merge (Array.concat (List.map fst l)), List.for_all snd l)
            (Fut.of_list (List.map (fun (lo, hi) -> misspelled ~ask speller path data kind lo hi) (clusters file offset f)))
        | _ -> Fut.return ([||], true))
        files in
    Fut.map (fun results ->
        let words = Array.of_list (List.map fst results) in
        (* (the bytes kept of a text changed since: words that may have
           changed (barx made bar), checked again once the typing stops) *)
        let stale = Js.Tbl.fold (fun _ s acc -> acc || match s with
            | Some (Bytes _, version) -> version <> Tags.inf && version < !App.text_version
            | _ -> false) texts false in
        let complete = List.for_all snd results && lost = 0 && not stale in
        (* (the page still has those glyphs; with many glyphs of text edited
           since the bytes kept, the marks before are kept until checked) *)
        if active () && (match Page_index.glyphs_now index i with Some g -> g == glyphs | None -> false)
           && lost * 20 <= Array.length glyphs then begin
          if complete then st.checked <- Some glyphs;
          st.glyphs <- Some glyphs;
          let hits = underlines glyphs files versions file offset words in
          st.hits <- hits;
          Preview.underline (preview ()) i (List.map under hits)
        end;
        complete)
      (Fut.of_list (Array.to_list words))
  | _ -> Fut.return true

let rec run () =
  match !pending with
  | [] -> ()
  | l ->
    (* (the page nearest the one shown first) *)
    let current = Preview.current (preview ()) in
    let i = List.fold_left (fun b i -> if abs (i - current) < abs (b - current) then i else b) (List.hd l) l in
    pending := List.filter (( <> ) i) l;
    Fut.await (check_page i) (fun _ -> if not (List.is_empty !pending) then App_outline.when_idle "preview-spelling" run)

let schedule i =
  if not (List.mem i !pending) then pending := i :: !pending;
  App_outline.when_idle "preview-spelling" run

(* A page drawn (its glyphs: Page_index.drawn_glyphs). Other glyphs (an
   edit): its marks kept, placed again at once with the words checked
   before (no flicker while typing); the words not checked yet, once the
   typing stops *)
let drawn i =
  if active () then
    match Page_index.glyphs_now index i with
    | None -> ()
    | Some glyphs ->
      let st = page_state i in
      (match st.glyphs with
       | Some g when same_glyphs g glyphs -> st.glyphs <- Some glyphs; st.checked <- (if Option.is_some st.checked then Some glyphs else None)
       | _ -> st.checked <- None);
      if not (match st.checked with Some c -> c == glyphs | None -> false) then
        Fut.await (check_page ~ask:false i) (fun complete -> if not complete then schedule i)

(* The words to check again (dictionaries, a word added, the mode) *)
let recheck () =
  Dynarray.iteri (fun i st ->
      st.checked <- None;
      if not (active ()) && Option.is_some st.glyphs then begin
        st.glyphs <- None;
        st.hits <- [];
        Preview.underline (preview ()) i []
      end)
    pages;
  if not (active ()) then pending := []
  else
    (* (the pages drawn, also before the mode was this one) *)
    for i = 0 to Preview.count (preview ()) - 1 do
      if Option.is_some (Page_index.glyphs_now index i) then schedule i
    done

(* The suggestions of a word underlined: a right click on it *)

(* The word underlined under a point of the pages (client coordinates) *)
let hit_at x y =
  match Preview.point_at (preview ()) x y with
  | Some (i, x, y) when i < Dynarray.length pages ->
    List.find_opt (fun h -> x >= h.box.x0 -. 1. && x <= h.box.x1 +. 1. && y >= h.box.y0 -. 1. && y <= h.box.y1 +. 1.)
      (Dynarray.get pages i).hits
  | _ -> None

(* The place of the word in the text now (UTF-16): in the text the engine
   read, moved by the changes made since (App.sent_texts) *)
let place_now (h : hit) =
  (* (in the text sent last) *)
  let b = if h.version = Tags.inf then h.source.from else Edits.forward App.sent_edits h.path h.version h.source.from in
  if b < 0 then None
  else
    Option.map (fun (source, _) ->
        let from = match source with
          | Ascii _ -> b
          | Bytes data -> Js.Str.length (Js.decode (Tarray.sub ~stop:b data)) in
        match Js.Tbl.find_opt App.sent_texts h.path with
        | Some { changes = Some c; _ } -> Cm.Changes.map_pos c from 1
        | _ -> from)
      (source_of ~fresh:true h.path)

(* The word replaced in its file, opened in the editor: where it is now, or
   the same word nearest it (in a line edited since: the changes kept are
   those of the texts sent) *)
let near = 2000
let replace (h : hit) word =
  match place_now h with
  | None -> ()
  | Some from ->
    if not (App.is_open h.path) then App.open_file h.path;
    let ed = App.editor () in
    let doc = Cm.State.doc (Cm.View.state ed) in
    let n = Cm.Text.length doc and len = Js.Str.length h.source.word in
    let a = Int.max 0 (from - near) and b = Int.min n (from + len + near) in
    let text = Cm.Text.slice_string doc a b in
    let rec occurrences start acc =
      match Jstr.find_sub ~start ~sub:h.source.word text with
      | Some k -> occurrences (k + 1) ((a + k) :: acc)
      | None -> acc in
    match List.sort (fun x y -> Int.compare (abs (x - from)) (abs (y - from))) (occurrences 0 []) with
    | at :: _ ->
      Cm.View.dispatch ed ~changes:[ { Cm.from = at; to_ = Some (at + len); insert = word } ]
        ~effects:[ Cm.View.scroll_into_view at ] ~user_event:"input.spell"
    | [] -> App.notify ~is_error:true (Jstr.concat [ Jstr.v "“"; h.source.word; Jstr.v "” is no longer in "; h.path; Jstr.v "." ])

let menu (h : hit) x y =
  let speller = Lazy.force App_spelling.speller in
  Fut.await (Spell.suggest speller h.source.word) (fun words ->
      Context_menu.open_
        ((if List.is_empty words then [ Some ("(no suggestions)", fun () -> ()) ]
          else List.map (fun w -> Some (Jstr.to_string w, fun () -> replace h w)) words)
         @ [ None;
             Some (Printf.sprintf "Add “%s” to the dictionary" (Jstr.to_string h.source.word), fun () -> Spell.add_word speller h.source.word);
             Some ("Spelling settings…", fun () -> App_settings.show_settings (Some "spelling")) ])
        x y)

let setup () =
  App_spelling.on_recheck := recheck :: !App_spelling.on_recheck;
  App_preview.on_drawn := drawn :: !App_preview.on_drawn;
  (* (before the menu of the pages: Page_select; not in the preview's own
     window, the menu being in this one) *)
  let pages = App.el "pages" in
  ignore (Ev.listen ~opts:(Ev.listen_opts ~capture:true ()) App.contextmenu (fun e ->
      if active () && Dom_window.of_el pages == Dom_window.global then begin
        let m = Ev.as_type e in
        let x = Ev.Mouse.client_x m and y = Ev.Mouse.client_y m in
        match hit_at x y with
        | Some h -> Ev.prevent_default e; Ev.stop_propagation e; menu h x y
        | None -> ()
      end)
    (El.as_target pages))
