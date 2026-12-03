(* (A port of ui/tags.js.) *)

let inf = Edits.inf

(* A glyph of a page, in bp (y down): its tag, and the context of the macro
   call that made it (0: none) *)
type glyph = {
  x0 : float; x1 : float; y0 : float; y1 : float; baseline : float;
  tag : int; context : int;
}

type entry = { clock : int; file : int; offset : int; parent : int; version : int }
type call = { parent : int; tag : int }
type place = { file : Jstr.t; line : int; mutable column : int }
type rect = { x0 : float; x1 : float; y0 : float; y1 : float }
type caret = { page : int; rects : rect list; exact : bool; g : glyph option }
type page = { index : int; glyphs : glyph array }
type hint = { page : int; x : float; y : float }
(* The tags of a page of the scanner: runs [first, end) of consecutive tags,
   flat, and the contexts of macro calls *)
type page_tags = Xdv.page_tags = { runs : int array; contexts : int array }

let nl = 10

let get = Js.byte

(* The starts of the lines of a text, counted as far as asked: once by
   text (a text is not changed: a version of a file is another one). The
   caret and the pages of a line ask for them many times at each update;
   counted from the start each time, line 300000 of a book took most of the
   main thread while the engine ran. *)
type lines = {
  base : int array; (* of lines 1, 2, ...: its first nbase (shared by the
                       versions of a text made by patches: not changed) *)
  nbase : int;
  more : int Dynarray.t; (* the next ones *)
  mutable scanned : int;
}
let lines : (Brr.Tarray.uint8, lines) Weak_map.t Lazy.t = lazy (Weak_map.create ())
let lines_of data = Weak_map.find_or_add (Lazy.force lines) data (fun _ ->
    { base = [| 0 |]; nbase = 1; more = Dynarray.create (); scanned = 0 })
let count t = t.nbase + Dynarray.length t.more
let start t k = if k < t.nbase then t.base.(k) else Dynarray.get t.more (k - t.nbase)
let scan_one t data n =
  match Uint8.index_of data nl ~from:t.scanned with
  | -1 -> t.scanned <- n
  | i -> Dynarray.add_last t.more (i + 1); t.scanned <- i + 1

(* The byte at which line (from 1) of data starts *)
let line_start data line =
  if line <= 1 then 0
  else begin
    let t = lines_of data in
    let n = Brr.Tarray.length data in
    while count t < line && t.scanned < n do scan_one t data n done;
    if line <= count t then start t (line - 1) else n
  end

(* (the number of the starts of t at or before offset, of those counted) *)
let starts_upto t offset =
  let lo = ref 0 and hi = ref (count t) in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if start t mid <= offset then lo := mid + 1 else hi := mid
  done;
  !lo

let line_of data offset =
  let n = Brr.Tarray.length data in
  let offset = Int.max 0 (Int.min offset n) in
  let t = lines_of data in
  while t.scanned <= offset && t.scanned < n do scan_one t data n done;
  starts_upto t offset

let spliced before now from =
  match Weak_map.find_opt (Lazy.force lines) before with
  | None -> ()
  | Some b ->
    let k = starts_upto b from in
    let base =
      if k <= b.nbase then b.base
      else Array.append (Array.sub b.base 0 b.nbase) (Array.sub (Dynarray.to_array b.more) 0 (k - b.nbase)) in
    Weak_map.replace (Lazy.force lines) now
      { base; nbase = k; more = Dynarray.create (); scanned = Int.min b.scanned from }

(* The characters of a line of a text (UTF-8 bytes) *)
let line_chars data line : Jstr.t array =
  let start = line_start data line in
  let n = Brr.Tarray.length data in
  let end_ = ref start in
  while !end_ < n && get data !end_ <> nl && get data !end_ <> 13 do incr end_ done;
  Js.chars (Js.decode (Brr.Tarray.sub ~start ~stop:!end_ data))

let u32 b i = get b i lor (get b (i + 1) lsl 8) lor (get b (i + 2) lsl 16) lor (get b (i + 3) lsl 24)
(* signed (file -1: none): already so with the 32-bit ints of js_of_ocaml,
   not with native ones *)
let i32 b i = let shift = Sys.int_size - 32 in (u32 b i lsl shift) asr shift

(* Columns are code points, offsets bytes (UTF-8): the code points of data
   in [from, to_), and the byte column code points after from *)
let code_points data from to_ =
  let n = ref 0 in
  for k = from to to_ - 1 do if get data k land 0xc0 <> 0x80 then incr n done;
  !n

let byte_at data from column =
  let n = Brr.Tarray.length data in
  let b = ref from and column = ref column and stop = ref false in
  while not !stop && !b < n && get data !b <> nl do
    if get data !b land 0xc0 <> 0x80 then begin
      let c = !column in
      decr column;
      if c <= 0 then stop := true
    end;
    if not !stop then incr b
  done;
  !b

(* The code points from byte offset b to the one shift bytes away
   (negative when shift is) *)
let shift_in data b shift =
  if shift >= 0 then code_points data b (b + shift) else - code_points data (b + shift) b

let tab = Jstr.v "\t"
let is_blank c = Js.Str.equal c Jstr.sp || Js.Str.equal c tab

(* chars.(i), or None out of the line (undefined) *)
let char_at chars i = if i >= 0 && i < Array.length chars then Some chars.(i) else None

(* Whether the characters of line (from 1) of data between column and the
   one shift characters away are spaces: those after it up to that one
   (shift > 0, the end of the line counting as one), or after that one up
   to it (shift < 0) *)
let spaces_only data line column shift =
  match data with
  | None -> false
  | Some data ->
    let chars = line_chars data line in
    let from, to_ = if shift > 0 then (column, column + shift) else (column + shift + 1, column) in
    if from < 0 || to_ > Array.length chars + 1 then false
    else begin
      let ok = ref true in
      for i = from to to_ - 1 do
        if i < Array.length chars && not (is_blank chars.(i)) then ok := false
      done;
      !ok
    end

let box_distance (g : glyph) x y =
  let dx = if x < g.x0 then g.x0 -. x else if x > g.x1 then x -. g.x1 else 0. in
  let dy = if y < g.y0 then g.y0 -. y else if y > g.y1 then y -. g.y1 else 0. in
  (* prefer the glyphs of the line *)
  dx +. 4. *. dy

(* How far a glyph of a page is from hint: on another page, farther than all
   of this one *)
let hint_distance (hint : hint) page g =
  float (abs (page - hint.page)) *. 1e7 +. box_distance g hint.x hint.y

(* The entries of a file in the log, and where they read it: by the
   offset they start at (in the text of their version), in buckets of
   bucket_bytes, for the entries that read a range (stretches) *)
type file_entries = {
  entries : int Dynarray.t;           (* in order *)
  offsets : int Dynarray.t;           (* theirs (kept: the log is rewritten after a rollback) *)
  versions_of : int Dynarray.t;
  buckets : int Dynarray.t Dynarray.t; (* by offset / bucket_bytes: the entries starting there, in order *)
  long : int Dynarray.t;              (* those that read more than long_bytes (whose end is known), in order *)
  versions : int Js.Ints.t;           (* version → how many *)
}

type t = {
  resolve : Jstr.t -> Jstr.t;
  edits : Edits.t option;
  mutable clock : Brr.Tarray.uint8; (* the log: entries of 20 bytes, read when used *)
  mutable n_log : int;
  oldest : int Dynarray.t; (* b: the oldest version of the entries before (b + 1) * block *)
  mutable files : Jstr.t array;
  mutable call_bytes : Brr.Tarray.uint8; (* the calls: 8 bytes each *)
  mutable n_calls : int;
  mutable end_ : int; (* the end of the clock: past the last entry, unknown (inf) *)
  mutable serial : int; (* the updates that changed the log or the calls *)
  changes : (int * int * int) Dynarray.t; (* serial, first entry and first call changed *)
  page_last : (page_tags * int) option Dynarray.t; (* by page: its last tag (last_tag), while the page is the same *)
  by_file : file_entries Dynarray.t; (* by file: its entries of the log *)
  mutable indexed : int; (* the entries in by_file *)
}

(* The first entry and the first call changed by the updates after serial
   (max_int: none). The oldest changes merged, the latest 64 kept apart. *)
let changed_since t serial =
  Dynarray.fold_left (fun (e, c) (s, e', c') -> if s > serial then Int.min e e', Int.min c c' else e, c)
    (max_int, max_int) t.changes

let record_change t entry call =
  t.serial <- t.serial + 1;
  if Dynarray.length t.changes >= 64 then begin
    let c = t.changes in
    let _, e0, c0 = Dynarray.get c 0 and s1, e1, c1 = Dynarray.get c 1 in
    Dynarray.set c 1 (s1, Int.min e0 e1, Int.min c0 c1);
    Dynarray.blit ~src:c ~src_pos:1 ~dst:c ~dst_pos:0 ~len:(Dynarray.length c - 1);
    Dynarray.remove_last c
  end;
  Dynarray.add_last t.changes (t.serial, entry, call)

let block = 1024
let bucket_bytes = 2048
let long_bytes = 16384

let entry t i =
  let b = t.clock and o = 20 * i in
  { clock = u32 b o; file = i32 b (o + 4); offset = u32 b (o + 8); parent = u32 b (o + 12); version = u32 b (o + 16) }
let entry_clock t i = u32 t.clock (20 * i)
let entry_file t i = i32 t.clock (20 * i + 4)
let call t c = let o = 8 * c in { parent = u32 t.call_bytes o; tag = u32 t.call_bytes (o + 4) }

(* The oldest version of the entries [from, to_) *)
let oldest_in t from to_ =
  let m = ref inf in
  for k = from to to_ - 1 do m := Int.min !m (u32 t.clock (20 * k + 16)) done;
  !m

(* How many records of size bytes are the same: those before the offset
   from *)
let kept before n size from = Int.max 0 (Int.min before (Int.min n (from / size)))

let update ?(clock_from = 0) ?(files_from = 0) ?(calls_from = 0) t clock files calls =
  let n = Brr.Tarray.length clock / 20 and n_calls = Brr.Tarray.length calls / 8 in
  let keep = kept t.n_log n 20 clock_from and keep_calls = kept t.n_calls n_calls 8 calls_from in
  if keep < t.n_log || keep < n || keep_calls < t.n_calls || keep_calls < n_calls then
    record_change t keep keep_calls;
  t.clock <- clock; t.n_log <- n;
  t.call_bytes <- calls; t.n_calls <- n_calls;
  (* (the entries by file: those kept, those added) *)
  if keep < t.indexed then begin
    (* (the entries taken out: the last ones of their buckets) *)
    Dynarray.iter (fun fe ->
        (* (the last entry kept: its end moves, known again with the next) *)
        while not (Dynarray.is_empty fe.long) && Dynarray.get_last fe.long >= keep - 1 do ignore (Dynarray.pop_last fe.long) done;
        while not (Dynarray.is_empty fe.entries) && Dynarray.get_last fe.entries >= keep do
          ignore (Dynarray.pop_last fe.entries);
          let offset = Dynarray.pop_last fe.offsets and version = Dynarray.pop_last fe.versions_of in
          ignore (Dynarray.pop_last (Dynarray.get fe.buckets (offset / bucket_bytes)));
          match Js.Ints.find_opt fe.versions version with
          | Some 1 | None -> Js.Ints.remove fe.versions version
          | Some c -> Js.Ints.replace fe.versions version (c - 1)
        done)
      t.by_file;
    t.indexed <- keep
  end;
  for i = t.indexed to n - 1 do
    (* (the bytes read by the entry before, known now: up to this one) *)
    if i > 0 then begin
      let j = i - 1 in
      let fj = entry_file t j in
      if fj >= 0 && fj < Dynarray.length t.by_file then begin
        let fe = Dynarray.get t.by_file fj in
        if entry_clock t i - entry_clock t j > long_bytes
        && not (not (Dynarray.is_empty fe.long) && Dynarray.get_last fe.long = j) then Dynarray.add_last fe.long j
      end
    end;
    let f = entry_file t i in
    if f >= 0 then begin
      while Dynarray.length t.by_file <= f do
        Dynarray.add_last t.by_file
          { entries = Dynarray.create (); offsets = Dynarray.create (); versions_of = Dynarray.create ();
            buckets = Dynarray.create (); long = Dynarray.create (); versions = Js.Ints.create 4 }
      done;
      let fe = Dynarray.get t.by_file f and e = entry t i in
      Dynarray.add_last fe.entries i;
      Dynarray.add_last fe.offsets e.offset;
      Dynarray.add_last fe.versions_of e.version;
      let b = e.offset / bucket_bytes in
      while Dynarray.length fe.buckets <= b do Dynarray.add_last fe.buckets (Dynarray.create ()) done;
      Dynarray.add_last (Dynarray.get fe.buckets b) i;
      Js.Ints.replace fe.versions e.version (1 + Option.value (Js.Ints.find_opt fe.versions e.version) ~default:0)
    end
  done;
  t.indexed <- n;
  (* (the blocks of entries kept, those added) *)
  Dynarray.truncate t.oldest (keep / block);
  while (Dynarray.length t.oldest + 1) * block <= n do
    let b = Dynarray.length t.oldest in
    let before = if b > 0 then Dynarray.get t.oldest (b - 1) else inf in
    Dynarray.add_last t.oldest (Int.min before (oldest_in t (b * block) ((b + 1) * block)))
  done;
  if files_from < max_int then
    t.files <-
      (if Brr.Tarray.length files = 0 then [||]
       else
         let names = Array.of_list (Jstr.cuts ~sep:(Jstr.v "\000") (Js.decode files)) in
         Array.map t.resolve (Array.sub names 0 (Array.length names - 1)));
  t.end_ <- inf;
  (* (the entries posted later are read in the versions from the engine's
     now on) *)
  match t.edits with
  | Some edits when n > 0 ->
    let blocks = Dynarray.length t.oldest in
    let before = if blocks > 0 then Dynarray.get t.oldest (blocks - 1) else inf in
    Edits.prune edits (Int.min before (oldest_in t (blocks * block) n))
  | _ -> ()

let create ?(resolve = Fun.id) ?edits () =
  let empty = Brr.Tarray.create Brr.Tarray.Uint8 0 in
  let t = { resolve; edits; clock = empty; n_log = 0; oldest = Dynarray.create (); files = [||]; call_bytes = empty; n_calls = 0; serial = 0; changes = Dynarray.create (); end_ = inf;
            page_last = Dynarray.create (); by_file = Dynarray.create (); indexed = 0 } in
  update t empty empty empty;
  t

let empty t = t.n_log = 0

let entry_end t i = if i + 1 < t.n_log then entry_clock t (i + 1) else t.end_

(* The file of the entry i, or None (undefined) *)
let file_of t (e : entry) = if e.file >= 0 && e.file < Array.length t.files then Some t.files.(e.file) else None

(* The entry of the log for tag *)
let entry_of t tag =
  let lo = ref 0 and hi = ref t.n_log in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if entry_clock t mid <= tag then lo := mid + 1 else hi := mid
  done;
  !lo - 1

(* The offset of tag, in the entry i, in version target of its file (the
   last sent by default): -1 if an edit replaced it. A character of a line
   is at the offset of the line plus its column. *)
let offset_of ?(target = inf) t i tag =
  let e = entry t i in (* (i: from entry_of) *)
  let b = e.offset + (tag - e.clock) in
  match t.edits, file_of t e with
  | Some edits, Some file -> Edits.forward ~target edits file e.version b
  | _ -> b

(* The offset in the text of the entry i of an offset of the text last
   sent: that of the first byte from it on that it has *)
let offset_in t i offset =
  let e = entry t i in
  match t.edits, file_of t e with
  | Some edits, Some file -> Edits.backward edits file e.version offset
  | _ -> offset

(* The place of tag in a file of the project, or None *)
let place_at file data b =
  if b < 0 then None
  else begin
    let start = ref (Int.min b (Brr.Tarray.length data)) in
    while !start > 0 && get data (!start - 1) <> nl && get data (!start - 1) <> 13 do decr start done;
    let line = ref 1 in
    for k = 0 to !start - 1 do if get data k = nl then incr line done;
    Some { file; line = !line; column = code_points data !start b }
  end

let place t tag text_of =
  if tag = 0 then None
  else
    let i = entry_of t tag in
    if i < 0 then None
    else
      match file_of t (entry t i) with
      | None -> None
      | Some file ->
        match text_of file with
        | None -> None
        | Some data -> place_at file data (offset_of t i tag)

(* The contexts of the macro calls from c outwards, while f is None: the
   first Some *)
let rec outward t c f =
  if c > 0 && c < t.n_calls then
    match f (call t c) with None -> outward t (call t c).parent f | found -> found
  else None

(* Whether one of the macro calls from c outwards has p *)
let rec exists_outward t c p =
  c > 0 && c < t.n_calls
  && (let call = call t c in p call || exists_outward t call.parent p)

(* The place of a glyph: of its tag, or of the innermost macro call made in
   the project (the text made by macros of the distribution) *)
(* Whether the place [p] was read before [c] (or is [c]: a character of
   the call itself, \chardef, an active character), in the file of [c]: [p]
   taken there by the places that read its file (\input, the parents of
   the log), where the clock follows the bytes. Across files the clock is
   not the order of reading: a line enters it as a whole, and the line
   after \documentclass{...} or \usepackage{...} enters before the file
   is read (LaTeX looks for a [date] after it). Without a file in common,
   the clock. *)
let read_before t p c =
  let file i = entry_file t i in
  let ci = entry_of t c in
  let rec lift p depth =
    let i = entry_of t p in
    if i < 0 || ci < 0 || file ci < 0 || depth > 64 then None
    else if file i = file ci then Some p
    else
      let parent = (entry t i).parent in
      if parent <= 0 || parent >= p then None else lift parent (depth + 1) in
  Option.value (lift p 0) ~default:p <= c

(* Text read before the call it was made in comes from a definition (a
   macro of a style file, a shorthand set at \begin{document}), or from
   the call itself: the glyph
   is placed at that call instead, and so on outwards (the text of an
   argument, or of a file read in a call, is read after it) *)
let rec out_of_definitions t tag c =
  if c > 0 && c < t.n_calls && read_before t tag (call t c).tag
  then out_of_definitions t (call t c).tag (call t c).parent
  else tag, c

let place_of_glyph ?shown t (g : glyph) text_of =
  let tag, context = out_of_definitions t g.tag g.context in
  let g = { g with tag; context } in
  let first () =
    match place t g.tag text_of with
    | Some _ as found -> found
    | None -> outward t g.context (fun call -> place t call.tag text_of) in
  match shown with
  | None -> first ()
  | Some shown ->
    (* Files not shown (hidden in the files of the project): further out,
       the macro calls the glyph was made in, innermost first, then the
       places that read its file (\input), to the first place in a file
       shown; else as without *)
    let shown_at tag = match place t tag text_of with Some p when shown p.file -> Some p | _ -> None in
    let rec read_from tag depth =
      if depth > 64 || tag <= 0 then None
      else
        let i = entry_of t tag in
        if i < 0 then None
        else
          let parent = (entry t i).parent in
          if parent <= 0 || parent >= tag then None
          else match shown_at parent with Some _ as found -> found | None -> read_from parent (depth + 1) in
    match shown_at g.tag with
    | Some _ as found -> found
    | None ->
      match outward t g.context (fun call -> shown_at call.tag) with
      | Some _ as found -> found
      | None -> match read_from g.tag 0 with Some _ as found -> found | None -> first ()

(* The source of the glyph nearest to a point of a page (in bp). With caret,
   the place of a caret there: after the character of the glyph when the
   point is on its right half (a glyph of the text itself, not made by a
   macro) *)
let source_at ?(caret = false) ?shown t (glyphs : glyph array) x y text_of =
  let order = Array.mapi (fun i g -> (box_distance g x y, i)) glyphs in
  Array.stable_sort (fun (a, _) (b, _) -> compare a b) order;
  let n = Int.min 64 (Array.length order) in
  let rec go k =
    if k >= n then None
    else
      let g = glyphs.(snd order.(k)) in
      match place_of_glyph ?shown t g text_of with
      | None -> go (k + 1)
      | Some found ->
        let own = match place t g.tag text_of with Some p -> Js.Str.equal p.file found.file && p.line = found.line | None -> false in
        if caret && x > (g.x0 +. g.x1) /. 2. && own then
          found.column <- found.column + 1;
        Some found
  in
  go 0

(* A stretch of the clock that read the bytes of a range: [lo, hi) the
   stretch and [from, to_) the tags of the range in it *)
type stretch = { lo : int; hi : int; from : int; to_ : int }

(* The stretches of the clock that read the bytes from line0, column0 to
   line1, column1 of file (all of them: a file read twice is there twice) *)
let stretches t file line0 column0 line1 column1 text_of =
  match text_of file with
  | None -> []
  | Some data ->
    let p0 = byte_at data (line_start data line0) column0
    and p1 = byte_at data (line_start data line1) column1 in
    let within = Js.Ints.create 8 in (* version → p0, p1 in the text of that version *)
    let version = ref (-1) and q0 = ref 0 and q1 = ref 0 in (* those of the entry before *)
    let out = ref [] in
    (* (the entries of the file that may read the range, of each of its
       numbers: by the buckets of the bytes from the range back by
       long_bytes, in the text of each version; those that read more, and
       the last of the log (its end unknown) -- not all of them: a book in
       one file has hundreds of thousands, its macros read again from their
       definitions, at each update of the caret) *)
    let candidates f fe =
      let out = ref [] and nb = Dynarray.length fe.buckets in
      Js.Ints.iter (fun version _ ->
          let back p = match t.edits with Some edits -> Edits.backward edits file version p | None -> p in
          let q0 = back p0 and q1 = back p1 in
          if q0 <> inf then begin
            let lo = Int.max 0 ((q0 - long_bytes) / bucket_bytes) and hi = if q1 = inf then nb - 1 else Int.min (nb - 1) (q1 / bucket_bytes) in
            for b = lo to hi do
              Dynarray.iter (fun i -> if u32 t.clock (20 * i + 16) = version then out := i :: !out) (Dynarray.get fe.buckets b)
            done
          end)
        fe.versions;
      Dynarray.iter (fun i -> out := i :: !out) fe.long;
      let last = t.n_log - 1 in
      if last >= 0 && entry_file t last = f && not (List.mem last !out) then out := last :: !out;
      !out in
    let entries = ref [] in
    Array.iteri (fun f name ->
        if Js.Str.equal name file && f < Dynarray.length t.by_file then
          entries := candidates f (Dynarray.get t.by_file f) :: !entries) t.files;
    let entries = List.sort_uniq Int.compare (List.concat !entries) in
    List.iter (fun i -> begin
          let e = entry t i in
          let end_ = entry_end t i in
          (* (in the text the entry was read in) *)
          if e.version <> !version then begin
            version := e.version;
            match Js.Ints.find_opt within e.version with
            | Some (a, b) -> q0 := a; q1 := b
            | None ->
              q0 := offset_in t i p0; q1 := offset_in t i p1;
              Js.Ints.replace within e.version (!q0, !q1)
          end;
          let q0 = !q0 and q1 = !q1 in
          let at q = if q = inf then inf else e.clock + (q - e.offset) in
          let from = Int.max e.clock (at q0) and to_ = Int.min end_ (at q1) in
          if from < to_ || (from = to_ && from >= e.clock && from < end_) then
            out := { lo = e.clock; hi = end_; from; to_ } :: !out
        end) entries;
    List.rev !out

(* The tag standing for a glyph in the stretch [lo, hi): its own, or that
   of the innermost macro call in it; -1 if none *)
let effective t (g : glyph) lo hi =
  if g.tag >= lo && g.tag < hi then g.tag
  else
    let rec up c =
      if c > 0 && c < t.n_calls then
        let call = call t c in
        if call.tag >= lo && call.tag < hi then call.tag else up call.parent
      else -1 in
    up g.context

let utf8_length chars from to_ =
  Brr.Tarray.length (Js.encode (Jstr.concat (Array.to_list (Array.sub chars from (to_ - from)))))

let letter = Js.re ~flags:"u" {|\p{L}|@|}
let is_letter = function Some c -> Js.test letter c | None -> Js.test letter Jstr.empty

let rect_at (g : glyph) x = { x0 = x; x1 = x; y0 = g.y0; y1 = g.y1 }

(* The caret on the name of a macro called there (\testmacro{alpha}):
   before all that the call made, its arguments too, which the glyphs made
   by its definition would otherwise come before (they are placed at the
   call); just after a name with no arguments, after all it made *)
let call_caret t pages stretches data line column =
  match data with
  | None -> None
  | Some data ->
    let chars = line_chars data line in
    let c i = char_at chars i in
    let is c' s = match c' with Some x -> Js.Str.equal x (Jstr.v s) | None -> false in
    (* The control sequence around column, [from, to_) in columns: on its
       backslash, in its name, or just after it *)
    let from = ref column in
    while !from > 0 && is_letter (c (!from - 1)) do decr from done;
    let found =
      if is (c (!from - 1)) "\\" then (decr from; true)
      else if is (c column) "\\" then (from := column; true)
      else false in
    if not found then None
    else begin
      let from = !from in
      let n = Array.length chars in
      let to_ = ref (from + 1) in
      while !to_ < n && Js.test letter chars.(!to_) do incr to_ done;
      if !to_ = from + 1 && !to_ < n then incr to_; (* \, \\ ... *)
      let to_ = !to_ in
      if column > to_ then None
      else begin
        (* just after the name: arguments follow, or the caret goes after *)
        let after = column = to_ && not (is (c to_) "{" || is (c to_) "[") in
        (* The end of its arguments on the line ({...} and [...] after it) *)
        let args = ref to_ in
        (try
           while true do
             let k = ref !args in
             while is (c !k) " " do incr k done;
             let close = if is (c !k) "{" then "}" else if is (c !k) "[" then "]" else raise Exit in
             let opening = chars.(!k) in
             let depth = ref 0 and j = ref !k and stop = ref false in
             while not !stop && !j < n do
               if is (c !j) "\\" then incr j
               else if Js.Str.equal chars.(!j) opening then incr depth
               else if is (c !j) close then (decr depth; if !depth = 0 then stop := true);
               if not !stop then incr j
             done;
             if !j >= n then raise Exit;
             args := !j + 1
           done
         with Exit -> ());
        let rec over_stretches = function
          | [] -> None
          | { lo; hi; from = target; _ } :: rest ->
            (* (tags count bytes) *)
            let call = target - utf8_length chars from column in
            if call < lo || call >= hi then over_stretches rest
            else
              let is_call c = c.tag = call in
              let rec over_pages = function
                | [] -> over_stretches rest
                | { index; glyphs } :: pages ->
                  (* the first and last glyphs made by the call (-1: none) *)
                  let first = ref (-1) and last = ref (-1) in
                  for k = 0 to Array.length glyphs - 1 do
                    let g = Array.unsafe_get glyphs k in
                    (* (the text before the call is not made by it, though
                       TeX may have it with the call: the characters
                       before a command become glyphs when the command is
                       read) *)
                    if not (g.tag >= lo && g.tag < call) && exists_outward t g.context is_call then begin
                      if !first < 0 then first := k;
                      last := k
                    end
                  done;
                  if !first < 0 && after then over_pages pages
                  else begin
                    (* No glyph has the call (LuaTeX: only the macros of the
                       distribution have their calls): the first glyph of
                       its arguments, if it shows them *)
                    if !first < 0 then begin
                      let span = utf8_length chars from !args in
                      Array.iteri (fun k (g : glyph) ->
                          if g.tag >= call && g.tag < call + span && g.tag < hi
                             && (!first < 0 || g.tag < glyphs.(!first).tag) then
                            first := k)
                        glyphs
                    end;
                    if !first < 0 then over_pages pages
                    else begin
                      let g = glyphs.(if after then !last else !first) in
                      let x = if after then g.x1 else g.x0 in
                      Some { page = index; rects = [rect_at g x]; exact = true; g = None }
                    end
                  end
              in
              over_pages pages
        in
        over_stretches stretches
      end
    end

(* The caret at line, column (behind: after the character there) *)
let caret_at ?hint ?(behind = false) t pages file line column text_of =
  let stretches = stretches t file line column line column text_of in
  match call_caret t pages stretches (text_of file) line column with
  | Some _ as at_call -> at_call
  | None ->
    (* The best glyph (k: its index in glyphs, -1 if none), its distance,
       its distance to hint, its tag less the target *)
    let best_k = ref (-1) and best_glyphs = ref [||] and best_page = ref 0
    and best_d = ref max_int and best_away = ref 0. and best_shift = ref 0 in
    List.iter (fun { lo; hi; from = target; _ } ->
        List.iter (fun { index; glyphs } ->
            for k = 0 to Array.length glyphs - 1 do
              let g = Array.unsafe_get glyphs k in
              let tg = effective t g lo hi in
              if tg >= 0 then begin
                (* a glyph after the target is worth less than the one
                   before it at the same distance: the caret follows text *)
                let d = abs (tg - target) * 2 + (if tg > target then 1 else 0) in
                if d <= !best_d then begin
                  let away = match hint with Some h -> hint_distance h index g | None -> 0. in
                  if !best_k < 0 || d < !best_d || away < !best_away then begin
                    best_k := k; best_glyphs := glyphs; best_page := index;
                    best_d := d; best_away := away; best_shift := tg - target
                  end
                end
              end
            done)
          pages)
      stretches;
    if !best_k < 0 then None
    else
      let page = !best_page and g = !best_glyphs.(!best_k) and best_shift = !best_shift in
      let after = best_shift < 0 in
      (* exact: at the glyph of the character, or just after the one before
         it (d 2: the end of a word), or only spaces between them in the
         text (TeX makes one space of them, or none at the end of a line)
         (in characters: the tags count bytes) *)
      let x = if after || (behind && best_shift = 0) then g.x1 else g.x0 in
      let data = text_of file in
      let shift = match data with
        | Some data -> shift_in data (byte_at data (line_start data line) column) best_shift
        | None -> best_shift in
      let exact = shift = 0 || shift = -1 || spaces_only data line column shift in
      Some { page; rects = [rect_at g x]; exact; g = Some g }

(* The offset in file (the text last sent) of the character of tag, or -1
   (another file, replaced by an edit) *)
(* The offset in file of tag in the entry i *)
let offset_in_entry t i tag file =
  if i < 0 then -1
  else
    let e = entry t i in
    if e.file >= 0 && e.file < Array.length t.files && Js.Str.equal (Array.unsafe_get t.files e.file) file then begin
      let b = e.offset + (tag - e.clock) in
      match t.edits with Some edits -> Edits.forward edits file e.version b | None -> b
    end
    else -1

let offset_in_file t tag file = offset_in_entry t (entry_of t tag) tag file

(* entry_of, trying the entry hint first (that of a glyph before) *)
let entry_near t tag hint =
  if hint >= 0 && hint < t.n_log && entry_clock t hint <= tag
     && (hint + 1 = t.n_log || entry_clock t (hint + 1) > tag) then hint
  else entry_of t tag

(* The glyph of file nearest to offset there, on pages: before it rather
   than after at the same distance (the caret after it): page, glyph,
   after, distance *)
let nearest_in_file t pages file offset =
  let best_k = ref (-1) and best_glyphs = ref [||] and best_page = ref 0
  and best_distance = ref max_int and best_b = ref 0 and entry = ref (-1) in
  List.iter (fun { index; glyphs } ->
      for k = 0 to Array.length glyphs - 1 do
        let g = Array.unsafe_get glyphs k in
        entry := entry_near t g.tag !entry;
        let b = offset_in_entry t !entry g.tag file in
        if b >= 0 then begin
          let distance = abs (b - offset) * 2 + (if b >= offset then 1 else 0) in
          if distance < !best_distance then begin
            best_k := k; best_glyphs := glyphs; best_page := index;
            best_distance := distance; best_b := b
          end
        end
      done)
    pages;
  if !best_k < 0 then None
  else
    let b = !best_b in
    Some (!best_distance, !best_page, !best_glyphs.(!best_k), b < offset, abs (b - offset))

(* The caret at line, column of file: before the glyph of the character
   there, or after the glyph before it (the end of a word, of a line).
   pages: the page wanted first. The same text may be there several times
   (a macro writing its argument twice, its definition used here and
   there): of the glyphs as near the place, the one nearest hint (where the
   caret was, or a click), else the first.

   A blank or the end of a line placed nowhere exactly (minted's code: the
   code typeset is that of minted's file, whose spaces and line ends may
   have no place in the sources): after the nearest character before it
   that is placed, else before the next one, over blanks only; at the start
   of a line, the end of the line before. Not the text the stretch was read
   with, which may be elsewhere (the end of the paragraph before the
   listing, the page before a float). *)
let caret ?hint t pages file line column text_of =
  let found = caret_at ?hint t pages file line column text_of in
  let exact = function Some { exact = true; _ } as c -> c | _ -> None in
  match found with
  | Some { exact = true; _ } -> found
  | _ ->
    match text_of file with
    | None -> found
    | Some data ->
      let chars = line_chars data line in
      let blank = function None -> true | Some c -> is_blank c in
      let rec first_exact = function
        | [] -> None
        | f :: rest -> (match exact (f ()) with Some _ as c -> c | None -> first_exact rest) in
      (* the nearest non-blank before (behind it), then after; then the end
         of the line before *)
      let before_blank () =
        if not (blank (char_at chars column)) then None
        else begin
          let behind =
            let k = ref (column - 1) in
            while !k >= 0 && blank (char_at chars !k) do decr k done;
            if !k >= 0 then caret_at ?hint ~behind:true t pages file line !k text_of else None in
          match exact behind with
          | Some _ as c -> c
          | None ->
            let k = ref (column + 1) in
            while !k < Array.length chars && blank (char_at chars !k) do incr k done;
            if !k < Array.length chars then exact (caret_at ?hint t pages file line !k text_of) else None
        end in
      (* (\end{minted} after the code: just after it; not an empty line) *)
      let line_before () =
        let all_blank = ref true in
        for k = 0 to Int.min column (Array.length chars) - 1 do
          if not (blank (char_at chars k)) then all_blank := false
        done;
        if line > 1 && Array.length chars > 0 && !all_blank then begin
          let before = line_chars data (line - 1) in
          let k = ref (Array.length before - 1) in
          while !k >= 0 && blank (char_at before !k) do decr k done;
          if !k >= 0 then exact (caret_at ?hint ~behind:true t pages file (line - 1) !k text_of) else None
        end else None in
      match first_exact [before_blank; line_before] with
      | Some _ as c -> c
      | None ->
        (* Else the glyph nearest in the file, if nearer there than the one
           found in the stretch (the stretch of minted's environment has the
           text before it, not the code, read later from minted's file); none
           when none was found (the preamble: no caret) *)
        match found with
        | Some { g = Some fg; _ } ->
          let offset = byte_at data (line_start data line) column in
          let near = nearest_in_file t pages file offset in
          let at = offset_in_file t fg.tag file in
          (match near with
           | Some (_, page, g, after, distance)
             when at < 0 || distance < abs (at - offset) ->
             let x = if after then g.x1 else g.x0 in
             Some { page; rects = [rect_at g x]; exact = false; g = None }
           | _ -> found)
        | _ -> found

(* The last tag of a page: of its glyphs and of the calls around them. Each
   was read before the page was shipped out (its line in the clock before),
   so a page whose last tag is before a place cannot show it. Kept by page
   while the page is the same (the pages before a change stay, and so do
   the calls their contexts name) *)
let last_tag t index (p : page_tags) =
  match if index < Dynarray.length t.page_last then Dynarray.get t.page_last index else None with
  | Some (p', last) when p' == p -> last
  | _ ->
    let last = ref 0 in
    let i = ref 0 in
    while !i < Array.length p.runs do
      last := Int.max !last p.runs.(!i + 1);
      i := !i + 2
    done;
    Array.iter (fun c0 -> ignore (exists_outward t c0 (fun call -> last := Int.max !last (call.tag + 1); false))) p.contexts;
    while Dynarray.length t.page_last <= index do Dynarray.add_last t.page_last None done;
    Dynarray.set t.page_last index (Some (p, !last));
    !last

(* Whether a page shows the places of stretches iv (from first): a tag of
   them, or a macro call made in them (not when the page is before them:
   see last_tag) *)
let shows t iv first index page =
  match page with
  | Some ({ runs; contexts } as p) when last_tag t index p > first ->
    let hit lo hi = List.exists (fun s -> lo < s.to_ && s.from < hi) iv in
    let hit_call call = hit call.tag (call.tag + 1) in
    let found = ref false in
    let i = ref 0 in
    while not !found && !i < Array.length runs do
      found := hit runs.(!i) runs.(!i + 1);
      i := !i + 2
    done;
    Array.iter (fun c0 -> if not !found then found := exists_outward t c0 hit_call) contexts;
    !found
  | _ -> false

let first_of iv = List.fold_left (fun m s -> Int.min m s.from) max_int iv

(* The pages showing lines line0 to line1 of file *)
let pages_of t (pages : page_tags option array) file line0 line1 text_of =
  let iv = stretches t file line0 0 (line1 + 1) 0 text_of in
  if List.is_empty iv then []
  else begin
    let first = first_of iv in
    let out = ref [] in
    Array.iteri (fun index page -> if shows t iv first index page then out := index :: !out) pages;
    List.rev !out
  end

(* The page showing line of file nearest to current (the lower of two as
   near), searched outwards from it *)
let page_near t (pages : page_tags option array) file line current text_of =
  let iv = stretches t file line 0 (line + 1) 0 text_of in
  if List.is_empty iv then None
  else begin
    let first = first_of iv and n = Array.length pages in
    let current = Int.max 0 current in
    let at i = i >= 0 && i < n && shows t iv first i pages.(i) in
    let rec go d =
      if current - d < 0 && current + d >= n then None
      else if at (current - d) then Some (current - d)
      else if d > 0 && at (current + d) then Some (current + d)
      else go (d + 1) in
    go 0
  end

(* The rectangles of the glyphs from line0, column0 to line1, column1 of
   file on a page, consecutive ones on a line merged *)
let range_rects t (glyphs : glyph array) file line0 column0 line1 column1 text_of =
  let iv = stretches t file line0 column0 line1 column1 text_of in
  if List.is_empty iv then []
  else begin
    let in_range tg = List.exists (fun s -> tg >= s.from && tg < s.to_) iv in
    let in_range_call c = in_range c.tag in
    let rects = ref [] and open_ = ref false and baseline = ref 0. in
    Array.iter (fun (g : glyph) ->
        let selected = in_range g.tag
                       || exists_outward t g.context in_range_call in
        if not selected then open_ := false
        else begin
          let h = g.y1 -. g.y0 in
          match !rects with
          | last :: rest when !open_ && Float.abs (g.baseline -. !baseline) < 0.1 *. h
                              && g.x0 >= last.x0 -. 1. && g.x0 <= last.x1 +. h ->
            rects := { x0 = Float.min last.x0 g.x0; x1 = Float.max last.x1 g.x1;
                       y0 = Float.min last.y0 g.y0; y1 = Float.max last.y1 g.y1 } :: rest
          | _ ->
            rects := { x0 = g.x0; x1 = g.x1; y0 = g.y0; y1 = g.y1 } :: !rects;
            open_ := true;
            baseline := g.baseline
        end)
      glyphs;
    List.rev !rects
  end

(* The JavaScript class of ui/tags.js: new Tags(resolve, edits), its OCaml
   value in _ml *)

(* The stack of a glyph (Ctrl-click in the pages): its tag, the macro calls
   it was made in, innermost first, then the places that read the file of
   the outermost (\input) *)
type frame_kind = Glyph | Call | Input
type frame = { kind : frame_kind; tag : int; file : Jstr.t option; offset : int; at : place option }

let frame t kind tag text_of =
  let i = if tag > 0 then entry_of t tag else -1 in
  let file, offset = if i < 0 then None, -1 else file_of t (entry t i), offset_of t i tag in
  { kind; tag; file; offset; at = place t tag text_of }

let stack t (g : glyph) text_of =
  let calls =
    let rec go c depth acc =
      if depth > 256 || c <= 0 || c >= t.n_calls then List.rev acc
      else go (call t c).parent (depth + 1) (frame t Call (call t c).tag text_of :: acc) in
    go g.context 0 [] in
  let own = frame t Glyph g.tag text_of in
  let last = List.fold_left (fun last (f : frame) -> if f.tag > 0 then f.tag else last) g.tag calls in
  let rec inputs tag depth acc =
    if depth > 64 || tag <= 0 then List.rev acc
    else
      let i = entry_of t tag in
      if i < 0 then List.rev acc
      else
        let parent = (entry t i).parent in
        if parent <= 0 || parent >= tag then List.rev acc
        else inputs parent (depth + 1) (frame t Input parent text_of :: acc) in
  (own :: calls) @ inputs last 0 []

let nearest (glyphs : glyph array) x y =
  Array.fold_left (fun best g ->
      let d = box_distance g x y in
      match best with Some (_, bd) when bd <= d -> best | _ -> Some (g, d)) None glyphs
  |> Option.map fst
