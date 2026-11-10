(* Tags: the places in the sources of the glyphs of the preview, exactly,
   from the input clock of the engine (engine/src/rmain.c).

   Each character the engine reads gets a position of its clock, a tag; the
   XDV carries the tags of the glyphs (renderer/xdv.js: page.tagged). The
   engine posts the log of the clock on three channels (CHAN_CLOCK,
   CHAN_FILES, CHAN_CALLS in rmain.c), which grow and roll back like the
   XDV:
   - the log: an entry (clock, file, offset, parent, version) wherever the
     positions stop following the bytes of a file: a line of a file takes as
     many positions as its bytes, and a character of a line is the position
     of the line plus its index in the line (in code points); version: that
     of the texts it was read in, its offsets moved with the edits since
     (edits.ml);
   - the names of the files, by serial;
   - the contexts of the macro calls, (parent, tag): a glyph made by a
     macro of the distribution is placed at the call made in the sources.

     let tags = Tags.create ~resolve ~edits   (* resolve name: the path of a file of the clock *)
     Tags.update tags clock files calls      (* the bytes of the channels *)
     Tags.source_at tags glyphs x y text_of  (* → { file; line; column } or None *)
     Tags.source_at ~caret:true ...          (* between characters *)
     Tags.caret tags pages file line column text_of ~hint  (* → { page; rects } or None *)
                                             (* hint: { page; x; y }, of the glyphs
                                                as good, the one nearest it *)
     Tags.range_rects tags glyphs file ... text_of  (* → rects *)
     Tags.pages_of tags pages file line0 line1 text_of  (* → indices of the pages *)

   Positions are lines from 1 and columns in code points from 0. Files are
   named by their paths (resolve: the name TeX was given, \input{chapter},
   to that of the project, chapter.tex). text_of path gives the bytes
   (UTF-8) of a file of the project as last sent to the engine, or None;
   glyphs are those of a page, pages [{ index; glyphs }] (caret) or the
   pages of the scanner (pages_of, renderer/xdv.js: page.tags).

   (A port of ui/tags.js.) *)

let inf = Edits.inf

type bytes = Brr.Tarray.uint8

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
type page_tags = { runs : int array; contexts : int array }

let nl = 10

let get = Js.byte

(* The byte at which line (from 1) of data starts *)
let line_start data line =
  let n = Brr.Tarray.length data in
  let start = ref 0 and l = ref 1 in
  while !l < line && !start < n do
    if get data !start = nl then incr l;
    incr start
  done;
  !start

(* The characters of a line of a text (UTF-8 bytes) *)
let line_chars data line : Jstr.t array =
  let start = line_start data line in
  let n = Brr.Tarray.length data in
  let end_ = ref start in
  while !end_ < n && get data !end_ <> nl && get data !end_ <> 13 do incr end_ done;
  Js.chars (Js.decode (Brr.Tarray.sub ~start ~stop:!end_ data))

let u32 b i = get b i lor (get b (i + 1) lsl 8) lor (get b (i + 2) lsl 16) lor (get b (i + 3) lsl 24)
let i32 = u32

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

let is_blank c = Jstr.equal c Jstr.sp || Jstr.equal c (Jstr.v "\t")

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

type t = {
  resolve : Jstr.t -> Jstr.t;
  edits : Edits.t option;
  mutable log : entry array;
  mutable files : Jstr.t array;
  mutable calls : call array;
  mutable end_ : int; (* the end of the clock: past the last entry, unknown (inf) *)
}

let update t clock files calls =
  let n = Brr.Tarray.length clock / 20 in
  let oldest = ref inf in
  t.log <- Array.init n (fun k ->
      let i = 20 * k in
      let e = { clock = u32 clock i; file = i32 clock (i + 4); offset = u32 clock (i + 8);
                parent = u32 clock (i + 12); version = u32 clock (i + 16) } in
      if e.version < !oldest then oldest := e.version;
      e);
  t.files <-
    (if Brr.Tarray.length files = 0 then [||]
     else
       let names = Array.of_list (Jstr.cuts ~sep:(Jstr.v "\000") (Js.decode files)) in
       Array.map t.resolve (Array.sub names 0 (Array.length names - 1)));
  t.calls <- Array.init (Brr.Tarray.length calls / 8) (fun k ->
      { parent = u32 calls (8 * k); tag = u32 calls (8 * k + 4) });
  t.end_ <- inf;
  (* (the entries posted later are read in the versions from the engine's
     now on) *)
  match t.edits with
  | Some edits when Array.length t.log > 0 -> Edits.prune edits !oldest
  | _ -> ()

let create ?(resolve = Fun.id) ?edits () =
  let empty = Brr.Tarray.create Brr.Tarray.Uint8 0 in
  let t = { resolve; edits; log = [||]; files = [||]; calls = [||]; end_ = inf } in
  update t empty empty empty;
  t

let empty t = Array.length t.log = 0

let entry_end t i = if i + 1 < Array.length t.log then t.log.(i + 1).clock else t.end_

(* The file of the entry i, or None (undefined) *)
let file_of t (e : entry) = if e.file >= 0 && e.file < Array.length t.files then Some t.files.(e.file) else None

(* The entry of the log for tag *)
let entry_of t tag =
  let lo = ref 0 and hi = ref (Array.length t.log) in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if t.log.(mid).clock <= tag then lo := mid + 1 else hi := mid
  done;
  !lo - 1

let path f = Jstr.to_string f

(* The offset of tag, in the entry i, in version target of its file (the
   last sent by default): -1 if an edit replaced it. A character of a line
   is at the offset of the line plus its column. *)
let offset_of ?(target = inf) t i tag =
  let e = t.log.(i) in
  let b = e.offset + (tag - e.clock) in
  match t.edits, file_of t e with
  | Some edits, Some file -> Edits.forward ~target edits (path file) e.version b
  | _ -> b

(* The offset in the text of the entry i of an offset of the text last
   sent: that of the first byte from it on that it has *)
let offset_in t i offset =
  let e = t.log.(i) in
  match t.edits, file_of t e with
  | Some edits, Some file -> Edits.backward edits (path file) e.version offset
  | _ -> offset

(* The place of tag in a file of the project, or None *)
let place t tag text_of =
  if tag = 0 then None
  else
    let i = entry_of t tag in
    if i < 0 then None
    else
      match file_of t t.log.(i) with
      | None -> None
      | Some file ->
        match text_of file with
        | None -> None
        | Some data ->
          let b = offset_of t i tag in
          if b < 0 then None
          else begin
            let start = ref (min b (Brr.Tarray.length data)) in
            while !start > 0 && get data (!start - 1) <> nl && get data (!start - 1) <> 13 do decr start done;
            let line = ref 1 in
            for k = 0 to !start - 1 do if get data k = nl then incr line done;
            Some { file; line = !line; column = code_points data !start b }
          end

(* The contexts of the macro calls from c outwards, while f is None: the
   first Some *)
let rec outward t c f =
  if c > 0 && c < Array.length t.calls then
    match f t.calls.(c) with None -> outward t t.calls.(c).parent f | found -> found
  else None

(* The place of a glyph: of its tag, or of the innermost macro call made in
   the project (the text made by macros of the distribution) *)
let place_of_glyph t (g : glyph) text_of =
  match place t g.tag text_of with
  | Some _ as found -> found
  | None -> outward t g.context (fun call -> place t call.tag text_of)

(* The source of the glyph nearest to a point of a page (in bp). With caret,
   the place of a caret there: after the character of the glyph when the
   point is on its right half (a glyph of the text itself, not made by a
   macro) *)
let source_at ?(caret = false) t (glyphs : glyph array) x y text_of =
  let order = Array.mapi (fun i g -> (box_distance g x y, i)) glyphs in
  Array.stable_sort (fun (a, _) (b, _) -> compare a b) order;
  let n = min 64 (Array.length order) in
  let rec go k =
    if k >= n then None
    else
      let g = glyphs.(snd order.(k)) in
      match place_of_glyph t g text_of with
      | None -> go (k + 1)
      | Some found ->
        if caret && x > (g.x0 +. g.x1) /. 2. && place t g.tag text_of <> None then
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
    let within = Hashtbl.create 8 in (* version → p0, p1 in the text of that version *)
    let out = ref [] in
    Array.iteri (fun i (e : entry) ->
        match file_of t e with
        | Some f when Jstr.equal f file ->
          let end_ = entry_end t i in
          (* (in the text the entry was read in) *)
          let q0, q1 =
            match Hashtbl.find_opt within e.version with
            | Some q -> q
            | None ->
              let q = (offset_in t i p0, offset_in t i p1) in
              Hashtbl.replace within e.version q;
              q
          in
          let at q = if q = inf then inf else e.clock + (q - e.offset) in
          let from = max e.clock (at q0) and to_ = min end_ (at q1) in
          if from < to_ || (from = to_ && from >= e.clock && from < end_) then
            out := { lo = e.clock; hi = end_; from; to_ } :: !out
        | _ -> ())
      t.log;
    List.rev !out

(* The tag standing for a glyph in the stretch [lo, hi): its own, or that
   of the innermost macro call in it; None if none *)
let effective t (g : glyph) lo hi =
  if g.tag >= lo && g.tag < hi then Some g.tag
  else outward t g.context (fun call -> if call.tag >= lo && call.tag < hi then Some call.tag else None)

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
    let is c' s = match c' with Some x -> Jstr.equal x (Jstr.v s) | None -> false in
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
               else if Jstr.equal chars.(!j) opening then incr depth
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
              let rec over_pages = function
                | [] -> over_stretches rest
                | { index; glyphs } :: pages ->
                  let first = ref None and last = ref None in
                  Array.iter (fun (g : glyph) ->
                      (* (the text before the call is not made by it, though
                         TeX may have it with the call: the characters
                         before a command become glyphs when the command is
                         read) *)
                      if not (g.tag >= lo && g.tag < call) then
                        let made = outward t g.context (fun c -> if c.tag = call then Some () else None) in
                        if made <> None then begin
                          if !first = None then first := Some g;
                          last := Some g
                        end)
                    glyphs;
                  if !first = None && after then over_pages pages
                  else begin
                    (* No glyph has the call (LuaTeX: only the macros of the
                       distribution have their calls): the first glyph of
                       its arguments, if it shows them *)
                    if !first = None then begin
                      let span = utf8_length chars from !args in
                      Array.iter (fun (g : glyph) ->
                          if g.tag >= call && g.tag < call + span && g.tag < hi
                             && (match !first with None -> true | Some f -> g.tag < f.tag) then
                            first := Some g)
                        glyphs
                    end;
                    match !first with
                    | None -> over_pages pages
                    | Some first ->
                      let g = if after then Option.get !last else first in
                      let x = if after then g.x1 else g.x0 in
                      Some { page = index; rects = [rect_at g x]; exact = true; g = None }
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
    let best = ref None in
    List.iter (fun { lo; hi; from = target; _ } ->
        List.iter (fun { index; glyphs } ->
            Array.iter (fun g ->
                match effective t g lo hi with
                | None -> ()
                | Some tg ->
                  (* a glyph after the target is worth less than the one
                     before it at the same distance: the caret follows text *)
                  let d = abs (tg - target) * 2 + (if tg > target then 1 else 0) in
                  let skip = match !best with Some (bd, _, _, _, _, _) -> d > bd | None -> false in
                  if not skip then begin
                    let away = match hint with Some h -> hint_distance h index g | None -> 0. in
                    match !best with
                    | Some (bd, baway, _, _, _, _) when not (d < bd || away < baway) -> ()
                    | _ -> best := Some (d, away, index, g, tg < target, tg - target)
                  end)
              glyphs)
          pages)
      stretches;
    match !best with
    | None -> None
    | Some (_, _, page, g, after, best_shift) ->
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

(* The offset in file (the text last sent) of the character of tag, or None
   (another file, replaced by an edit) *)
let offset_in_file t tag file =
  let i = entry_of t tag in
  if i < 0 then None
  else match file_of t t.log.(i) with
    | Some f when Jstr.equal f file -> let b = offset_of t i tag in if b < 0 then None else Some b
    | _ -> None

(* The glyph of file nearest to offset there, on pages: before it rather
   than after at the same distance (the caret after it): page, glyph,
   after, distance *)
let nearest_in_file t pages file offset =
  let best = ref None in
  List.iter (fun { index; glyphs } ->
      Array.iter (fun (g : glyph) ->
          match offset_in_file t g.tag file with
          | None -> ()
          | Some b ->
            let distance = abs (b - offset) * 2 + (if b >= offset then 1 else 0) in
            match !best with
            | Some (d, _, _, _, _) when not (distance < d) -> ()
            | _ -> best := Some (distance, index, g, b < offset, abs (b - offset)))
        glyphs)
    pages;
  !best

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
        for k = 0 to min column (Array.length chars) - 1 do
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
             when (match at with None -> true | Some at -> distance < abs (at - offset)) ->
             let x = if after then g.x1 else g.x0 in
             Some { page; rects = [rect_at g x]; exact = false; g = None }
           | _ -> found)
        | _ -> found

(* The pages showing lines line0 to line1 of file: those with a tag of
   them, or a macro call made in them *)
let pages_of t (pages : page_tags option array) file line0 line1 text_of =
  let iv = stretches t file line0 0 (line1 + 1) 0 text_of in
  if iv = [] then []
  else begin
    let hit lo hi = List.exists (fun s -> lo < s.to_ && s.from < hi) iv in
    let out = ref [] in
    Array.iteri (fun index page ->
        let { runs; contexts } = match page with Some p -> p | None -> { runs = [||]; contexts = [||] } in
        let found = ref false in
        let i = ref 0 in
        while not !found && !i < Array.length runs do
          found := hit runs.(!i) runs.(!i + 1);
          i := !i + 2
        done;
        Array.iter (fun c0 ->
            if not !found then
              found := outward t c0 (fun call -> if hit call.tag (call.tag + 1) then Some () else None) <> None)
          contexts;
        if !found then out := index :: !out)
      pages;
    List.rev !out
  end

(* The rectangles of the glyphs from line0, column0 to line1, column1 of
   file on a page, consecutive ones on a line merged *)
let range_rects t (glyphs : glyph array) file line0 column0 line1 column1 text_of =
  let iv = stretches t file line0 column0 line1 column1 text_of in
  if iv = [] then []
  else begin
    let in_range tg = List.exists (fun s -> tg >= s.from && tg < s.to_) iv in
    let rects = ref [] and open_ = ref false and baseline = ref 0. in
    Array.iter (fun (g : glyph) ->
        let selected = in_range g.tag
                       || outward t g.context (fun c -> if in_range c.tag then Some () else None) <> None in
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
let of_js v : t = Obj.magic (Jv.get v "_ml")

let int = Jv.to_int and num = Jv.to_float
let inf_of v = Js.of_int_inf inf v

(* The glyphs of a page (renderer/xdv.js: page.tagged), converted once per
   array *)
let glyph_cache = lazy (Jv.new' (Jv.get Jv.global "WeakMap") [||])
let glyphs_of (v : Jv.t) : glyph array =
  let cache = Lazy.force glyph_cache in
  let cached = Jv.call cache "get" [| v |] in
  if not (Jv.is_undefined cached) then Obj.magic cached
  else begin
    let g = Jv.to_array (fun g ->
        { x0 = num (Jv.get g "x0"); x1 = num (Jv.get g "x1"); y0 = num (Jv.get g "y0");
          y1 = num (Jv.get g "y1");
          baseline = (let b = Jv.get g "baseline" in if Jv.is_undefined b then nan else num b);
          tag = int (Jv.get g "tag"); context = int (Jv.get g "context") }) v in
    ignore (Jv.call cache "set" [| v; Jv.repr g |]);
    g
  end

let glyph_of v = { x0 = num (Jv.get v "x0"); x1 = num (Jv.get v "x1"); y0 = num (Jv.get v "y0");
                   y1 = num (Jv.get v "y1"); baseline = nan;
                   tag = int (Jv.get v "tag"); context = int (Jv.get v "context") }

let text_of_js f path =
  let v = Jv.apply f [| Jv.of_jstr path |] in
  if Js.truthy v then Some (Brr.Tarray.of_jv v) else None

let rect_to_js (r : rect) =
  Jv.obj [| "x0", Jv.of_float r.x0; "x1", Jv.of_float r.x1; "y0", Jv.of_float r.y0; "y1", Jv.of_float r.y1 |]

let place_to_js = Js.nullable (fun (p : place) ->
    Jv.obj [| "file", Jv.of_jstr p.file; "line", Jv.of_int p.line; "column", Jv.of_int p.column |])

let exports =
  let constructor = Jv.callback ~arity:2 (fun resolve edits ->
      let resolve = if Jv.is_undefined resolve then None
        else Some (fun name -> Jv.to_jstr (Jv.apply resolve [| Jv.of_jstr name |])) in
      let edits = if Js.truthy edits then Some (Edits.of_js edits) else None in
      let t = create ?resolve ?edits () in
      (* log, files and calls as JavaScript arrays, made once per update *)
      let js = ref None in
      let arrays () = match !js with
        | Some a -> a
        | None ->
          let a = (Jv.of_array (fun (e : entry) ->
              Jv.obj [| "clock", Jv.of_int e.clock; "file", Jv.of_int e.file; "offset", Jv.of_int e.offset;
                        "parent", Jv.of_int e.parent; "version", Jv.of_int e.version |]) t.log,
                   Jv.of_array Jv.of_jstr t.files,
                   Jv.of_array (fun (c : call) -> Jv.obj [| "parent", Jv.of_int c.parent; "tag", Jv.of_int c.tag |]) t.calls) in
          js := Some a; a in
      let pages_js v = Jv.to_list (fun p ->
          { index = int (Jv.get p "index"); glyphs = glyphs_of (Jv.get p "glyphs") }) v in
      let hint_js v = if not (Js.truthy v) then None
        else Some { page = int (Jv.get v "page"); x = num (Jv.get v "x"); y = num (Jv.get v "y") } in
      let caret_js = Js.nullable (fun (c : caret) ->
          Jv.obj [| "page", Jv.of_int c.page; "rects", Jv.of_list rect_to_js c.rects; "exact", Jv.of_bool c.exact |]) in
      let o = Jv.obj [|
          "_ml", Jv.repr t;
          "update", Jv.callback ~arity:3 (fun clock files calls ->
              update t (Brr.Tarray.of_jv clock) (Brr.Tarray.of_jv files) (Brr.Tarray.of_jv calls);
              js := None; Jv.undefined);
          "entryEnd", Jv.callback ~arity:1 (fun i -> inf_of (entry_end t (int i)));
          "entryOf", Jv.callback ~arity:1 (fun tag -> Jv.of_int (entry_of t (int tag)));
          "offsetOf", Jv.callback ~arity:3 (fun i tag target ->
              let target = if Jv.is_undefined target then inf else Js.to_int_inf inf target in
              inf_of (offset_of ~target t (int i) (int tag)));
          "offsetIn", Jv.callback ~arity:2 (fun i offset -> inf_of (offset_in t (int i) (int offset)));
          "place", Jv.callback ~arity:2 (fun tag f -> place_to_js (place t (int tag) (text_of_js f)));
          "placeOfGlyph", Jv.callback ~arity:2 (fun g f -> place_to_js (place_of_glyph t (glyph_of g) (text_of_js f)));
          "sourceAt", Jv.callback ~arity:5 (fun glyphs x y f opts ->
              let caret = Js.truthy opts && Js.truthy (Jv.get opts "caret") in
              place_to_js (source_at ~caret t (glyphs_of glyphs) (num x) (num y) (text_of_js f)));
          "caret", Jv.callback ~arity:6 (fun pages file line column f hint ->
              caret_js (caret ?hint:(hint_js hint) t (pages_js pages) (Jv.to_jstr file) (int line) (int column)
                          (text_of_js f)));
          "pagesOf", Jv.callback ~arity:5 (fun pages file line0 line1 f ->
              let pages = Jv.to_array (fun p ->
                  let tags = Jv.get p "tags" in
                  if not (Js.truthy tags) then None
                  else Some { runs = Jv.to_array int (Jv.get tags "runs");
                              contexts = Jv.to_array int (Jv.get tags "contexts") }) pages in
              Jv.of_list Jv.of_int (pages_of t pages (Jv.to_jstr file) (int line0) (int line1) (text_of_js f)));
          "rangeRects", Jv.callback ~arity:7 (fun glyphs file line0 column0 line1 column1 f ->
              Jv.of_list rect_to_js (range_rects t (glyphs_of glyphs) (Jv.to_jstr file) (int line0) (int column0)
                                       (int line1) (int column1) (text_of_js f)));
        |] in
      Js.getter o "empty" (fun () -> Jv.of_bool (empty t));
      Js.getter o "log" (fun () -> let l, _, _ = arrays () in l);
      Js.getter o "files" (fun () -> let _, f, _ = arrays () in f);
      Js.getter o "calls" (fun () -> let _, _, c = arrays () in c);
      o) in
  Jv.obj [| "Tags", constructor |]
