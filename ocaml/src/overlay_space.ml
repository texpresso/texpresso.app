(* The spaces of the overlay (overlay.ml): those TeX keeps, the width of
   those of a line, and the lines kept as wide (justify) *)

open Overlay_types
open Dvi_patch

let v = Jstr.v

(* The environments whose spaces TeX keeps (when the page does not tell)
   (flag g: for matchAll, which leaves its lastIndex alone) *)
let verbatim_re = Js.re ~flags:"g" {|\\(begin|end)\{(verbatim\*?|Verbatim\*?|BVerbatim|LVerbatim|lstlisting|minted|alltt)\}|}
let lookback = 20000 (* characters of the text searched for them *)
let max_lines = 12 (* lines of the page searched for spaces kept or not *)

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
let literal_spaces (record : record) (base : text) (g0 : glyph) at =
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

(* The width of a space on the line of g0, in DVI units, as TeX set it
   (its glue stretched or shrunk): the mean of the gaps between glyphs of
   its font one space apart in the text (base), else the font's *)
let line_space (record : record) (base : text) (g0 : glyph) (font : font) s =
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
let justify ~font (record : record) base s (edited : place list) cuts =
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
          let f = font (space_font u w) in
          let sf = float (space_factor line i) in
          let model = Option.map (fun f ->
              let sp, st, sh, ex = f.glue in
              (sp +. (if sf >= 2000. then ex else 0.), st *. sf /. 1000., sh *. 1000. /. sf), (sp, st, sh)) f in
          gaps := (w, gap, model) :: !gaps
        end
      done;
      let gaps = List.rev !gaps in
      if d <> 0. && others >= 2 && not (List.is_empty gaps) then begin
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
