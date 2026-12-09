(* The edits since a version are composed once, into the pieces of the text
   kept (cached), and an offset is moved with one search.

   (A port of ui/edits.js.) *)

(* Infinity of the offsets and versions *)
let inf = max_int

let cached = 256 (* composed edits kept *)

(* A piece of the text kept: the bytes [from, to_) of the text before are at
   [at] in the text after ([to_] may be [inf]: up to the end) *)
type piece = { from : int; to_ : int; at : int }

(* [at + (to_ - from)], the end of a piece in the text after *)
let piece_end p = if p.to_ = inf then inf else p.at + (p.to_ - p.from)

(* The pieces of the text kept by the ranges of an edit, (from, to, length):
   the bytes from..to of the text before are replaced by length bytes *)
let kept ranges =
  let out = ref [] and prev = ref 0 and shift = ref 0 in
  List.iter (fun (from, to_, length) ->
      if from > !prev then out := { from = !prev; to_ = from; at = !prev + !shift } :: !out;
      shift := !shift + length - (to_ - from);
      prev := to_)
    ranges;
  Array.of_list (List.rev ({ from = !prev; to_ = inf; at = !prev + !shift } :: !out))

(* The pieces of map (from a version to a text) then of step (from that text
   to the next): from the version to the next text *)
let compose map step =
  let out = ref [] and j = ref 0 in
  let n = Array.length step in
  Array.iter (fun { from = a; to_ = b; at = c } ->
      let end_ = piece_end { from = a; to_ = b; at = c } in
      while !j < n && step.(!j).to_ <= c do incr j done;
      let k = ref !j in
      while !k < n && step.(!k).from < end_ do
        let { from = p; to_ = q; at = r } = step.(!k) in
        let x0 = Int.max c p and x1 = Int.min end_ q in
        if x0 < x1 then
          out := { from = a + (x0 - c); to_ = (if x1 = inf then inf else a + (x1 - c));
                   at = r + (x0 - p) } :: !out;
        incr k
      done)
    map;
  Array.of_list (List.rev !out)

(* The index of the first of items (in order) with end item > x *)
let search items (x : int) end_ =
  let lo = ref 0 and hi = ref (Array.length items) in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if end_ items.(mid) <= x then lo := mid + 1 else hi := mid
  done;
  !lo

type step = { version : int; kept : piece array }

(* A text: its edits, and the text last sent (the patches since not applied) *)
(* Versions v0, v1 *)
module Versions = Hashtbl.Make (struct
    type t = int * int
    let equal ((a, b) : t) (c, d) = a = c && b = d
    let hash ((a, b) : t) = (a * 65599 + b) land max_int
  end)

(* By version *)
module Starts = Hashtbl.Make (struct
    type t = int
    let equal (a : int) b = a = b
    let hash (a : int) = a land max_int
  end)

type file = {
  mutable steps : step array;
  mutable text : Brr.Tarray.uint8 option;
  mutable pending : (int * int * Brr.Tarray.uint8) list list;
  cache : piece array Versions.t; (* (v0, v1) → the pieces kept from v0 to v1 *)
  latest : (int * piece array) Starts.t; (* v0 → the last (v1, pieces) composed from it *)
}

(* By path *)
type t = {
  files : file Js.Tbl.t;
  mutable last_path : Jstr.t; (* the file looked up last (none: no file) *)
  mutable last : file;
}

let none = { steps = [||]; text = None; pending = []; cache = Versions.create 1; latest = Starts.create 1 }

let create () = { files = Js.Tbl.create 16; last_path = Jstr.empty; last = none }

(* The file of path, or none (per glyph: allocating nothing) *)
let find t path =
  if t.last != none && Js.Str.equal t.last_path path then t.last
  else
    match Js.Tbl.find_opt t.files path with
    | Some f -> t.last_path <- path; t.last <- f; f
    | None -> none

let file t path =
  let f = find t path in
  if f != none then f
  else
    let f = { steps = [||]; text = None; pending = []; cache = Versions.create 16; latest = Starts.create 16 } in
    Js.Tbl.replace t.files path f;
    f

let step f version ranges =
  if not (List.is_empty ranges) then f.steps <- Array.append f.steps [| { version; kept = kept ranges } |]

let patch t path version ranges =
  let f = file t path in
  step f version (List.map (fun (from, to_, bytes) -> (from, to_, Brr.Tarray.length bytes)) ranges);
  if Option.is_some f.text then f.pending <- f.pending @ [ranges]

(* The text last sent of f: with its patches *)
let text f =
  List.iter (fun ranges ->
      f.text <- Some (Uint8.splice (Option.get f.text) ranges))
    f.pending;
  f.pending <- [];
  f.text

let whole t path version bytes =
  let f = file t path in
  let old = text f in
  f.text <- Some bytes;
  f.pending <- [];
  match old with
  | Some old when old == bytes -> ()
  | None ->
    (* (the text before is not known: none of it is kept) *)
    f.steps <- Array.append f.steps [| { version; kept = [||] } |]
  | Some old ->
    let lo = Brr.Tarray.length old and lb = Brr.Tarray.length bytes in
    let p = ref 0 and s = ref 0 in
    while !p < lo && !p < lb && Js.byte old !p = Js.byte bytes !p do incr p done;
    while !s < lo - !p && !s < lb - !p
          && Js.byte old (lo - 1 - !s) = Js.byte bytes (lb - 1 - !s) do incr s done;
    if !p < lo || !p < lb then step f version [ (!p, lo - !s, lb - !p - !s) ]

(* The pieces kept from version to target, or None if nothing changed.
   Composed from the steps after the last composition from the same
   version, if before target (typing: one step more), else from the first:
   each step is composed once per version asked from, however many edits
   (the entries of the clock read long ago, of the first version, are
   moved with all of them). *)
let pieces t path version target =
  let { steps; cache; latest; _ } = find t path in
  let n = Array.length steps in
  if n = 0 || steps.(n - 1).version <= version then None
  else begin
    let i = search steps version (fun s -> s.version) in
    let j = if target = inf then n else search steps target (fun s -> s.version) in
    if i >= j then None
    else begin
      let v0 = steps.(i).version and v1 = steps.(j - 1).version in
      match Versions.find_opt cache (v0, v1) with
      | Some m -> Some m
      | None ->
        let k, map = match Starts.find_opt latest v0 with
          | Some (v, m) when v <= v1 -> search steps v (fun s -> s.version), m
          | _ -> i + 1, steps.(i).kept in
        let map = ref map in
        for k = k to j - 1 do map := compose !map steps.(k).kept done;
        if Versions.length cache >= cached then Versions.reset cache;
        if Starts.length latest >= cached then Starts.reset latest;
        (match Starts.find_opt latest v0 with
         | Some (v, _) when v > v1 -> ()
         | _ -> Starts.replace latest v0 (v1, !map));
        Versions.replace cache (v0, v1) !map;
        Some !map
    end
  end

let forward ?(target = inf) t path version offset =
  match pieces t path version target with
  | None -> offset
  | Some map ->
    let k = search map offset (fun m -> m.to_) in
    if k < Array.length map && map.(k).from <= offset then map.(k).at + (offset - map.(k).from)
    else -1

let backward ?(target = inf) t path version offset =
  match pieces t path version target with
  | None -> offset
  | Some map ->
    let n = Array.length map in
    let k = search map offset piece_end in
    if k = n then (if n > 0 then map.(n - 1).to_ else offset)
    else
      let { from = a; at = c; _ } = map.(k) in
      if offset >= c then a + (offset - c) else a

(* (the compositions from the versions dropped are no longer asked; the
   others stay right) *)
let prune t version =
  Js.Tbl.iter (fun _ f ->
      let k = search f.steps version (fun s -> s.version) in
      if k > 0 then begin
        f.steps <- Array.sub f.steps k (Array.length f.steps - k);
        Versions.filter_map_inplace (fun (v0, _) m -> if v0 <= version then None else Some m) f.cache;
        Starts.filter_map_inplace (fun v0 m -> if v0 <= version then None else Some m) f.latest
      end)
    t.files
