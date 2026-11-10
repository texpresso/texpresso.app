(* Edits: the edits of the texts sent to the engine, to move the places of
   the clock (tags.ml) read in a text before them to the text now.

   The texts are numbered as they are sent (textVersion, index.html), and the
   engine has the version of those it has (worker.js, tex_set_version in
   engine/src/rmain.c): each entry of its clock is posted with the version
   its text was read in. The engine reads again what an edit changes, but not
   all of it: the titles of a table of contents read back from the .toc
   before the sections are edited are not read again. A place read in
   version v moves with the edits of its file sent after v; the bytes an
   edit replaced have no place now.

   The edits since a version are composed once, into the pieces of the text
   kept (cached), and an offset is moved with one search.

     let edits = Edits.create ()
     Edits.patch edits path version ranges  (* (from, to, bytes): bytes from..to of
                                               the text sent before replaced, in order *)
     Edits.whole edits path version bytes   (* the whole text sent (the edit: what
                                               changed between the bytes kept at both ends) *)
     Edits.forward edits path version offset ~target  (* → the offset in version
                                               target (the last by default), or -1 *)
     Edits.backward edits path version offset ~target (* → the offset in version of
                                               one of target: that of the first byte
                                               kept from it on *)
     Edits.prune edits version              (* nothing of version or before is asked *)

   Offsets are in bytes; those of the clock are only near them on a line with
   characters of several bytes (columns are code points), and move as well
   unless the line is edited between the start of the line and the place.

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
        let x0 = max c p and x1 = min end_ q in
        if x0 < x1 then
          out := { from = a + (x0 - c); to_ = (if x1 = inf then inf else a + (x1 - c));
                   at = r + (x0 - p) } :: !out;
        incr k
      done)
    map;
  Array.of_list (List.rev !out)

(* The index of the first of items (in order) with end item > x *)
let search items x end_ =
  let lo = ref 0 and hi = ref (Array.length items) in
  while !lo < !hi do
    let mid = (!lo + !hi) lsr 1 in
    if end_ items.(mid) <= x then lo := mid + 1 else hi := mid
  done;
  !lo

type step = { version : int; kept : piece array }

(* A text: its edits, and the text last sent (the patches since not applied) *)
type file = {
  mutable steps : step array;
  mutable text : Brr.Tarray.uint8 option;
  mutable pending : (int * int * Brr.Tarray.uint8) list list;
}

type t = {
  files : (string, file) Hashtbl.t;
  cache : (string, piece array) Hashtbl.t; (* "path v0 v1" → the pieces kept from v0 to v1 *)
}

let create () = { files = Hashtbl.create 16; cache = Hashtbl.create 16 }

let file t path =
  match Hashtbl.find_opt t.files path with
  | Some f -> f
  | None ->
    let f = { steps = [||]; text = None; pending = [] } in
    Hashtbl.replace t.files path f;
    f

let step f version ranges =
  if ranges <> [] then f.steps <- Array.append f.steps [| { version; kept = kept ranges } |]

let patch t path version ranges =
  let f = file t path in
  step f version (List.map (fun (from, to_, bytes) -> (from, to_, Brr.Tarray.length bytes)) ranges);
  if Option.is_some f.text then f.pending <- f.pending @ [ranges]

(* The text last sent of f: with its patches *)
let text f =
  List.iter (fun ranges ->
      let old = Option.get f.text in
      let len = List.fold_left (fun len (from, to_, bytes) -> len + Brr.Tarray.length bytes - (to_ - from))
          (Brr.Tarray.length old) ranges in
      let data = Brr.Tarray.create Brr.Tarray.Uint8 len in
      let src = ref 0 and dst = ref 0 in
      List.iter (fun (from, to_, bytes) ->
          Brr.Tarray.set_tarray data ~dst:!dst (Brr.Tarray.sub ~start:!src ~stop:from old);
          dst := !dst + (from - !src);
          Brr.Tarray.set_tarray data ~dst:!dst bytes;
          dst := !dst + Brr.Tarray.length bytes;
          src := to_)
        ranges;
      Brr.Tarray.set_tarray data ~dst:!dst (Brr.Tarray.sub ~start:!src old);
      f.text <- Some data)
    f.pending;
  f.pending <- [];
  f.text

let whole t path version bytes =
  let f = file t path in
  let old = text f in
  f.text <- Some bytes;
  f.pending <- [];
  match old with
  | Some old when Jv.strict_equal (Brr.Tarray.to_jv old) (Brr.Tarray.to_jv bytes) -> ()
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

(* The pieces kept from version to target, or None if nothing changed *)
let pieces t path version target =
  match Hashtbl.find_opt t.files path with
  | None -> None
  | Some { steps; _ } ->
    let n = Array.length steps in
    if n = 0 || steps.(n - 1).version <= version then None
    else begin
      let i = search steps version (fun s -> s.version) in
      let j = if target = inf then n else search steps target (fun s -> s.version) in
      if i >= j then None
      else begin
        let key v = Printf.sprintf "%s %d %d" path steps.(i).version v in
        (* (the longest composition cached, then the steps after it) *)
        let k = ref j and map = ref None in
        while !k > i && (map := Hashtbl.find_opt t.cache (key steps.(!k - 1).version); !map = None) do
          decr k
        done;
        let map = match !map with
          | Some m -> ref m
          | None -> k := i + 1; ref steps.(i).kept in
        if Hashtbl.length t.cache > cached then Hashtbl.reset t.cache;
        while !k < j do
          map := compose !map steps.(!k).kept;
          Hashtbl.replace t.cache (key steps.(!k).version) !map;
          incr k
        done;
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

let prune t version =
  Hashtbl.iter (fun _ f ->
      let k = search f.steps version (fun s -> s.version) in
      if k > 0 then f.steps <- Array.sub f.steps k (Array.length f.steps - k))
    t.files;
  Hashtbl.reset t.cache

(* The JavaScript class of ui/edits.js: new Edits(), its OCaml value in
   _ml (tags.ml uses it) *)
let of_js v : t = Obj.magic (Jv.get v "_ml")

let exports =
  let int = Jv.to_int and path v = Jv.to_string v in
  let target v = if Jv.is_undefined v then inf else Js.to_int_inf inf v in
  let constructor = Jv.callback ~arity:1 (fun _ ->
      let t = create () in
      let ranges v = Jv.to_list (fun r ->
          (int (Jv.Jarray.get r 0), int (Jv.Jarray.get r 1), Brr.Tarray.of_jv (Jv.Jarray.get r 2))) v in
      Jv.obj [|
        "_ml", Jv.repr t;
        "patch", Jv.callback ~arity:3 (fun p version r ->
            patch t (path p) (int version) (ranges r); Jv.undefined);
        "whole", Jv.callback ~arity:3 (fun p version bytes ->
            whole t (path p) (int version) (Brr.Tarray.of_jv bytes); Jv.undefined);
        "forward", Jv.callback ~arity:4 (fun p version offset tg ->
            Js.of_int_inf inf (forward ~target:(target tg) t (path p) (int version) (int offset)));
        "backward", Jv.callback ~arity:4 (fun p version offset tg ->
            Js.of_int_inf inf (backward ~target:(target tg) t (path p) (int version) (int offset)));
        "prune", Jv.callback ~arity:1 (fun version -> prune t (Js.to_int_inf inf version); Jv.undefined);
      |]) in
  Jv.obj [| "Edits", constructor |]
