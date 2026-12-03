(* (see source_text.mli) *)

type t = {
  length : int;
  get : int -> int;
  sub : int -> int -> Brr.Tarray.uint8;
  line_start : int -> int;
  line_of : int -> int;
}

let nl = 10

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
let bytes_line_start data line =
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

let bytes_line_of data offset =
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


let of_bytes_ : (Brr.Tarray.uint8, t) Weak_map.t Lazy.t = lazy (Weak_map.create ())
let of_bytes data =
  Weak_map.find_or_add (Lazy.force of_bytes_) data (fun data ->
      let length = Brr.Tarray.length data in
      { length; get = (fun i -> if i >= 0 && i < length then Js.byte data i else -1);
        sub = (fun a b -> Brr.Tarray.sub ~start:(Int.max 0 a) ~stop:(Int.min length b) data);
        line_start = bytes_line_start data; line_of = bytes_line_of data })
