(* (see utf.mli) *)

let high c = c >= 0xD800 && c <= 0xDBFF
let low c = c >= 0xDC00 && c <= 0xDFFF
let at = Js.Str.code_at

let code_point_at s i =
  let hi = at s i in
  if high hi && i + 1 < Jstr.length s then
    let lo = at s (i + 1) in
    if low lo then (hi - 0xD800) * 0x400 + (lo - 0xDC00) + 0x10000 else hi
  else hi

(* the UTF-8 bytes of unit i (a high surrogate followed by a low one: the
   four of the pair, the low one none) *)
let bytes_of s i =
  let c = at s i in
  if c < 0x80 then 1 else if c < 0x800 then 2
  else if high c && i + 1 < Jstr.length s && low (at s (i + 1)) then 4
  else if low c && i > 0 && high (at s (i - 1)) then 0
  else 3

let utf8_length s n =
  let b = ref 0 in
  for i = 0 to n - 1 do b := !b + bytes_of s i done;
  !b

let byte_offsets s =
  let n = Jstr.length s in
  let b = Array.make (n + 1) 0 and o = ref 0 in
  for i = 0 to n - 1 do b.(i) <- !o; o := !o + bytes_of s i done;
  b.(n) <- !o;
  b

let units_of_bytes s b =
  let n = Jstr.length s in
  let rec go i o =
    if i >= n then i
    else if o >= b then (if low (at s i) && i > 0 && high (at s (i - 1)) then i + 1 else i)
    else go (i + 1) (o + bytes_of s i) in
  go 0 0

let code_points ?stop s =
  let n = match stop with Some k -> Int.min k (Jstr.length s) | None -> Jstr.length s in
  let rec count i acc = if i >= n then acc
    else if low (at s i) && i > 0 && high (at s (i - 1)) then count (i + 1) acc
    else count (i + 1) (acc + 1) in
  count 0 0

let units_of_code_points s ~from k =
  let n = Jstr.length s in
  let rec go i k =
    if i >= n || k <= 0 then i
    else go (if high (at s i) && i + 1 < n && low (at s (i + 1)) then i + 2 else i + 1) (k - 1) in
  go from k - from
