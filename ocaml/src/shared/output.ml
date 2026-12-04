open Brr

type t = {
  mutable bytes : Tarray.uint8; (* written in place, doubled when full *)
  mutable length : int;
  mutable changed : float; (* first offset changed since take_changed (infinity: none) *)
  mutable version : int; (* incremented by every change *)
  separator : int option; (* of lines, for outputs that keep what they showed *)
  mutable kept : Tarray.uint8; (* what was shown from kept_from on, before a rollback *)
  mutable kept_from : int;
}

let empty () = Tarray.create Tarray.Uint8 0
let create ?separator () = { bytes = empty (); length = 0; changed = 0.; version = 0; separator; kept = empty (); kept_from = 0 }

let data t = Tarray.sub ~start:0 ~stop:t.length t.bytes

(* The lines kept after the output (from the line after its last byte), and
   their separator *)
let kept_after t =
  let n = t.length in
  match t.separator with
  | None -> None
  | Some _ when t.kept_from + Tarray.length t.kept <= n -> None
  | Some sep ->
    let end_ = Uint8.index_of t.kept sep ~from:(Int.max 0 (n - 1 - t.kept_from)) in
    if end_ < 0 || end_ + 1 = Tarray.length t.kept then None
    else Some (sep, Tarray.sub ~start:(end_ + 1) t.kept)

(* live, then tail (a separator between them if live does not end with one) *)
let join live sep tail =
  let n = Tarray.length live in
  let glue = if n > 0 && Js.byte live (n - 1) <> sep then 1 else 0 in
  let joined = Tarray.create Tarray.Uint8 (n + glue + Tarray.length tail) in
  Tarray.set_tarray joined ~dst:0 live;
  if glue = 1 then Uint8.set joined n sep;
  Tarray.set_tarray joined ~dst:(n + glue) tail;
  joined

(* The output, then the lines kept after it *)
let shown t =
  let live = data t in
  match kept_after t with
  | None -> live
  | Some (sep, tail) -> join live sep tail

(* (what is shown from the byte before offset on is kept: shown reads the
   kept bytes from the end of the output on, which is never before offset
   until the next rollback; not the whole output, megabytes) *)
let truncate t offset =
  if Option.is_some t.separator && offset < t.length then begin
    let lo = Int.max 0 (offset - 1) in
    let live = Tarray.slice ~start:lo ~stop:t.length t.bytes in
    t.kept <- (match kept_after t with None -> live | Some (sep, tail) -> join live sep tail);
    t.kept_from <- lo
  end;
  t.version <- t.version + 1;
  t.length <- Int.min t.length offset;
  t.changed <- Float.min t.changed (float offset)

let write t offset (chunk : Tarray.uint8) =
  let n = Tarray.byte_length chunk in
  if n = 0 then truncate t offset
  else begin
    t.version <- t.version + 1;
    t.changed <- Float.min t.changed (float offset);
    let end_ = offset + n in
    if end_ > Tarray.byte_length t.bytes then begin
      let grown = Tarray.create Tarray.Uint8 (Int.max end_ (2 * Tarray.byte_length t.bytes)) in
      Tarray.set_tarray grown ~dst:0 (Tarray.sub ~start:0 ~stop:t.length t.bytes);
      t.bytes <- grown
    end;
    Tarray.set_tarray t.bytes ~dst:offset chunk;
    t.length <- Int.max t.length end_
  end

let finish t =
  t.kept <- empty ();
  t.kept_from <- 0;
  t.version <- t.version + 1

let take_changed t =
  let changed = t.changed in
  t.changed <- Float.infinity;
  changed
