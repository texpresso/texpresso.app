open Brr

type t = {
  mutable bytes : Tarray.uint8;
  mutable length : int;
  mutable changed : float; (* first offset changed since take_changed (infinity: none) *)
  mutable version : int; (* incremented by every change *)
  separator : int option; (* of lines, for outputs that keep what they showed *)
  mutable kept : Tarray.uint8;
  mutable shared : int; (* the bytes of [bytes] seen by a snapshot: they stay *)
}

let empty () = Tarray.create Tarray.Uint8 0
let create ?separator () = { bytes = empty (); length = 0; changed = 0.; version = 0; separator; kept = empty (); shared = 0 }

let data t = Tarray.sub ~start:0 ~stop:t.length t.bytes

(* The bytes written so far, unchanged by later writes: a write over them
   (after a rollback) goes to a new buffer, the bytes before it copied *)
let snapshot t =
  t.shared <- Int.max t.shared t.length;
  data t

(* The output, then the lines kept after it *)
let shown t =
  let live = data t in
  let n = t.length in
  match t.separator with
  | _ when Tarray.length t.kept <= n -> live
  | None -> live
  | Some sep ->
    let end_ = Uint8.index_of t.kept sep ~from:(Int.max 0 (n - 1)) in
    if end_ < 0 || end_ + 1 = Tarray.length t.kept then live
    else begin
      let tail = Tarray.sub ~start:(end_ + 1) t.kept in
      let glue = if n > 0 && Js.byte live (n - 1) <> sep then 1 else 0 in
      let shown = Tarray.create Tarray.Uint8 (n + glue + Tarray.length tail) in
      Tarray.set_tarray shown ~dst:0 live;
      if glue = 1 then Uint8.set shown n sep;
      Tarray.set_tarray shown ~dst:(n + glue) tail;
      shown
    end

let truncate t offset =
  if Option.is_some t.separator && offset < t.length then t.kept <- Tarray.slice (shown t);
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
    if end_ > Tarray.byte_length t.bytes || offset < t.shared then begin
      let keep = Int.min offset t.length in
      let grown = Tarray.create Tarray.Uint8 (Int.max end_ (Tarray.byte_length t.bytes * (if end_ > Tarray.byte_length t.bytes then 2 else 1))) in
      Tarray.set_tarray grown ~dst:0 (Tarray.sub ~start:0 ~stop:(if offset < t.shared then keep else t.length) t.bytes);
      t.bytes <- grown;
      t.shared <- 0
    end;
    Tarray.set_tarray t.bytes ~dst:offset chunk;
    t.length <- Int.max t.length end_
  end

let finish t =
  t.kept <- empty ();
  t.version <- t.version + 1

let take_changed t =
  let changed = t.changed in
  t.changed <- Float.infinity;
  changed
