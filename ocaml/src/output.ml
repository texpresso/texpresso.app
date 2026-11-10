(* An output of the engine (the DVI, the log, the terminal, the
   diagnostics, the channels of the clock), assembled from offset-tagged
   chunks: an empty chunk truncates (the engine rolled back to that
   position). The outputs shown as text keep what they showed after the
   place the engine rolled back to, from the next line (separator), until
   it reaches the end (finish). *)

open Brr

type t = {
  mutable bytes : Tarray.uint8;
  mutable length : int;
  mutable changed : float; (* first offset changed since take_changed (infinity: none) *)
  mutable version : int; (* incremented by every change *)
  separator : int option; (* of lines, for outputs that keep what they showed *)
  mutable kept : Tarray.uint8;
}

let empty () = Tarray.create Tarray.Uint8 0
let create ?separator () = { bytes = empty (); length = 0; changed = 0.; version = 0; separator; kept = empty () }

let data t = Tarray.sub ~start:0 ~stop:t.length t.bytes

(* The output, then the lines kept after it *)
let shown t =
  let live = data t in
  let n = t.length in
  match t.separator with
  | _ when Tarray.length t.kept <= n -> live
  | None -> live
  | Some sep ->
    let end_ = Jv.to_int (Jv.call (Tarray.to_jv t.kept) "indexOf" [| Jv.of_int sep; Jv.of_int (max 0 (n - 1)) |]) in
    if end_ < 0 || end_ + 1 = Tarray.length t.kept then live
    else begin
      let tail = Tarray.sub ~start:(end_ + 1) t.kept in
      let glue = if n > 0 && Js.byte live (n - 1) <> sep then 1 else 0 in
      let shown = Tarray.create Tarray.Uint8 (n + glue + Tarray.length tail) in
      Tarray.set_tarray shown ~dst:0 live;
      if glue = 1 then Jv.Jarray.set (Tarray.to_jv shown) n (Jv.of_int sep);
      Tarray.set_tarray shown ~dst:(n + glue) tail;
      shown
    end

let truncate t offset =
  if t.separator <> None && offset < t.length then t.kept <- Tarray.of_jv (Jv.call (Tarray.to_jv (shown t)) "slice" [||]);
  t.version <- t.version + 1;
  t.length <- min t.length offset;
  t.changed <- Float.min t.changed (float offset)

let write t offset (chunk : Tarray.uint8) =
  let n = Tarray.byte_length chunk in
  if n = 0 then truncate t offset
  else begin
    t.version <- t.version + 1;
    t.changed <- Float.min t.changed (float offset);
    let end_ = offset + n in
    if end_ > Tarray.byte_length t.bytes then begin
      let grown = Tarray.create Tarray.Uint8 (max end_ (Tarray.byte_length t.bytes * 2)) in
      Tarray.set_tarray grown ~dst:0 (Tarray.sub ~start:0 ~stop:t.length t.bytes);
      t.bytes <- grown
    end;
    Tarray.set_tarray t.bytes ~dst:offset chunk;
    t.length <- max t.length end_
  end

let finish t =
  t.kept <- empty ();
  t.version <- t.version + 1

let take_changed t =
  let changed = t.changed in
  t.changed <- Float.infinity;
  changed
