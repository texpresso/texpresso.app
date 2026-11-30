open Brr

type t = {
  mutable bytes : Tarray.uint8;
  mutable length : int;
  mutable changed : float; (* first offset changed since take_changed (infinity: none) *)
  mutable version : int; (* incremented by every change *)
  separator : int option; (* of lines, for outputs that keep what they showed *)
  mutable kept : Tarray.uint8;
  mutable shared : int; (* the bytes of [bytes] seen by a snapshot: they stay *)
  mutable from : int; (* the bytes of [bytes] before: in [older] (zeros there) *)
  mutable extent : int; (* the end of the bytes written in [bytes] *)
  mutable older : (int * Tarray.uint8 * int) list; (* (start, buffer, extent): the bytes before [from],
                                                      from the start of each to that of the one after,
                                                      last first *)
  mutable rescan : int -> int; (* where a reader of the snapshots rereads from, after a change at an offset *)
}

let empty () = Tarray.create Tarray.Uint8 0
let create ?separator () = { bytes = empty (); length = 0; changed = 0.; version = 0; separator; kept = empty (); shared = 0;
                                    from = 0; extent = 0; older = []; rescan = (fun _ -> 0) }

let set_rescan t f = t.rescan <- f

(* [copy t dst lo hi]: the bytes [lo, hi) into dst, at the same offsets *)
let copy t dst lo hi =
  let piece start stop buffer =
    let a = Int.max lo start and b = Int.min hi stop in
    if a < b then Tarray.set_tarray dst ~dst:a (Tarray.sub ~start:a ~stop:b buffer) in
  if not (dst == t.bytes) then piece t.from max_int t.bytes;
  ignore (List.fold_left (fun stop (start, buffer, _) -> piece start stop buffer; start) t.from t.older)

(* The bytes before [from] in [older] up to lo: [lo, from) in [bytes] (an
   older buffer is never written again) *)
let keep_before t lo =
  let rec drop = function
    | (start, _, _) :: rest when start >= lo -> drop rest
    | l -> l in
  t.older <- drop t.older;
  t.from <- (match t.older with [] -> 0 | _ -> lo)

let data t =
  if t.from > 0 then begin
    (* (a copy, once: the export and the tests read it) *)
    let flat = Tarray.create Tarray.Uint8 (Tarray.byte_length t.bytes) in
    copy t flat 0 t.length;
    t.bytes <- flat; t.from <- 0; t.older <- []; t.shared <- 0; t.extent <- t.length
  end;
  Tarray.sub ~start:0 ~stop:t.length t.bytes

(* The bytes written so far, unchanged by later writes: a write over them
   (after a rollback) goes to a new buffer, the bytes before it copied from
   where a reader rereads (rescan), the others left in the old one. A
   reader keeps the buffer of the bytes it read: those before (rescan) of
   the snapshot are zeros. *)
let snapshot t =
  t.shared <- Int.max t.shared t.length;
  Tarray.sub ~start:0 ~stop:t.length t.bytes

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
  t.changed <- Float.min t.changed (float offset);
  (* (a reader rereads from where the change, at the first offset changed
     since the last snapshot, makes it: the bytes before, if not in this
     buffer, come from the older ones; a rollback can go before them) *)
  let changed = Int.min (int_of_float t.changed) t.length in
  let lo = Int.min (t.rescan changed) t.length in
  if lo < t.from then begin
    copy t t.bytes lo (Int.min t.from t.length);
    keep_before t lo
  end

let write t offset (chunk : Tarray.uint8) =
  let n = Tarray.byte_length chunk in
  if n = 0 then truncate t offset
  else begin
    t.version <- t.version + 1;
    t.changed <- Float.min t.changed (float offset);
    let end_ = offset + n in
    (* (from where a reader rereads: the bytes before stay where they are) *)
    let lo = Int.min (t.rescan (int_of_float (Float.min t.changed (float offset)))) offset in
    if end_ > Tarray.byte_length t.bytes || offset < t.shared then begin
      let keep = if offset < t.shared then Int.min offset t.length else t.length in
      let grown = Tarray.create Tarray.Uint8 (Int.max end_ (Tarray.byte_length t.bytes * (if end_ > Tarray.byte_length t.bytes then 2 else 1))) in
      let older = (t.from, t.bytes, t.extent) :: t.older in
      (* (the bytes of a buffer that has more of them no longer used
         copied too: the buffer can go) *)
      let rec fold stop = function
        | (start, _, _) :: rest when start >= stop -> fold stop rest
        | (start, _, extent) :: rest when extent - stop > stop - start -> fold start rest
        | _ -> stop in
      let lo = fold lo older in
      copy t grown lo keep;
      t.older <- older;
      t.bytes <- grown;
      t.extent <- keep;
      keep_before t lo;
      t.shared <- 0
    end else if lo < t.from then begin
      copy t t.bytes lo t.from;
      keep_before t lo
    end;
    Tarray.set_tarray t.bytes ~dst:offset chunk;
    t.extent <- Int.max t.extent end_;
    t.length <- Int.max t.length end_
  end

let finish t =
  t.kept <- empty ();
  t.version <- t.version + 1

let take_changed t =
  let changed = t.changed in
  t.changed <- Float.infinity;
  changed
