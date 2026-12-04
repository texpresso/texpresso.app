(* (see clock_log.mli) *)

module Entries = Pvec.Make (struct
    type t = Js.ints
    let size = 1024
    let create () = Js.ints (5 * size)
    let copy = Js.ints_copy
    (* (the oldest version: Edits.prune) *)
    let summary a n =
      let m = ref max_int in
      for i = 0 to n - 1 do m := Int.min !m (Js.ints_get a (5 * i + 4)) done;
      !m
  end)

module Calls = Pvec.Make (struct
    type t = Js.ints
    let size = 2048
    let create () = Js.ints (2 * size)
    let copy = Js.ints_copy
    let summary _ _ = max_int
  end)

type t = {
  entries : Entries.t;
  calls : Calls.t;
  files_out : Output.t; (* the names, NUL after each *)
  mutable files : Jstr.t array;
  mutable resolve : Jstr.t -> Jstr.t;
  mutable edits : Edits.t option;
  mutable version : int;
  mutable serial : int;
  changes : (int * int * int) Dynarray.t; (* serial, first entry and first call changed *)
}

let create () =
  { entries = Entries.create (); calls = Calls.create (); files_out = Output.create (); files = [||];
    resolve = Fun.id; edits = None; version = 0; serial = 0; changes = Dynarray.create () }

let set_resolve t f = t.resolve <- f
let set_edits t e = t.edits <- Some e
let resolve t = t.resolve
let edits t = t.edits
let entries t = t.entries
let calls t = t.calls
let files t = t.files
let length t = Entries.length t.entries
let version t = t.version
let serial t = t.serial

(* (the oldest changes merged, the latest 64 kept apart) *)
let record_change t entry call =
  t.version <- t.version + 1;
  t.serial <- t.serial + 1;
  if Dynarray.length t.changes >= 64 then begin
    let c = t.changes in
    let _, e0, c0 = Dynarray.get c 0 and s1, e1, c1 = Dynarray.get c 1 in
    Dynarray.set c 1 (s1, Int.min e0 e1, Int.min c0 c1);
    Dynarray.blit ~src:c ~src_pos:1 ~dst:c ~dst_pos:0 ~len:(Dynarray.length c - 1);
    Dynarray.remove_last c
  end;
  Dynarray.add_last t.changes (t.serial, entry, call)

let changed_since t serial =
  Dynarray.fold_left (fun (e, c) (s, e', c') -> if s > serial then Int.min e e', Int.min c c' else e, c)
    (max_int, max_int) t.changes

let u32 b i = Js.byte b i lor (Js.byte b (i + 1) lsl 8) lor (Js.byte b (i + 2) lsl 16) lor (Js.byte b (i + 3) lsl 24)

(* Records of size ints from offset (bytes): those from it on dropped, then
   the new ones added *)
let write_records (type v) (module V : Pvec.S with type t = v and type leaf = Js.ints) (v : v) size offset chunk =
  let first = offset / (4 * size) in
  V.truncate v first;
  let n = Brr.Tarray.length chunk / (4 * size) in
  for r = 0 to n - 1 do
    let leaf, j = V.slot v in
    for k = 0 to size - 1 do Js.ints_set leaf (size * j + k) (u32 chunk (4 * (size * r + k))) done
  done;
  first

let write_clock t offset chunk =
  let first = write_records (module Entries) t.entries 5 offset chunk in
  record_change t first max_int

let write_calls t offset chunk =
  let first = write_records (module Calls) t.calls 2 offset chunk in
  record_change t max_int first

let write_files t offset chunk =
  Output.write t.files_out offset chunk;
  let data = Output.data t.files_out in
  t.files <-
    (if Brr.Tarray.length data = 0 then [||]
     else
       let names = Array.of_list (Jstr.cuts ~sep:(Jstr.v "\000") (Js.decode data)) in
       Array.map t.resolve (Array.sub names 0 (Array.length names - 1)));
  t.version <- t.version + 1

let reset t =
  write_clock t 0 (Brr.Tarray.create Brr.Tarray.Uint8 0);
  write_calls t 0 (Brr.Tarray.create Brr.Tarray.Uint8 0);
  write_files t 0 (Brr.Tarray.create Brr.Tarray.Uint8 0)
