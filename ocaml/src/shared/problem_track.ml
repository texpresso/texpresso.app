(* (see problem_track.mli) *)

type entry = { p : Diagnostics.problem; at : int }
type t = { mutable diag : entry list; mutable log : entry list; mutable stale : entry list }

let create () = { diag = []; log = []; stale = [] }

(* A problem by its place and message (its severity may change) *)
let key (p : Diagnostics.problem) =
  String.concat "\n" [
    (match p.file with Some f -> Jstr.to_string f | None -> "null");
    (match p.line with Some l -> string_of_int l | None -> "null");
    Diagnostics.field_text p.of_log p.column;
    Jstr.to_string p.message ]

let same a b = String.equal (key a) (key b)

let stream t progress old news =
  (* the common start: emitted the same *)
  let rec common olds news acc = match olds, news with
    | o :: os, n :: ns when same o.p n -> common os ns ({ o with p = n } :: acc)
    | _ -> List.rev acc, olds, news in
  let kept, before, fresh = common old news [] in
  let at = match progress with
    | Some p -> p
    | None -> List.fold_left (fun m e -> Int.max m e.at) 0 kept in
  (* the problems of before, past where this run is: aside; those emitted
     again are no more *)
  t.stale <- List.filter (fun s -> not (List.exists (same s.p) fresh)) (before @ t.stale);
  kept @ List.map (fun p -> { p; at }) fresh

let update t ~progress ~diag ~log =
  t.diag <- stream t progress t.diag diag;
  t.log <- stream t progress t.log log

let shown t ~progress =
  (match progress with
   | Some pr -> t.stale <- List.filter (fun s -> s.at > pr) t.stale
   | None -> ());
  List.map (fun e -> e.p) (t.diag @ t.log)
  @ List.map (fun e -> { e.p with error = None }) t.stale

let has_stale t = not (List.is_empty t.stale)

let finish t = t.stale <- []
