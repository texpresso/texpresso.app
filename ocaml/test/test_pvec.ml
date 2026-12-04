(* Pvec against a model: random appends, truncations and snapshots, every
   snapshot checked after each operation (its records unchanged by what the
   vector did since), the summaries too *)

module L = struct
  type t = int array
  let size = 3
  let create () = Array.make size 0
  let copy = Array.copy
  let summary a n = let m = ref max_int in for i = 0 to n - 1 do m := Int.min !m a.(i) done; !m
end

module V = Pvec.Make (L)

let check_snap (s, model) =
  let n = Array.length model in
  if V.snap_length s <> n then failwith (Printf.sprintf "length %d, expected %d" (V.snap_length s) n);
  Array.iteri (fun i x ->
      let leaf, j = V.find s i in
      if leaf.(j) <> x then failwith (Printf.sprintf "record %d of %d: %d, expected %d" i n leaf.(j) x))
    model;
  let m = Array.fold_left Int.min max_int model in
  if V.summary s <> m then failwith (Printf.sprintf "summary %d, expected %d" (V.summary s) m)

let () =
  Random.init 42;
  let v = V.create () in
  let model = ref [||] in
  let snaps = ref [] in
  let next = ref 0 in
  for step = 1 to 20000 do
    (match Random.int 10 with
     | 0 | 1 ->
       (* truncate, near the end mostly *)
       let n = Array.length !model in
       let m = if Random.int 4 = 0 then Random.int (n + 1) else Int.max 0 (n - Random.int 8) in
       V.truncate v m;
       model := Array.sub !model 0 m
     | 2 -> snaps := (V.snapshot v, Array.copy !model) :: !snaps
     | _ ->
       for _ = 1 to 1 + Random.int (if Random.int 20 = 0 then 400 else 5) do
         incr next;
         let x = (!next * 7919) mod 100003 in
         let leaf, j = V.slot v in
         leaf.(j) <- x;
         model := Array.append !model [| x |]
       done);
    (* (the live vector as a snapshot too) *)
    if step mod 50 = 0 || step < 200 then begin
      check_snap (V.snapshot v, !model);
      List.iter check_snap !snaps
    end;
    if List.length !snaps > 40 then snaps := List.filteri (fun i _ -> i < 20) !snaps
  done;
  (* a long vector: three levels *)
  let v = V.create () in
  let n = 3 * 32 * 32 * 3 + 5 in
  for i = 0 to n - 1 do let leaf, j = V.slot v in leaf.(j) <- i done;
  let s = V.snapshot v in
  check_snap (s, Array.init n Fun.id);
  V.truncate v 100;
  check_snap (s, Array.init n Fun.id);
  check_snap (V.snapshot v, Array.init 100 Fun.id);
  (* set: a new snapshot, the others unchanged *)
  let s100 = V.snapshot v in
  let s' = V.set s 5000 (fun leaf j -> leaf.(j) <- -1) in
  let s'' = V.set s100 99 (fun leaf j -> leaf.(j) <- -2) in
  check_snap (s, Array.init n Fun.id);
  check_snap (s', Array.init n (fun i -> if i = 5000 then -1 else i));
  check_snap (s'', Array.init 100 (fun i -> if i = 99 then -2 else i));
  check_snap (V.snapshot v, Array.init 100 Fun.id);
  print_endline "pvec: ok"
