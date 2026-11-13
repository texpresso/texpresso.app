(* Patches of the operations of a DVI page (overlay.ml): operations
   written as byte lists, cuts (from, to, bytes) *)

let set1 = Xdv.set1 and right4 = Xdv.right4 and xdv_glyphs = Xdv.xdv_glyphs

(* Cuts (from, to, bytes) in the order to apply them: from the end, a
   removal before an insertion at the same offset (it is not removed) *)
let sort_cuts cuts =
  List.stable_sort (fun (f1, t1, _) (f2, t2, _) -> let d = f2 - f1 in if d <> 0 then d else (t2 - f2) - (t1 - f1)) cuts

(* The offset after the cuts of a byte not cut at old *)
let moved cuts old =
  old + List.fold_left (fun d (from, to_, add) -> if to_ <= old then d + List.length add - (to_ - from) else d) 0 cuts

let set_char code = if code < set1 then [ code ] else if code < 256 then [ set1; code ] else [ set1 + 1; code asr 8; code land 255 ]

let s32 x = [ (x lsr 24) land 255; (x lsr 16) land 255; (x lsr 8) land 255; x land 255 ]

let write_glyphs width dx dy ids =
  let n = List.length ids in
  [ xdv_glyphs ] @ s32 width @ [ n asr 8; n land 255 ]
  @ List.concat (List.map2 (fun x y -> s32 x @ s32 y) dx dy)
  @ List.concat_map (fun id -> [ id asr 8; id land 255 ]) ids

let right k = right4 :: s32 k
