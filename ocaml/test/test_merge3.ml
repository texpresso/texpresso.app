(* The table of Merge3.decide: every case of the sides, once *)
open Merge3

let name = function
  | Nothing -> "nothing" | Record -> "record" | Take_there -> "take there"
  | Take_here -> "take here" | Conflict -> "conflict"

(* side: "=" unchanged, "~" edited (present), "-" removed (absent), "+"
   created (present, no base) *)
let side = function
  | "=" -> { changed = false; present = true }
  | "~" | "+" -> { changed = true; present = true }
  | "-" -> { changed = true; present = false }
  | s -> failwith s

let table = [
  (* here, there, same, first, prefer_here -> action *)
  "=", "=", false, false, false, Nothing;
  "=", "~", false, false, false, Take_there;
  "=", "-", false, false, false, Take_there;
  "~", "=", false, false, false, Take_here;
  "-", "=", false, false, false, Take_here;
  "~", "~", true, false, false, Record; (* the same edit on both sides *)
  "-", "-", true, false, false, Record; (* removed on both sides *)
  "~", "~", false, false, false, Conflict;
  "~", "-", false, false, false, Take_here; (* edited here, removed there: kept *)
  "-", "~", false, false, false, Take_there; (* removed here, edited there: kept *)
  (* The first sync: no base, both created *)
  "+", "+", true, true, false, Record;
  "+", "+", false, true, false, Take_there;
  "+", "+", false, true, true, Take_here;
  "+", "-", false, true, false, Take_here; (* only here *)
  "-", "+", false, true, false, Take_there; (* only there *)
  (* first only matters to a conflict *)
  "~", "-", false, true, false, Take_here;
  "=", "~", false, true, true, Take_there;
]

let () =
  let failed = ref 0 in
  List.iter (fun (h, t, same, first, prefer_here, want) ->
      let got = decide ~first ~prefer_here ~here:(side h) ~there:(side t) ~same in
      if got <> want then begin
        incr failed;
        Printf.printf "here %s there %s same %b first %b prefer_here %b: %s, not %s\n"
          h t same first prefer_here (name got) (name want)
      end) table;
  if !failed > 0 then exit 1;
  Printf.printf "merge3: %d cases\n" (List.length table)
