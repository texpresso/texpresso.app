(* Latex_scan on the cases its callers meet *)
let text s = { Latex_scan.code = (fun i -> Char.code s.[i]); length = String.length s }

let show = function Some e -> string_of_int e | None -> "none"

let failed = ref 0
let check what got want =
  if got <> want then begin incr failed; Printf.printf "%s: %s, not %s\n" what got want end

let group ?comments s ~open_ ~close want =
  check (Printf.sprintf "group_end %S" s) (show (Latex_scan.group_end ?comments (text s) 0 ~open_ ~close)) (show want)

let () =
  group "{a}b" ~open_:'{' ~close:'}' (Some 3);
  group "{a{b}c}d" ~open_:'{' ~close:'}' (Some 7);
  group "{a\\}b}c" ~open_:'{' ~close:'}' (Some 6); (* \} *)
  group "{a\\\\}b}" ~open_:'{' ~close:'}' (Some 5); (* \\ then } *)
  group "{a" ~open_:'{' ~close:'}' None;
  group "a{b}" ~open_:'{' ~close:'}' None; (* not at a group *)
  group "{50% }\n}x" ~open_:'{' ~close:'}' (Some 8); (* a comment *)
  group ~comments:false "{a%20b}x" ~open_:'{' ~close:'}' (Some 7); (* \url *)
  group "{a% }" ~open_:'{' ~close:'}' None;
  group "<2->x" ~open_:'<' ~close:'>' (Some 4);
  group "[a[b]]x" ~open_:'[' ~close:']' (Some 6);
  let options s want = check (Printf.sprintf "options_end %S" s) (string_of_int (Latex_scan.options_end (text s) 0)) (string_of_int want) in
  options "{T}" 0;
  options " <2->[t] {T}" 8; (* the spaces after are not *)
  options "[a" 0; (* not closed *)
  options " \n[a]x" 5;
  check "spaces" (string_of_int (Latex_scan.spaces (text " \t\r\nx") 0)) "4";
  if !failed > 0 then exit 1;
  print_endline "latex_scan: ok"
