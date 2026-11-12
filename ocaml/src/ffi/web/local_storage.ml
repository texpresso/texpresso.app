(* localStorage: what the website keeps in the browser *)

let storage () = Jv.get Jv.global "localStorage"
let get_item k = try Jv.to_option Jv.to_jstr (Jv.call (storage ()) "getItem" [| Jv.of_string k |]) with Jv.Error _ -> None
let set_item k v = try ignore (Jv.call (storage ()) "setItem" [| Jv.of_string k; Jv.of_jstr v |]) with Jv.Error _ -> ()

let json = Dom.json
let load k fallback =
  try match get_item k with
    | None -> fallback
    | Some s -> let v = Jv.call json "parse" [| Jv.of_jstr s |] in if Jv.is_none v then fallback else v
  with Jv.Error _ -> fallback
let save k v = try set_item k (Jv.to_jstr (Jv.call json "stringify" [| v |])) with Jv.Error _ -> ()

(* B2 group 4: AI assistance *)

let set_item_exn k v = ignore (Jv.call (storage ()) "setItem" [| Jv.of_string k; Jv.of_jstr v |])
let remove_item_exn k = ignore (Jv.call (storage ()) "removeItem" [| Jv.of_string k |])
(* B2 group 1: an item removed; read, failing when blocked *)
let remove_item k = try ignore (Jv.call (storage ()) "removeItem" [| Jv.of_string k |]) with Jv.Error _ -> ()
let get_item_exn k = Jv.to_option Jv.to_jstr (Jv.call (storage ()) "getItem" [| Jv.of_string k |])
