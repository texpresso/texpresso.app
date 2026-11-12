(* (see indexed_db.mli) *)

type db = Jv.t
type store = Jv.t
type range = Jv.t
type key = Str of string | Arr of key list

let rec key_jv = function
  | Str s -> Jv.of_string s
  | Arr l -> Jv.of_jv_array (Array.of_list (List.map key_jv l))
let rec key_of v =
  if Jv.is_array v then Arr (Jv.to_list key_of v) else Str (Jv.to_string v)

(* The result of a request, or its error, once *)
let request req : Jv.t Fut.or_error =
  let fut, set = Fut.create () and settled = ref false in
  let set x = if not !settled then begin settled := true; set x end in
  Jv.set req "onsuccess" (Jv.callback ~arity:1 (fun _ -> set (Ok (Jv.get req "result")); Jv.undefined));
  Jv.set req "onerror" (Jv.callback ~arity:1 (fun _ -> set (Error (Jv.to_error (Jv.get req "error"))); Jv.undefined));
  fut

let open_ name version ~stores =
  match Jv.call (Jv.get Jv.global "indexedDB") "open" [| Jv.of_string name; Jv.of_int version |] with
  | exception Jv.Error e -> Fut.return (Error e)
  | req ->
    Jv.set req "onupgradeneeded" (Jv.callback ~arity:1 (fun _ ->
        List.iter (fun s -> ignore (Jv.call (Jv.get req "result") "createObjectStore" [| Jv.of_string s |])) stores;
        Jv.undefined));
    request req

let store db name mode =
  let mode = match mode with `Readonly -> "readonly" | `Readwrite -> "readwrite" in
  Jv.call (Jv.call db "transaction" [| Jv.of_string name; Jv.of_string mode |]) "objectStore" [| Jv.of_string name |]

let range f args = Jv.call (Jv.get Jv.global "IDBKeyRange") f args
let upper_bound k ~open_ = range "upperBound" [| key_jv k; Jv.of_bool open_ |]
let lower_bound k ~open_ = range "lowerBound" [| key_jv k; Jv.of_bool open_ |]
let bound a b ~lower_open ~upper_open = range "bound" [| key_jv a; key_jv b; Jv.of_bool lower_open; Jv.of_bool upper_open |]

let delete st r = ignore (Jv.call st "delete" [| r |])
let get_all_keys st r = Fut.map (Result.map (Jv.to_array key_of)) (request (Jv.call st "getAllKeys" [| r |]))
let get_all st r = Fut.map (Result.map (Jv.to_array Brr.Tarray.of_jv)) (request (Jv.call st "getAll" [| r |]))
let put st data k = ignore (Jv.call st "put" [| Brr.Tarray.to_jv data; key_jv k |])
