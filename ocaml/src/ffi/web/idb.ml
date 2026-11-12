(* IndexedDB *)

type value = Jv.t

module Value = struct
  type t = value
  let null = Jv.null
  let undefined = Jv.undefined
  let is_none = Jv.is_none
  let is_undefined = Jv.is_undefined
  let truthy = Js.truthy
  let equal = Jv.strict_equal
  let of_jstr = Jv.of_jstr
  let to_jstr = Jv.to_jstr
  let text x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
  let of_float = Jv.of_float
  let to_float = Jv.to_float
  let of_bool = Jv.of_bool
  let of_bytes = Brr.Tarray.to_jv
  let to_bytes : t -> Brr.Tarray.uint8 = Brr.Tarray.of_jv
  let of_list = Jv.of_list Fun.id
  let to_list = Jv.to_list Fun.id
  let index a i = Jv.Jarray.get a i
  let obj = Jv.obj
  let get = Jv.get
  let set = Jv.set
  let delete = Jv.delete
  let assign o fields = ignore (Jv.call (Jv.get Jv.global "Object") "assign" [| o; fields |])
  let merge = Js.merge
  let values o = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "values" [| o |])
  let entries o = Jv.to_list (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), Jv.Jarray.get e 1)
      (Jv.call (Jv.get Jv.global "Object") "entries" [| o |])
  let obj' fields =
    let o = Jv.obj [||] in
    List.iter (fun (k, x) -> Jv.set' o k x) fields;
    o
  let typeof_is x ty = Js.Str.equal (Jv.typeof x) (Jstr.v ty)
  let is_array = Jv.is_array
  let string x = if typeof_is x "string" then Some (Jv.to_jstr x) else None
  let number x = if typeof_is x "number" then Some (Jv.to_float x) else None
  let bool x = if typeof_is x "boolean" then Some (Jv.to_bool x) else None
  let of_json j : t = Json_value.to_json j
  let to_json (x : t) = Json_value.of_json x
  let of_jv x = x
  let to_jv x = x
  let option_of_jv x = if Jv.is_none x then None else Some x
  let nullable_to_jv = function Some x -> x | None -> Jv.null
end

type 'a request = { req : Jv.t; result : Jv.t -> 'a }

let callback f = Jv.callback ~arity:1 (fun e -> f e; Jv.undefined)

let await r : 'a Fut.or_error =
  let fut, set = Fut.create () in
  let settled = ref false in
  let set x = if not !settled then begin settled := true; set x end in
  Jv.set r.req "onsuccess" (callback (fun _ -> set (Ok (r.result (Jv.get r.req "result")))));
  Jv.set r.req "onerror" (callback (fun _ -> set (Error (Jv.to_error (Jv.get r.req "error")))));
  fut

let on_success r f = Jv.set r.req "onsuccess" (callback (fun e -> f (r.result (Jv.get (Jv.get e "target") "result"))))

type db = Jv.t
type transaction = Jv.t
type store = Jv.t
type range = Jv.t

let idb () = Jv.get Jv.global "indexedDB"
let available () = Js.truthy (idb ())

let open_ name version =
  match Jv.call (idb ()) "open" [| Jv.of_string name; Jv.of_int version |] with
  | req -> Ok { req; result = Fun.id }
  | exception Jv.Error e -> Error e

let on_upgrade_needed r f =
  Jv.set r.req "onupgradeneeded" (callback (fun e ->
      f (Jv.get r.req "result") (Jv.get r.req "transaction") (Jv.to_int (Jv.get e "oldVersion"))))

let on_blocked r f = Jv.set r.req "onblocked" (callback (fun _ -> f ()))

let create_store db name = Jv.call db "createObjectStore" [| Jv.of_string name |]
let on_close db f = Jv.set db "onclose" (callback (fun _ -> f ()))
let on_version_change db f = Jv.set db "onversionchange" (callback (fun _ -> f ()))
let close db = ignore (Jv.call db "close" [||])

let stores names = match names with [ s ] -> Jv.of_string s | _ -> Jv.of_list Jv.of_string names

let transaction db names ~mode =
  match Jv.call db "transaction" [| stores names; Jv.of_string mode |] with
  | tx -> Ok tx
  | exception Jv.Error e -> Error e

let store tx name = Jv.call tx "objectStore" [| Jv.of_string name |]

let complete tx : unit Fut.or_error =
  let fut, set = Fut.create () in
  let settled = ref false in
  let set x = if not !settled then begin settled := true; set x end in
  let failed = callback (fun _ -> set (Error (Jv.to_error (Jv.get tx "error")))) in
  Jv.set tx "oncomplete" (callback (fun _ -> set (Ok ())));
  Jv.set tx "onerror" failed;
  Jv.set tx "onabort" failed;
  fut

let bound lower upper = Jv.call (Jv.get Jv.global "IDBKeyRange") "bound" [| lower; upper |]

let range_args = function Some r -> [| r |] | None -> [||]
let get s key = { req = Jv.call s "get" [| key |]; result = Fun.id }
let get_key s key = { req = Jv.call s "getKey" [| key |]; result = Fun.id }
let get_all ?range s = { req = Jv.call s "getAll" (range_args range); result = Jv.to_list Fun.id }
let get_all_keys ?range s = { req = Jv.call s "getAllKeys" (range_args range); result = Jv.to_list Fun.id }
let put s value key = ignore (Jv.call s "put" [| value; key |])
let delete s key = ignore (Jv.call s "delete" [| key |])
let delete_range s range = ignore (Jv.call s "delete" [| range |])
