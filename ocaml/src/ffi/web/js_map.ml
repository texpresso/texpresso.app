(* Maps of JavaScript keyed by strings *)

type 'a t = Jv.t

let create () = Jv.new' (Jv.get Jv.global "Map") [||]
(* (undefined: no value; values of JavaScript are never undefined here) *)
let find_opt m k = let d = Jv.call m "get" [| Jv.of_jstr k |] in if Jv.is_undefined d then None else Some (Obj.magic d)
let mem m k = Jv.to_bool (Jv.call m "has" [| Jv.of_jstr k |])
let replace m k (x : 'a) = ignore (Jv.call m "set" [| Jv.of_jstr k; Jv.repr x |])
let remove m k = Jv.to_bool (Jv.call m "delete" [| Jv.of_jstr k |])
let clear m = ignore (Jv.call m "clear" [||])
let length m = Jv.to_int (Jv.get m "size")
let array_from x = Jv.call (Jv.get Jv.global "Array") "from" [| x |]
let keys m = Jv.to_list Jv.to_jstr (array_from (Jv.call m "keys" [||]))
let bindings m = Jv.to_list (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), Obj.magic (Jv.Jarray.get e 1)) (array_from m)
let to_jv m = m
