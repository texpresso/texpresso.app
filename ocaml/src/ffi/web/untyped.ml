(* Values of JavaScript between the typed modules and the others *)

let value = Idb.Value.of_jv
let jv = Idb.Value.to_jv
let option x = if Jv.is_none x then None else Some (value x)
let nullable = function Some x -> jv x | None -> Jv.null
let nullable_fut f = Fut.map (Result.map nullable) f
let string = Jv.of_jstr
let error = Jv.to_error
let dir = Fs_access.of_jv
let map_has m k = Jv.to_bool (Jv.call m "has" [| jv k |])
let json v = Json_value.of_json (jv v)
let of_json j = value (Json_value.to_json j)
let meta_string : Yjs.Map.string_value -> Idb.value = function
  | Undefined -> value Jv.undefined | Null -> value Jv.null | String s -> value (Jv.of_jstr s)
