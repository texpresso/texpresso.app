(* Values of JSON, as values of JavaScript *)

type t = Jv.t

let undefined = Jv.undefined
let null = Jv.null
let of_jstr = Jv.of_jstr
let of_string = Jv.of_string
let of_int = Jv.of_int
let of_float = Jv.of_float
let of_bool = Jv.of_bool
let obj l = Jv.obj (Array.of_list l)
let array l = Jv.of_list Fun.id l
let obj' fields =
  let o = Jv.obj [||] in
  List.iter (fun (k, x) -> Jv.set' o k x) fields;
  o

let is_none = Jv.is_none
let is_undefined = Jv.is_undefined
let is_array = Jv.is_array
let typeof_is x ty = Js.Str.equal (Jv.typeof x) (Jstr.v ty)
let is_string x = typeof_is x "string"
let is_number x = typeof_is x "number"
let truthy = Js.truthy
let equal = Jv.strict_equal
let equal_jstr x s = Jv.strict_equal x (Jv.of_jstr s)

let get o k = Jv.get o k
let get' o k = Jv.get' o k
let field o k = if Jv.is_none o then Jv.undefined else Jv.get o k
let member o k = Jv.find' o k
let ( |? ) x d = if Jv.is_none x then d else x
let string x = if is_string x then Some (Jv.to_jstr x) else None
let as_jstr = Jv.to_jstr
let as_float = Jv.to_float
let as_int = Jv.to_int
let text x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let number x = Jv.to_float (Jv.apply (Jv.get Jv.global "Number") [| x |])
let to_int32 x = Js.to_int32 x
let to_list a = Jv.to_list Fun.id a
let to_jstr_list a = Jv.to_list Jv.to_jstr a
let length a = Jv.Jarray.length a
let nth a i = Jv.Jarray.get a i
let keys o = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Object") "keys" [| o |])

let set o k x = Jv.set o k x
let set' o k x = Jv.set' o k x
let delete o k = ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| o; Jv.of_jstr k |])
let assign l = Jv.call (Jv.get Jv.global "Object") "assign" (Array.of_list (Jv.obj [||] :: l))
let assign_into o l = ignore (Jv.call (Jv.get Jv.global "Object") "assign" (Array.of_list (o :: l)))
let push a x = ignore (Jv.call a "push" [| x |])

let json = lazy (Jv.get Jv.global "JSON")
let parse s = try Some (Jv.call (Lazy.force json) "parse" [| Jv.of_jstr s |]) with Jv.Error _ -> None
let parse_exn s = Jv.call (Lazy.force json) "parse" [| Jv.of_jstr s |]
let stringify ?indent x =
  let args = match indent with Some n -> [| x; Jv.null; Jv.of_int n |] | None -> [| x |] in
  Jv.to_jstr (Jv.call (Lazy.force json) "stringify" args)
let unique_sorted l =
  Jv.call (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.new' (Jv.get Jv.global "Set") [| Jv.of_list Fun.id l |] |])
    "sort" [||]

let of_json x = x
let to_json x = x

let live ~keys ~get ~set =
  let reflect = Jv.get Jv.global "Reflect" in
  let key k = if is_string k then Some (Jv.to_jstr k) else None in
  let has k = match key k with Some k -> List.exists (Js.Str.equal k) (keys ()) | None -> false in
  let handler = Jv.obj [|
      "get", Jv.callback ~arity:3 (fun target k receiver ->
          if has k then get (Jv.to_jstr k) else Jv.call reflect "get" [| target; k; receiver |]);
      "set", Jv.callback ~arity:4 (fun target k x receiver ->
          match key k with
          | Some s -> set s x; Jv.true'
          | None -> Jv.call reflect "set" [| target; k; x; receiver |]);
      "has", Jv.callback ~arity:2 (fun target k -> Jv.of_bool (has k || Jv.to_bool (Jv.call reflect "has" [| target; k |])));
      "ownKeys", Jv.callback ~arity:1 (fun _ -> Jv.of_list Jv.of_jstr (keys ()));
      "getOwnPropertyDescriptor", Jv.callback ~arity:2 (fun _ k ->
          if has k then Jv.obj [| "value", get (Jv.to_jstr k); "writable", Jv.true'; "enumerable", Jv.true';
                                  "configurable", Jv.true' |]
          else Jv.undefined) |] in
  Jv.new' (Jv.get Jv.global "Proxy") [| Jv.obj [||]; handler |]

(* B2 group 2: bytes among the values *)

let uint8 x = if Jv.instanceof x ~cons:(Jv.get Jv.global "Uint8Array") then Some (Brr.Tarray.of_jv x) else None
