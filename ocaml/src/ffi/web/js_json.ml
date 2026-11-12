(* (see js_json.mli) *)

type t = Jv.t

let json = lazy (Jv.get Jv.global "JSON")
let parse s = Jv.call (Lazy.force json) "parse" [| Jv.of_jstr s |]
let stringify ?indent x =
  let args = match indent with Some n -> [| x; Jv.null; Jv.of_int n |] | None -> [| x |] in
  Jv.to_jstr (Jv.call (Lazy.force json) "stringify" args)
let get o k = Jv.get o k
let member o k = Jv.find' o k
let to_jstr = Jv.to_jstr
let to_jstr_list v = Jv.to_list Jv.to_jstr v
let of_jstr = Jv.of_jstr
let of_list l = Jv.of_list Fun.id l
let null = Jv.null
let undefined = Jv.undefined
let obj fields =
  let o = Jv.obj [||] in
  List.iter (fun (k, x) -> Jv.set' o k x) fields;
  o
let unique_sorted l =
  Jv.call (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.new' (Jv.get Jv.global "Set") [| Jv.of_list Fun.id l |] |])
    "sort" [||]
