(* Yjs: updates and state vectors *)

open Brr

type doc = Yjs.Doc.t

let y () = Cm_bundle.get "Y"
let j = Yjs.Doc.to_jv
let client_id d = Jv.to_float (Jv.get (j d) "clientID")
let encode_state_vector d = Tarray.of_jv (Jv.call (y ()) "encodeStateVector" [| j d |])
let entries map = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| map |])

let decode_state_vector sv =
  List.map (fun e -> Jv.to_float (Jv.Jarray.get e 0), Jv.to_float (Jv.Jarray.get e 1))
    (entries (Jv.call (y ()) "decodeStateVector" [| Tarray.to_jv sv |]))

let encode_state_as_update ?sv d =
  Tarray.of_jv (Jv.call (y ()) "encodeStateAsUpdate"
                  (match sv with Some sv -> [| j d; Tarray.to_jv sv |] | None -> [| j d |]))

let update_meta u =
  let meta = Jv.call (y ()) "parseUpdateMeta" [| Tarray.to_jv u |] in
  let from = Jv.get meta "from" in
  List.map (fun e ->
      let client = Jv.Jarray.get e 0 in
      Jv.to_float client, Jv.to_float (Jv.call from "get" [| client |]), Jv.to_float (Jv.Jarray.get e 1))
    (entries (Jv.get meta "to"))

type origin = Jv.t

let origin () = Jv.obj [||]
let same_origin = Jv.strict_equal
let apply_update d u origin = ignore (Jv.call (y ()) "applyUpdate" [| j d; Tarray.to_jv u; origin |])

type listener = Jv.t

let on_update d f =
  let l = Jv.callback ~arity:2 (fun _ origin -> f origin; Jv.undefined) in
  ignore (Jv.call (j d) "on" [| Jv.of_string "update"; l |]);
  l

let off_update d l = ignore (Jv.call (j d) "off" [| Jv.of_string "update"; l |])
let origin_of_jv o = o
