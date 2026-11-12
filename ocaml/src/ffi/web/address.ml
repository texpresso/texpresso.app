(* The address of the page (see address.mli) *)

let set_hash h = Jv.set (Jv.get Jv.global "location") "hash" (Jv.of_jstr h)
let replace url = ignore (Jv.call (Jv.get Jv.global "history") "replaceState" [| Jv.null; Jv.of_string ""; Jv.of_jstr url |])
let params_set p k v = ignore (Jv.call (Brr.Uri.Params.to_jv p) "set" [| Jv.of_string k; Jv.of_jstr v |])
let params_delete p k = ignore (Jv.call (Brr.Uri.Params.to_jv p) "delete" [| Jv.of_string k |])
