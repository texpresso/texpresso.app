(* (see drag_data.mli) *)

let jv = Brr.Ev.Data_transfer.to_jv
let has_type dt t = Jv.to_bool (Jv.call (Jv.get (jv dt) "types") "includes" [| Jv.of_jstr t |])
let get dt t = Jv.to_jstr (Jv.call (jv dt) "getData" [| Jv.of_jstr t |])
let set dt t data = ignore (Jv.call (jv dt) "setData" [| Jv.of_jstr t; Jv.of_jstr data |])
