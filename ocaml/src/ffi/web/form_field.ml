(* (see form_field.mli) *)

type t = Control of Brr.El.t | Radios of Brr.El.t list

let get form name =
  let x = Jv.get (Brr.El.to_jv form) name in
  if Jv.is_none x then raise Not_found
  else if Jv.instanceof x ~cons:(Jv.get Jv.global "RadioNodeList") then
    Radios (Jv.to_list Brr.El.of_jv (Jv.call (Jv.get Jv.global "Array") "from" [| x |]))
  else Control (Brr.El.of_jv x)
