(* Times relative to now (see relative_time.mli) *)

type t = Jv.t

let create ?numeric () =
  Jv.new' (Jv.get (Jv.get Jv.global "Intl") "RelativeTimeFormat")
    [| Jv.undefined; match numeric with Some n -> Jv.obj [| "numeric", Jv.of_string n |] | None -> Jv.undefined |]
let format t value unit = Jv.to_jstr (Jv.call t "format" [| Jv.of_float value; Jv.of_string unit |])
