(* (see cm_bundle.mli) *)

let bundle = ref Jv.undefined
let get name = Jv.get !bundle name
let set = Exports.of_jv (Jv.callback ~arity:1 (fun cm -> bundle := cm; Jv.undefined))
