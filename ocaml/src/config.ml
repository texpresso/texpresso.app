(* config.js (which a deployment replaces): its exports, set by the shims of
   the modules that read it (texpresso_ocaml.config(config)) *)

let v = ref Jv.undefined
let get name = Jv.get !v name
let set = Jv.callback ~arity:1 (fun config -> v := config; Jv.undefined)
