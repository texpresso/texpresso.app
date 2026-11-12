let v = ref Jv.undefined
let get name = Jv.get !v name
let set = Jv.callback ~arity:1 (fun config -> v := config; Jv.undefined)
