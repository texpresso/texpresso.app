(* Messages between the tabs (see broadcast_channel.mli) *)

type t = Jv.t

let create name =
  let c = Jv.get Jv.global "BroadcastChannel" in
  if Js.truthy c then Some (Jv.new' c [| Jv.of_string name |]) else None
let post c data = ignore (Jv.call c "postMessage" [| Json_value.to_json data |])
let on_message c f =
  ignore (Jv.call c "addEventListener" [| Jv.of_string "message"; Jv.callback ~arity:1 (fun e ->
      f (Json_value.of_json (Jv.get e "data")); Jv.undefined) |])
