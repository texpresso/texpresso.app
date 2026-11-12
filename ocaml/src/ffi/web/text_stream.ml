(* The text of a body, read as it comes *)

type reader = Jv.t

let reader response =
  let body = Jv.get (Brr_io.Fetch.Response.to_jv response) "body" in
  let stream = Jv.call body "pipeThrough" [| Jv.new' (Jv.get Jv.global "TextDecoderStream") [||] |] in
  Jv.call stream "getReader" [||]

let read reader =
  let p = try Ok (Jv.call reader "read" [||]) with Jv.Error e -> Error e in
  match p with
  | Error e -> Fut.return (Error e)
  | Ok p ->
    Fut.of_promise ~ok:(fun r -> if Js.truthy (Jv.get r "done") then None else Some (Jv.to_jstr (Jv.get r "value"))) p

let cancel reader =
  ignore (Jv.call (Jv.call reader "cancel" [||]) "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.undefined) |])

let release_lock reader = ignore (Jv.call reader "releaseLock" [||])
