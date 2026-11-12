(* fetch, at each call *)

let fetch ?meth ?headers ?cache ?body ?signal url =
  let init = Jv.obj [||] in
  Option.iter (fun m -> Jv.set init "method" (Jv.of_string m)) meth;
  Option.iter (fun s -> Jv.set init "signal" (Brr.Abort.Signal.to_jv s)) signal;
  Option.iter (fun h -> Jv.set init "headers" (Jv.obj (Array.of_list (List.map (fun (k, v) -> k, Jv.of_string v) h)))) headers;
  Option.iter (fun c -> Jv.set init "cache" (Jv.of_string c)) cache;
  Option.iter (fun b -> Jv.set init "body" (Jv.of_jstr b)) body;
  match Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_jstr url; init |] with
  | p -> Fut.of_promise ~ok:Brr_io.Fetch.Response.of_jv p
  | exception Jv.Error e -> Fut.return (Error e)

let json response = Fut.of_promise ~ok:Json_value.of_json (Jv.call (Brr_io.Fetch.Response.to_jv response) "json" [||])
