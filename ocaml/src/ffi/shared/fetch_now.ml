(* fetch, looked up at each call *)

let url u =
  match Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_jstr u |] with
  | p -> Fut.of_promise ~ok:Brr_io.Fetch.Response.of_jv p
  | exception Jv.Error e -> Fut.return (Error e)
