(* (see scripts.mli) *)

let fetch_text path =
  let hook = Jv.get Jv.global "texpresso_load" in
  if Jv.is_some hook then Fut.map (Result.map Jv.to_jstr) (Js.await_js (Jv.apply hook [| Jv.of_string path |]))
  else
    Fut.bind (Js.await_js (Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string (Js.url path) |])) (function
        | Ok r when Jv.to_bool (Jv.get r "ok") -> Fut.map (Result.map Jv.to_jstr) (Js.await_js (Jv.call r "text" [||]))
        | Ok r -> Fut.return (Error (Jv.Error.v (Jstr.v (Printf.sprintf "%s: HTTP %d" path (Jv.to_int (Jv.get r "status"))))))
        | Error e -> Fut.return (Error e))

let run text =
  let hook = Jv.get Jv.global "texpresso_run_script" in
  if Jv.is_some hook then Fut.map (Result.map ignore) (Js.await_js (Jv.apply hook [| Jv.of_jstr text |]))
  else Fut.return (match Jv.apply (Jv.get Jv.global "eval") [| Jv.of_jstr text |] with
      | _ -> Ok ()
      | exception Jv.Error e -> Error e)

let project_file () =
  let hook = Jv.get Jv.global "texpresso_project_file" in
  if Jv.is_none hook then None
  else Some (fun paths ->
      Fut.map (function
          | Ok r when Jv.is_some r -> Some (Jv.to_string (Jv.get r "path"), Brr.Tarray.of_jv (Jv.get r "data"))
          | _ -> None)
        (Js.await_js (Jv.apply hook [| Jv.of_list Jv.of_string paths |])))
