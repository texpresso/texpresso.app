(* (see engine_requests.mli) *)

let post w message transfer =
  ignore (Jv.call (Brr_webworkers.Worker.to_jv w) "postMessage" (match transfer with
      | Some t -> [| message; t |]
      | None -> [| message |]))

let patch w ~path ~version edits =
  let edit (a, b, bytes) = Jv.of_list Fun.id [ Jv.of_int a; Jv.of_int b; Brr.Tarray.to_jv bytes ] in
  post w (Jv.obj [| "cmd", Jv.of_string "patch"; "path", Jv.of_jstr path; "edits", Jv.of_list edit edits;
                    "version", Jv.of_int version |])
    (Some (Jv.of_list (fun (_, _, bytes) -> Brr.Tarray.Buffer.to_jv (Brr.Tarray.buffer bytes)) edits))

let cursor w ~path ~offset =
  post w (Jv.obj [| "cmd", Jv.of_string "cursor"; "path", Jv.of_jstr path; "offset", Jv.of_int offset |]) None

let query w ~qid question =
  post w (Js.merge (Jv.obj [| "cmd", Jv.of_string "query"; "qid", Jv.of_int qid |]) (Json_value.to_json question)) None
