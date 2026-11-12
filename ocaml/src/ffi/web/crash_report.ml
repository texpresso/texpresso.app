(* Crash reports *)

type sent = { at : float; repeats : float }

let number x = if Js.Str.equal (Jv.typeof x) (Jstr.v "number") then Jv.to_float x else Float.nan

let load_sent key =
  let log = Local_storage.load key (Jv.obj [||]) in
  try
    List.filter_map (fun e ->
        let s = Jv.Jarray.get e 1 in
        if not (Js.truthy s) then None
        else
          let r = Jv.get s "repeats" in
          Some (Jv.to_jstr (Jv.Jarray.get e 0), { at = number (Jv.get s "at"); repeats = (if Jv.is_none r then 0. else number r) }))
      (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| log |]))
  with Jv.Error _ -> []

let save_sent key log =
  let o = Jv.obj [||] in
  List.iter (fun (k, s) -> Jv.set' o k (Jv.obj [| "at", Jv.of_float s.at; "repeats", Jv.of_float s.repeats |])) log;
  Local_storage.save key o

type report = {
  kind : string; message : Jstr.t; stack : Jstr.t; repeats : float; uid : Jstr.t; version : string; bundle : Jstr.t;
}

let send ~url:to_ r =
  let body = Jv.obj [|
      "kind", Jv.of_string r.kind; "message", Jv.of_jstr r.message; "stack", Jv.of_jstr r.stack;
      "repeats", Jv.of_float r.repeats; "uid", Jv.of_jstr r.uid; "version", Jv.of_string r.version;
      "bundle", Jv.of_jstr r.bundle; "agent", Jv.get (Jv.get Jv.global "navigator") "userAgent" |] in
  let open Brr_io.Fetch in
  let init = Request.init ~method':(Jstr.v "POST") ~keepalive:true
      ~headers:(Headers.of_assoc [ Jstr.v "Content-Type", Jstr.v "application/json" ])
      ~body:(Body.of_jstr (Jv.to_jstr (Jv.call Dom.json "stringify" [| body |]))) () in
  ignore (url ~init (Jstr.v to_))
