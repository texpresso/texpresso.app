(* (see sse.mli) *)

let v = Jstr.v
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok
let guard = Fut_result.guard

let blank_line = lazy (Js.re {|\r?\n\r?\n|})
let leading_blank_line = lazy (Js.re {|^\r?\n\r?\n|})
let newline = lazy (Js.re {|\r?\n|})
let leading_spaces = lazy (Js.re {|^\s+|})

let json_events response ~aborted handle =
  let reader = Text_stream.reader response in
  let buffer = ref Jstr.empty in
  let rec drain () =
    let end_ = match Js.exec (Lazy.force blank_line) !buffer with
      | Some m -> Brr.Regexp.Result.start_index m | None -> -1 in
    if end_ >= 0 then begin
      let event = Jstr.slice ~stop:end_ !buffer in
      buffer := Js.replace (Lazy.force leading_blank_line) ~by:"" (Jstr.slice ~start:end_ !buffer);
      let lines = Array.to_list (Js.split (Lazy.force newline) event) in
      let data = Jstr.concat ~sep:(v "\n") (List.filter_map (fun l ->
          if Jstr.starts_with ~prefix:(v "data:") l then
            Some (Js.replace (Lazy.force leading_spaces) ~by:"" (Jstr.slice ~start:5 l))
          else None) lines) in
      (if not (Jstr.is_empty data || Js.Str.equal data (v "[DONE]")) then
         match Json_value.parse data with
         | Some parsed -> handle parsed
         | None -> ());
      drain ()
    end in
  let rec loop () =
    let* chunk = Text_stream.read reader in
    match chunk with
    | None -> ok ()
    | Some chunk ->
      buffer := Jstr.append !buffer chunk;
      drain ();
      loop () in
  Fut.bind (guard loop) (fun r ->
      guard (fun () ->
          if aborted () then Text_stream.cancel reader;
          Text_stream.release_lock reader;
          Fut.return r))
