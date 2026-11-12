(* (A port of spell-worker.js.) *)

let v = Jstr.v

(* The encoding the .aff names (SET), as TextDecoder knows it *)
let set_re = Js.re ~flags:"m" {|^SET\s+(\S+)|}
let iso_re = Js.re ~flags:"i" {|^ISO-?8859-(\d+)$|}
let encoding bytes =
  let head = Text_decoder.decode ~label:(v "latin1") (Brr.Tarray.sub ~stop:4096 bytes) in
  let set = match Js.exec set_re head with
    | Some m -> Option.get (Js.group m 1)
    | None -> v "UTF-8" in
  match Js.exec iso_re set with
  | Some m -> Jstr.append (v "iso-8859-") (Option.get (Js.group m 1))
  | None ->
    match Jstr.to_string set with
    | "microsoft-cp1251" -> v "windows-1251"
    | "TIS620-2533" -> v "tis-620"
    | _ -> set

let decode bytes enc =
  try Text_decoder.decode ~label:enc bytes
  with Js_error.Error _ -> Text_decoder.decode bytes

let base = lazy (Jstr.v (Js.url "vendor/dictionaries/"))

let fetch_bytes name : Brr.Tarray.uint8 Fut.or_error =
  let ( let* ) f k = Fut.bind f (function
      | Ok x -> (try k x with Js_error.Error e -> Fut.return (Error e))
      | Error e -> Fut.return (Error e)) in
  let url = Brr.Uri.to_jstr (Brr.Uri.v ~base:(Lazy.force base) (Jstr.v name)) in
  let* r = try Brr_io.Fetch.url url with Js_error.Error e -> Fut.return (Error e) in
  if not (Brr_io.Fetch.Response.ok r) then
    Fut.return (Error (Js_error.v (Jstr.v (Printf.sprintf "%s: %d" name (Brr_io.Fetch.Response.status r)))))
  else
    let* buffer = Brr_io.Fetch.Body.array_buffer (Brr_io.Fetch.Response.as_body r) in
    Fut.return (Ok (Brr.Tarray.of_buffer Brr.Tarray.Uint8 buffer))

(* file → its dictionary, or None (tried again next time) *)
let loaded : Hunspell.t option Fut.t Js.Strings.t = Js.Strings.create 8
let active = ref []

let load file =
  match Js.Strings.find_opt loaded file with
  | Some d -> d
  | None ->
    let aff = fetch_bytes (file ^ ".aff") and dic = fetch_bytes (file ^ ".dic") in
    let d = Fut.bind aff (fun aff -> Fut.map (fun dic ->
        match aff, dic with
        | Ok aff, Ok dic ->
          let enc = encoding aff in
          (try Ok (Hunspell.create (decode aff enc) (decode dic enc)) with
           | exn -> Error (Js_error.of_any exn))
        | Error e, _ | _, Error e -> Error e) dic) in
    let d = Fut.map (function
        | Ok h -> Some h
        | Error e ->
          Brr.Console.warn [ Jstr.v "spell checker:"; e ];
          Js.Strings.remove loaded file;
          None) d in
    Js.Strings.replace loaded file d;
    d

(* Right in one of the languages; with an apostrophe, also as the word
   after an elision (l'homme, dell'anno) or before a possessive ('s) *)
let apostrophe_re = Js.re {|['’]|}
let curly_re = Js.re ~flags:"g" "’"
let elided_re = Js.re ~flags:"u" {|^\p{L}{1,4}'(.+)$|}
let possessive_re = Js.re {|^(.+)'s$|}
let right word =
  let forms =
    if not (Js.test apostrophe_re word) then [ word ]
    else
      let straight = Js.replace curly_re ~by:"'" word in
      let group re = match Js.exec re straight with Some m -> Option.to_list (Js.group m 1) | None -> [] in
      word :: straight :: group elided_re @ group possessive_re in
  List.exists (fun w -> List.exists (fun d -> Hunspell.check d w) !active) forms

(* A few of each language in turn *)
let suggest word =
  let lists = List.map (fun d -> Array.of_list (Hunspell.suggest d word)) !active in
  let out = ref [] in
  let i = ref 0 in
  while List.length !out < 8 && List.exists (fun l -> !i < Array.length l) lists do
    List.iter (fun l ->
        if !i < Array.length l && not (Jstr.is_empty l.(!i)) && not (List.exists (Js.Str.equal l.(!i)) !out) then
          out := !out @ [ l.(!i) ])
      lists;
    incr i
  done;
  List.filteri (fun i _ -> i < 8) !out

let main () =
  Spell_messages.on_message (function
      | Use { id; files } ->
        Fut.await (Fut.of_list (List.map load files)) (fun dicts ->
            active := List.filter_map Fun.id dicts;
            Spell_messages.missing id (List.concat (List.map2 (fun f d -> if Option.is_none d then [ f ] else []) files dicts)))
      | Check { id; words } ->
        Spell_messages.bad id (if List.is_empty !active then [] else List.filter (fun w -> not (right w)) words)
      | Suggest { id; word } ->
        Spell_messages.words id (if List.is_empty !active then [] else suggest word)
      | Other -> ())
