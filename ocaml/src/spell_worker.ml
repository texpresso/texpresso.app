(* The spell checker of the editor (spell.ml), away from the page, in
   spell-worker.js: it loads the Hunspell dictionaries of
   vendor/dictionaries (hunspell.ml), and checks words against all those in
   use: a word is right when one of the languages has it.

   Messages: { id, type: 'use', files } → { id, missing: [file] }
             { id, type: 'check', words } → { id, bad: [word] }
             { id, type: 'suggest', word } → { id, words: [word] }

   (A port of spell-worker.js.) *)

let v = Jstr.v
let global = Jv.global

(* The encoding the .aff names (SET), as TextDecoder knows it *)
let set_re = Js.re ~flags:"m" {|^SET\s+(\S+)|}
let iso_re = Js.re ~flags:"i" {|^ISO-?8859-(\d+)$|}
let decoder enc = Jv.new' (Jv.get global "TextDecoder") [| Jv.of_string enc |]
let encoding bytes =
  let head = Jv.to_jstr (Jv.call (decoder "latin1") "decode" [| Brr.Tarray.to_jv (Brr.Tarray.sub ~stop:4096 bytes) |]) in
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
  let bytes = Brr.Tarray.to_jv bytes in
  try Jv.to_jstr (Jv.call (Jv.new' (Jv.get global "TextDecoder") [| Jv.of_jstr enc |]) "decode" [| bytes |])
  with Jv.Error _ -> Jv.to_jstr (Jv.call (Jv.new' (Jv.get global "TextDecoder") [||]) "decode" [| bytes |])

let base = lazy (Jv.new' (Jv.get global "URL") [| Jv.of_string (Js.url "vendor/dictionaries/") |])

let fetch_bytes name : Brr.Tarray.uint8 Fut.or_error =
  let ( let* ) = Sync.( let* ) in
  let url = Jv.new' (Jv.get global "URL") [| Jv.of_string name; Lazy.force base |] in
  let* r = Sync.await_js (Jv.apply (Jv.get global "fetch") [| url |]) in
  if not (Js.truthy (Jv.get r "ok")) then
    Fut.return (Error (Jv.Error.v (Jstr.v (Printf.sprintf "%s: %d" name (Jv.to_int (Jv.get r "status"))))))
  else
    let* buffer = Sync.await_js (Jv.call r "arrayBuffer" [||]) in
    Fut.return (Ok (Brr.Tarray.of_buffer Brr.Tarray.Uint8 (Brr.Tarray.Buffer.of_jv buffer)))

(* file → its dictionary, or None (tried again next time) *)
let loaded : (string, Hunspell.t option Fut.t) Hashtbl.t = Hashtbl.create 8
let active = ref []

let load file =
  match Hashtbl.find_opt loaded file with
  | Some d -> d
  | None ->
    let aff = fetch_bytes (file ^ ".aff") and dic = fetch_bytes (file ^ ".dic") in
    let d = Fut.bind aff (fun aff -> Fut.map (fun dic ->
        match aff, dic with
        | Ok aff, Ok dic ->
          let enc = encoding aff in
          (try Ok (Hunspell.create (decode aff enc) (decode dic enc)) with
           | Jv.Error e -> Error e
           | exn -> Error (Jv.Error.v (Jstr.v (Printexc.to_string exn))))
        | Error e, _ | _, Error e -> Error e) dic) in
    let d = Fut.map (function
        | Ok h -> Some h
        | Error e ->
          Brr.Console.warn [ Jv.of_string "spell checker:"; Jv.repr e ];
          Hashtbl.remove loaded file;
          None) d in
    Hashtbl.replace loaded file d;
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
  let post fields = ignore (Jv.call global "postMessage" [| Jv.obj fields |]) in
  Jv.set global "onmessage" (Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      let id = Jv.get data "id" in
      (match Jv.to_string (Jv.get data "type") with
       | "use" ->
         let files = Jv.to_list Jv.to_string (Jv.get data "files") in
         Fut.await (Fut.of_list (List.map load files)) (fun dicts ->
             active := List.filter_map Fun.id dicts;
             post [| "id", id; "missing", Jv.of_list Jv.of_string
                                            (List.concat (List.map2 (fun f d -> if Option.is_none d then [ f ] else []) files dicts)) |])
       | "check" ->
         let words = Jv.to_list Jv.to_jstr (Jv.get data "words") in
         post [| "id", id; "bad", Jv.of_list Jv.of_jstr (if List.is_empty !active then [] else List.filter (fun w -> not (right w)) words) |]
       | "suggest" ->
         post [| "id", id; "words", Jv.of_list Jv.of_jstr (if List.is_empty !active then [] else suggest (Jv.to_jstr (Jv.get data "word"))) |]
       | _ -> ());
      Jv.undefined))
