(* The Web API of Zotero, for a bibliography made from a library (see
   zotero.mli): the key of the user, the libraries and collections it
   reaches, the export of the items as a .bib. *)

open Brr

module J = Json_value
let ( |? ) = J.( |? )
module Fetch = Brr_io.Fetch

let v = Jstr.v
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let api = v "https://api.zotero.org"
let page = 100 (* the most items the API gives in one answer *)

let error status message =
  let m = if Jstr.is_empty message then Jstr.append (v "HTTP ") (v (string_of_int status)) else message in
  Js_error.v ~status (Jstr.append (v "Zotero: ") m)
let fail status message = Fut.return (Error (error status message))

(* The account of this browser: the key, its user *)
type account = { key : Jstr.t; user_id : Jstr.t; username : Jstr.t }
module Account = Stored_account.Make (struct
    type t = account
    let key = "zotero"
    let decode a =
      let a = Idb.Value.to_json a in
      if J.truthy a then
        Some { key = J.text (J.get a "key" |? J.of_string ""); user_id = J.text (J.get a "userID" |? J.of_string "");
               username = J.text (J.get a "username" |? J.of_string "") }
      else None
    let encode a = Idb.Value.of_json (J.obj [ "key", J.of_jstr a.key; "userID", J.of_jstr a.user_id;
                                              "username", J.of_jstr a.username ])
  end)

(* A request to the API: its answer if ok, or 304 (not modified) *)
let request ?key ?(headers = []) path : Fetch.Response.t Fut.or_error =
  let* key = match key with
    | Some k -> ok k
    | None -> let* a = Account.load () in ok (match a with Some a -> a.key | None -> Jstr.empty) in
  if Jstr.is_empty key then fail 401 (v "not connected")
  else begin
    let headers = [ "Zotero-API-Key", Jstr.to_string key; "Zotero-API-Version", "3" ] @ headers in
    let* response = Http.fetch ~headers ~cache:"no-cache" (Jstr.append api path) in
    let status = Fetch.Response.status response in
    if Fetch.Response.ok response || status = 304 then ok response
    else
      let* text = Fetch.Body.text (Fetch.Response.as_body response) in
      let text = match status with
        | 403 -> v "this key may not read this library (its access, on zotero.org: Settings, Security)"
        | _ -> Jstr.trim text in
      fail status text
  end

let int_header name response =
  match Fetch.Headers.find (v name) (Fetch.Response.headers response) with
  | None -> None
  | Some h -> let f = Jstr.to_float h in if Float.is_nan f then None else Some (Float.to_int f)

let call ?key path : J.t Fut.or_error =
  let* response = request ?key path in
  Http.json response

let connect key =
  let* k = call ~key (v "/keys/current") in
  let user_id = J.text (J.get k "userID") and username = J.text (J.get k "username" |? J.of_string "") in
  if Jstr.is_empty user_id then fail 0 (v "this key has no user")
  else
    let* () = Account.save (Some { key; user_id; username }) in
    ok username

let connected = Account.connected
let username () =
  let* a = Account.load () in
  ok (Option.map (fun a -> a.username) a)
let disconnect () = Account.save None

(* All the answers of a listing, page by page (Total-Results) *)
let all ?key path : J.t list Fut.or_error =
  let rec go start acc =
    let* response = request ?key (Jstr.concat [ path; v (Printf.sprintf "?limit=%d&start=%d" page start) ]) in
    let* items = Http.json response in
    let items = J.to_list items in
    let total = Option.value ~default:0 (int_header "Total-Results" response) in
    let acc = List.rev_append items acc and next = start + List.length items in
    if List.is_empty items || next >= total then ok (List.rev acc) else go next acc in
  go 0 []

type library = { lib : Jstr.t; name : Jstr.t }

let libraries () =
  let* a = Account.load () in
  match a with
  | None -> fail 401 (v "not connected")
  | Some a ->
    let* groups = all (Jstr.concat [ v "/users/"; a.user_id; v "/groups" ]) in
    ok ({ lib = Jstr.append (v "users/") a.user_id; name = v "My Library" }
        :: List.map (fun g ->
            { lib = Jstr.append (v "groups/") (J.text (J.get g "id"));
              name = J.text (J.get (J.get g "data") "name") }) groups)

type collection = { key : Jstr.t; path : Jstr.t }

let collections lib =
  let* cs = all (Jstr.concat [ v "/"; lib; v "/collections" ]) in
  let info = List.map (fun c ->
      let d = J.get c "data" in
      J.text (J.get c "key"), (J.text (J.get d "name"), J.string (J.get d "parentCollection"))) cs in
  (* (parentCollection: a key, or false) *)
  let rec path key depth =
    match List.assoc_opt key info with
    | None -> Jstr.empty
    | Some (name, parent) ->
      match parent with
      | Some p when depth < 32 && List.mem_assoc p info -> Jstr.concat [ path p (depth + 1); v " / "; name ]
      | _ -> name in
  ok (List.sort (fun a b -> Jstr.compare a.path b.path)
        (List.map (fun (key, _) -> { key; path = path key 0 }) info))

type link = {
  library : Jstr.t; library_name : Jstr.t;
  collection : Jstr.t option; collection_name : Jstr.t option;
  file : Jstr.t; format : Jstr.t; version : int option;
}

let link_of_json j =
  if not (J.truthy j) then None
  else
    let opt k = J.string (J.get j k) in
    match opt "library", opt "file" with
    | Some library, Some file ->
      Some { library; library_name = Option.value ~default:library (opt "library_name");
             collection = opt "collection"; collection_name = opt "collection_name"; file;
             format = Option.value ~default:(v "biblatex") (opt "format");
             version = (let n = J.get j "version" in if J.is_number n then Some (J.as_int n) else None) }
    | _ -> None

let link_to_json l =
  let opt = function Some s -> J.of_jstr s | None -> J.null in
  J.obj [ "library", J.of_jstr l.library; "library_name", J.of_jstr l.library_name;
          "collection", opt l.collection; "collection_name", opt l.collection_name;
          "file", J.of_jstr l.file; "format", J.of_jstr l.format;
          "version", (match l.version with Some n -> J.of_int n | None -> J.null) ]

let where l =
  match l.collection_name with
  | Some c -> Jstr.concat [ l.library_name; v " / "; c ]
  | None -> l.library_name

(* The key of an entry: the item's Citation Key, else that of its Extra *)
let extra_key = Js.re ~flags:"mi" {|^\s*Citation Key:\s*(\S+)\s*$|}
let entry_key = Js.re {|^(\s*@[A-Za-z]+\{)[^,]*,|}
let dollars = Js.re ~flags:"g" {|\$|}

let citation_key data =
  match J.string (J.get data "citationKey") with
  | Some k when not (Jstr.is_empty (Jstr.trim k)) -> Some (Jstr.trim k)
  | _ ->
    match J.string (J.get data "extra") with
    | Some extra -> Option.bind (Js.exec extra_key extra) (fun m -> Js.group m 1)
    | None -> None

let rekey ~entry ~data =
  match citation_key data with
  | None -> entry
  | Some key ->
    (* (a $ of the key, as itself in the replacement) *)
    let key = Js.replace dollars ~by:"$$$$" key in
    Js.replace entry_key ~by:(Jstr.to_string (Jstr.concat [ v "$1"; key; v "," ])) entry

type export = { text : Jstr.t; entries : int; version : int }

let export ?(force = false) l =
  let base = Jstr.concat [ v "/"; l.library;
                           (match l.collection with Some c -> Jstr.append (v "/collections/") c | None -> Jstr.empty);
                           v "/items/top?format=json&include=data,"; l.format ] in
  let unchanged = match l.version with Some n when not force -> [ "If-Modified-Since-Version", string_of_int n ] | _ -> [] in
  (* the first page: unchanged (304), or the version and the number of items *)
  let* first = request ~headers:unchanged (Jstr.concat [ base; v (Printf.sprintf "&limit=%d&start=0" page) ]) in
  if Fetch.Response.status first = 304 then ok None
  else begin
    let version = Option.value ~default:0 (int_header "Last-Modified-Version" first) in
    let total = Option.value ~default:0 (int_header "Total-Results" first) in
    let* items = Http.json first in
    let rec rest start acc =
      if start >= total then ok (List.rev acc)
      else
        let* response = request (Jstr.concat [ base; v (Printf.sprintf "&limit=%d&start=%d" page start) ]) in
        let* items = Http.json response in
        let items = J.to_list items in
        if List.is_empty items then ok (List.rev acc)
        else rest (start + List.length items) (List.rev_append items acc) in
    let items = J.to_list items in
    let* items = rest (List.length items) (List.rev items) in
    let entries = List.filter_map (fun item ->
        let entry = Jstr.trim (J.text (J.get item (Jstr.to_string l.format) |? J.of_string "")) in
        if Jstr.is_empty entry then None else Some (rekey ~entry ~data:(J.get item "data"))) items in
    let head = Jstr.concat [
        v "% Made by TeXpresso from Zotero: "; where l; v (Printf.sprintf " (version %d).\n" version);
        v "% Made again when the library changes: edit the items in Zotero, not here.\n\n" ] in
    ok (Some { text = Jstr.concat [ head; Jstr.concat ~sep:(v "\n\n") entries; v "\n" ];
               entries = List.length entries; version })
  end
