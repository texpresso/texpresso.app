(* The Web API of Zotero (see zotero.mli): the key of the user, the
   libraries it reaches, and a copy of their items kept in this browser. *)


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

(* The account of this browser: the key, its user, the libraries used
   (None: all) *)
type account = { key : Jstr.t; user_id : Jstr.t; username : Jstr.t; used : Jstr.t list option }
module Account = Stored_account.Make (struct
    type t = account
    let key = "zotero"
    let decode a =
      let a = Idb.Value.to_json a in
      if J.truthy a then
        let used = J.get a "libraries" in
        Some { key = J.text (J.get a "key" |? J.of_string ""); user_id = J.text (J.get a "userID" |? J.of_string "");
               username = J.text (J.get a "username" |? J.of_string "");
               used = (if J.is_array used then Some (J.to_jstr_list used) else None) }
      else None
    let encode a =
      Idb.Value.of_json (J.obj [ "key", J.of_jstr a.key; "userID", J.of_jstr a.user_id; "username", J.of_jstr a.username;
                                 "libraries", (match a.used with
                                     | Some l -> J.array (List.map J.of_jstr l) | None -> J.null) ])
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

(* All the answers of a listing, page by page (Total-Results); path has a
   query already or not *)
let all ?key ?(headers = []) path : (J.t list * Fetch.Response.t option) Fut.or_error =
  let sep = if Option.is_some (Jstr.find_sub ~sub:(v "?") path) then "&" else "?" in
  let rec go start acc first =
    let* response = request ?key ~headers (Jstr.concat [ path; v (Printf.sprintf "%slimit=%d&start=%d" sep page start) ]) in
    if Fetch.Response.status response = 304 then ok ([], None)
    else begin
      let first = match first with Some f -> Some f | None -> Some response in
      let* items = Http.json response in
      let items = J.to_list items in
      let total = Option.value ~default:0 (int_header "Total-Results" response) in
      let acc = List.rev_append items acc and next = start + List.length items in
      if List.is_empty items || next >= total then ok (List.rev acc, first) else go next acc first
    end in
  go 0 [] None

let connect key =
  let* k = call ~key (v "/keys/current") in
  let user_id = J.text (J.get k "userID") and username = J.text (J.get k "username" |? J.of_string "") in
  if Jstr.is_empty user_id then fail 0 (v "this key has no user")
  else
    let* () = Account.save (Some { key; user_id; username; used = None }) in
    ok username

let connected = Account.connected
let username () =
  let* a = Account.load () in
  ok (Option.map (fun a -> a.username) a)

type library = { lib : Jstr.t; name : Jstr.t }

let libraries () =
  let* a = Account.load () in
  match a with
  | None -> fail 401 (v "not connected")
  | Some a ->
    let* groups, _ = all (Jstr.concat [ v "/users/"; a.user_id; v "/groups" ]) in
    ok ({ lib = Jstr.append (v "users/") a.user_id; name = v "My Library" }
        :: List.map (fun g ->
            { lib = Jstr.append (v "groups/") (J.text (J.get g "id"));
              name = J.text (J.get (J.get g "data") "name") }) groups)

let used () =
  let* a = Account.load () in
  ok (match a with Some a -> a.used | None -> None)

(* {1 The items} *)

type item = { ikey : Jstr.t; citekey : Jstr.t; title : Jstr.t; creators : Jstr.t; year : Jstr.t;
              entry : Jstr.t; lib : Jstr.t; version : int }

(* The key of an entry: the item's Citation Key, else that of its Extra,
   else that of the export *)
let extra_key = Js.re ~flags:"mi" {|^\s*Citation Key:\s*(\S+)\s*$|}
let entry_key = Js.re {|^(\s*@[A-Za-z]+\s*\{)\s*([^,\s]*)\s*,|}
let dollars = Js.re ~flags:"g" {|\$|}
let year_re = Js.re {|\b(\d{4})\b|}

let citation_key data =
  match J.string (J.get data "citationKey") with
  | Some k when not (Jstr.is_empty (Jstr.trim k)) -> Some (Jstr.trim k)
  | _ ->
    match J.string (J.get data "extra") with
    | Some extra -> Option.bind (Js.exec extra_key extra) (fun m -> Js.group m 1)
    | None -> None

let with_key entry key =
  (* (a $ of the key, as itself in the replacement) *)
  let key = Js.replace dollars ~by:"$$$$" key in
  Js.replace entry_key ~by:(Jstr.to_string (Jstr.concat [ v "$1"; key; v "," ])) entry

let rekey ~entry ~data =
  match citation_key data with
  | None -> entry
  | Some key -> with_key entry key

let key_of_entry entry = Option.bind (Js.exec entry_key entry) (fun m -> Js.group m 2)

let item_of lib j =
  let data = J.get j "data" in
  let entry = Jstr.trim (J.text (J.get j "bibtex" |? J.of_string "")) in
  if Jstr.is_empty entry then None
  else
    let entry = rekey ~entry ~data in
    match key_of_entry entry with
    | None -> None
    | Some citekey ->
      let creators = List.filter_map (fun c ->
          match J.string (J.get c "lastName"), J.string (J.get c "name") with
          | Some n, _ | None, Some n when not (Jstr.is_empty n) -> Some n
          | _ -> None) (J.to_list (J.get data "creators" |? J.array [])) in
      let creators = match creators with
        | a :: b :: _ :: _ -> Jstr.concat [ a; v ", "; b; v " et al." ]
        | l -> Jstr.concat ~sep:(v ", ") l in
      let year = match J.string (J.get data "date") with
        | Some d -> Option.value ~default:Jstr.empty (Option.bind (Js.exec year_re d) (fun m -> Js.group m 1))
        | None -> Jstr.empty in
      Some { ikey = J.text (J.get j "key"); citekey; title = J.text (J.get data "title" |? J.of_string "");
             creators; year; entry; lib; version = (let n = J.get j "version" in if J.is_number n then J.as_int n else 0) }

let item_to_json i =
  J.obj [ "k", J.of_jstr i.ikey; "c", J.of_jstr i.citekey; "t", J.of_jstr i.title; "a", J.of_jstr i.creators;
          "y", J.of_jstr i.year; "e", J.of_jstr i.entry; "v", J.of_int i.version ]
let item_of_json lib j =
  let s k = J.text (J.get j k |? J.of_string "") in
  { ikey = s "k"; citekey = s "c"; title = s "t"; creators = s "a"; year = s "y"; entry = s "e"; lib;
    version = (let n = J.get j "v" in if J.is_number n then J.as_int n else 0) }

(* A library as kept: its version (Last-Modified-Version), its items *)
type copy = { name : Jstr.t; lversion : int; items : item list; updated : float }

let state_key lib = "zotero-library:" ^ Jstr.to_string lib
let copies : (Jstr.t * copy) list ref = ref []
let loaded = ref false

let load_copy lib : copy option Fut.or_error =
  let* s = Project.state (state_key lib) in
  match s with
  | Some s when Idb.Value.truthy s ->
    let j = Idb.Value.to_json s in
    ok (Some { name = J.text (J.get j "name" |? J.of_string ""); lversion = J.as_int (J.get j "version" |? J.of_int 0);
               items = List.map (item_of_json lib) (J.to_list (J.get j "items" |? J.array []));
               updated = J.number (J.get j "updated" |? J.of_int 0) })
  | _ -> ok None

let save_copy lib c =
  Project.set_state (state_key lib)
    (Some (Idb.Value.of_json (J.obj [ "name", J.of_jstr c.name; "version", J.of_int c.lversion;
                                      "items", J.array (List.map item_to_json c.items);
                                      "updated", J.of_float c.updated ])))

(* The libraries used, of the account (all: those listed) *)
let used_of (all : library list) used = match used with
  | None -> all
  | Some used -> List.filter (fun (l : library) -> List.exists (Jstr.equal l.lib) used) all

(* The copies of the libraries used, loaded once *)
let load () : unit Fut.or_error =
  if !loaded then ok ()
  else
    let* a = Account.load () in
    match a with
    | None -> loaded := true; ok ()
    | Some _ ->
      (* (the libraries copied at the last update) *)
      let* ids = Project.state "zotero-libraries" in
      let ids = match ids with Some l when Idb.Value.truthy l -> J.to_jstr_list (Idb.Value.to_json l) | _ -> [] in
      let rec go acc = function
        | [] -> ok (List.rev acc)
        | lib :: rest ->
          let* c = load_copy lib in
          go (match c with Some c -> (lib, c) :: acc | None -> acc) rest in
      let* cs = go [] ids in
      copies := cs;
      loaded := true;
      ok ()

let items () = List.concat_map (fun (_, c) -> c.items) !copies
let copies_now () = List.map (fun (lib, c) -> lib, c.name, List.length c.items, c.updated) !copies

let find citekey = List.find_opt (fun i -> Jstr.equal i.citekey citekey) (items ())

(* A library brought up to date: the items changed since its version (with
   their BibTeX), less those deleted or trashed since *)
let update_library (l : library) : (copy * int) Fut.or_error =
  let* old = match List.assoc_opt l.lib !copies with
    | Some c -> ok (Some c)
    | None -> load_copy l.lib in
  let since = match old with Some c -> c.lversion | None -> 0 in
  let headers = if since > 0 then [ "If-Modified-Since-Version", string_of_int since ] else [] in
  let* changed, first = all ~headers (Jstr.concat [ v "/"; l.lib; v (Printf.sprintf "/items/top?format=json&include=data,bibtex&since=%d" since) ]) in
  match first with
  | None ->
    (* (304: unchanged) *)
    let c = match old with Some c -> { c with name = l.name; updated = Js_date.now () }
                           | None -> { name = l.name; lversion = since; items = []; updated = Js_date.now () } in
    ok (c, 0)
  | Some first ->
    let lversion = Option.value ~default:since (int_header "Last-Modified-Version" first) in
    let* gone =
      if since = 0 then ok []
      else
        let* deleted = call (Jstr.concat [ v "/"; l.lib; v (Printf.sprintf "/deleted?since=%d" since) ]) in
        let* trashed, _ = all (Jstr.concat [ v "/"; l.lib; v (Printf.sprintf "/items/trash?format=json&since=%d" since) ]) in
        ok (J.to_jstr_list (J.get deleted "items" |? J.array []) @ List.map (fun t -> J.text (J.get t "key")) trashed) in
    let fresh = List.filter_map (item_of l.lib) changed in
    let replaced = List.map (fun i -> i.ikey) fresh @ gone in
    let kept = match old with
      | Some c -> List.filter (fun i -> not (List.exists (Jstr.equal i.ikey) replaced)) c.items
      | None -> [] in
    let items = List.sort (fun a b -> Jstr.compare a.citekey b.citekey) (fresh @ kept) in
    ok ({ name = l.name; lversion; items; updated = Js_date.now () }, List.length fresh + List.length gone)

let updating = ref None

let update () : int Fut.or_error =
  match !updating with
  | Some f -> f
  | None ->
    let f = Fut_result.guard (fun () ->
        let* a = Account.load () in
        match a with
        | None -> ok 0
        | Some a ->
          let* libs = libraries () in
          let libs = used_of libs a.used in
          let rec go acc n = function
            | [] -> ok (List.rev acc, n)
            | l :: rest ->
              let* c, k = update_library l in
              let* () = save_copy l.lib c in
              go ((l.lib, c) :: acc) (n + k) rest in
          let* cs, n = go [] 0 libs in
          (* (copies of libraries no longer used: forgotten) *)
          let* () = List.fold_left (fun acc (lib, _) ->
              let* () = acc in
              if List.mem_assoc lib cs then ok () else Project.set_state (state_key lib) None) (ok ()) !copies in
          let* () = Project.set_state "zotero-libraries"
              (Some (Idb.Value.of_json (J.array (List.map (fun (lib, _) -> J.of_jstr lib) cs)))) in
          copies := cs;
          loaded := true;
          ok n) in
    updating := Some f;
    Fut.map (fun r -> updating := None; r) f

let set_used used =
  let* a = Account.load () in
  match a with
  | None -> ok ()
  | Some a ->
    let* () = Account.save (Some { a with used }) in
    copies := List.filter (fun (lib, _) -> match used with Some u -> List.exists (Jstr.equal lib) u | None -> true) !copies;
    ok ()

let disconnect () =
  let* () = load () in
  let ids = List.map fst !copies in
  copies := [];
  let rec forget = function
    | [] -> ok ()
    | lib :: rest -> let* () = Project.set_state (state_key lib) None in forget rest in
  let* () = forget ids in
  let* () = Project.set_state "zotero-libraries" None in
  Account.save None

(* The items whose key, authors, title or year have all the words *)
let search query =
  let words = List.filter (fun w -> not (Jstr.is_empty w)) (Jstr.cuts ~sep:(v " ") (Jstr.lowercased (Jstr.trim query))) in
  let text i = Jstr.lowercased (Jstr.concat ~sep:(v " ") [ i.citekey; i.creators; i.title; i.year ]) in
  List.filter (fun i -> let t = text i in List.for_all (fun w -> Jstr.find_sub ~sub:w t <> None) words) (items ())
