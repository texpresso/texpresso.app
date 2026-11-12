(* Dropbox's API over HTTP *)

open Brr

type response = Jv.t

type body = No_body | Form of (string * Jstr.t) list | Text of Jstr.t | Bytes of Tarray.uint8

let post url ~headers body : response Fut.or_error =
  let body = match body with
    | No_body -> Jv.undefined
    | Form params ->
      Jv.new' (Jv.get Jv.global "URLSearchParams") [| Jv.obj (Array.of_list (List.map (fun (k, x) -> k, Jv.of_jstr x) params)) |]
    | Text s -> Jv.of_jstr s
    | Bytes b -> Tarray.to_jv b in
  let headers = Jv.obj (Array.of_list (List.map (fun (k, x) -> k, Jv.of_jstr x) headers)) in
  try
    Fut.of_promise ~ok:Fun.id
      (Jv.apply (Jv.get Jv.global "fetch")
         [| Jv.of_jstr url; Jv.obj [| "method", Jv.of_string "POST"; "headers", headers; "body", body |] |])
  with Jv.Error e -> Fut.return (Error e)

let ok r = Js.truthy (Jv.get r "ok")
let status r = Jv.to_int (Jv.get r "status")
let retry_after r =
  let retry = Jv.to_float (Jv.apply (Jv.get Jv.global "Number")
                             [| Jv.call (Jv.get r "headers") "get" [| Jv.of_string "Retry-After" |] |]) in
  if Float.is_nan retry then 0. else retry

type json = Jv.t

let await ok f = try Fut.of_promise ~ok (f ()) with Jv.Error e -> Fut.return (Error e)
let json r = await Fun.id (fun () -> Jv.call r "json" [||])
let text r = await Jv.to_jstr (fun () -> Jv.call r "text" [||])
let bytes r = await (fun b -> Tarray.of_jv (Jv.new' (Jv.get Jv.global "Uint8Array") [| b |])) (fun () -> Jv.call r "arrayBuffer" [||])

type arg = Jv.t

let str = Jv.of_jstr
let list_folder ?include_deleted ~path ~recursive () =
  Jv.obj (Array.append [| "path", str path; "recursive", Jv.of_bool recursive |]
            (match include_deleted with Some d -> [| "include_deleted", Jv.of_bool d |] | None -> [||]))
let cursor c = Jv.obj [| "cursor", (match c with Some c -> str c | None -> Jv.undefined) |]
let path p = Jv.obj [| "path", str p |]
let upload ~path ~update =
  let mode = match update with
    | Some rev -> Jv.obj [| ".tag", Jv.of_string "update"; "update", str rev |]
    | None -> Jv.obj [| ".tag", Jv.of_string "add" |] in
  Jv.obj [| "path", str path; "autorename", Jv.false'; "mute", Jv.true'; "strict_conflict", Jv.true'; "mode", mode |]
let delete ~path ~parent_rev =
  Jv.obj (Array.append [| "path", str path |] (match parent_rev with Some r -> [| "parent_rev", str r |] | None -> [||]))
let create_folder p = Jv.obj [| "path", str p; "autorename", Jv.false' |]
let longpoll ~cursor ~timeout = Jv.obj [| "cursor", str cursor; "timeout", Jv.of_int timeout |]

let to_json a = Jv.to_jstr (Jv.call Dom.json "stringify" [| a |])

(* JSON in an HTTP header: ASCII only *)
let non_ascii = Js.re ~flags:"g" "[\\u007f-\\uffff]"
let header a =
  let json = Jv.call Dom.json "stringify" [| Option.value a ~default:Jv.null |] in
  Jv.to_jstr (Jv.call json "replace" [| Regexp.to_jv non_ascii; Jv.callback ~arity:1 (fun c ->
      let code = Jv.to_int (Jv.call c "charCodeAt" [| Jv.of_int 0 |]) in
      Jv.of_string (Printf.sprintf "\\u%04x" code)) |])

type token = { access_token : Jstr.t; expires_in : float; refresh_token : Jstr.t }
let token j =
  { access_token = Jv.to_jstr (Jv.get j "access_token"); expires_in = Jv.to_float (Jv.get j "expires_in");
    refresh_token = Jv.to_jstr (Jv.get j "refresh_token") }

let nullable_str x = if Jv.is_none x then None else Some (Jv.to_jstr x)
let token_error j =
  let d = Jv.get j "error_description" in
  nullable_str (if Jv.is_none d then Jv.get j "error" else d)

let empty = Jv.obj [||]

type entry = { tag : Jstr.t; name : Jstr.t; path_lower : Jstr.t; path_display : Jstr.t; rev : Jstr.t; size : float }
type listing = { entries : entry list; cursor : Jstr.t option; has_more : bool }

let entry e =
  { tag = Jv.to_jstr (Jv.get e ".tag"); name = Jv.to_jstr (Jv.get e "name");
    path_lower = Jv.to_jstr (Jv.get e "path_lower"); path_display = Jv.to_jstr (Jv.get e "path_display");
    rev = Jv.to_jstr (Jv.get e "rev"); size = Jv.to_float (Jv.get e "size") }
let listing j =
  { entries = Jv.to_list entry (Jv.get j "entries"); cursor = nullable_str (Jv.get j "cursor");
    has_more = Js.truthy (Jv.get j "has_more") }

let rev j = Jv.to_jstr (Jv.get j "rev")
let metadata_path j = Jv.to_jstr (Jv.get (Jv.get j "metadata") "path_display")
let account_name me =
  let email = Jv.get me "email" in
  if not (Jv.is_none email) then Some (Jv.to_jstr email)
  else
    let n = Jv.get me "name" in
    nullable_str (if Jv.is_none n then Jv.undefined else Jv.get n "display_name")

type changes = { changes : bool; backoff : float option }
let changes j =
  let b = Jv.get j "backoff" in
  { changes = Js.truthy (Jv.get j "changes"); backoff = (if Js.truthy b then Some (Jv.to_float b) else None) }

let error_summary body =
  try let s = Jv.get (Jv.call Dom.json "parse" [| Jv.of_jstr body |]) "error_summary" in
    if Jv.is_none s then body else Jv.to_jstr s
  with Jv.Error _ -> body

(* new DropboxError(status, summary, retryAfter) *)
let error ?retry status summary =
  let text = match summary with
    | Some s when not (Jstr.is_empty s) -> s
    | _ -> Jstr.append (Jstr.v "HTTP ") (Jstr.of_int status) in
  let e = Jv.new' (Jv.get Jv.global "Error") [| Jv.of_jstr (Jstr.append (Jstr.v "Dropbox: ") text) |] in
  Jv.set e "status" (Jv.of_int status);
  Jv.set e "summary" (Jv.of_jstr (Option.value summary ~default:Jstr.empty));
  Jv.set e "retryAfter" (match retry with Some r -> Jv.of_float r | None -> Jv.undefined);
  Jv.to_error e

let field (e : Jv.Error.t) k = let e = Jv.of_error e in if Jv.is_none e then Jv.undefined else Jv.get e k
let error_status e = let s = field e "status" in if Jv.is_none s then None else Some (Jv.to_int s)
let error_summary_of e = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| field e "summary" |])

let authorize_url base params =
  let url = Jv.new' (Jv.get Jv.global "URL") [| Jv.of_jstr base |] in
  List.iter (fun (k, x) -> ignore (Jv.call (Jv.get url "searchParams") "set" [| Jv.of_string k; Jv.of_jstr x |])) params;
  Jv.to_jstr (Jv.get url "href")

let open_window url ~name ~features =
  Js.truthy (Jv.call Jv.global "open" [| Jv.of_jstr url; Jv.of_string name; Jv.of_string features |])

type redirect = { state : Jstr.t option; error : Jstr.t option; code : Jstr.t }

let listen name f =
  let channel = Jv.new' (Jv.get Jv.global "BroadcastChannel") [| Jv.of_string name |] in
  Jv.set channel "onmessage" (Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      let get k = if Jv.is_none data then Jv.undefined else Jv.get data k in
      let st = get "state" and err = get "error" in
      f { state = (if Js.Str.equal (Jv.typeof st) (Jstr.v "string") then Some (Jv.to_jstr st) else None);
          error = (if Js.truthy err then Some (Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| err |])) else None);
          code = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| get "code" |]) };
      Jv.undefined));
  fun () -> ignore (Jv.call channel "close" [||])
