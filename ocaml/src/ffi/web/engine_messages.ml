(* (see engine_messages.mli) *)

type bundle = {
  name : string;
  title : string;
  files : string;
  list : string;
  deps : string option;
  format : string;
  luatex_format : string option;
  luatex_cache : string option;
}

type bundles = Jv.t

let bundle_of_js b =
  let s k = Jv.to_string (Jv.get b k) and o k = Jv.to_option Jv.to_string (Jv.get b k) in
  let name = s "name" in
  { name; title = Option.value ~default:name (o "title"); files = s "files"; list = s "list"; deps = o "deps"; format = s "format";
    luatex_format = o "luatexFormat"; luatex_cache = o "luatexCache" }

let bundle bundles name =
  let name = match name with Some n -> Jv.of_string n | None -> Jv.null in
  Option.map bundle_of_js (Jv.to_option Fun.id (Jv.call bundles "get" [| name |]))

let bundle_list bundles =
  List.map bundle_of_js (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call bundles "values" [||] |]))

let bundles_of_jv x = x

let set_main f =
  Jv.set Jv.global "texpresso_ocaml" (Jv.obj [|
      "worker", Jv.obj [| "main", Jv.callback ~arity:2 (fun bundles default ->
          f bundles (Jv.to_string default); Jv.undefined) |] |])

let param name =
  let given = Jv.get Jv.global "texpresso_params" in
  if Jv.is_some given && Jv.is_some (Jv.get given name) then Some (Jv.to_string (Jv.get given name))
  else
    let params = Jv.new' (Jv.get Jv.global "URLSearchParams") [| Jv.get (Jv.get Jv.global "location") "search" |] in
    Jv.to_option Jv.to_string (Jv.call params "get" [| Jv.of_string name |])

type id = Jv.t
let no_id = Jv.null

type contents = Text of Jstr.t | Bytes of Brr.Tarray.uint8
type edit = int * int * Brr.Tarray.uint8
type raw = Jv.t

type message =
  | Files of { put : (string * contents) list; remove : string list; version : int option }
  | Patch of { path : string; edits : edit list; version : int option }
  | Cursor of { path : string; offset : int }
  | Start of { id : id; name : string; seeds : (string * Brr.Tarray.uint8) list }
  | Stop
  | View of { page : float; last : float }
  | Power of bool
  | Whole
  | Drawn
  | Query of { qid : id; kind : int; path : string; line : int; column : int; arg : string; flag : int }
  | Export of { id : id; xdv : Brr.Tarray.uint8 }
  | Unknown of raw

(* Object.entries of an object of a message ([] if none) *)
let entries f o =
  if Jv.is_none o then []
  else Jv.to_list (fun e -> Jv.to_string (Jv.Jarray.get e 0), f (Jv.Jarray.get e 1))
      (Jv.call (Jv.get Jv.global "Object") "entries" [| o |])

let string_type = Jstr.v "string"
let contents v =
  if Js.Str.equal (Jv.typeof v) string_type then Text (Jv.to_jstr v) else Bytes (Brr.Tarray.of_jv v)

let message data =
  let get k = Jv.get data k in
  let version () = let v = get "version" in if Jv.is_undefined v then None else Some (Jv.to_int v) in
  match Jv.to_string (get "cmd") with
  | "files" ->
    let remove = get "remove" in
    Files { put = entries contents (get "put");
            remove = (if Jv.is_none remove then [] else Jv.to_list Jv.to_string remove);
            version = version () }
  | "patch" ->
    let edits = Jv.to_list (fun e -> Jv.to_int (Jv.Jarray.get e 0), Jv.to_int (Jv.Jarray.get e 1),
                                     Brr.Tarray.of_jv (Jv.Jarray.get e 2)) (get "edits") in
    Patch { path = Jv.to_string (get "path"); edits; version = version () }
  | "view" ->
    View { page = Jv.to_float (get "page"); last = Jv.to_float (if Jv.is_none (get "last") then get "page" else get "last") }
  | "power" -> Power (Js.truthy (get "low"))
  | "whole" -> Whole
  | "drawn" -> Drawn
  | "cursor" -> Cursor { path = Jv.to_string (get "path"); offset = Jv.to_int (get "offset") }
  | "start" ->
    Start { id = get "id"; name = Jv.to_string (get "name"); seeds = entries Brr.Tarray.of_jv (get "seeds") }
  | "stop" -> Stop
  | "query" ->
    Query { qid = get "qid"; kind = Jv.to_int (get "kind"); path = Jv.to_string (get "path");
            line = Jv.to_int (get "line"); column = Jv.to_int (get "column");
            arg = (if Jv.is_undefined (get "arg") then "" else Jv.to_string (get "arg"));
            flag = (if Jv.is_undefined (get "flag") then 0 else Jv.to_int (get "flag")) }
  | "export" -> Export { id = get "id"; xdv = Brr.Tarray.of_jv (get "xdv") }
  | _ -> Unknown data

let on_message f =
  Jv.set Jv.global "onmessage" (Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      if Js.truthy data then f (message data);
      Jv.undefined))

type reply =
  | Ready
  | Init_failed of Js_error.t
  | Error of { id : id; error : Js_error.t }
  | Refused of { id : id; message : string }
  | File of { name : string; data : Brr.Tarray.uint8 }
  | Network of { name : string; detail : string }
  | Downloads of { name : string option; count : int }
  | Prefetch of string list
  | Done of id
  | Failed of { id : id; message : string option }
  | Paused of { id : id; cycle : int }
  | Unchanged of id
  | Typing of { id : id; page : int }
  | Shown of { id : id; page : int }
  | Idled of { id : id; ms : float }
  | Page of { id : id; page : int }
  | Outputs of { id : id; put : (string * Brr.Tarray.uint8) list; remove : string list; all : bool }
  | Result of { id : id; success : bool; fatal : string option }
  | Answer of { qid : id; fields : Jstr.t list option }
  | Exported of { id : id; pdf : Brr.Tarray.uint8 option; log : Jstr.t }
  | Export_failed of { id : id; message : Jstr.t }

let cmd c = "cmd", Jv.of_string c
let error_fields (e : Js_error.t) =
  [ "message", Jv.of_jstr (Js_error.message e); "stack", Jv.of_jstr (Js_error.stack e) ]

let fields = function
  | Ready -> [ cmd "ready" ]
  | Init_failed e -> cmd "error" :: error_fields e
  | Error { id; error } -> cmd "error" :: ("id", id) :: error_fields error
  | Refused { id; message } -> [ cmd "error"; "id", id; "message", Jv.of_string message ]
  | File { name; data } -> [ cmd "file"; "name", Jv.of_string name; "data", Brr.Tarray.to_jv data ]
  | Network { name; detail } -> [ cmd "network"; "name", Jv.of_string name; "detail", Jv.of_string detail ]
  | Downloads { name; count } -> [ cmd "downloads"; "name", Js.nullable Jv.of_string name; "count", Jv.of_int count ]
  | Prefetch names -> [ cmd "prefetch"; "names", Jv.of_list Jv.of_string names ]
  | Done id -> [ cmd "done"; "id", id ]
  | Failed { id; message } -> [ cmd "failed"; "message", Js.nullable Jv.of_string message; "id", id ]
  | Paused { id; cycle } -> [ cmd "paused"; "cycle", Jv.of_int cycle; "id", id ]
  | Unchanged id -> [ cmd "unchanged"; "id", id ]
  | Typing { id; page } -> [ cmd "typing"; "id", id; "page", Jv.of_int page ]
  | Shown { id; page } -> [ cmd "shown"; "id", id; "page", Jv.of_int page ]
  | Idled { id; ms } -> [ cmd "idled"; "id", id; "ms", Jv.of_float ms ]
  | Page { id; page } -> [ cmd "page"; "id", id; "page", Jv.of_int page ]
  | Outputs { id; put; remove; all } ->
    [ cmd "outputs"; "id", id; "put", Jv.obj (Array.of_list (List.map (fun (p, d) -> p, Brr.Tarray.to_jv d) put));
      "remove", Jv.of_list Jv.of_string remove; "all", Jv.of_bool all ]
  | Result { id; success; fatal } ->
    [ cmd "result"; "id", id; "success", Jv.of_bool success; "fatal", Js.nullable Jv.of_string fatal ]
  | Answer { qid; fields } -> [ cmd "answer"; "qid", qid; "fields", Js.nullable (Jv.of_list Jv.of_jstr) fields ]
  | Exported { id; pdf; log } ->
    [ cmd "exported"; "id", id; "pdf", Js.nullable Brr.Tarray.to_jv pdf; "log", Jv.of_jstr log ]
  | Export_failed { id; message } ->
    [ cmd "exported"; "id", id; "pdf", Jv.null; "log", Jv.of_string ""; "message", Jv.of_jstr message ]

let post reply =
  let transfer = match reply with
    | Exported { pdf = Some p; _ } -> [ Brr.Tarray.Buffer.to_jv (Brr.Tarray.buffer p) ]
    | _ -> [] in
  ignore (Jv.apply (Jv.get Jv.global "postMessage") [| Jv.obj (Array.of_list (fields reply)); Jv.of_list Fun.id transfer |])
