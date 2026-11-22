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
  | Converge of bool
  | Bibliography of bool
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
  | "converge" -> Converge (Js.truthy (get "on"))
  | "bibliography" -> Bibliography (Js.truthy (get "on"))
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
  | Converged of id
  | Passes of id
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
  | Converged id -> [ cmd "converged"; "id", id ]
  | Passes id -> [ cmd "passes"; "id", id ]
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

(* B2 group 2: the page's side (app_compile.ml) *)

module Page = struct
  let id n = Jv.of_int n

  let send w ?(transfer = []) fields =
    let w = Brr_webworkers.Worker.to_jv w and m = Jv.obj (Array.of_list fields) in
    ignore (if List.is_empty transfer then Jv.call w "postMessage" [| m |]
            else Jv.call w "postMessage" [| m; Jv.of_list Fun.id transfer |])

  let version = function Some v -> [ "version", Jv.of_int v ] | None -> []
  let bytes_obj l = Jv.obj (Array.of_list (List.map (fun (p, d) -> p, Brr.Tarray.to_jv d) l))

  let post w (m : message) =
    match m with
    | Files { put; remove; version = v } ->
      let contents = function Text t -> Jv.of_jstr t | Bytes b -> Brr.Tarray.to_jv b in
      send w ([ cmd "files"; "put", Jv.obj (Array.of_list (List.map (fun (p, c) -> p, contents c) put));
                "remove", Jv.of_list Jv.of_string remove ] @ version v)
    | Patch { path; edits; version = v } ->
      (* (copied, not transferred: the page keeps the bytes of the edits,
         Edits.patch, applied to the text sent when it is sent whole) *)
      send w
        ([ cmd "patch"; "path", Jv.of_string path;
                "edits", Jv.of_list (fun (a, b, d) -> Jv.of_list Fun.id [ Jv.of_int a; Jv.of_int b; Brr.Tarray.to_jv d ]) edits ]
              @ version v)
    | Cursor { path; offset } -> send w [ cmd "cursor"; "path", Jv.of_string path; "offset", Jv.of_int offset ]
    | Start { id; name; seeds } -> send w [ cmd "start"; "id", id; "name", Jv.of_string name; "seeds", bytes_obj seeds ]
    | Stop -> send w [ cmd "stop" ]
    | View { page; last } -> send w [ cmd "view"; "page", Jv.of_float page; "last", Jv.of_float last ]
    | Power low -> send w [ cmd "power"; "low", Jv.of_bool low ]
    | Converge on -> send w [ cmd "converge"; "on", Jv.of_bool on ]
    | Bibliography on -> send w [ cmd "bibliography"; "on", Jv.of_bool on ]
    | Whole -> send w [ cmd "whole" ]
    | Drawn -> send w [ cmd "drawn" ]
    | Query { qid; kind; path; line; column; arg; flag } ->
      send w [ cmd "query"; "qid", qid; "kind", Jv.of_int kind; "path", Jv.of_string path; "line", Jv.of_int line;
               "column", Jv.of_int column; "arg", Jv.of_string arg; "flag", Jv.of_int flag ]
    | Export { id; xdv } ->
      send w ~transfer:[ Brr.Tarray.Buffer.to_jv (Brr.Tarray.buffer xdv) ]
        [ cmd "export"; "id", id; "xdv", Brr.Tarray.to_jv xdv ]
    | Unknown raw ->
      ignore (Jv.call (Brr_webworkers.Worker.to_jv w) "postMessage" [| raw |])

  type kind = Complete | Prefix | Environments | Definition | Trace
  type question = { kind : kind; path : Jstr.t; line : int; column : int; arg : Jstr.t option; flag : int option }

  (* (the numbers of tex_query) *)
  let kind_number = function Complete -> 0 | Prefix -> 1 | Environments -> 2 | Definition -> 3 | Trace -> 4
  let kind_of_number = function
    | 0 -> Complete | 1 -> Prefix | 2 -> Environments | 3 -> Definition | 4 -> Trace
    | n -> invalid_arg (Printf.sprintf "kind_of_number %d" n)

  let ask w ~qid q =
    post w (Query { qid = id qid; kind = kind_number q.kind; path = Jstr.to_string q.path; line = q.line; column = q.column;
                    arg = (match q.arg with Some a -> Jstr.to_string a | None -> "");
                    flag = Option.value ~default:0 q.flag })

  type event =
    | Output of { channel : int; offset : int; data : Brr.Tarray.uint8; version : int option }
    | Answer of { qid : int; fields : Jstr.t list option }
    | Page of int
    | Ready
    | Done
    | Converged
    | Passes
    | Outputs of { id : int option; put : (Jstr.t * Brr.Tarray.uint8) list; remove : Jstr.t list; all : bool }
    | Exported of { pdf : Brr.Tarray.uint8 option; log : Jstr.t; message : Jstr.t option }
    | Paused
    | Shown of int
    | Typing of { id : int option; page : int }
    | Idled of { id : int option; ms : float }
    | Failed of Jstr.t option
    | Prefetch of string list
    | Downloads of { name : string option; count : int }
    | File of { name : string; data : Brr.Tarray.uint8 }
    | Network of { name : Jstr.t; detail : Jstr.t }
    | Unchanged
    | Result of { id : int option; success : bool; fatal : Jstr.t option }
    | Error of { id : int option; loading : bool; message : Jstr.t; stack : Jstr.t option }
    | Unknown

  (* String(x) *)
  let text x = Jv.to_jstr (Jv.call Jv.global "String" [| x |])
  let int_id x = if Jv.is_none x || not (Jv.to_bool (Jv.call (Jv.get Jv.global "Number") "isInteger" [| x |])) then None
    else Some (Jv.to_int x)
  let jstr_entries o =
    if Jv.is_none o then []
    else Jv.to_list (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), Brr.Tarray.of_jv (Jv.Jarray.get e 1))
        (Jv.call (Jv.get Jv.global "Object") "entries" [| o |])

  let event data =
    let get k = Jv.get data k in
    let cmd = get "cmd" in
    if Jv.strict_equal cmd (Jv.of_string "answer") then
      Answer { qid = Jv.to_int (get "qid"); fields = Jv.to_option (Jv.to_list Jv.to_jstr) (get "fields") }
    else if Jv.strict_equal (get "command") (Jv.of_string "output") then
      Output { channel = Jv.to_int (get "channel"); offset = Jv.to_int (get "offset");
               data = Brr.Tarray.of_buffer Brr.Tarray.Uint8 (Brr.Tarray.Buffer.of_jv (get "data"));
               version = (let v = get "version" in if Jv.is_undefined v then None else Some (Jv.to_int v)) }
    else if not (Js.Str.equal (Jv.typeof cmd) string_type) then Unknown
    else match Jv.to_string cmd with
      | "page" -> Page (Jv.to_int (get "page"))
      | "ready" -> Ready
      | "done" -> Done
      | "converged" -> Converged
      | "passes" -> Passes
      | "outputs" ->
        Outputs { id = int_id (get "id"); put = jstr_entries (get "put"); remove = Jv.to_list Jv.to_jstr (get "remove");
                  all = Js.truthy (get "all") }
      | "exported" ->
        let log = get "log" in
        Exported { pdf = (let p = get "pdf" in if Js.truthy p then Some (Brr.Tarray.of_jv p) else None);
                   log = (if Jv.is_undefined log then Jstr.empty else text log);
                   message = Jv.to_option text (get "message") }
      | "paused" -> Paused
      | "shown" -> Shown (Jv.to_int (get "page"))
      | "typing" -> Typing { id = int_id (get "id"); page = Jv.to_int (get "page") }
      | "idled" -> Idled { id = int_id (get "id"); ms = Jv.to_float (get "ms") }
      | "failed" -> Failed (Jv.to_option text (get "message"))
      | "prefetch" -> Prefetch (Jv.to_list Jv.to_string (get "names"))
      | "downloads" -> Downloads { name = Jv.to_option Jv.to_string (get "name"); count = Jv.to_int (get "count") }
      | "file" -> File { name = Jv.to_string (get "name"); data = Brr.Tarray.of_jv (get "data") }
      | "network" -> Network { name = text (get "name"); detail = text (get "detail") }
      | "unchanged" -> Unchanged
      | "result" ->
        let fatal = get "fatal" in
        Result { id = int_id (get "id"); success = Js.truthy (get "success");
                 fatal = (if Js.truthy fatal then Some (text fatal) else None) }
      | "error" ->
        Error { id = int_id (get "id"); loading = Jv.is_undefined (get "id"); message = text (get "message");
                stack = Jv.to_option text (get "stack") }
      | _ -> Unknown

  let on_event w f =
    Jv.set (Brr_webworkers.Worker.to_jv w) "onmessage" (Jv.callback ~arity:1 (fun e ->
        let data = Jv.get e "data" in
        if Js.truthy data then f data (event data);
        Jv.undefined))

  type error = { not_loaded : bool; message : Jstr.t; stack : Jstr.t; event : raw }

  let on_error w f =
    Jv.set (Brr_webworkers.Worker.to_jv w) "onerror" (Jv.callback ~arity:1 (fun ev ->
        let message = Jv.get ev "message" and error = Jv.get ev "error" in
        let stack = if Jv.is_none error then Jv.undefined else Jv.get error "stack" in
        (* (a script that did not load: an Event, not an ErrorEvent) *)
        f { not_loaded = Jv.is_none (Jv.get ev "filename") && Jv.is_none message;
            message = (if Jv.is_none message then Jstr.empty else text message);
            stack = (if not (Jv.is_none stack) then text stack
                     else Jstr.concat [ text (Jv.get ev "filename"); Jstr.v ":"; text (Jv.get ev "lineno"); Jstr.v ":";
                                        text (Jv.get ev "colno") ]);
            event = ev };
        Jv.undefined))
end
