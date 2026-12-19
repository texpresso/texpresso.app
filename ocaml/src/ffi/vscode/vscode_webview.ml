open Brr
module P = Vscode_protocol

let vscode = lazy (Jv.call Jv.global "acquireVsCodeApi" [||])
let tell m = ignore (Jv.call (Lazy.force vscode) "postMessage" [| P.encode_to_extension m |])
let on_message f =
  ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string "message"; Jv.callback ~arity:1 (fun e ->
      Option.iter f (P.decode_to_view (Jv.get e "data")); Jv.undefined) |])

let on_error f =
  let listen name get =
    ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string name; Jv.callback ~arity:1 (fun e ->
        let x = get e in
        f (Jv.to_string (Jv.call Jv.global "String" [| if Jv.is_some (Jv.get x "stack") then Jv.get x "stack" else x |]));
        Jv.undefined) |]) in
  listen "error" (fun e -> if Jv.is_some (Jv.get e "error") then Jv.get e "error" else Jv.get e "message");
  listen "unhandledrejection" (fun e -> Jv.get e "reason")

let json x = Jv.to_string (Jv.call (Jv.get Jv.global "JSON") "stringify" [| x |])

let fetch url = Js.await_js (Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string url |])
let body url f = Fut.bind (fetch url) (function
    | Ok r when Jv.to_bool (Jv.get r "ok") -> Js.await_js (Jv.call r f [||])
    | Ok r -> Fut.error (Jv.Error.v (Jstr.v (Printf.sprintf "%s: HTTP %d" url (Jv.to_int (Jv.get r "status")))))
    | Error e -> Fut.error e)
let fetch_text url = Fut.map (Result.map Jv.to_string) (body url "text")

(* A script from its source (the CSP of the webview allows blobs) *)
let script_url source =
  let blob = Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Jv.of_string [ source ]; Jv.obj [| "type", Jv.of_string "text/javascript" |] |] in
  Jv.to_string (Jv.call (Jv.get Jv.global "URL") "createObjectURL" [| blob |])

(* The files of the engine's worker, from media/app/, as blobs: name →
   address (those of the engine used only) *)
let worker_files engine =
  let build = if engine = "luatex" then "dluatex-bin-jspi" else "dxetex-bin-jspi" in
  [ "ocaml-worker.js", "text/javascript"; build ^ ".js", "text/javascript"; build ^ ".wasm", "application/wasm" ]
let worker_urls app engine : (Jv.t, Jv.Error.t) result Fut.t =
  let one (name, type_) =
    let blob = body (app ^ name) "blob" in
    Fut.map (Result.map (fun b ->
        let b = Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Fun.id [ b ]; Jv.obj [| "type", Jv.of_string type_ |] |] in
        name, Jv.call (Jv.get Jv.global "URL") "createObjectURL" [| b |])) blob in
  Fut.map (fun l ->
      List.fold_left (fun acc r -> match acc, r with
          | Error e, _ | _, Error e -> Error e
          | Ok l, Ok x -> Ok (x :: l)) (Ok []) l
      |> Result.map (fun l -> Jv.obj (Array.of_list l)))
    (Fut.of_list (List.map one (worker_files engine)))

(* The cache of what comes from the servers, in the page and in the worker:
   a webview has no service worker of its own, so fetch does what the
   app's does (sw.js). An immutable copy (the files of the bundles) is
   used as it is; anything else is asked for, kept, and used offline. The
   Cache API's storage is the webview's origin, which VS Code keeps for a
   view of an extension across sessions. *)
let cache_fetch = {js|{
  const network = globalThis.fetch.bind(globalThis);
  globalThis.fetch = async (input, init) => {
    const request = new Request(input, init);
    // (not the extension's own files: they are on disk)
    if (request.method !== 'GET' || !/^https?:/.test(request.url) || request.headers.has('range') ||
        request.url.includes('.vscode-resource.')) return network(request);
    let cache = null, cached = null;
    try { cache = await caches.open('texpresso'); cached = await cache.match(request); } catch (e) {}
    if (cached && /\bimmutable\b/.test(cached.headers.get('Cache-Control') ?? '')) return cached;
    try {
      const response = await network(request);
      if (cache && response.ok && response.status === 200 && response.type !== 'opaque')
        cache.put(request, response.clone()).catch(() => {});
      return response;
    } catch (e) {
      if (cached) return cached;
      throw e;
    }
  };
}|js}

let use_cache () = Fut.map ignore (Js.await_js (Js.import (script_url cache_fetch)))

let count_cache () =
  Fut.bind (Js.await_js (Jv.call (Jv.get Jv.global "caches") "open" [| Jv.of_string "texpresso" |])) (function
      | Ok c -> Fut.map (Result.map Jv.Jarray.length) (Js.await_js (Jv.call c "keys" [||]))
      | Error e -> Fut.error e)

type worker = Jv.t
type need = Jv.t

type said =
  | Output of { channel : int; offset : int; data : Tarray.uint8 }
  | Ready
  | Console of { level : string; text : string }
  | Load of { id : Jv.t; path : string }
  | File of { name : string; data : Tarray.uint8 }
  | Need of { id : need; paths : Jstr.t list }
  | Page
  | Done
  | Failed of string
  | Answer of { qid : int; fields : Jstr.t list option }
  | Converged
  | Passes
  | Other

let said data =
  let str k = Jv.to_string (Jv.call Jv.global "String" [| Jv.get data k |]) in
  if Jv.strict_equal (Jv.get data "command") (Jv.of_string "output") then
    Output { channel = Jv.to_int (Jv.get data "channel"); offset = Jv.to_int (Jv.get data "offset");
             data = Tarray.of_jv (Jv.new' (Jv.get Jv.global "Uint8Array") [| Jv.get data "data" |]) }
  else match Jv.to_option Jv.to_string (Jv.get data "cmd") with
    | Some "ready" -> Ready
    | Some "console" -> Console { level = str "level"; text = str "text" }
    | Some "load" -> Load { id = Jv.get data "id"; path = str "path" }
    | Some "need" -> Need { id = Jv.get data "id"; paths = Jv.to_list Jv.to_jstr (Jv.get data "paths") }
    | Some "file" -> File { name = str "name"; data = Tarray.of_jv (Jv.get data "data") }
    | Some "page" -> Page
    | Some "done" -> Done
    | Some ("error" | "failed") -> Failed (str "message")
    | Some "answer" ->
      Answer { qid = Jv.to_int (Jv.get data "qid"); fields = Jv.to_option (Jv.to_list Jv.to_jstr) (Jv.get data "fields") }
    | Some "converged" -> Converged
    | Some "passes" -> Passes
    | _ -> Other

let start_worker ~app ~engine ~bundle f =
  (* The engine's worker: the app's (as its worker.js does, with the
     bundle of the extension), from a blob, its files too (urls): the
     webview's files are not available to its workers. Its warnings and
     errors are told to the extension. (VS Code's webview delays each
     request of a worker to localhost or 127.0.0.1 by 30 s, its port
     mapping waiting for an answer: a local server of the bundle is on
     another address, as 127.0.0.2, see test.sh) *)
  let source urls = cache_fetch ^ Printf.sprintf
      "for (const k of ['log', 'warn', 'error']) { const f = console[k]; console[k] = (...a) => { f(...a); postMessage({ cmd: 'console', level: k, text: a.map(x => x && x.stack || String(x)).join(' ') }); }; }\n\
       globalThis.texpresso_urls = %s;\n\
       globalThis.texpresso_params = { engine: %s };\n\
       const loading = new Map(); let loads = 0;\n\
       globalThis.texpresso_load = path => new Promise((resolve, reject) => { loading.set(++loads, [resolve, reject]); postMessage({ cmd: 'load', id: loads, path }); });\n\
       globalThis.texpresso_run_script = text => import(URL.createObjectURL(new Blob([text + '\\n;if (typeof hljs !== \\'undefined\\') globalThis.hljs = hljs;'], { type: 'text/javascript' })));\n\
       addEventListener('message', e => { const d = e.data, l = d && loading.get(d.loaded); if (!l) return; e.stopImmediatePropagation(); loading.delete(d.loaded); if (d.error) l[1](new Error(d.error)); else l[0](d.text); });\n\
       const needs = new Map(); let need = 0;\n\
       globalThis.texpresso_project_file = paths => new Promise(resolve => { needs.set(++need, resolve); postMessage({ cmd: 'need', id: need, paths }); });\n\
       addEventListener('message', e => { const d = e.data, r = d && needs.get(d.provided); if (!r) return; e.stopImmediatePropagation(); needs.delete(d.provided); r(d.path ? { path: d.path, data: d.data } : null); });\n\
       const bundle = %s;\n\
       import(texpresso_urls['ocaml-worker.js']).then(() => texpresso_ocaml.worker.main(new Map([[bundle.name, bundle]]), bundle.name))\n\
       .catch(e => postMessage({ cmd: 'error', message: 'loading the engine: ' + e }));"
      (json urls) (json (Jv.of_string engine)) (json bundle) in
  Fut.map (Result.map (fun urls ->
      let source = source urls in
      let worker = Jv.new' (Jv.get Jv.global "Worker") [| Jv.of_string (script_url source); Jv.obj [| "type", Jv.of_string "module" |] |] in
      Jv.set worker "onerror" (Jv.callback ~arity:1 (fun e ->
          f (Failed ("the worker: " ^ Jv.to_string (Jv.call Jv.global "String" [| Jv.get e "message" |]))); Jv.undefined));
      Jv.set worker "onmessage" (Jv.callback ~arity:1 (fun e -> f (said (Jv.get e "data")); Jv.undefined));
      worker))
    (worker_urls app engine)

let send worker fields = ignore (Jv.call worker "postMessage" [| Jv.obj fields |])
let send_files w ~version put = send w [| "cmd", Jv.of_string "files"; "put", put; "version", Jv.of_int version |]
let patch w ~version path edits =
  let edit (from, to_, b) = Jv.of_array Fun.id [| Jv.of_int from; Jv.of_int to_; Tarray.to_jv b |] in
  send w [| "cmd", Jv.of_string "patch"; "path", Jv.of_jstr path; "edits", Jv.of_list edit edits;
            "version", Jv.of_int version |]
let view w ~page ~last = send w [| "cmd", Jv.of_string "view"; "page", Jv.of_float page; "last", Jv.of_float last |]
let start w main = send w [| "cmd", Jv.of_string "start"; "id", Jv.of_int 1; "name", Jv.of_jstr main |]
let query w ~qid ~kind ~path ~line ~column ~arg ~flag =
  send w [| "cmd", Jv.of_string "query"; "qid", Jv.of_int qid; "kind", Jv.of_int kind; "path", Jv.of_jstr path;
            "line", Jv.of_int line; "column", Jv.of_int column; "arg", Jv.of_jstr arg; "flag", Jv.of_int flag |]
let converge w on = send w [| "cmd", Jv.of_string "converge"; "on", Jv.of_bool on |]
let bibliography w on = send w [| "cmd", Jv.of_string "bibliography"; "on", Jv.of_bool on |]
let drawn w = send w [| "cmd", Jv.of_string "drawn" |]
let cursor w path offset = send w [| "cmd", Jv.of_string "cursor"; "path", Jv.of_jstr path; "offset", Jv.of_int offset |]
let provided w id = function
  | Some (path, data) -> send w [| "provided", id; "path", Jv.of_jstr path; "data", Tarray.to_jv data |]
  | None -> send w [| "provided", id |]
let loaded w id = function
  | Ok text -> send w [| "loaded", id; "text", Jv.of_string text |]
  | Error e -> send w [| "loaded", id; "error", Jv.of_jstr (Jv.Error.message e) |]

let expose_files f =
  Jv.set Jv.global "texpressoViewFile"
    (Jv.callback ~arity:1 (fun path -> Jv.of_option ~none:Jv.null Tarray.to_jv (f (Jv.to_string path))))

let set_base app = Jv.set Jv.global "texpresso_base" (Jv.of_jstr app)
