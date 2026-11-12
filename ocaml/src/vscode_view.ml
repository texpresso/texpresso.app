(* The preview of the VS Code extension (vscode/), in its webview: the
   engine's worker of the app (worker.ml) compiles the files the extension
   sends, and the pages are drawn as in the app (render.ml, preview.ml).

   The extension sends { type: 'init', server, main, files } (server: the
   address of the app, whose config.js gives the bundles and whose worker.js
   starts the engine; files: path → text), then { type: 'files', put } as
   files change. The scripts and the data come from the server (a webview's
   own resources are not available to its workers), cached by the browser. The view tells it { type:
   'status', text }.

   A spike: the editor's cursor, clicks on the pages, the errors and a
   cache of our own (the browser's HTTP cache only) are not there yet. *)

open Brr

let v = Jstr.v
let vscode = lazy (Jv.call Jv.global "acquireVsCodeApi" [||])
let tell fields = ignore (Jv.call (Lazy.force vscode) "postMessage" [| Jv.obj fields |])
let status text = tell [| "type", Jv.of_string "status"; "text", Jv.of_string text |]

let files : Jv.t Js.Strings.t = Js.Strings.create 16 (* path → text *)
let dvi = Output.create ()

let start config bundle =
  let server = Jv.to_string (Jv.get config "server") in
  let field k = Jv.to_string (Jv.get bundle k) in
  (* Bundle files of the renderer (fonts, pictures), as in app_preview.ml *)
  let list = Prefetch.load_list ~delays:Prefetch.startup_delays ~list:(field "list") ~files:(field "files") () in
  let bundle_files = Prefetch.create ~jobs:6 (fun name _ ->
      Fut.bind list (function
          | Ok (list : Prefetch.list) when Js.Strings.mem list.folders name ->
            Fut.map (fun { Prefetch.data; _ } -> Ok data)
              (Prefetch.fetch_retrying ~hashed:list.hashed (Prefetch.file_url list name))
          | _ -> Fut.return (Ok None))) in
  let load name =
    match Js.Strings.find_opt files name with
    | Some text -> Fut.return (Some (Js.encode (Jv.to_jstr text)))
    | None -> Prefetch.get bundle_files name in
  let viewer = Render.create load in
  let pages = Option.get (Document.find_el_by_id G.document (v "pages")) in
  let preview = Preview.create pages viewer
      ~on_page:(fun _ _ -> ()) ~on_zoom:(fun _ _ -> ()) ~on_link:(fun _ -> ()) ~on_draw:(fun _ _ -> ()) in
  (* The engine's worker: the app's (worker.js, with the bundles of the
     server's config.js), from a blob, as a webview's scripts are on another
     origin. Its warnings and errors are told to the extension. (VS Code's
     webview delays each request of a worker to localhost or 127.0.0.1 by
     30 s, its port mapping waiting for an answer: serve on another
     address, as 127.0.0.2, see test.sh) *)
  let source = Printf.sprintf "for (const k of ['warn', 'error']) { const f = console[k]; console[k] = (...a) => { f(...a); postMessage({ cmd: 'console', text: 'worker ' + k + ': ' + a.map(x => x && x.stack || String(x)).join(' ') }); }; } import(%s).catch(e => postMessage({ cmd: 'error', message: 'loading the engine: ' + e }));"
      (Jv.to_string (Jv.call Dom.json "stringify" [| Jv.of_string (server ^ "worker.js") |])) in
  let blob = Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Jv.of_string [ source ]; Jv.obj [| "type", Jv.of_string "text/javascript" |] |] in
  let url = Jv.call (Jv.get Jv.global "URL") "createObjectURL" [| blob |] in
  let worker = Jv.new' (Jv.get Jv.global "Worker") [| url; Jv.obj [| "type", Jv.of_string "module" |] |] in
  let send fields = ignore (Jv.call worker "postMessage" [| Jv.obj fields |]) in
  let put () = Jv.obj (Array.of_list (Js.Strings.fold (fun k x acc -> (k, x) :: acc) files [])) in
  (* Drawn as the DVI grows, one update at a time *)
  let busy = ref false and again = ref false in
  let rec draw () =
    if !busy then again := true
    else begin
      busy := true;
      again := false;
      Fut.await (Preview.update preview (Output.data dvi)) (fun r ->
          (match r with Error e -> Console.error [ Jv.of_string "view:"; Jv.of_error e ] | Ok () -> ());
          busy := false;
          send [| "cmd", Jv.of_string "drawn" |];
          if !again then draw ())
    end in
  Jv.set worker "onerror" (Jv.callback ~arity:1 (fun e ->
      status ("worker error: " ^ Jv.to_string (Jv.call Jv.global "String" [| Jv.get e "message" |])); Jv.undefined));
  Jv.set worker "onmessage" (Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      let cmd = Jv.get data "cmd" in
      if Jv.strict_equal (Jv.get data "command") (Jv.of_string "output") then begin
        if Jv.to_int (Jv.get data "channel") = 0 then begin
          Output.write dvi (Jv.to_int (Jv.get data "offset"))
            (Tarray.of_jv (Jv.new' (Jv.get Jv.global "Uint8Array") [| Jv.get data "data" |]));
          draw ()
        end
      end else if Js.truthy cmd then begin
        match Jv.to_string cmd with
        | "ready" ->
          status "engine ready";
          send [| "cmd", Jv.of_string "files"; "put", put () |];
          send [| "cmd", Jv.of_string "start"; "id", Jv.of_int 1; "name", Jv.get config "main" |]
        | "console" -> status (Jv.to_string (Jv.get data "text"))
        | "file" -> Prefetch.put bundle_files (Jv.to_string (Jv.get data "name")) (Tarray.of_jv (Jv.get data "data"))
        | "page" -> draw ()
        | "done" ->
          Fut.await (Preview.update preview (Output.data dvi)) (fun _ ->
              status (Printf.sprintf "%d page(s), %d bytes" (Preview.count preview) (Tarray.length (Output.data dvi))))
        | "error" | "failed" -> status ("error: " ^ Jv.to_string (Jv.call Jv.global "String" [| Jv.get data "message" |]))
        | _ -> ()
      end;
      Jv.undefined));
  fun put_files ->
    send [| "cmd", Jv.of_string "files"; "put", put_files |]

let () =
  let started = ref None in
  ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string "message"; Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      let put o = List.iter (fun k -> Js.Strings.replace files (Jv.to_string k) (Jv.get o (Jv.to_string k)))
          (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "keys" [| o |])) in
      (match Jv.to_string (Jv.get data "type") with
      | "init" when Option.is_none !started ->
        put (Jv.get data "files");
        (* (the bundles of the server: its default one) *)
        let server = Jv.to_string (Jv.get data "server") in
        (* (the page's imports, as vendor/opentype.module.js: from there) *)
        Jv.set Jv.global "texpresso_base" (Jv.of_string server);
        let started_f, set = Fut.create () in
        started := Some (fun put -> Fut.await started_f (fun f -> f put));
        Fut.await (Js.await_js (Js.import (server ^ "config.js"))) (function
            | Ok config ->
              let bundle = Jv.call (Jv.get config "BUNDLES") "get" [| Jv.get config "DEFAULT_BUNDLE" |] in
              set (start data bundle)
            | Error e -> status ("loading the app's config.js: " ^ Jstr.to_string (Jv.Error.message e)))
      | "files" ->
        put (Jv.get data "put");
        Option.iter (fun f -> f (Jv.get data "put")) !started
      | _ -> ());
      Jv.undefined) |]);
  tell [| "type", Jv.of_string "loaded" |]
