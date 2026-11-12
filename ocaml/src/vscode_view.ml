(* The preview of the VS Code extension (vscode/), in its webview: the
   engine's worker of the app (worker.ml) compiles the files the extension
   sends, and the pages are drawn as in the app (render.ml, preview.ml).
   The engine and the scripts are the extension's (media/app/, from
   vscode/pack.sh); the TeX Live files come from where its bundle says,
   kept in a cache (cache_fetch).

   From the extension:
   - { type: 'init', main, files, app, bundle, engine }: files, path →
     text (a string) or contents (Uint8Array); app, the address of
     media/app/ in the webview; bundle, the one of the engine
     (media/app/bundle.json, as the BUNDLES of config.js); engine, "xetex"
     or "luatex" (the extension reloads the page for another)
   - { type: 'files', put }: files changed
   - { type: 'cursor', path, line, column, offset }: the cursor of the
     editor (line from 1, column in code points from 0; offset in bytes,
     for the engine), marked on the pages
   - { type: 'cache' }: how many files are kept, told as a status

   To it:
   - { type: 'loaded' }, then { type: 'status', text }
   - { type: 'reveal', path, line, column }: a click on the pages, at the
     source of the glyph clicked
   - { type: 'problems', problems: [{ severity, path, line, column,
     message }] } once the document is finished (column: in bytes from 1,
     or null)
   - { type: 'outline', entries: [{ level, kind, path, line, column,
     title }] } then (see outline.mli) *)

open Brr

let v = Jstr.v
let vscode = lazy (Jv.call Jv.global "acquireVsCodeApi" [||])
let tell fields = ignore (Jv.call (Lazy.force vscode) "postMessage" [| Jv.obj fields |])
let status text = tell [| "type", Jv.of_string "status"; "text", Jv.of_string text |]
let json x = Jv.to_string (Jv.call Dom.json "stringify" [| x |])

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
    let blob = Fut.bind (Js.await_js (Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string (app ^ name) |])) (function
        | Ok r when Jv.to_bool (Jv.get r "ok") -> Js.await_js (Jv.call r "blob" [||])
        | Ok r -> Fut.error (Jv.Error.v (Jstr.v (Printf.sprintf "%s: HTTP %d" name (Jv.to_int (Jv.get r "status")))))
        | Error e -> Fut.error e) in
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

(* The files: path → a text (string) or contents (Uint8Array) *)
let files : Jv.t Js.Strings.t = Js.Strings.create 16
let bytes_of x =
  if Jv.instanceof x ~cons:(Jv.get Jv.global "Uint8Array") then Tarray.of_jv x else Js.encode (Jv.to_jstr x)
(* The bytes of a file as last sent to the engine (for the tags) *)
let encoded : (Jv.t * Tarray.uint8) Js.Strings.t = Js.Strings.create 16
let text_of path =
  let path = Jstr.to_string path in
  match Js.Strings.find_opt files path with
  | None -> None
  | Some x ->
    match Js.Strings.find_opt encoded path with
    | Some (y, b) when Jv.strict_equal x y -> Some b
    | _ -> let b = bytes_of x in Js.Strings.replace encoded path (x, b); Some b

(* A name TeX was given, as a path of the workspace (chapter → chapter.tex) *)
let dots = lazy (Js.re {|^(?:\.\/+)+|})
let project_file name =
  let name = Jstr.to_string (Js.replace (Lazy.force dots) ~by:"" name) in
  let has n = Js.Strings.mem files n in
  Jstr.v (if has name then name
          else match List.find_opt (fun ext -> has (name ^ ext)) [ ".tex"; ".sty"; ".cls"; ".bib" ] with
            | Some ext -> name ^ ext
            | None -> name)

(* The outputs of the engine, by channel (see App.channels) *)
let dvi = Output.create ()
let log = Output.create ~separator:10 ()
let diag = Output.create ~separator:0 ()
let clock_out = Output.create () and files_out = Output.create () and calls_out = Output.create ()
let channels = [ 0, dvi; 1, log; 4, diag; 5, clock_out; 6, files_out; 7, calls_out ]

(* The tags, up to date with the outputs (see app_index.ml) *)
let tags = lazy (Tags.create ~resolve:project_file ())
let tags_version = ref ""
let tag_index () =
  let t = Lazy.force tags in
  let version = Printf.sprintf "%d %d %d" clock_out.version files_out.version calls_out.version in
  if version <> !tags_version then begin
    tags_version := version;
    Tags.update t (Output.data clock_out) (Output.data files_out) (Output.data calls_out)
  end;
  if Tags.empty t then None else Some t

let outline = Outline.create ()

let glyphs_of_layout (r : Xdv.result) : Tags.glyph array =
  Array.map (fun (g : Xdv.tagged) ->
      { Tags.x0 = g.tx0; x1 = g.tx1; y0 = g.ty0; y1 = g.ty1; baseline = g.baseline; tag = g.tag; context = g.context })
    r.ptagged
let xdv_rect (r : Tags.rect) : Xdv.rect = { x0 = r.x0; x1 = r.x1; y0 = r.y0; y1 = r.y1 }

let start ~app ~main ~engine ~urls bundle =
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
    | Some x -> Fut.return (Some (bytes_of x))
    | None -> Prefetch.get bundle_files name in
  let viewer = Render.create load in
  let pages = Option.get (Document.find_el_by_id G.document (v "pages")) in
  let preview = Preview.create pages viewer
      ~on_page:(fun _ _ -> ()) ~on_zoom:(fun _ _ -> ()) ~on_link:(fun _ -> ()) ~on_draw:(fun _ _ -> ()) in
  (* The glyphs of a page, laid out for the output shown *)
  let glyphs = Js.Ints.create 16 and glyphs_bytes = ref None in
  let page_glyphs index : Tags.glyph array Fut.t =
    let bytes = viewer.bytes in
    if not (match !glyphs_bytes with Some b -> b == bytes | None -> false) then begin
      glyphs_bytes := Some bytes;
      Js.Ints.reset glyphs
    end;
    match Js.Ints.find_opt glyphs index with
    | Some f -> f
    | None ->
      let f = Fut.map (function Ok l -> glyphs_of_layout l | Error _ -> [||]) (Render.layout viewer index) in
      Js.Ints.replace glyphs index f;
      f in
  (* The engine's worker: the app's (as its worker.js does, with the
     bundle of the extension), from a blob, its files too (urls): the
     webview's files are not available to its workers. Its warnings and
     errors are told to the extension. (VS Code's webview delays each
     request of a worker to localhost or 127.0.0.1 by 30 s, its port
     mapping waiting for an answer: a local server of the bundle is on
     another address, as 127.0.0.2, see test.sh) *)
  let source = cache_fetch ^ Printf.sprintf
      "for (const k of ['warn', 'error']) { const f = console[k]; console[k] = (...a) => { f(...a); postMessage({ cmd: 'console', text: 'worker ' + k + ': ' + a.map(x => x && x.stack || String(x)).join(' ') }); }; }\n\
       globalThis.texpresso_urls = %s;\n\
       globalThis.texpresso_params = { engine: %s };\n\
       const loading = new Map(); let loads = 0;\n\
       globalThis.texpresso_load = path => new Promise((resolve, reject) => { loading.set(++loads, [resolve, reject]); postMessage({ cmd: 'load', id: loads, path }); });\n\
       globalThis.texpresso_run_script = text => import(URL.createObjectURL(new Blob([text + '\\n;if (typeof hljs !== \\'undefined\\') globalThis.hljs = hljs;'], { type: 'text/javascript' })));\n\
       addEventListener('message', e => { const d = e.data, l = d && loading.get(d.loaded); if (!l) return; e.stopImmediatePropagation(); loading.delete(d.loaded); if (d.error) l[1](new Error(d.error)); else l[0](d.text); });\n\
       const bundle = %s;\n\
       import(texpresso_urls['ocaml-worker.js']).then(() => texpresso_ocaml.worker.main(new Map([[bundle.name, bundle]]), bundle.name))\n\
       .catch(e => postMessage({ cmd: 'error', message: 'loading the engine: ' + e }));"
      (json urls) (json (Jv.of_string engine)) (json bundle) in
  let worker = Jv.new' (Jv.get Jv.global "Worker") [| Jv.of_string (script_url source); Jv.obj [| "type", Jv.of_string "module" |] |] in
  let send fields = ignore (Jv.call worker "postMessage" [| Jv.obj fields |]) in
  let put () = Jv.obj (Array.of_list (Js.Strings.fold (fun k x acc -> (k, x) :: acc) files [])) in

  (* The cursor of the editor, marked on the pages: the pages showing its
     line first, else all of them *)
  let cursor = ref None in
  let mark () =
    match !cursor, tag_index () with
    | Some (path, line, column), Some tags ->
      let count = Preview.count preview in
      let showing = Tags.pages_of tags (Array.map (fun (p : Xdv.page) -> Some p.tags) viewer.doc.pages) path line line text_of in
      let order = List.filter (fun i -> i >= 0 && i < count) showing in
      let order = if List.is_empty order then List.init count Fun.id else order in
      Fut.await (Fut.of_list (List.map page_glyphs order)) (fun gs ->
          let pages = List.map2 (fun index glyphs -> { Tags.index; glyphs }) order gs in
          match Tags.caret tags pages path line column text_of with
          | Some caret ->
            status (Printf.sprintf "caret on page %d" (caret.page + 1));
            Preview.mark ~scroll:true ~kind:"caret" ~focus:(List.map xdv_rect caret.rects) preview (Some caret.page)
              (List.map xdv_rect caret.rects)
          | None -> Preview.mark preview None [])
    | _ -> () in
  (* A click: the source of the glyph there, in the editor *)
  Dom.on' pages Ev.click (fun e ->
      let e = Ev.to_jv e in
      match Preview.point_at preview (Jv.to_float (Jv.get e "clientX")) (Jv.to_float (Jv.get e "clientY")), tag_index () with
      | Some (index, x, y), Some tags ->
        Fut.await (page_glyphs index) (fun glyphs ->
            match Tags.source_at ~caret:true tags glyphs x y text_of with
            | Some place ->
              tell [| "type", Jv.of_string "reveal"; "path", Jv.of_jstr (project_file place.file);
                      "line", Jv.of_int place.line; "column", Jv.of_int place.column |]
            | None -> ())
      | _ -> ());
  (* The problems, for VS Code's *)
  let tell_problems () =
    let problems = Diagnostics.collect_problems (Output.shown diag) (Js.decode (Output.shown log)) None in
    tell [| "type", Jv.of_string "problems";
            "problems", Jv.of_list (fun (_, (p : Diagnostics.problem)) ->
                Jv.obj [| "severity", Jv.of_string (Diagnostics.severity_name p.severity);
                          "path", (match p.file with Some f -> Jv.of_jstr (project_file f) | None -> Jv.null);
                          "line", Js.nullable Jv.of_int p.line; "column", Js.nullable Jv.of_int p.column;
                          "message", Jv.of_jstr p.message |]) problems |] in

  (* The outline, for VS Code's (the sections as TeX ran them) *)
  let tell_outline () =
    let entries = match tag_index () with
      | Some tags -> Outline.entries outline tags text_of
      | None -> [] in
    tell [| "type", Jv.of_string "outline";
            "entries", Jv.of_list (fun (e : Outline.entry) ->
                Jv.obj [| "level", Jv.of_int e.level; "kind", Jv.of_string e.kind; "path", Jv.of_jstr e.file;
                          "line", Jv.of_int e.line; "column", Jv.of_int e.column; "title", Jv.of_jstr e.title |])
                entries |] in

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
      status ("error: the worker: " ^ Jv.to_string (Jv.call Jv.global "String" [| Jv.get e "message" |])); Jv.undefined));
  Jv.set worker "onmessage" (Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      let cmd = Jv.get data "cmd" in
      if Jv.strict_equal (Jv.get data "command") (Jv.of_string "output") then begin
        match List.assoc_opt (Jv.to_int (Jv.get data "channel")) channels with
        | Some output ->
          Output.write output (Jv.to_int (Jv.get data "offset"))
            (Tarray.of_jv (Jv.new' (Jv.get Jv.global "Uint8Array") [| Jv.get data "data" |]));
          if output == dvi then draw ()
        | None -> ()
      end else if Js.truthy cmd then begin
        match Jv.to_string cmd with
        | "ready" ->
          status (if engine = "luatex" then "engine ready: LuaLaTeX" else "engine ready: XeLaTeX");
          send [| "cmd", Jv.of_string "files"; "put", put () |];
          send [| "cmd", Jv.of_string "start"; "id", Jv.of_int 1; "name", main |]
        | "console" -> status (Jv.to_string (Jv.get data "text"))
        | "load" ->
          (* (a file of media/app/ the worker asks for, by texpresso_load:
             those of minted) *)
          let id = Jv.get data "id" and path = Jv.to_string (Jv.get data "path") in
          let reply fields = ignore (Jv.call worker "postMessage" [| Jv.obj (Array.append [| "loaded", id |] fields) |]) in
          Fut.await (Fut.bind (Js.await_js (Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string (app ^ path) |])) (function
              | Ok r when Jv.to_bool (Jv.get r "ok") -> Js.await_js (Jv.call r "text" [||])
              | Ok r -> Fut.error (Jv.Error.v (Jstr.v (Printf.sprintf "%s: HTTP %d" path (Jv.to_int (Jv.get r "status")))))
              | Error e -> Fut.error e)) (function
              | Ok text -> reply [| "text", text |]
              | Error e -> reply [| "error", Jv.of_jstr (Jv.Error.message e) |])
        | "file" -> Prefetch.put bundle_files (Jv.to_string (Jv.get data "name")) (Tarray.of_jv (Jv.get data "data"))
        | "page" -> draw ()
        | "done" ->
          List.iter (fun (_, o) -> Output.finish o) channels;
          Fut.await (Preview.update preview (Output.data dvi)) (fun _ ->
              tell_problems ();
              tell_outline ();
              mark ();
              status (Printf.sprintf "%d page(s), %d bytes" (Preview.count preview) (Tarray.length (Output.data dvi))))
        | "error" | "failed" ->
          tell_problems ();
          status ("error: " ^ Jv.to_string (Jv.call Jv.global "String" [| Jv.get data "message" |]))
        | _ -> ()
      end;
      Jv.undefined));
  fun message ->
    match Jv.to_string (Jv.get message "type") with
    | "files" -> send [| "cmd", Jv.of_string "files"; "put", Jv.get message "put" |]
    | "cursor" ->
      let path = Jv.get message "path" in
      cursor := Some (Jv.to_jstr path, Jv.to_int (Jv.get message "line"), Jv.to_int (Jv.get message "column"));
      send [| "cmd", Jv.of_string "cursor"; "path", path; "offset", Jv.get message "offset" |];
      mark ()
    | _ -> ()

let () =
  let started = ref None in
  ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string "message"; Jv.callback ~arity:1 (fun e ->
      let data = Jv.get e "data" in
      let put o = List.iter (fun k -> Js.Strings.replace files (Jv.to_string k) (Jv.get o (Jv.to_string k)))
          (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "keys" [| o |])) in
      (match Jv.to_string (Jv.get data "type") with
       | "init" when Option.is_none !started ->
         put (Jv.get data "files");
         let app = Jv.to_string (Jv.get data "app") in
         (* (the page's imports, as vendor/opentype.module.js: from there) *)
         Jv.set Jv.global "texpresso_base" (Jv.of_string app);
         let handler, set = Fut.create () in
         started := Some (fun m -> Fut.await handler (fun f -> f m));
         let engine = Jv.to_string (Jv.get data "engine") in
         Fut.await (Fut.bind (Js.await_js (Js.import (script_url cache_fetch))) (fun _ -> worker_urls app engine)) (function
             | Ok urls -> set (start ~app ~main:(Jv.get data "main") ~engine ~urls (Jv.get data "bundle"))
             | Error e -> status ("error: loading the engine: " ^ Jstr.to_string (Jv.Error.message e)))
       | "files" ->
         put (Jv.get data "put");
         Option.iter (fun f -> f data) !started
       | "cursor" -> Option.iter (fun f -> f data) !started
       | "cache" ->
         (* (how many files are kept: for the tests) *)
         Fut.await (Fut.bind (Js.await_js (Jv.call (Jv.get Jv.global "caches") "open" [| Jv.of_string "texpresso" |]))
                      (function Ok c -> Js.await_js (Jv.call c "keys" [||]) | Error e -> Fut.error e)) (function
             | Ok keys -> status (Printf.sprintf "cache: %d files" (Jv.Jarray.length keys))
             | Error e -> status ("cache: " ^ Jstr.to_string (Jv.Error.message e)))
       | _ -> ());
      Jv.undefined) |]);
  tell [| "type", Jv.of_string "loaded" |]
