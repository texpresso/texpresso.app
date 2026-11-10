(* The engine side: the worker (started, restarted), its runs, its
   messages; the compilation loop (live preview: edits trigger a
   compilation, and pages are rendered as soon as the engine outputs them;
   with the JSPI backend, a single run lasts the whole session, changed
   files are sent to the engine, which rolls back to a snapshot before the
   first change; otherwise each change starts a new run, at most one
   running, plus one pending with the latest files); the rendering of the
   output, the view and the power sent to the engine; the export of the
   PDF.

   The editor's state stays the script's for now (textVersion, sentTexts,
   pendingPut...), and the outputs (dvi, log...).

   (A port of sections of the script of index.html.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let strict = Jv.strict_equal
let now () = performance_now ()
let set_timeout f ms = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_float ms |]
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])
let promise_resolve x = Jv.call (Jv.get Jv.global "Promise") "resolve" [| x |]
let new_promise f = Jv.new' (Jv.get Jv.global "Promise") [| Jv.callback ~arity:2 (fun resolve reject -> f resolve reject; Jv.undefined) |]
let then_ p f = Jv.call p "then" [| Jv.callback ~arity:1 f |]
let set_status state text = ignore (call "setStatus" [| Jv.of_string state; Jv.of_jstr text |])
let notify_error text = ignore (call "notify" [| Jv.of_jstr text; Jv.true' |])
let dvi () = get "dvi"

(* The worker *)
let worker = ref Jv.null
let ready = ref false
let post_message ?(transfer = []) message =
  ignore (Jv.call !worker "postMessage" (Array.of_list (message :: (if transfer = [] then [] else [ Jv.of_list Fun.id transfer ]))))

(* The state of the runs *)
let incremental = ref false (* the worker keeps runs alive (JSPI backend) *)
let live = ref false        (* a run is in progress, possibly waiting for changes *)
let busy = ref false        (* the engine is working on the latest change *)
let stopping = ref false    (* the run was asked to stop, to start again *)
let dirty = ref false
let debounce = ref Jv.null
let need_restart = ref false (* the run must start again (main file changed...) *)
let fatal_message = ref Jv.null (* the message of a run that failed (see app_problems) *)
(* The times reported are from the change, without the waits of the engine
   for the typing to pause (idle_ms, see TYPING_IDLE_MS in worker.ml) *)
let change_start = ref 0. and idle_ms = ref 0. and last_duration = ref 0.
let last_status = ref ("ok", v "Ready")
let elapsed () = Float.round (now () -. !change_start -. !idle_ms)
let ms_text () = Printf.sprintf "%d ms" (int_of_float (elapsed ()))
let idle_waiters = ref []

(* Engine runs *)
let next_id = ref 1
let pending : (int, Jv.t * Jv.t) Hashtbl.t = Hashtbl.create 4 (* id → resolve, reject *)
let pending_ids () = List.sort compare (Hashtbl.fold (fun id _ acc -> id :: acc) pending [])

let run name =
  let id = !next_id in
  incr next_id;
  App_outline.set_engine_held false;
  List.iter (fun output -> ignore (Jv.call output "truncate" [| Jv.of_int 0 |]))
    (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "values" [| get "channels" |]));
  new_promise (fun resolve reject ->
      Hashtbl.replace pending id (resolve, reject);
      post_message (Jv.obj [| "cmd", Jv.of_string "start"; "id", Jv.of_int id; "name", name; "seeds", App_outputs.output_seeds () |]))

(* The engine computes the page shown first, and waits for it to be drawn
   before going on (see POLL_PAGE in engine/src/rmain.c); while the user
   types, it stops after the last page in the viewport (see TYPING_IDLE_MS
   in worker.ml) *)
let view_sent = ref (-1) and last_sent = ref (-1.) and waiting_draw = ref (-1)

(* Low power mode: the engine stops after the pages in the viewport
   ('shown', at shown_at), and goes on when a later one is shown, or the
   mode is left, or the whole document is wanted (the PDF) *)
let shown_at = ref (-1)
let going_on () =
  shown_at := -1;
  busy := true;
  change_start := now ();
  idle_ms := 0.;
  set_status "busy" (v "Compiling…")
let send_view () =
  let p = preview () in
  let current = p.current and last = p.last in
  if Js.truthy !worker && not (current = !view_sent && last = !last_sent) then begin
    view_sent := current;
    last_sent := last;
    post_message (Jv.obj [| "cmd", Jv.of_string "view"; "page", Jv.of_int current; "last", Jv.of_float last |]);
    if !shown_at >= 0 && !last_sent > float !shown_at then going_on ()
  end
let send_power () =
  if Js.truthy !worker then post_message (Jv.obj [| "cmd", Jv.of_string "power"; "low", Jv.get (settings ()) "lowPower" |]);
  if not (Js.truthy (Jv.get (settings ()) "lowPower")) && !shown_at >= 0 then going_on ()
let want_whole () =
  if Js.truthy !worker then post_message (Jv.obj [| "cmd", Jv.of_string "whole" |]);
  if !shown_at >= 0 then going_on ()
let drawn_page () =
  waiting_draw := -1;
  if Js.truthy !worker then post_message (Jv.obj [| "cmd", Jv.of_string "drawn" |])

(* Output arrives in many small chunks: render at most once per frame (now
   when the engine waits for the page). Pages past the end of the output
   are removed only when the output is that of a run that finished without
   errors: finished is the version of the DVI when the run ended. Once a
   newer change rolls back, the output is truncated until the engine
   reaches the end again. And only once the edits pause (trim_quiet ms),
   the engine idle: while typing, the page count and the scroll do not
   move, even if a run ends short of the pages shown. *)
let render_request = ref Jv.null and finished = ref (-1) and drawn_version = ref (-1) (* the version drawn *)
(* The version of the texts the output is made of (see textVersion), and of
   the bytes drawn *)
let dvi_version = ref Jv.(of_int 0)
let text_version_of = Jv.new' (Jv.get Jv.global "WeakMap") [||]
let trim_quiet = 1000.
let last_edit = ref Float.neg_infinity and trim_timer = ref Jv.null
let dvi_version_now () = Jv.to_int (Jv.get (dvi ()) "version")

let rec trim_when_quiet () =
  clear_timeout !trim_timer;
  let wait = !last_edit +. trim_quiet -. now () in
  if wait > 0. then trim_timer := set_timeout trim_when_quiet wait
  (* A newer run trims when it finishes *)
  else if not (!busy || !dirty || Js.truthy !debounce || !stopping || dvi_version_now () <> !finished || !drawn_version <> !finished) then
    Preview.trim (preview ())

let schedule_render ?(delay = 16.) () =
  if Jv.is_none !render_request then
    render_request := new_promise (fun resolve _ ->
        ignore (set_timeout (fun () ->
            render_request := Jv.null;
            let d = dvi () in
            let version = dvi_version_now () and bytes = Jv.call (Jv.get d "data") "slice" [||] in
            ignore (Jv.call text_version_of "set" [| bytes; !dvi_version |]);
            let p = preview () in
            let changed = Jv.call d "takeChanged" [||] in
            let changed_from = if Jv.is_none changed then None else Some (Jv.to_int changed) in
            let bytes_ = Tarray.of_jv bytes in
            ignore (Jv.apply resolve [| then_ (Fut.to_promise ~ok:(fun () -> Jv.undefined)
                                                 (Fut.map (fun _ -> Ok ()) (Preview.update ?changed_from p bytes_))) (fun _ ->
                (* ... and not when a later update overtook this one *)
                if p.bytes == bytes_ then drawn_version := version;
                if version = !finished then trim_when_quiet ();
                if !App_slides.follow_pending then App_slides.follow ();
                if App_tags.show_cursor () then ignore (App_tags.mark_cursor ());
                ignore (Jv.call (get "slideWindow") "updated" [||]);
                Jv.of_int (Preview.count p)) |]))
          delay));
  !render_request
let rendered () = then_ (promise_resolve !render_request) (fun _ ->
    match (preview ()).rendering with
    | Some f -> Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map (fun _ -> Ok ()) f)
    | None -> Jv.null)

(* The output drawn is that of a finished run (the pages after the last one
   are not those of a run going on) *)
let output_complete () =
  not !busy && not !dirty && not (Js.truthy !debounce) && not !stopping
  && dvi_version_now () = !finished && !drawn_version = !finished

let render_pages () =
  then_ (schedule_render ()) (fun _ ->
      Fut.to_promise ~ok:(fun () -> Jv.of_int (Preview.count (preview ())))
        (Fut.map (fun _ -> Ok ()) (Preview.invalidate (preview ()))))

(* The compilation loop *)
let report ?(error = false) text =
  last_status := ((if error then "error" else "ok"), text);
  set_status (fst !last_status) text

let notify_idle () =
  if not (!busy || !dirty || Js.truthy !debounce || !stopping) then
    ignore (then_ (rendered ()) (fun _ ->
        if !App_slides.follow_pending then App_slides.follow ();
        let waiters = !idle_waiters in
        idle_waiters := [];
        List.iter (fun f -> f ()) (List.rev waiters);
        Jv.undefined))

(* Send the files changed since the last call; returns true if any *)
let send_files () =
  let pending_put = get "pendingPut" and pending_remove = get "pendingRemove" in
  if Jv.to_int (Jv.get pending_put "size") = 0 && Jv.to_int (Jv.get pending_remove "size") = 0 then false
  else begin
    let put = Jv.obj [||] and pictures = ref false in
    let images = (viewer ()).images in
    List.iter (fun path ->
        if Jv.to_bool (Jv.call (files ()) "has" [| path |]) then begin
          let data = Jv.call (files ()) "get" [| path |] in
          Jv.set' put (Jv.to_jstr path) data;
          Images.forget images (Jv.to_string path);
          if not (Project.is_text (Jv.to_jstr path) data) then pictures := true
        end)
      (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| pending_put |]));
    let removed = Jv.call (Jv.get Jv.global "Array") "from" [| pending_remove |] in
    List.iter (fun path -> Images.forget images (Jv.to_string path)) (Jv.to_list Fun.id removed);
    post_message (Jv.obj [| "cmd", Jv.of_string "files"; "put", put; "remove", removed; "version", get "textVersion" |]);
    ignore (Jv.call pending_put "clear" [||]);
    ignore (Jv.call pending_remove "clear" [||]);
    (* Pages may show a changed picture with the same XDV *)
    if !pictures then ignore (Preview.invalidate (preview ()));
    true
  end

let report_crash kind message stack = ignore (call "reportCrash" [| Jv.of_string kind; message; stack |])

(* (restart_worker, below) *)
let restart_worker_ref = ref (fun (_ : string) -> ())

(* Send the latest files; start a run if there is none. *)
let rec compile () : unit Fut.t =
  clear_timeout !debounce;
  debounce := Jv.null;
  (* A running incremental engine takes patches *)
  let patching = !ready && !live && !incremental && not !need_restart in
  if not patching then ignore (call "flushEdits" [||]);
  if not !ready then Fut.return () (* compiles when ready *)
  else begin
    let name = Jv.get (project ()) "main" in
    if !live && (not !incremental || !need_restart) then begin
      dirty := true;
      if !incremental && not !stopping then begin
        (* The main file changed or a file was removed: start again *)
        stopping := true;
        post_message (Jv.obj [| "cmd", Jv.of_string "stop" |])
      end else if not !incremental && now () -. !change_start > Float.max 1000. (2. *. !last_duration) then
        (* A run taking much longer than usual is probably stuck (TeX loops
           forever on \def\x{\x}\x): replace the worker. *)
        !restart_worker_ref "cancelled";
      Fut.return ()
    end else begin
      (* The cursor first: the engine takes a snapshot before the cursor
         line when it gets there again, after rolling back for the change *)
      ignore (call "sendCursor" [||]);
      let patched = patching && Js.truthy (call "sendPatches" [||]) in
      let sent = send_files () || patched in
      if sent then App_tags.changes_untaken := true;
      if not (Js.truthy name) then begin
        report ~error:true (v "No main file: create or upload a .tex file");
        notify_idle ();
        Fut.return ()
      end else if !live then begin
        (* The running engine picks up the change *)
        if sent then begin
          busy := true;
          change_start := now ();
          idle_ms := 0.;
          set_status "busy" (v "Compiling…")
        end else notify_idle ();
        Fut.return ()
      end else begin
        dirty := false;
        need_restart := false;
        busy := true;
        live := true;
        fatal_message := Jv.null;
        change_start := now ();
        idle_ms := 0.;
        set_status "busy" (v "Compiling…");
        Fut.bind (Sync.await_js (run name)) (fun r ->
            let result, failure = match r with
              | Ok result -> result, None
              | Error err ->
                let err = Jv.repr err in
                (* The engine failed (not stopped by the app) *)
                if Js.truthy (Jv.get err "fromWorker") then report_crash "engine" (Jv.get err "message") (Jv.get err "workerStack");
                Jv.null, Some (Jv.get err "message") in
            live := false;
            busy := false;
            let fatal = if Js.truthy result then Jv.get result "fatal" else Jv.undefined in
            let failed =
              if !stopping then (stopping := false; Fut.return ())
              else if failure <> None || Js.truthy fatal then begin
                (* A failed run keeps the pages it did not reach. *)
                fatal_message := (match failure with Some f -> f | None -> fatal);
                App_runs.render_outputs ();
                Fut.map (fun _ ->
                    let tex_error = App_engine.first_error () in
                    match failure with
                    | Some f ->
                      let f = str f in
                      report ~error:true (Jstr.concat [ v "Failed after "; v (ms_text ()); v ": "; f;
                                                        (match tex_error with Some e when not (Jstr.equal e f) -> Jstr.append (v " — ") e | _ -> Jstr.empty) ])
                    | None ->
                      report ~error:true (Jstr.concat [ v "Stopped after "; v (ms_text ()); v ": ";
                                                        (match tex_error with Some e -> e | None -> str fatal) ]))
                  (Sync.await_js (schedule_render ()))
              end else Fut.return () in
            Fut.bind failed (fun () -> if !dirty then compile () else (notify_idle (); Fut.return ())))
      end
    end
  end

(* The incremental engine takes changes as they come: an edit is sent at
   once, unless one was sent less than send_interval ms ago (each send
   copies the edited files). Otherwise a change restarts the run: edits are
   debounced. *)
let send_interval = 50.
let last_send = ref Float.neg_infinity
let request_compile () =
  if !incremental then begin
    if not (Js.truthy !debounce) then begin
      let delay = Float.max 0. (!last_send +. send_interval -. now ()) in
      debounce := set_timeout (fun () -> last_send := now (); ignore (compile ())) delay
    end
  end else begin
    clear_timeout !debounce;
    debounce := set_timeout (fun () -> ignore (compile ())) 150.
  end

let tex_error_suffix prefix = match App_engine.first_error () with Some e -> Jstr.append (v prefix) e | None -> Jstr.empty

(* The document is finished (again). *)
let on_done () =
  shown_at := -1;
  busy := false;
  fatal_message := Jv.null;
  App_runs.finish_outputs ();
  App_outline.set_engine_held false;
  App_outline.update ~done_:true ();
  (* A document with errors may have lost pages by mistake: keep them *)
  finished := (if App_engine.first_error () <> None then -1 else dvi_version_now ());
  ignore (Fut.map (fun _ ->
      let count = Array.length (viewer ()).doc.pages in (* not the pages kept *)
      let ms = elapsed () in
      (match App_engine.first_error () with
       | Some e -> report ~error:true (Jstr.concat [ v (Printf.sprintf "%d page(s) in %d ms, with errors: " count (int_of_float ms)); e ])
       | None -> report (v (Printf.sprintf "%d page(s) in %d ms" count (int_of_float ms))));
      last_duration := ms;
      notify_idle ())
      (Sync.await_js (schedule_render ())))

(* Low power mode: the pages up to page done, the engine waits for a later
   one to be shown *)
let on_shown page =
  busy := false;
  shown_at := page;
  App_runs.render_outputs ();
  ignore (Fut.map (fun _ ->
      let error = App_engine.first_error () <> None in
      report ~error (Jstr.concat [ v (Printf.sprintf "%d page(s) in %s; low power: the next ones as you scroll" (page + 1) (ms_text ()));
                                   tex_error_suffix ", with errors: " ]);
      notify_idle ())
      (Sync.await_js (schedule_render ())))

(* The engine seems to loop, it waits for a change. *)
let on_paused () =
  busy := false;
  App_runs.render_outputs ();
  ignore (Fut.map (fun _ ->
      report ~error:true (Jstr.concat [ v "Paused: TeX seems to loop";
                                        (match App_engine.first_error () with Some e -> Jstr.concat [ v " ("; e; v ")" ] | None -> Jstr.empty);
                                        v "; waiting for an edit" ]);
      notify_idle ())
      (Sync.await_js (schedule_render ())))

(* Fatal error: the engine waits for a change, then rolls back. *)
let on_failed message =
  busy := false;
  App_outline.set_engine_held false;
  fatal_message := message;
  App_runs.render_outputs ();
  ignore (Fut.map (fun _ ->
      report ~error:true (Jstr.concat [ v "Stopped after "; v (ms_text ()); v ": ";
                                        (match App_engine.first_error () with Some e -> e | None -> str message);
                                        v "; waiting for an edit" ]);
      notify_idle ())
      (Sync.await_js (schedule_render ())))

(* Resolves once all changes have been compiled and rendered. *)
let idle () =
  if not (!busy || !dirty || Js.truthy !debounce || !stopping) then then_ (rendered ()) (fun _ -> Jv.undefined)
  else new_promise (fun resolve _ -> idle_waiters := (fun () -> ignore (Jv.apply resolve [||])) :: !idle_waiters)

(* The PDF of the document, made by xdvipdfmx in the worker from the XDV
   the preview shows, once compiled. Images it cannot include (PostScript)
   are left out, and said. *)
let exported = ref None (* resolves the export in progress *)
let left_re = Js.re ~flags:"g" {|(?:Failed to read image file: |inclusion failed for ")([^"\n]+)|}
let error_re = Js.re ~flags:"m" {|^error: (.*)$|}
let export_pdf ?(download = true) () : Jv.t Fut.t =
  if !exported <> None then Fut.return Jv.null
  else begin
    let button = el "export-pdf" in
    Dom.set_prop button "disabled" Jv.true';
    let low_power () = Js.truthy (Jv.get (settings ()) "lowPower") in
    let made : Jv.t option Fut.t =
      Fut.map (function Ok x -> x | Error _ -> None) (Sync.guard (fun () ->
          if !busy || !dirty || Js.truthy !debounce || low_power () then notify (v "The PDF, once compiled…");
          (* In low power mode, the whole document (a stop at the pages shown
             may have been said before the worker heard it: asked again) *)
          if low_power () then want_whole ();
          let* _ = Sync.await_js (idle ()) in
          let rec whole () =
            if !shown_at >= 0 then begin want_whole (); let* _ = Sync.await_js (idle ()) in whole () end else ok () in
          let* () = whole () in
          let d = dvi () in
          if Jv.to_int (Jv.get d "length") = 0 || not (Js.truthy !worker) then begin
            notify_error (v "Nothing to download yet: no page");
            ok None
          end else begin
            notify (v "Making the PDF…");
            (* (without the tags of the retcon engine, the one with a clock:
               250 is another operation for xdvipdfmx, BEGIN_REFLECT, which
               the XDV of the other engines can have) *)
            let data = Jv.get d "data" in
            let xdv = Jv.call (if Jv.to_int (Jv.get (get "clockOut") "length") > 0
                               then Tarray.to_jv (Xdv.strip_tags (Tarray.of_jv data)) else data) "slice" [||] in
            let* result = Sync.await_js (new_promise (fun resolve _ ->
                exported := Some (fun r -> ignore (Jv.apply resolve [| r |]));
                post_message ~transfer:[ Jv.get xdv "buffer" ]
                  (Jv.obj [| "cmd", Jv.of_string "export"; "id", Jv.of_int !next_id; "xdv", xdv |]))) in
            ok (Some result)
          end)) in
    Fut.map (fun result ->
        exported := None;
        Dom.set_prop button "disabled" Jv.false';
        match result with
        | None -> Jv.null
        | Some result ->
          let pdf = Jv.get result "pdf" and message = Jv.get result "message" in
          let log = let l = Jv.get result "log" in if Jv.is_undefined l then Jv.of_string "" else l in
          if Js.truthy log then ignore (Jv.call (Jv.get Jv.global "console") "log" [| Jv.of_jstr (Jstr.append (v "xdvipdfmx:\n") (str log)) |]);
          let left = List.fold_left (fun acc m ->
              let f = Jv.to_jstr (Jv.Jarray.get m 1) in if List.exists (Jstr.equal f) acc then acc else acc @ [ f ]) []
              (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call log "matchAll" [| Regexp.to_jv left_re |] |])) in
          let answer = Jv.obj [| "pdf", pdf; "log", log; "left", Jv.of_list Jv.of_jstr left |] in
          if not (Js.truthy pdf) then begin
            let error =
              if not (Jv.is_none message) then str message
              else match Js.exec error_re (str log) with Some m -> Option.get (Js.group m 1) | None -> v "unknown error" in
            notify_error (Jstr.append (v "No PDF: ") error);
            answer
          end else begin
            if download then begin
              let main = Jv.get (project ()) "main" in
              let path = if Jv.is_none main then v "document" else str main in
              let parts = Jstr.cuts ~sep:(v "/") path in
              let stem = Js.replace (Js.re {|\.tex$|}) ~by:"" (List.nth parts (List.length parts - 1)) in
              let a = Dom.el "a" in
              let url = Jv.call (Jv.get Jv.global "URL") "createObjectURL"
                  [| Jv.new' (Jv.get Jv.global "Blob") [| Jv.of_list Fun.id [ pdf ]; Jv.obj [| "type", Jv.of_string "application/pdf" |] |] |] in
              Dom.set_prop a "href" url;
              Dom.set_prop a "download" (Jv.of_jstr (Jstr.append stem (v ".pdf")));
              ignore (Jv.call (El.to_jv a) "click" [||]);
              let href = Dom.get_prop a "href" in
              ignore (set_timeout (fun () -> ignore (Jv.call (Jv.get Jv.global "URL") "revokeObjectURL" [| href |])) 60000.)
            end;
            if left <> [] then
              notify_error (Jstr.concat [ v "PDF without "; Jstr.concat ~sep:(v ", ") left; v ": ";
                                          (if List.exists (fun f -> Js.test (Js.re ~flags:"i" {|\.e?ps$|}) f) left
                                           then v "PostScript images are not supported, convert them to PDF" else v "not found") ])
            else if App_engine.first_error () <> None then notify_error (v "PDF downloaded, as the preview shows it: the document has errors")
            else notify (v "PDF downloaded");
            answer
          end)
      made
  end

(* Without JSPI, compiling starts again from the start at each change:
   said once in this browser, then by a discreet link in the header *)
let jspi_warned = "texpresso.jspi-warned"
let no_jspi () =
  if Js.truthy (Dom.get_prop (el "no-jspi") "hidden") then begin
    Dom.set_prop (el "no-jspi") "hidden" Jv.false';
    let warned = try Js.truthy (Jv.call (Jv.get Jv.global "localStorage") "getItem" [| Jv.of_string jspi_warned |]) with Jv.Error _ -> false in
    if not warned then Dom.set_prop (el "jspi-warning") "hidden" Jv.false'
  end

(* The engine could not load (over an unstable connection, after its own
   attempts): a new worker in a while, or as soon as the browser is online
   again. What arrived is in the service worker's cache. *)
let load_retry_ms = 15000.
let load_retry = ref Jv.null
let retry_load () =
  let rec again = lazy (Jv.callback ~arity:1 (fun _ ->
      clear_timeout !load_retry;
      ignore (Jv.call Jv.global "removeEventListener" [| Jv.of_string "online"; Lazy.force again |]);
      if not !ready then !restart_worker_ref "loading failed";
      Jv.undefined)) in
  clear_timeout !load_retry;
  load_retry := Jv.call Jv.global "setTimeout" [| Lazy.force again; Jv.of_float load_retry_ms |];
  ignore (Jv.call Jv.global "addEventListener" [| Jv.of_string "online"; Lazy.force again; Jv.obj [| "once", Jv.true' |] |])

let console f args = ignore (Jv.call (Jv.get Jv.global "console") f (Array.of_list args))
let current_run id = Jv.to_int id = !next_id - 1

(* Incoming messages from the worker *)
let on_worker_message e =
  let data = Jv.get e "data" in
  let cmd = Jv.get data "cmd" in
  let is c = strict cmd (Jv.of_string c) in
  if not (Js.truthy data) then ()
  else if is "answer" then App_definitions.answered data
  else if strict (Jv.get data "command") (Jv.of_string "output") then begin
    let output = Jv.get' (get "channels") (str (Jv.get data "channel")) in
    if Js.truthy output then begin
      let chunk = Jv.new' (Jv.get Jv.global "Uint8Array") [| Jv.get data "data" |] in
      ignore (Jv.call output "write" [| Jv.get data "offset"; chunk |]);
      (* The engine rolled back: it has the changes *)
      if strict output (get "clockOut") && Jv.to_int (Jv.get chunk "byteLength") = 0 then App_tags.changes_untaken := false;
      let d = dvi () in
      if strict output d && not (Jv.is_undefined (Jv.get data "version")) then dvi_version := Jv.get data "version";
      if strict output d && !busy then ignore (schedule_render ());
      if List.exists (fun k -> strict output (get k)) [ "log"; "diag"; "terminal"; "callsOut" ] then App_runs.schedule_outputs ()
    end
  end
  else if is "page" then begin
    (* The page shown is complete: draw it now. If it did not change,
       nothing is drawn: answer once drawing is over. *)
    let page = Jv.to_int (Jv.get data "page") in
    waiting_draw := page;
    ignore (schedule_render ~delay:0. ());
    ignore (then_ (rendered ()) (fun _ -> if !waiting_draw = page then drawn_page (); Jv.undefined))
  end
  else begin
    if not (is "prefetch" || is "file" || is "downloads") then console "log" [ Jv.of_string "message"; data ];
    match if Jv.typeof cmd = v "string" then Jv.to_string cmd else "" with
    | "ready" ->
      let backend = Jv.get data "backend" in
      console "log" [ Jv.of_jstr (Jstr.concat [ v "🟢 Main: worker ready ("; str backend; v " backend)" ]) ];
      incremental := strict backend (Jv.of_string "jspi");
      if not !incremental && not (Jv.typeof (Jv.get (Jv.get Jv.global "WebAssembly") "Suspending") = v "function") then no_jspi ();
      ready := true;
      Dom.set_prop (el "run") "disabled" Jv.false';
      set_status "ok" (v "Ready");
      if not !live then ignore (compile ())
    | "done" -> on_done ()
    | "outputs" -> if current_run (Jv.get data "id") then App_outputs.got_outputs data
    | "exported" -> Option.iter (fun f -> f data) !exported
    | "paused" -> on_paused ()
    | "shown" -> on_shown (Jv.to_int (Jv.get data "page"))
    (* While typing, the engine waits after the pages in the viewport *)
    | "typing" ->
      if current_run (Jv.get data "id") && !busy then
        set_status "busy" (v (Printf.sprintf "Page %d in %s" (Jv.to_int (Jv.get data "page") + 1) (ms_text ())));
      if current_run (Jv.get data "id") then App_outline.set_engine_held true
    | "idled" ->
      (* (a wait ended as an edit came: not before the change) *)
      if current_run (Jv.get data "id") then
        idle_ms := !idle_ms +. Float.min (Jv.to_float (Jv.get data "ms")) (now () -. !change_start -. !idle_ms);
      App_outline.set_engine_held false
    | "failed" -> on_failed (Jv.get data "message")
    | "prefetch" -> ignore (Jv.call (get "bundleFiles") "want" [| Jv.get data "names" |])
    | "downloads" ->
      Jv.set (get "downloads") "worker" (Jv.obj [| "name", Jv.get data "name"; "count", Jv.get data "count" |]);
      App_preview.show_downloads ()
    | "file" -> (* a font the worker downloaded *)
      ignore (Jv.call (get "bundleFiles") "put" [| Jv.get data "name"; Jv.get data "data" |])
    | "network" ->
      (* A bundle file could not be downloaded, even after a few attempts:
         TeX went on as if it did not exist *)
      notify_error (Jstr.concat [ v "Could not download "; str (Jv.get data "name"); v " ("; str (Jv.get data "detail");
                                  v "): errors may follow. Run again to retry." ])
    | "unchanged" ->
      busy := false;
      set_status (fst !last_status) (snd !last_status);
      notify_idle ()
    | "result" ->
      let id = Jv.to_int (Jv.get data "id") in
      (match Hashtbl.find_opt pending id with
       | Some (resolve, _) ->
         let fatal = Jv.get data "fatal" in
         ignore (Jv.apply resolve [| if Js.truthy fatal then Jv.obj [| "fatal", fatal |] else Jv.get data "success" |]);
         Hashtbl.remove pending id
       | None -> ())
    | "error" ->
      let message = Jv.get data "message" and id = Jv.get data "id" in
      console "error" [ Jv.of_string "🚨 Worker reported error:"; message ];
      if Jv.is_undefined id then begin
        set_status "error" (Jstr.append (str message) (v ". Trying again…"));
        (* With what may explain a failure to download: the service worker,
           the network as the browser sees it *)
        let nav = Jv.get Jv.global "navigator" in
        let sw = Jv.get nav "serviceWorker" in
        let controlled = not (Jv.is_none sw) && Js.truthy (Jv.get sw "controller") in
        let stack = Jv.get data "stack" in
        report_crash "load" message (Jv.of_jstr (Jstr.concat [
            (if Jv.is_none stack then Jstr.empty else str stack); v "\nservice worker: "; v (if controlled then "yes" else "no");
            v ", online: "; str (Jv.get nav "onLine") ]));
        retry_load ()
      end;
      List.iter (fun pid ->
          if Jv.is_undefined id || Jv.to_int id = pid then begin
            let _, reject = Hashtbl.find pending pid in
            let err = Jv.new' (Jv.get Jv.global "Error") [| message |] in
            Jv.set err "fromWorker" Jv.true';
            Jv.set err "workerStack" (Jv.get data "stack");
            ignore (Jv.apply reject [| err |]);
            Hashtbl.remove pending pid
          end)
        (pending_ids ())
    | _ -> console "warn" [ Jv.of_string "Main: unknown command"; data ]
  end

(* Forward ?backend=jspi|sync to the worker, with the bundle and the
   engine *)
let start_worker () =
  ready := false;
  Option.iter (fun f -> f (Jv.obj [| "pdf", Jv.null; "log", Jv.of_string ""; "message", Jv.of_string "the engine was restarted" |])) !exported;
  let params = Jv.new' (Jv.get Jv.global "URLSearchParams") [| Jv.get (Jv.get Jv.global "location") "search" |] in
  ignore (Jv.call params "set" [| Jv.of_string "bundle"; Jv.get (get "bundle") "name" |]);
  let engine = get "engine" in
  if not (strict engine (Jv.of_string "xetex")) then ignore (Jv.call params "set" [| Jv.of_string "engine"; engine |]);
  worker := Jv.new' (Jv.get Jv.global "Worker") [| Jv.of_jstr (Jstr.append (v "worker.js?") (str params));
                                                  Jv.obj [| "type", Jv.of_string "module"; "name", Jv.of_string "TeXworker" |] |];
  Jv.set !worker "onmessage" (Jv.callback ~arity:1 (fun e -> on_worker_message e; Jv.undefined));
  view_sent := -1; last_sent := -1.; shown_at := -1;
  send_view ();
  send_power ();
  Jv.set !worker "onerror" (Jv.callback ~arity:1 (fun ev ->
      (* This catches errors that bypass the worker's own handler *)
      console "error" [ Jv.of_string "🛑 Uncaught worker error:"; Jv.get ev "message"; ev ];
      let error = Jv.get ev "error" in
      let stack = if Jv.is_none error then Jv.undefined else Jv.get error "stack" in
      report_crash "worker" (Jv.get ev "message")
        (if not (Jv.is_none stack) then stack
         else Jv.of_jstr (Jstr.concat [ str (Jv.get ev "filename"); v ":"; str (Jv.get ev "lineno"); v ":"; str (Jv.get ev "colno") ]));
      Jv.undefined));
  ignore (call "flushEdits" [||]);
  ignore (Jv.call (get "pendingPut") "clear" [||]);
  ignore (Jv.call (get "pendingRemove") "clear" [||]);
  ignore (Jv.call (get "sentTexts") "clear" [||]);
  let open_path = get "openPath" in
  let open_state = if Js.truthy open_path then call "editorState" [| open_path |] else open_path in
  let overlay = !the_overlay in
  if Js.truthy open_state && overlay <> None then begin
    let version = Jv.to_int (get "textVersion") + 1 in
    Jv.set !js "textVersion" (Jv.of_int version);
    Overlay.sent (Option.get overlay) (Jv.to_jstr open_path) (Jv.get open_state "doc") version
  end;
  List.iter (fun path -> ignore (call "sentWhole" [| path; get "textVersion" |]))
    (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call (files ()) "keys" [||] |]));
  if Jv.to_int (Jv.get (files ()) "size") > 0 then
    post_message (Jv.obj [| "cmd", Jv.of_string "files"; "put", Jv.call (Jv.get Jv.global "Object") "fromEntries" [| files () |];
                            "version", get "textVersion" |])

(* The engine cannot be interrupted: terminate the worker, and start a new
   one with the same files. *)
let restart_worker reason =
  console "warn" [ Jv.of_jstr (Jstr.concat [ v "Main: restarting worker ("; v reason; v ")" ]) ];
  ignore (Jv.call !worker "terminate" [||]);
  List.iter (fun id ->
      let _, reject = Hashtbl.find pending id in
      ignore (Jv.apply reject [| Jv.new' (Jv.get Jv.global "Error") [| Jv.of_string reason |] |]))
    (pending_ids ());
  Hashtbl.reset pending;
  start_worker ()
let () = restart_worker_ref := restart_worker

let setup () =
  Dom.on' (el "export-pdf") Ev.click (fun _ -> ignore (export_pdf ()));
  Dom.on' (el "jspi-ok") Ev.click (fun _ ->
      Dom.set_prop (el "jspi-warning") "hidden" Jv.true';
      try ignore (Jv.call (Jv.get Jv.global "localStorage") "setItem" [| Jv.of_string jspi_warned; Jv.of_string "1" |]) with Jv.Error _ -> ())

let exports =
  let unit_promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) (Fut.map (fun () -> Ok ()) f) in
  let o = Jv.obj [|
      "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
      "run", Jv.callback ~arity:1 run;
      "compile", Jv.callback ~arity:1 (fun _ -> unit_promise (compile ()));
      "requestCompile", Jv.callback ~arity:1 (fun _ -> request_compile (); Jv.undefined);
      "idle", Jv.callback ~arity:1 (fun _ -> idle ());
      "exportPdf", Jv.callback ~arity:1 (fun o ->
          let download = Jv.is_none o || (let d = Jv.get o "download" in Jv.is_undefined d || Js.truthy d) in
          Fut.to_promise ~ok:Fun.id (Fut.map (fun x -> Ok x) (export_pdf ~download ())));
      "scheduleRender", Jv.callback ~arity:1 (fun d -> schedule_render ?delay:(if Jv.is_undefined d then None else Some (Jv.to_float d)) ());
      "rendered", Jv.callback ~arity:1 (fun _ -> rendered ());
      "renderPages", Jv.callback ~arity:1 (fun _ -> render_pages ());
      "outputComplete", Jv.callback ~arity:1 (fun _ -> Jv.of_bool (output_complete ()));
      "sendView", Jv.callback ~arity:1 (fun _ -> send_view (); Jv.undefined);
      "sendPower", Jv.callback ~arity:1 (fun _ -> send_power (); Jv.undefined);
      "drawnPage", Jv.callback ~arity:1 (fun _ -> drawn_page (); Jv.undefined);
      "startWorker", Jv.callback ~arity:1 (fun _ -> start_worker (); Jv.undefined);
      "textVersionOf", text_version_of;
    |] in
  let prop name ~get ~set = Js.property o name ~get ~set:(fun x -> set x; Jv.undefined) in
  let bool name r = prop name ~get:(fun () -> Jv.of_bool !r) ~set:(fun x -> r := Js.truthy x) in
  bool "ready" ready; bool "incremental" incremental; bool "busy" busy; bool "dirty" dirty; bool "needRestart" need_restart;
  prop "debounce" ~get:(fun () -> !debounce) ~set:(fun x -> debounce := x);
  prop "worker" ~get:(fun () -> !worker) ~set:(fun x -> worker := x);
  prop "fatalMessage" ~get:(fun () -> !fatal_message) ~set:(fun x -> fatal_message := x);
  prop "waitingDraw" ~get:(fun () -> Jv.of_int !waiting_draw) ~set:(fun x -> waiting_draw := Jv.to_int x);
  prop "lastEdit" ~get:(fun () -> Jv.of_float !last_edit) ~set:(fun x -> last_edit := Jv.to_float x);
  o
