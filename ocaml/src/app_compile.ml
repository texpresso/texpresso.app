(* (A port of sections of the script of index.html.) *)

open Brr
open App

module M = Engine_messages
module P = Engine_messages.Page

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let now () = performance_now ()
(* setTimeout(f, ms) (ms: a delay as JavaScript has it, truncated) *)
let set_timeout f ms = G.set_timeout ~ms:(Float.to_int ms) f
let prop_bool k = El.Prop.bool (v k)
let set_disabled e b = El.set_prop (prop_bool "disabled") b e

(* The worker *)
let ready = ref false
let post_message = post_engine

(* The passes at the end of the document (the button ↻, before ⏸):
   on when the project opens, until they settle (the worker says so, and
   the button is released); pushed, they run at once if the engine is
   idle. By themselves too, as the setting passes says (the menu ▾): when
   the bibliography changes (the engine turns them on, and says so), or
   whenever typing pauses (below, after a run) *)
let passes_on = ref true
(* Whenever typing pauses: the passes once a run is done, after an edit,
   if no other edit came for idle_passes_ms *)
let edited_since_passes = ref false
let idle_passes = Timer.create ()
let idle_passes_ms = 1500.
let show_passes () =
  let b = el "converge" in
  El.set_at (v "aria-pressed") (Some (v (string_of_bool !passes_on))) b;
  El.set_class (v "on") !passes_on b
let set_passes on =
  if on then begin edited_since_passes := false; Timer.cancel idle_passes end;
  passes_on := on;
  show_passes ();
  post_message (M.Converge on)
let passes () = !passes_on
(* Resolved when the passes settle next (the worker's Converged): true;
   false when the worker is started again (restarted: no Converged) *)
let settle_waiters = ref []
let settled () =
  let f, set = Fut.create () in
  settle_waiters := set :: !settle_waiters;
  f
let settle settled_ =
  let waiters = !settle_waiters in
  settle_waiters := [];
  List.iter (fun set -> set settled_) waiters

let passes_mode () = Jstr.to_string (Settings.get (settings ()) Settings.passes)
let send_passes_mode () = post_message (M.Bibliography (String.equal (passes_mode ()) "bibliography"))


(* The state of the runs *)
let live = ref false        (* a run is in progress, possibly waiting for changes *)
let stopping = ref false    (* the run was asked to stop, to start again *)
(* The times reported are from the change, without the waits of the engine
   for the typing to pause (idle_ms, see TYPING_IDLE_MS in worker.ml) *)
let change_start = ref 0. and idle_ms = ref 0.
let last_status = ref ("ok", v "Ready")
let elapsed () = Float.round (now () -. !change_start -. !idle_ms)
let ms_text () = Printf.sprintf "%d ms" (int_of_float (elapsed ()))
let idle_waiters = ref []

(* Engine runs *)
type run_end = Success of bool | Fatal of Jstr.t
type run_failure = { message : Jstr.t; from_worker : bool; worker_stack : Jstr.t option }

let runs : (run_end, run_failure) result Pending.t = Pending.create () (* id → its end *)

let run name =
  let id, ended = Pending.add runs in
  App_outline.set_engine_held false;
  List.iter (fun (_, output) -> Output.truncate output 0) channels;
  Clock_log.reset clock_log;
  post_message (M.Converge !passes_on);
  send_passes_mode ();
  post_message (M.Start { id = P.id id; name = Jstr.to_string name;
                          seeds = List.map (fun (p, d) -> Jstr.to_string p, d) (App_outputs.output_seeds ()) });
  ended

(* The engine computes the page shown first, and waits for it to be drawn
   before going on (see POLL_PAGE in driver/src/rmain.c); while the user
   types, it stops after the last page in the viewport (see TYPING_IDLE_MS
   in worker.ml) *)
let view_sent = ref (-1) and last_sent = ref (-1.)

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
  let current = Preview.current p and last = Preview.last p in
  if Option.is_some !worker && not (current = !view_sent && last = !last_sent) then begin
    view_sent := current;
    last_sent := last;
    post_message (M.View { page = float current; last });
    if !shown_at >= 0 && !last_sent > float !shown_at then going_on ()
  end
let send_power () =
  post_message (M.Power (Settings.get (settings ()) Settings.low_power));
  if not (Settings.get (settings ()) Settings.low_power) && !shown_at >= 0 then going_on ()
let want_whole () =
  post_message M.Whole;
  if !shown_at >= 0 then going_on ()
(* While an export waits for the passes: each pass the whole document (in
   low power mode, a pass would stop at the pages shown, and never settle) *)
let whole_passes = ref false
let drawn_page () =
  waiting_draw := -1;
  post_message M.Drawn

(* Output arrives in many small chunks: render at most once per frame (now
   when the engine waits for the page). Pages past the end of the output
   are removed only when the output is that of a run that finished without
   errors: finished is the version of the DVI when the run ended. Once a
   newer change rolls back, the output is truncated until the engine
   reaches the end again. And only once the edits pause (trim_quiet ms),
   the engine idle: while typing, the page count and the scroll do not
   move, even if a run ends short of the pages shown. *)
let render_request = ref None and finished = ref (-1) and drawn_version = ref (-1) (* the version drawn *)
(* The version of the texts the output is made of (see textVersion), and of
   the bytes drawn *)
let dvi_version = ref 0
let trim_quiet = 1000.
let trim_timer = Timer.create ()
let dvi_version_now () = dvi.version

let rec trim_when_quiet () =
  Timer.cancel trim_timer;
  let wait = !last_edit +. trim_quiet -. now () in
  if wait > 0. then Timer.after_f trim_timer wait trim_when_quiet
  (* A newer run trims when it finishes *)
  else if not (!busy || !dirty || Timer.pending debounce || !stopping || dvi_version_now () <> !finished || !drawn_version <> !finished) then
    Preview.trim (preview ())

(* Where the engine is in the source, and the cursor from there, in the
   status while it runs (twice a second at most): its line by the starts of
   the lines of the text (Tags.line_of: counted once by text, those before
   an edit kept from the text before) *)
let progress_at = ref 0.
let line_at (text : Source_text.t) offset = text.line_of offset
let show_progress () =
  if !busy && now () -. !progress_at > 500. then begin
    progress_at := now ();
    let doc = (Preview.viewer (preview ())).doc in
    let page = Xdv.page_count doc in
    (* (the last tag of the output: runs [first, end) of its last page) *)
    let last_tag = if page = 0 then 0 else Array.fold_left Int.max 0 (Xdv.page doc (page - 1)).tags.runs - 1 in
    let at = match App_index.tag_index () with
      | Some tags when last_tag > 0 ->
        let i = Tags.entry_of tags last_tag in
        if i < 0 then None
        else
          let e = Tags.entry tags i in
          Option.bind (Tags.file_of tags e) (fun file ->
              Option.map (fun text -> file, line_at text (e.offset + last_tag - e.clock)) (App_index.source file))
      | _ -> None in
    let where = match at, App_tags.cursor_line () with
      | Some (file, line), Some (cfile, cline) when Js.Str.equal file cfile ->
        Printf.sprintf ", at %s:%d; the cursor %s" (Jstr.to_string file) line
          (if cline > line then Printf.sprintf "%d lines further" (cline - line)
           else if cline < line then Printf.sprintf "%d lines before" (line - cline) else "on this line")
      | Some (file, line), Some (cfile, cline) ->
        Printf.sprintf ", at %s:%d; the cursor in %s:%d" (Jstr.to_string file) line (Jstr.to_string cfile) cline
      | Some (file, line), None -> Printf.sprintf ", at %s:%d" (Jstr.to_string file) line
      | None, _ -> "" in
    set_status_detail (v (Printf.sprintf "Compiling: page %d%s" page where))
  end

let schedule_render ?(delay = 16.) () =
  match !render_request with
  | Some r -> r
  | None ->
    let r, set = Fut.create () in
    render_request := Some r;
    ignore (set_timeout (fun () ->
        render_request := None;
        (* (the bytes now, written over later: the scanner reads them at
           once, the pages keep copies of theirs, Xdv.update) *)
        let version = dvi_version_now () and bytes = Output.data dvi in
        let p = preview () in
        let changed = Output.take_changed dvi in
        (* (infinity: nothing changed) *)
        let changed_from = if Float.is_integer changed then Some (int_of_float changed) else Some max_int in
        let before = (Preview.viewer p).doc in
        let updated = Preview.update ?changed_from p bytes in
        (* (the document of the output, made at once: before it is drawn) *)
        let doc = (Preview.viewer p).doc in
        if doc != before then Weak_map.replace text_version_of doc !dvi_version;
        Fut.await updated (fun _ ->
            (* ... and not when a later update overtook this one *)
            if Preview.bytes p == bytes then drawn_version := version;
            if version = !finished then trim_when_quiet ();
            if !App_slides.follow_pending then App_slides.follow ();
            if App_tags.show_cursor () then ignore (App_tags.mark_cursor ());
            show_progress ();
            set ()))
        delay);
    r
let rendered () =
  Fut.bind (match !render_request with Some r -> r | None -> Fut.return ()) (fun () ->
      Preview.rendered (preview ()))

(* The output drawn is that of a finished run (the pages after the last one
   are not those of a run going on) *)
let output_complete () =
  not !busy && not !dirty && not (Timer.pending debounce) && not !stopping
  && dvi_version_now () = !finished && !drawn_version = !finished

let render_pages () =
  Fut.bind (schedule_render ()) (fun () ->
      Fut.map (fun _ -> Preview.count (preview ())) (Preview.invalidate (preview ())))

(* The compilation loop *)
let report ?(error = false) text =
  last_status := ((if error then "error" else "ok"), text);
  set_status (fst !last_status) text

let notify_idle () =
  if not (!busy || !dirty || Timer.pending debounce || !stopping) then
    Fut.await (rendered ()) (fun () ->
        if !App_slides.follow_pending then App_slides.follow ();
        let waiters = !idle_waiters in
        idle_waiters := [];
        List.iter (fun f -> f ()) (List.rev waiters))

(* Send the files changed since the last call; returns true if any *)
let send_files () =
  if Js_set.length pending_put = 0 && Js_set.length pending_remove = 0 then false
  else begin
    let pictures = ref false in
    let images = (viewer ()).images in
    let put = List.filter_map (fun path ->
        match file path with
        | Some data ->
          let name = Jstr.to_string path in
          Images.forget images name;
          if not (Project.is_text path (Some data)) then pictures := true;
          Some (name, M.Bytes data)
        | None -> None)
        (Js_set.elements pending_put) in
    let removed = List.map Jstr.to_string (Js_set.elements pending_remove) in
    List.iter (fun path -> Images.forget images path) removed;
    post_message (M.Files { put; remove = removed; version = Some !text_version });
    Js_set.clear pending_put;
    Js_set.clear pending_remove;
    (* Pages may show a changed picture with the same XDV *)
    if !pictures then ignore (Preview.invalidate (preview ()));
    true
  end

let report_crash kind message stack = !App.report_crash kind message stack

(* (restart_worker, below) *)
let restart_worker_ref = ref (fun (_ : string) -> ())

(* Send the latest files; start a run if there is none. *)
let rec compile () : unit Fut.t =
  Timer.cancel debounce;
  (* A running engine takes patches *)
  let patching = !ready && !live && not !need_restart in
  if not patching then flush_edits ();
  if not !ready then Fut.return () (* compiles when ready *)
  else begin
    let name = match main () with Some n when not (Jstr.is_empty n) -> Some n | _ -> None in
    if !live && !need_restart then begin
      dirty := true;
      if not !stopping then begin
        (* The main file changed or a file was removed: start again *)
        stopping := true;
        post_message M.Stop
      end;
      Fut.return ()
    end else begin
      (* The cursor first: the engine takes a snapshot before the cursor
         line when it gets there again, after rolling back for the change *)
      send_cursor ();
      let paths = Js_set.elements edited @ Js_set.elements pending_put in
      let patched = patching && hooks.send_patches () in
      let sent = send_files () || patched in
      if sent then begin
        changes_untaken := true;
        List.iter (Js_set.add untaken_paths) paths;
        edited_since_passes := true;
        Timer.cancel idle_passes
      end;
      match name with
      | None ->
        report ~error:true (v "No main file: create or upload a .tex file");
        notify_idle ();
        Fut.return ()
      | Some _ when !live ->
        (* The running engine picks up the change *)
        if sent then begin
          busy := true;
          change_start := now ();
          idle_ms := 0.;
          set_status "busy" (v "Compiling…")
        end else notify_idle ();
        Fut.return ()
      | Some name ->
        dirty := false;
        need_restart := false;
        busy := true;
        live := true;
        fatal_message := None;
        change_start := now ();
        idle_ms := 0.;
        set_status "busy" (v "Compiling…");
        Fut.bind (run name) (fun r ->
            let fatal, failure = match r with
              | Ok (Fatal f) -> Some f, None
              | Ok (Success _) -> None, None
              | Error err ->
                (* The engine failed (not stopped by the app) *)
                if err.from_worker then
                  report_crash "engine" err.message (Option.value ~default:Jstr.empty err.worker_stack);
                None, Some err.message in
            live := false;
            busy := false;
            let failed =
              if !stopping then (stopping := false; Fut.return ())
              else match failure, fatal with
                | None, None -> Fut.return ()
                | _ ->
                  (* A failed run keeps the pages it did not reach. *)
                  fatal_message := (match failure with Some f -> Some f | None -> fatal);
                  App_runs.render_outputs ();
                  Fut.map (fun () ->
                      let tex_error = App_engine.first_error () in
                      match failure, fatal with
                      | Some f, _ ->
                        report ~error:true (Jstr.concat [ v "Failed after "; v (ms_text ()); v ": "; f;
                                                          (match tex_error with Some e when not (Js.Str.equal e f) -> Jstr.append (v " — ") e | _ -> Jstr.empty) ])
                      | None, fatal ->
                        report ~error:true (Jstr.concat [ v "Stopped after "; v (ms_text ()); v ": ";
                                                          (match tex_error, fatal with Some e, _ -> e | None, Some f -> f | None, None -> Jstr.empty) ]))
                    (schedule_render ()) in
            Fut.bind failed (fun () -> if !dirty then compile () else (notify_idle (); Fut.return ())))
    end
  end

(* The engine takes changes as they come: an edit is sent at once, unless
   one was sent less than send_interval ms ago (each send copies the edited
   files). *)
let send_interval = 50.
let last_send = ref Float.neg_infinity
let request_compile () =
  if not (Timer.pending debounce) then begin
    let delay = Float.max 0. (!last_send +. send_interval -. now ()) in
    Timer.after_f debounce delay (fun () -> last_send := now (); ignore (compile ()))
  end

let tex_error_suffix prefix = match App_engine.first_error () with Some e -> Jstr.append (v prefix) e | None -> Jstr.empty

(* The document is finished (again). *)
let on_done () =
  shown_at := -1;
  busy := false;
  fatal_message := None;
  App_runs.finish_outputs ();
  App_outline.set_engine_held false;
  App_outline.update ~done_:true ();
  (* A document with errors may have lost pages by mistake: keep them *)
  finished := (if Option.is_some (App_engine.first_error ()) then -1 else dvi_version_now ());
  Fut.await (schedule_render ()) (fun () ->
      let count = Xdv.page_count (viewer ()).doc in (* not the pages kept *)
      let ms = elapsed () in
      (match App_engine.first_error () with
       | Some e -> report ~error:true (Jstr.concat [ v (Printf.sprintf "%d page(s) in %d ms, with errors: " count (int_of_float ms)); e ])
       | None -> report (v (Printf.sprintf "%d page(s) in %d ms" count (int_of_float ms))));
      notify_idle ());
  if String.equal (passes_mode ()) "idle" && !edited_since_passes && not !passes_on then
    Timer.after_f idle_passes idle_passes_ms (fun () ->
        if String.equal (passes_mode ()) "idle" && !edited_since_passes && not !passes_on
           && not (!busy || !dirty || Timer.pending debounce || !stopping) then
          set_passes true)

(* Low power mode: the pages up to page done, the engine waits for a later
   one to be shown *)
let on_shown page =
  busy := false;
  shown_at := page;
  if !whole_passes then want_whole () else begin
  let shown () =
    let error = Option.is_some (App_engine.first_error ()) in
    report ~error (Jstr.concat [ v (Printf.sprintf "%d page(s) in %s; low power: the next ones as you scroll" (page + 1) (ms_text ()));
                                 tex_error_suffix ", with errors: " ]) in
  (* (the problems once the typing stops, the status with them then) *)
  App_outline.when_idle "outputs-shown" (fun () ->
      App_runs.render_outputs ();
      if not !busy && !shown_at = page then shown ());
  Fut.await (schedule_render ()) (fun () -> shown (); notify_idle ())
  end

(* The engine seems to loop, it waits for a change. *)
let on_paused () =
  busy := false;
  App_runs.render_outputs ();
  Fut.await (schedule_render ()) (fun () ->
      report ~error:true (Jstr.concat [ v "Paused: TeX seems to loop";
                                        (match App_engine.first_error () with Some e -> Jstr.concat [ v " ("; e; v ")" ] | None -> Jstr.empty);
                                        v "; waiting for an edit" ]);
      notify_idle ())

(* Fatal error: the engine waits for a change, then rolls back. *)
let on_failed message =
  busy := false;
  App_outline.set_engine_held false;
  fatal_message := message;
  App_runs.render_outputs ();
  Fut.await (schedule_render ()) (fun () ->
      report ~error:true (Jstr.concat [ v "Stopped after "; v (ms_text ()); v ": ";
                                        (match App_engine.first_error (), message with
                                         | Some e, _ -> e | None, Some m -> m | None, None -> v "null");
                                        v "; waiting for an edit" ]);
      notify_idle ())

(* Resolves once all changes have been compiled and rendered. *)
let idle () =
  if not (!busy || !dirty || Timer.pending debounce || !stopping) then rendered ()
  else begin
    let f, set = Fut.create () in
    idle_waiters := set :: !idle_waiters;
    f
  end

(* The PDF of the document, made by xdvipdfmx in the worker from the XDV
   the preview shows, once compiled. Images it cannot include (PostScript)
   are left out, and said. *)
type export = { pdf : Tarray.uint8 option; log : Jstr.t; left : Jstr.t list }
type exported = { pdf : Tarray.uint8 option; log : Jstr.t; message : Jstr.t option }
let exported : (exported -> unit) option ref = ref None (* resolves the export in progress *)
let left_re = Js.re ~flags:"g" {|(?:Failed to read image file: |inclusion failed for ")([^"\n]+)|}
let error_re = Js.re ~flags:"m" {|^error: (.*)$|}
let ps_re = Js.re ~flags:"i" {|\.e?ps$|}
let export_pdf ?(download = true) () : export option Fut.t =
  if Option.is_some !exported then Fut.return None
  else begin
    let button = el "export-pdf" in
    set_disabled button true;
    let low_power () = Settings.get (settings ()) Settings.low_power in
    let made : exported option Fut.t =
      Fut.map (function
          | Ok x -> x
          | Error e -> notify_error (Jstr.append (v "No PDF: ") (Js_error.message e)); None)
        (Fut_result.guard (fun () ->
          if !busy || !dirty || Timer.pending debounce || low_power () then notify (v "The PDF, once compiled…");
          (* In low power mode, the whole document (a stop at the pages shown
             may have been said before the worker heard it: asked again) *)
          if low_power () then want_whole ();
          let* () = Fut.map Result.ok (idle ()) in
          let rec whole () =
            if !shown_at >= 0 then begin want_whole (); let* () = Fut.map Result.ok (idle ()) in whole () end else ok () in
          let* () = whole () in
          (* The passes until they settle, as LaTeX would be run again
             (contents, references, bibliography): an edit does not run them
             by themselves (the setting passes), the preview may show a
             single run. The worker says Converged once no other pass is
             needed, at once if none is. *)
          let* () =
            if Option.is_none !worker then ok ()
            else begin
              let settled = settled () in
              notify (v "The PDF, once the passes settle…");
              whole_passes := true;
              set_passes true;
              let* settled = Fut.map Result.ok (Fut.map (fun s -> whole_passes := false; s) settled) in
              if not settled then Fut.return (Error (Js_error.v (v "the engine was restarted")))
              else
                let* () = Fut.map Result.ok (idle ()) in
                whole ()
            end in
          match !worker with
          | Some w when dvi.length <> 0 ->
            notify (v "Making the PDF…");
            (* (without the tags of the retcon engine, the one with a clock:
               250 is another operation for xdvipdfmx, BEGIN_REFLECT, which
               the XDV of the other engines can have) *)
            let data = Output.data dvi in
            let xdv = Tarray.slice (if Clock_log.length clock_log > 0 then Xdv.strip_tags data else data) in
            let result, set = Fut.create () in
            exported := Some set;
            P.post w (M.Export { id = P.id (Pending.last runs + 1); xdv });
            Fut.map (fun r -> Ok (Some r)) result
          | _ ->
            notify_error (v "Nothing to download yet: no page");
            ok None)) in
    Fut.map (fun result ->
        exported := None;
        set_disabled button false;
        match result with
        | None -> None
        | Some ({ pdf; log; message } : exported) ->
          if not (Jstr.is_empty log) then Console.log [ Jstr.append (v "xdvipdfmx:\n") log ];
          let left = List.fold_left (fun acc m ->
              let f = Option.get (Js.group m 1) in if List.exists (Js.Str.equal f) acc then acc else acc @ [ f ]) []
              (Array.to_list (Js.match_all left_re log)) in
          let answer = Some { pdf; log; left } in
          match pdf with
          | None ->
            let error = match message with
              | Some m -> m
              | None -> match Js.exec error_re log with Some m -> Option.get (Js.group m 1) | None -> v "unknown error" in
            notify_error (Jstr.append (v "No PDF: ") error);
            answer
          | Some pdf ->
            if download then begin
              let path = Option.value (main ()) ~default:(v "document") in
              App.download ~type':(v "application/pdf") (Jstr.append (Path.stem path) (v ".pdf")) [ pdf ]
            end;
            if not (List.is_empty left) then
              notify_error (Jstr.concat [ v "PDF without "; Jstr.concat ~sep:(v ", ") left; v ": ";
                                          (if List.exists (fun f -> Js.test ps_re f) left
                                           then v "PostScript images are not supported, convert them to PDF" else v "not found") ])
            else if Option.is_some (App_engine.first_error ()) then notify_error (v "PDF downloaded, as the preview shows it: the document has errors")
            else notify (v "PDF downloaded");
            answer)
      made
  end

(* The engine could not load (over an unstable connection, after its own
   attempts): a new worker in a while, or as soon as the browser is online
   again. What arrived is in the service worker's cache. *)
let load_retry_ms = 15000.
let load_retry = Timer.create ()
let online : Ev.void = Ev.Type.void (v "online")
let retry_load () =
  Timer.cancel load_retry;
  let listener = ref None in
  let again () =
    Timer.cancel load_retry;
    Option.iter Ev.unlisten !listener;
    if not !ready then !restart_worker_ref "loading failed" in
  Timer.after_f load_retry load_retry_ms again;
  listener := Some (Ev.listen ~opts:(Ev.listen_opts ~once:true ()) online (fun _ -> again ()) (Window.as_target G.window))

let current_run id = match id with Some id -> id = Pending.last runs | None -> false

(* Questions to the engine (see QUERY in complete.ml): the fields of the
   answer, None without an engine (or after 3 s) *)
let questions : Jstr.t list option Pending.t = Pending.create ()
let ask (question : P.question) =
  (* (the engine paused: the state as it is, the run not going back to the
     place, QUERY_NOW in rmain.c) *)
  let question = match question.kind with
    | (Complete | Prefix | Environments) when engine_paused () ->
      { question with flag = Some (Option.value question.flag ~default:0 lor 2) }
    | _ -> question in
  match !worker with
  | None -> Fut.return None
  | Some w ->
    let qid, answer = Pending.add ~timeout:(3000, None) questions in
    P.ask w ~qid question;
    answer
let answered qid fields = Pending.resolve questions qid fields

(* Incoming messages from the worker *)
let on_worker_message data (event : P.event) =
  match event with
  | Answer { qid; fields } -> answered qid fields
  | Output { channel; offset; data = chunk; version } ->
    (match List.assoc_opt channel clock_channels with
     | Some write ->
       let rollback = channel = 5 && Tarray.byte_length chunk = 0 in
       (* (a rollback, the clock truncated before the progress: the pages
          of the output now keep the log until then, see
          Page_index.before_rollback) *)
       if rollback then Page_index.before_rollback App_index.index;
       write clock_log offset chunk;
       (* The engine rolled back: it has the changes *)
       if rollback then (changes_untaken := false; Js_set.clear untaken_paths);
       if channel = 7 then App_runs.schedule_outputs ()
     | None ->
     match List.assoc_opt channel channels with
     | None -> ()
     | Some output ->
       Output.write output offset chunk;
       if output == dvi then Option.iter (fun v -> dvi_version := v) version;
       if output == dvi && !busy then ignore (schedule_render ());
       if List.exists (( == ) output) [ log; diag; terminal ] then App_runs.schedule_outputs ();
       if output == progress_out && App_problems.has_stale () then App_runs.schedule_outputs ())
  | Page page ->
    (* The page shown is complete: draw it now. If it did not change,
       nothing is drawn: answer once drawing is over. *)
    waiting_draw := page;
    ignore (schedule_render ~delay:0. ());
    Fut.await (rendered ()) (fun () -> if !waiting_draw = page then drawn_page ())
  | event ->
    (match event with Prefetch _ | File _ | Downloads _ -> () | _ -> Console.log [ v "message"; data ]);
    match event with
    | Ready ->
      Console.log [ v "🟢 Main: worker ready" ];
      ready := true;
      post_message (M.Converge !passes_on);
      send_passes_mode ();
      set_disabled (el "run") false;
      set_status "ok" (v "Ready");
      if not !live then ignore (compile ())
    | Done -> on_done ()
    | Converged -> passes_on := false; show_passes (); settle true
    | Passes -> passes_on := true; show_passes ()
    | Outputs { id; put; remove; all } -> if current_run id then App_outputs.got_outputs ~all ~put ~remove
    | Exported { pdf; log; message } -> Option.iter (fun f -> f { pdf; log; message }) !exported
    | Paused -> on_paused ()
    | Shown page -> on_shown page
    (* While typing, the engine waits after the pages in the viewport *)
    | Typing { id; page } ->
      if current_run id && !busy then
        set_status "busy" (v (Printf.sprintf "Page %d in %s" (page + 1) (ms_text ())));
      if current_run id then App_outline.set_engine_held true
    | Idled { id; ms } ->
      (* (a wait ended as an edit came: not before the change) *)
      if current_run id then
        idle_ms := !idle_ms +. Float.min ms (now () -. !change_start -. !idle_ms);
      App_outline.set_engine_held false
    | Failed message -> on_failed message
    | Prefetch names -> Prefetch.want App_preview.bundle_files names
    | Downloads { name; count } ->
      App_preview.worker_downloads.name <- name;
      App_preview.worker_downloads.count <- count;
      App_preview.show_downloads ()
    | File { name; data } -> (* a font the worker downloaded *)
      Prefetch.put App_preview.bundle_files name data
    | Network { name; detail } ->
      (* A bundle file could not be downloaded, even after a few attempts:
         TeX went on as if it did not exist *)
      notify_error (Jstr.concat [ v "Could not download "; name; v " ("; detail;
                                  v "): errors may follow. Run again to retry." ])
    | Unchanged ->
      busy := false;
      set_status (fst !last_status) (snd !last_status);
      notify_idle ()
    | Result { id; success; fatal } ->
      Option.iter (fun id -> Pending.resolve runs id (Ok (match fatal with Some f -> Fatal f | None -> Success success))) id
    | Error { id; loading; message; stack } ->
      Console.error [ v "🚨 Worker reported error:"; message ];
      if loading then begin
        set_status "error" (Jstr.append message (v ". Trying again…"));
        (* With what may explain a failure to download: the service worker,
           the network as the browser sees it *)
        let controlled = Dom_more.service_worker_controlled () in
        report_crash "load" message (Jstr.concat [
            Option.value ~default:Jstr.empty stack; v "\nservice worker: "; v (if controlled then "yes" else "no");
            v ", online: "; v (if Navigator.online G.navigator then "true" else "false") ]);
        retry_load ()
      end;
      List.iter (fun pid ->
          if loading || (match id with Some id -> id = pid | None -> false) then
            Pending.resolve runs pid (Error { message; from_worker = true; worker_stack = stack }))
        (Pending.ids runs)
    | Answer _ | Output _ | Page _ -> ()
    | Unknown -> Console.warn [ v "Main: unknown command"; data ]

(* The worker, with the bundle and the engine of the project *)
let set_param k value params =
  let rec go seen = function
    | [] -> if seen then [] else [ k, value ]
    | (k', _) :: rest when Js.Str.equal k k' -> if seen then go true rest else (k, value) :: go true rest
    | b :: rest -> b :: go seen rest in
  go false params
let start_worker () =
  ready := false;
  Option.iter (fun f -> f { pdf = None; log = Jstr.empty; message = Some (v "the engine was restarted") }) !exported;
  settle false;
  let params = Uri.Params.to_assoc (Uri.query_params (Window.location G.window)) in
  let params = set_param (v "bundle") (Jstr.v (bundle ()).name) params in
  let engine = engine () in
  let params = if not (Js.Str.equal engine (v "xetex")) then set_param (v "engine") engine params else params in
  let w = Brr_webworkers.Worker.(create ~opts:(opts ~type':Type.module' ~name:(v "TeXworker") ())
                                    (Jstr.append (v "worker.js?") (Uri.Params.to_jstr (Uri.Params.of_assoc params)))) in
  worker := Some w;
  P.on_event w on_worker_message;
  view_sent := -1; last_sent := -1.; shown_at := -1;
  send_view ();
  send_power ();
  P.on_error w (fun e ->
      (* This catches errors that bypass the worker's own handler *)
      Console.error [ v "🛑 Uncaught worker error:"; e.message; e.event ];
      if e.not_loaded then begin
        (* Its script, or a module it imports, did not load (the network,
           the service worker): as a failure to load the engine (the
           browser says no more) *)
        set_status "error" (v "The engine did not load. Trying again…");
        let controlled = Dom_more.service_worker_controlled () in
        report_crash "load" (v "the worker's script did not load") (Jstr.concat [
            v "service worker: "; v (if controlled then "yes" else "no");
            v ", online: "; v (if Navigator.online G.navigator then "true" else "false") ]);
        retry_load ()
      end else
        report_crash "worker" e.message e.stack);
  flush_edits ();
  Js_set.clear pending_put;
  Js_set.clear pending_remove;
  Js.Tbl.reset sent_texts;
  (match open_path (), !the_overlay with
   | Some path, Some overlay ->
     (match editor_state path with
      | Some state ->
        incr text_version;
        Overlay.sent overlay path (Cm.State.doc state) !text_version
      | None -> ())
   | _ -> ());
  let files = Project.entries (project ()) in
  List.iter (fun (path, _) -> hooks.sent_whole path !text_version) files;
  if not (List.is_empty files) then
    post_message (M.Files { put = List.map (fun (path, data) -> Jstr.to_string path, M.Bytes data) files; remove = [];
                            version = Some !text_version })

(* The engine cannot be interrupted: terminate the worker, and start a new
   one with the same files. *)
let restart_worker reason =
  Console.warn [ Jstr.concat [ v "Main: restarting worker ("; v reason; v ")" ] ];
  Option.iter Brr_webworkers.Worker.terminate !worker;
  Pending.settle_all runs (fun _ -> Error { message = v reason; from_worker = false; worker_stack = None });
  (* (the questions too: no answer from the worker terminated) *)
  Pending.settle_all questions (fun _ -> None);
  start_worker ()
let () = restart_worker_ref := restart_worker

let setup () =
  Dom.on' (el "export-pdf") Ev.click (fun _ -> ignore (export_pdf ()));
  Dom.on' (el "converge") Ev.click (fun _ -> set_passes (not !passes_on));
  show_passes ()

let () =
  hooks.compile <- (fun () -> ignore (compile ()));
  hooks.output_complete <- output_complete;
  hooks.send_view <- send_view;
  hooks.drawn_page <- drawn_page;
  hooks.ask_engine <- ask

(* Start again without the auxiliary files, the passes on *)
let rebuild () =
  App_outputs.forget_auxiliary ();
  (* (sent with the start of the run: the run stopped would settle them) *)
  passes_on := true;
  show_passes ();
  need_restart := true;
  ignore (compile ())
