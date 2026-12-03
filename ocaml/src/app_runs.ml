(* (A port of a section of the script of index.html.) *)

open Brr
open App

(* The problems and the terminal follow the outputs, at most every
   output_delay ms during a run, once the typing stops (when_idle: they read
   the whole log and terminal, megabytes for a book, at each update) *)
let output_delay = 250
let output_timer = Timer.create ()
let shown_versions = ref ""
let shown_terminal = ref (-1)


let render_outputs () =
  Timer.cancel output_timer;
  (* (problems of a run before go as the engine progresses) *)
  let versions = Printf.sprintf "%d %d %s %d" log.version diag.version
      (Jstr.to_string (match !fatal_message with Some m -> m | None -> v "null"))
      (if App_problems.has_stale () then progress_out.version else 0) in
  if versions <> !shown_versions then begin
    shown_versions := versions;
    App_problems.update ()
  end;
  App_outline.update ();
  let stdout = el "stdout" in
  if terminal.version <> !shown_terminal then begin
  shown_terminal := terminal.version;
  let text = decode (Output.shown terminal) in
  if not (Js.Str.equal (El.prop (El.Prop.jstr (v "textContent")) stdout) text) then begin
    let prop k = El.Prop.float (v k) in
    let f k = El.prop (prop k) stdout in
    let at_end = f "scrollTop" +. f "clientHeight" >= f "scrollHeight" -. 4. in
    Dom.set_text stdout text;
    if at_end then El.set_prop (prop "scrollTop") (f "scrollHeight") stdout
  end
  end

let schedule_outputs () =
  if not (Timer.pending output_timer) then
    Timer.after output_timer ~ms:output_delay (fun () -> App_outline.when_idle "outputs" render_outputs)

(* The engine reached the end: forget what it did not write again. The
   problems of the last outputs first: those of a run before that they
   have no more are put aside then, and go with the others (read after,
   they would stay until the end of the next run) *)
let finish_outputs () =
  List.iter Output.finish [ log; terminal; diag ];
  App_problems.update ();
  App_problems.finish ();
  shown_versions := "";
  render_outputs ()
