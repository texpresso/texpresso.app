(* Engine runs: the outputs of the current run, assembled from
   offset-tagged chunks (an empty chunk truncates: the engine rolled back
   to that position), and the problems and the terminal following them.

   Like the pages, the text outputs (problems, terminal) show what the
   engine wrote up to where it is, then the rest of what they showed
   before it rolled back, from the next line (separator), until the
   engine reaches the end (finish).

   (A port of a section of the script of index.html.) *)

open Brr
open App

(* The problems and the terminal follow the outputs, at most every
   output_delay ms during a run *)
let output_delay = 250
let output_timer = ref None
let shown_versions = ref ""


let render_outputs () =
  Option.iter G.stop_timer !output_timer;
  output_timer := None;
  let versions = Printf.sprintf "%d %d %s" log.version diag.version
      (Jstr.to_string (str (get "fatalMessage"))) in
  if versions <> !shown_versions then begin
    shown_versions := versions;
    App_problems.update ()
  end;
  ignore (call "updateOutline" [||]);
  let stdout = el "stdout" in
  let text = decode (Tarray.to_jv (Output.shown terminal)) in
  if not (Jv.strict_equal (Dom.get_prop stdout "textContent") (Jv.of_jstr text)) then begin
    let f k = Jv.to_float (Dom.get_prop stdout k) in
    let at_end = f "scrollTop" +. f "clientHeight" >= f "scrollHeight" -. 4. in
    Dom.set_text stdout text;
    if at_end then Dom.set_prop stdout "scrollTop" (Dom.get_prop stdout "scrollHeight")
  end

let schedule_outputs () =
  if !output_timer = None then output_timer := Some (G.set_timeout ~ms:output_delay render_outputs)

(* The engine reached the end: forget what it did not write again *)
let finish_outputs () =
  List.iter Output.finish [ log; terminal; diag ];
  render_outputs ()

let exports =
  Jv.obj [|
    "scheduleOutputs", Jv.callback ~arity:1 (fun _ -> schedule_outputs (); Jv.undefined);
    "renderOutputs", Jv.callback ~arity:1 (fun _ -> render_outputs (); Jv.undefined);
    "finishOutputs", Jv.callback ~arity:1 (fun _ -> finish_outputs (); Jv.undefined);
  |]
