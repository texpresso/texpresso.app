(* (A port of a section of the script of index.html.) *)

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
      (Jstr.to_string (match !fatal_message with Some m -> m | None -> v "null")) in
  if versions <> !shown_versions then begin
    shown_versions := versions;
    App_problems.update ()
  end;
  App_outline.update ();
  let stdout = el "stdout" in
  let text = decode (Output.shown terminal) in
  if not (Js.Str.equal (El.prop (El.Prop.jstr (v "textContent")) stdout) text) then begin
    let prop k = El.Prop.float (v k) in
    let f k = El.prop (prop k) stdout in
    let at_end = f "scrollTop" +. f "clientHeight" >= f "scrollHeight" -. 4. in
    Dom.set_text stdout text;
    if at_end then El.set_prop (prop "scrollTop") (f "scrollHeight") stdout
  end

let schedule_outputs () =
  if Option.is_none !output_timer then output_timer := Some (G.set_timeout ~ms:output_delay render_outputs)

(* The engine reached the end: forget what it did not write again *)
let finish_outputs () =
  List.iter Output.finish [ log; terminal; diag ];
  render_outputs ()
