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

module Output = struct
  type t = {
    mutable bytes : Tarray.uint8;
    mutable length : int;
    mutable changed : float; (* first offset changed since take_changed (infinity: none) *)
    mutable version : int; (* incremented by every change *)
    separator : int option; (* of lines, for outputs that keep what they showed *)
    mutable kept : Tarray.uint8;
  }

  let empty () = Tarray.create Tarray.Uint8 0
  let create ?separator () = { bytes = empty (); length = 0; changed = 0.; version = 0; separator; kept = empty () }

  let data t = Tarray.sub ~start:0 ~stop:t.length t.bytes

  (* The output, then the lines kept after it *)
  let shown t =
    let live = data t in
    let n = t.length in
    match t.separator with
    | _ when Tarray.length t.kept <= n -> live
    | None -> live
    | Some sep ->
      let end_ = Jv.to_int (Jv.call (Tarray.to_jv t.kept) "indexOf" [| Jv.of_int sep; Jv.of_int (max 0 (n - 1)) |]) in
      if end_ < 0 || end_ + 1 = Tarray.length t.kept then live
      else begin
        let tail = Tarray.sub ~start:(end_ + 1) t.kept in
        let glue = if n > 0 && Js.byte live (n - 1) <> sep then 1 else 0 in
        let shown = Tarray.create Tarray.Uint8 (n + glue + Tarray.length tail) in
        Tarray.set_tarray shown ~dst:0 live;
        if glue = 1 then Jv.Jarray.set (Tarray.to_jv shown) n (Jv.of_int sep);
        Tarray.set_tarray shown ~dst:(n + glue) tail;
        shown
      end

  let truncate t offset =
    if t.separator <> None && offset < t.length then t.kept <- Tarray.of_jv (Jv.call (Tarray.to_jv (shown t)) "slice" [||]);
    t.version <- t.version + 1;
    t.length <- min t.length offset;
    t.changed <- Float.min t.changed (float offset)

  let write t offset (chunk : Tarray.uint8) =
    let n = Tarray.byte_length chunk in
    if n = 0 then truncate t offset
    else begin
      t.version <- t.version + 1;
      t.changed <- Float.min t.changed (float offset);
      let end_ = offset + n in
      if end_ > Tarray.byte_length t.bytes then begin
        let grown = Tarray.create Tarray.Uint8 (max end_ (Tarray.byte_length t.bytes * 2)) in
        Tarray.set_tarray grown ~dst:0 (Tarray.sub ~start:0 ~stop:t.length t.bytes);
        t.bytes <- grown
      end;
      Tarray.set_tarray t.bytes ~dst:offset chunk;
      t.length <- max t.length end_
    end

  let finish t =
    t.kept <- empty ();
    t.version <- t.version + 1

  let take_changed t =
    let changed = t.changed in
    t.changed <- Float.infinity;
    changed

  (* The object of JavaScript: new Output(separator) *)
  let to_js t =
    let o = Jv.obj [|
        "_ml", Jv.repr t;
        "truncate", Jv.callback ~arity:1 (fun offset -> truncate t (Jv.to_int offset); Jv.undefined);
        "write", Jv.callback ~arity:2 (fun offset chunk -> write t (Jv.to_int offset) (Tarray.of_jv chunk); Jv.undefined);
        "shown", Jv.callback ~arity:1 (fun _ -> Tarray.to_jv (shown t));
        "finish", Jv.callback ~arity:1 (fun _ -> finish t; Jv.undefined);
        "takeChanged", Jv.callback ~arity:1 (fun _ -> Jv.of_float (take_changed t));
      |] in
    Js.getter o "data" (fun () -> Tarray.to_jv (data t));
    Js.getter o "length" (fun () -> Jv.of_int t.length);
    Js.getter o "version" (fun () -> Jv.of_int t.version);
    Js.getter o "changed" (fun () -> Jv.of_float t.changed);
    o

  let of_js o : t = Obj.magic (Jv.get o "_ml")

  let constructor = Jv.callback ~arity:1 (fun sep ->
      to_js (create ?separator:(if Jv.is_none sep then None else Some (Jv.to_int sep)) ()))
end

(* The problems and the terminal follow the outputs, at most every
   output_delay ms during a run *)
let output_delay = 250
let output_timer = ref None
let shown_versions = ref ""

let output name = Output.of_js (get name)

let render_outputs () =
  Option.iter G.stop_timer !output_timer;
  output_timer := None;
  let versions = Printf.sprintf "%d %d %s" (output "log").version (output "diag").version
      (Jstr.to_string (str (get "fatalMessage"))) in
  if versions <> !shown_versions then begin
    shown_versions := versions;
    App_problems.update ()
  end;
  ignore (call "updateOutline" [||]);
  let stdout = el "stdout" in
  let text = decode (Tarray.to_jv (Output.shown (output "terminal"))) in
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
  List.iter (fun name -> Output.finish (output name)) [ "log"; "terminal"; "diag" ];
  render_outputs ()

let exports =
  Jv.obj [|
    "Output", Output.constructor;
    "scheduleOutputs", Jv.callback ~arity:1 (fun _ -> schedule_outputs (); Jv.undefined);
    "renderOutputs", Jv.callback ~arity:1 (fun _ -> render_outputs (); Jv.undefined);
    "finishOutputs", Jv.callback ~arity:1 (fun _ -> finish_outputs (); Jv.undefined);
  |]
