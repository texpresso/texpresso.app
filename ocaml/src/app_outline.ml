(* Background analyses wait for the typing to pause, as the engine does
   before going on past the pages in the viewport: when_idle key f runs f
   once the edits have stopped for typing_idle_ms and the engine is not
   held by them (from its message 'typing' to 'idled'), at once if so; once
   for the tasks of a key asked meanwhile.

   The outline (outline.ml), beside the files: the sectioning commands as
   TeX ran them, from the clock. While the engine runs again after an
   edit, the entries it has not reached yet stay, from its last run (moved
   by the edits), dimmed.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let typing_idle_ms = 300. (* as in worker.ml *)
let engine_held = ref false

type task = { mutable timer : Jv.t; mutable wait : unit -> unit }
(* key → task, in the order of a Map *)
let idle_tasks : (string * task) list ref = ref []
let has_task key = List.mem_assoc key !idle_tasks
let set_task key task =
  if has_task key then idle_tasks := List.map (fun (k, t) -> if k = key then k, task else k, t) !idle_tasks
  else idle_tasks := !idle_tasks @ [ key, task ]
let delete_task key = idle_tasks := List.remove_assoc key !idle_tasks

let set_timeout ms f = Jv.call Jv.global "setTimeout" [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined); Jv.of_float ms |]
let clear_timeout t = ignore (Jv.call Jv.global "clearTimeout" [| t |])

let when_idle key fn =
  if not (has_task key) then begin
    let task = { timer = Jv.null; wait = ignore } in
    task.wait <- (fun () ->
        clear_timeout task.timer;
        let left = if !engine_held then Float.infinity else last_edit () +. typing_idle_ms -. performance_now () in
        set_task key task;
        if left > 0. then begin
          if left < Float.infinity then task.timer <- set_timeout left task.wait
        end else begin
          delete_task key;
          fn ()
        end);
    task.wait ()
  end

(* The engine held by the typing, or not (any more) *)
let set_engine_held held =
  engine_held := held;
  if not held then List.iter (fun (_, task) -> task.wait ()) !idle_tasks

type shown = { entry : Outline.entry; stale : bool }

let outline = Outline.create ()
let outline_shown : shown list ref = ref [] (* the entries shown *)
let outline_done : Outline.entry list ref = ref [] (* those of the last whole run *)
let outline_key = ref ""
let visible () = not (Js.truthy (Dom.get_prop (el "outline") "hidden"))
let done_pending = ref false

let entry_js (e : Outline.entry) =
  Jv.obj [| "level", Jv.of_int e.level; "kind", Jv.of_string e.kind; "file", Jv.of_jstr e.file;
            "line", Jv.of_int e.line; "column", Jv.of_int e.column; "title", Jv.of_jstr e.title |]
let shown_js s = let o = entry_js s.entry in if s.stale then Jv.set o "stale" Jv.true'; o

let editor_doc () = Jv.get (Jv.get (editor ()) "state") "doc"

(* The entry the cursor is in (the last one before it in its file) *)
let mark () =
  match open_path () with
  | Some path when visible () ->
    let state = Jv.get (editor ()) "state" in
    let head = Jv.get (Jv.get (Jv.get state "selection") "main") "head" in
    let line = Jv.to_int (Jv.get (Jv.call (Jv.get state "doc") "lineAt" [| head |]) "number") in
    let current = ref (-1) in
    List.iteri (fun i s -> if Jstr.equal s.entry.file path && s.entry.line <= line then current := i) !outline_shown;
    List.iter (fun li ->
        let on = (match Dom.data li "i" with Some i -> Js.number i = float !current | None -> false) in
        if El.class' (v "current") li <> on then begin
          El.set_class (v "current") on li;
          if on then ignore (Jv.call (El.to_jv li) "scrollIntoView" [| Jv.obj [| "block", Jv.of_string "nearest" |] |])
        end)
      (El.children ~only_els:true (el "outline"))
  | _ -> ()

let render ?(t = tag_index ()) () =
  let entries = !outline_shown in
  let key = Jstr.to_string (Jv.to_jstr (Jv.call Dom.json "stringify" [| Jv.of_list shown_js entries |]))
            ^ (if Js.truthy t then "true" else "false") in
  if key = !outline_key then mark ()
  else begin
    outline_key := key;
    let list = el "outline" in
    if entries = [] then begin
      Dom.set_prop list "innerHTML" (Jv.of_string "<li class=\"empty\"></li>");
      Dom.set_text (List.hd (El.children list))
        (v (if not (Js.truthy t) then "The outline comes from the engine, once it has run."
            else "No \\part, \\chapter, \\section… or frame in the document yet."))
    end else begin
      let top = List.fold_left (fun m s -> min m s.entry.level) max_int entries in
      El.set_children list (List.mapi (fun i s ->
          let e = s.entry in
          let li = Dom.el "li" in
          Dom.set_prop li "className" (Jv.of_string (Printf.sprintf "l%d%s%s" e.level
                                                       (if e.kind = "frame" then " frame" else "")
                                                       (if s.stale then " stale" else "")));
          Dom.style li "paddingLeft" (Js.num_str (0.4 +. 0.9 *. float (min (e.level - top) 5)) ^ "rem");
          Jv.set (Dom.get_prop li "dataset") "i" (Jv.of_int i);
          if not (Jstr.is_empty e.title) then Dom.set_text li e.title
          else begin
            let span = Dom.el "span" in
            Dom.set_prop span "className" (Jv.of_string "untitled");
            Dom.set_text span (v (if e.kind = "frame" then "frame" else e.kind));
            El.append_children li [ span ]
          end;
          Dom.set_prop li "title" (Jv.of_jstr (Jstr.concat [ e.file; v ":"; v (string_of_int e.line) ]));
          Dom.on' li Ev.click (fun _ ->
              open_file e.file ~line:e.line;
              let editor = editor () in
              let doc = editor_doc () in
              let line = Jv.call doc "line" [| Jv.of_int (max 1 (min e.line (Jv.to_int (Jv.get doc "lines")))) |] in
              let text = Jv.get line "text" in
              let prefix = Jv.call (Jv.call (Jv.call (Jv.get Jv.global "Array") "from" [| text |]) "slice"
                                      [| Jv.of_int 0; Jv.of_int e.column |]) "join" [| Jv.of_string "" |] in
              let at = Jv.to_int (Jv.get line "from")
                       + min (Jv.to_int (Jv.get prefix "length")) (Jv.to_int (Jv.get line "length")) in
              let scroll = Jv.call (Cm.get "EditorView") "scrollIntoView"
                  [| Jv.of_int at; Jv.obj [| "y", Jv.of_string "start"; "yMargin", Jv.of_int 40 |] |] in
              ignore (Jv.call editor "dispatch" [| Jv.obj [| "selection", Jv.obj [| "anchor", Jv.of_int at |];
                                                            "effects", scroll |] |]);
              reveal "edit";
              ignore (Jv.call editor "focus" [||]));
          li) entries);
      mark ()
    end
  end

(* The entries in a file edited: moved with its text, once the typing
   pauses (the changes are kept until then) *)
let outline_edits : (Jstr.t * (Jv.t * Jv.t)) list ref = ref [] (* path → (changes, before), as a Map *)

let flush_edits () =
  List.iter (fun (path, (changes, before)) ->
      let after = match open_path () with
        | Some p when Jstr.equal p path -> editor_doc ()
        | _ -> let s = Jv.call (states ()) "get" [| Jv.of_jstr path |] in if Jv.is_none s then Jv.undefined else Jv.get s "doc" in
      if not (Jv.is_none after) then begin
        let move (e : Outline.entry) =
          if not (Jstr.equal e.file path) || e.line > Jv.to_int (Jv.get before "lines") then e
          else
            let pos = Jv.call changes "mapPos" [| Jv.get (Jv.call before "line" [| Jv.of_int e.line |]) "from"; Jv.of_int 1 |] in
            { e with line = Jv.to_int (Jv.get (Jv.call after "lineAt" [| pos |]) "number") } in
        outline_done := List.map move !outline_done;
        outline_shown := List.map (fun s -> { s with entry = move s.entry }) !outline_shown
      end) !outline_edits;
  outline_edits := []

let rec update ?(done_ = false) () =
  if visible () then begin
    done_pending := !done_pending || done_;
    if !engine_held || performance_now () -. last_edit () < typing_idle_ms || has_task "outline" then
      when_idle "outline" (fun () -> update ())
    else begin
      let done_ = !done_pending in
      done_pending := false;
      flush_edits ();
      (* (the tags of the text before the changes the engine has not taken
         yet: the entries stay, moved by the edits) *)
      let busy = busy () in
      if not busy then Jv.set !js "changesUntaken" Jv.false';
      let pending = Js.truthy (get "debounce") || Js.truthy (get "dirty")
                    || Jv.to_int (Jv.get (get "edited") "size") > 0 || Js.truthy (get "changesUntaken") in
      if not done_ && pending then render ()
      else begin
        let t = tag_index () in
        let fresh = if Js.truthy t then Outline.entries outline (Tags.of_js t) (Tags.text_of_js (get "textOf")) else [] in
        if done_ then outline_done := fresh;
        let entries =
          if not done_ && busy then
            (* (the entries of the last run after the last one found again) *)
            let rest = match List.rev fresh with
              | [] -> !outline_done
              | last :: _ ->
                let same (e : Outline.entry) = Jstr.equal e.file last.file && e.kind = last.kind && Jstr.equal e.title last.title in
                let rec last_index i k = function [] -> k | e :: r -> last_index (i + 1) (if same e then i else k) r in
                let k = last_index 0 (-1) !outline_done in
                if k < 0 then [] else List.filteri (fun i _ -> i > k) !outline_done in
            List.map (fun e -> { entry = e; stale = false }) fresh @ List.map (fun e -> { entry = e; stale = true }) rest
          else List.map (fun e -> { entry = e; stale = false }) fresh in
        outline_shown := entries;
        render ~t ()
      end
    end
  end

let edited path changes before =
  (* (hidden: computed again when shown) *)
  if not (visible ()) then begin
    outline_edits := [];
    outline_done := []
  end else begin
    let entry = match List.assoc_opt path !outline_edits with
      | Some (pending, before) -> Jv.call pending "compose" [| changes |], before
      | None -> changes, before in
    if List.mem_assoc path !outline_edits then
      outline_edits := List.map (fun (p, x) -> if Jstr.equal p path then p, entry else p, x) !outline_edits
    else outline_edits := !outline_edits @ [ path, entry ];
    when_idle "outline" (fun () -> update ())
  end

let show_side side =
  List.iter (fun tab ->
      El.set_at (v "aria-selected")
        (Some (v (if (match Dom.data tab "side" with Some s -> Jstr.equal s side | None -> false) then "true" else "false"))) tab)
    (Dom.query_all (Document.body G.document) ".side-tab");
  let is_outline = Jstr.equal side (v "outline") in
  El.set_class (v "outline-mode") is_outline (el "sidebar");
  Dom.set_prop (el "outline") "hidden" (Jv.of_bool (not is_outline));
  Jv.set (get "layout") "side" (Jv.of_jstr side);
  ignore (call "saveLayout" [||]);
  if is_outline then begin
    outline_key := "";
    update ~done_:(not (busy ())) ()
  end

let setup () =
  List.iter (fun tab ->
      Dom.on' tab Ev.click (fun _ -> show_side (Option.value ~default:(Jv.to_jstr Jv.undefined) (Dom.data tab "side"))))
    (Dom.query_all (Document.body G.document) ".side-tab")

let exports =
  let o = Jv.obj [|
      "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
      "whenIdle", Jv.callback ~arity:2 (fun key f -> when_idle (Jv.to_string key) (fun () -> ignore (Jv.apply f [||])); Jv.undefined);
      "setEngineHeld", Jv.callback ~arity:1 (fun h -> set_engine_held (Js.truthy h); Jv.undefined);
      "updateOutline", Jv.callback ~arity:1 (fun d -> update ~done_:(Js.truthy d) (); Jv.undefined);
      "renderOutline", Jv.callback ~arity:1 (fun t -> (if Jv.is_undefined t then render () else render ~t ()); Jv.undefined);
      "markOutline", Jv.callback ~arity:1 (fun _ -> mark (); Jv.undefined);
      "outlineEdited", Jv.callback ~arity:3 (fun p c b -> edited (Jv.to_jstr p) c b; Jv.undefined);
      "showSide", Jv.callback ~arity:1 (fun s -> show_side (Jv.to_jstr s); Jv.undefined);
      "shown", Jv.callback ~arity:1 (fun _ -> Jv.of_list shown_js !outline_shown);
    |] in
  Js.getter o "engineHeld" (fun () -> Jv.of_bool !engine_held);
  o
