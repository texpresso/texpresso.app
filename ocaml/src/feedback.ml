(* The panel in a corner (index.html, #feedback-dialog), its tabs the
   feedback chat and AI assistance (assist.js), each a .pane[data-tab]:

     setup_panel dialog ~closed → panel
       closed () when people close the panel
     panel.enable tab on   a tab shown or not (the tab bar: with two)
     panel.open tab        shows the panel, expanded, at that tab (a click
                           on its header collapses it to the header, or
                           expands it)
     panel.restore ~open   shows the panel as it was left in this browser
                           (open, collapsed, closed), or open if never
     panel.refresh ()      the header again: the title and the subtitle of
                           the tab's pane (data-title, data-subtitle)

   The panel moves by its header, and is resized by the grips at its
   corners; it keeps to the corner of the window nearest to where it was
   left. A double-click on the header puts it back. Kept in this browser:
   the corner and the distances to it, a size per tab; always on screen. Not
   on small screens, where it lies along the bottom.

   The feedback chat: people write as in a messenger, a few words at a time.
   Each message goes to the feedback url (config.js; saved by
   cloudflare/feedback.js) with the version of the app, the bundle of the
   project and a random id of this browser (uid), never the document. A name
   and an e-mail are asked after the first message, optional: sent alone,
   they belong to the messages of the same uid.

     setup_feedback pane ~url ~version ~bundle ~crashes ~settings
       bundle () → its name; crashes: crash reports are on (said below the
       greeting, with settings () opening the settings to turn them off)

   What is kept in the browser (the contact, the messages sent, the place of
   the panel) is JSON, read and written as it is.

   (A port of ui/feedback.js.) *)

open Brr

let uid_key = "texpresso.feedback.uid"
let from_key = "texpresso.feedback.from" (* { name, email } given *)
let log_key = "texpresso.feedback.log" (* [{ text, at }] sent from this browser *)
let log_max = 50
let panel_key = "texpresso.feedback.panel" (* open, collapsed, closed *)
let tab_key = "texpresso.panel.tab"
(* { corner: { x: left | right, y: top | bottom, dx, dy }, sizes: { [tab]: { w, h } } } (px) *)
let geometry_key = "texpresso.panel.geometry"
let margin = 8. and min_width = 256. and min_height = 200. and drag_start = 4.

let greeting = "Hi! TeXpresso is in beta. What works, what doesn’t, what do you miss? A few words are enough."
let ask_contact_text = "Thanks, we read everything! If you would like an answer, leave an e-mail (optional)."

let v = Jstr.v
let random_uuid () = Jv.to_jstr (Jv.call (Jv.get Jv.global "crypto") "randomUUID" [||])

let session_uid = ref None
let browser_uid () =
  try
    match Jv.to_option Jv.to_jstr (Jv.call (Dom.storage ()) "getItem" [| Jv.of_string uid_key |]) with
    | Some uid when not (Jstr.is_empty uid) -> uid
    | _ ->
      let uid = random_uuid () in
      ignore (Jv.call (Dom.storage ()) "setItem" [| Jv.of_string uid_key; Jv.of_jstr uid |]);
      uid
  with Jv.Error _ ->
    match !session_uid with Some u -> u | None -> let u = random_uuid () in session_uid := Some u; u

let date at = Jv.new' (Jv.get Jv.global "Date") [| Jv.of_float at |]
let time at = Jv.to_jstr (Jv.call (date at) "toLocaleTimeString"
                            [| Jv.of_list Fun.id []; Jv.obj [| "hour", Jv.of_string "2-digit"; "minute", Jv.of_string "2-digit" |] |])
let day at = Jv.to_jstr (Jv.call (date at) "toLocaleDateString"
                           [| Jv.of_list Fun.id []; Jv.obj [| "weekday", Jv.of_string "short"; "day", Jv.of_string "numeric";
                                                             "month", Jv.of_string "short" |] |])
let now () = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "now" [||])
let str x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let some x = if Jv.is_none x then None else Some x

let prevent e = Ev.prevent_default e
let key e = Jstr.to_string (Ev.Keyboard.key (Ev.as_type e))

let setup_feedback pane ~url ~version ~bundle ~crashes ~settings =
  let q sel = Option.get (Dom.query pane sel) in
  let log = q ".log" and form = q ".compose" in
  let elements = Dom.get_prop form "elements" in
  let input = El.of_jv (Jv.get elements "message") in
  let send = Option.get (Dom.query form ".send") in
  let from = ref (Dom.load from_key (Jv.obj [||])) in
  let asked = ref false in (* the contact question, once per page *)
  let last_day = ref None in
  let scroll () = Dom.set_prop log "scrollTop" (Dom.get_prop log "scrollHeight") in
  (* Below the messages: what is sent, and where answers go (kept in this
     browser, sent with each message: typed once) *)
  let foot = q ".foot" in
  let rec show_from () =
    Dom.set_text foot (v (Printf.sprintf "Sent with the app’s version (%s) and this project’s TeX Live, never your documents." version));
    let email = Jv.get !from "email" in
    if Js.truthy email then begin
      let change = Dom.el ~text:(v "change") "a" in
      Dom.set_prop change "href" (Jv.of_string "#");
      Dom.on' change Ev.click (fun e -> prevent e; ask_contact ~changing:true ());
      El.append_children foot [ El.br (); El.txt (Jstr.concat [ v "We answer at "; str email; v " · " ]); change ]
    end

  and post fields : Jv.t Fut.t =
    let body = Jv.obj [| "message", Jv.of_string "" |] in
    List.iter (fun (k, x) -> Jv.set body k x) fields;
    Jv.set body "uid" (Jv.of_jstr (browser_uid ()));
    Jv.set body "version" (Jv.of_string version);
    Jv.set body "bundle" (Jv.of_jstr (bundle ()));
    Jv.set body "website" (Jv.get (Jv.get elements "website") "value");
    let request = Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string url; Jv.obj [|
        "method", Jv.of_string "POST";
        "headers", Jv.obj [| "Content-Type", Jv.of_string "application/json" |];
        "body", Jv.call Dom.json "stringify" [| body |] |] |] in
    Fut.bind (Js.await_js request) (function
        | Error _ -> Fut.return (Jv.obj [| "ok", Jv.false'; "error", Jv.of_string "Not sent: check the connection." |])
        | Ok resp ->
          Fut.map (function
              | Ok r -> r
              | Error _ -> Jv.obj [| "ok", Jv.false';
                                     "error", Jv.of_string (Printf.sprintf "HTTP %d" (Jv.to_int (Jv.get resp "status"))) |])
            (Js.await_js (Jv.call resp "json" [||])))

  and day_mark at =
    let d = day at in
    if Some d <> !last_day then
      El.append_children log [ Dom.el ~cls:"day" ~text:(if Jstr.equal d (day (now ())) then v "Today" else d) "div" ];
    last_day := Some d

  and them text =
    let m = Dom.el ~cls:"msg them" ~text "div" in
    El.append_children log [ m ];
    scroll ();
    m

  and me text at =
    day_mark at;
    let m = Dom.el ~cls:"msg me" ~text "div" in
    let meta = Dom.el ~cls:"meta" ~text:(time at) "span" in
    El.append_children m [ meta ];
    El.append_children log [ m ];
    scroll ();
    m, meta

  (* A message: shown at once, then sent; a failed one can be sent again *)
  and deliver ?bubble text =
    let at = now () in
    let m, meta = match bubble with Some b -> b | None -> me text at in
    El.set_class (v "failed") false m;
    Dom.set_text meta (v "sending…");
    Fut.await (post [ "message", Jv.of_jstr text; "name", Jv.get !from "name"; "email", Jv.get !from "email" ]) (fun reply ->
        if not (Js.truthy (Jv.get reply "ok")) then begin
          El.set_class (v "failed") true m;
          Dom.set_text meta (let e = Jv.get reply "error" in if Jv.is_none e then v "Not sent." else str e);
          let retry = Dom.el ~text:(v "Retry") "button" in
          Dom.set_prop retry "type" (Jv.of_string "button");
          Dom.on' retry Ev.click (fun _ -> deliver ~bubble:(m, meta) text);
          El.append_children meta [ retry ]
        end else begin
          Dom.set_text meta (Jstr.append (time at) (v " ✓"));
          let sent = Dom.load log_key (Jv.of_list Fun.id []) in
          ignore (Jv.call sent "push" [| Jv.obj [| "text", Jv.of_jstr text; "at", Jv.of_float at |] |]);
          Dom.save log_key (Jv.call sent "slice" [| Jv.of_int (- log_max) |]);
          if not (Js.truthy (Jv.get !from "email")) && not !asked then begin
            asked := true;
            ask_contact ()
          end
        end)

  and ask_contact ?(changing = false) () =
    Option.iter (fun f -> Option.iter El.remove (Dom.closest f ".msg")) (Dom.query pane "form.contact");
    let m = them (v (if changing then "Where should we answer?" else ask_contact_text)) in
    let f = Dom.el ~cls:"contact" "form" in
    let field name type_ placeholder max autocomplete =
      let i = Dom.el "input" in
      Dom.set_prop i "name" (Jv.of_string name);
      Option.iter (fun t -> Dom.set_prop i "type" (Jv.of_string t)) type_;
      Dom.set_prop i "placeholder" (Jv.of_string placeholder);
      Dom.set_prop i "maxLength" (Jv.of_int max);
      Dom.set_prop i "autocomplete" (Jv.of_string autocomplete);
      let value = Jv.get !from name in
      Dom.set_prop i "value" (if Jv.is_none value then Jv.of_string "" else value);
      i in
    let name = field "name" None "Name" 200 "name" in
    let email = field "email" (Some "email") "E-mail" 254 "email" in
    let buttons = Dom.el "div" in
    let ok = Dom.el ~text:(v "Save") "button" in
    El.append_children buttons [ ok ];
    El.append_children f [ name; email; buttons ];
    El.append_children m [ f ];
    scroll ();
    let value i = Jstr.trim (Jv.to_jstr (Dom.get_prop i "value")) in
    Dom.on' f Dom.submit (fun e ->
        prevent e;
        let given_name = value name and given_email = value email in
        if Jstr.is_empty given_email && Jstr.is_empty given_name && not (Js.truthy (Jv.get !from "email")) then
          El.set_has_focus true email
        else begin
          Dom.set_prop ok "disabled" Jv.true';
          let given = Jv.obj [| "name", Jv.of_jstr given_name; "email", Jv.of_jstr given_email |] in
          Fut.await (post [ "name", Jv.of_jstr given_name; "email", Jv.of_jstr given_email ]) (fun reply ->
              Dom.set_prop ok "disabled" Jv.false';
              if not (Js.truthy (Jv.get reply "ok")) then begin
                Dom.set_text ok (v "Save again");
                ignore (them (let e = Jv.get reply "error" in if Jv.is_none e then v "Not saved." else str e))
              end else begin
                from := given;
                Dom.save from_key !from;
                show_from ();
                El.remove f;
                ignore (them (if not (Jstr.is_empty given_email) then Jstr.concat [ v "Got it, we will answer at "; given_email; v "." ]
                              else if not (Jstr.is_empty given_name) then Jstr.concat [ v "Thanks, "; given_name; v "!" ]
                              else v "Got it, no e-mail."));
                El.set_has_focus true input
              end)
        end) in
  show_from ();
  (* The greeting, then what this browser sent before *)
  ignore (them (v greeting));
  if crashes then begin
    let note = Dom.el ~cls:"note" ~text:(v "Crashes are reported automatically: the error, never your documents. ") "div" in
    let link = Dom.el ~text:(v "Turn off in Settings") "a" in
    Dom.set_prop link "href" (Jv.of_string "#");
    Dom.on' link Ev.click (fun e -> prevent e; Option.iter (fun f -> f ()) settings);
    El.append_children note [ link; El.txt' "." ];
    El.append_children log [ note ]
  end;
  List.iter (fun item ->
      let at = Jv.to_float (Jv.get item "at") in
      let _, meta = me (str (Jv.get item "text")) at in
      Dom.set_text meta (Jstr.append (time at) (v " ✓")))
    (Jv.to_list Fun.id (Dom.load log_key (Jv.of_list Fun.id [])));
  let fit () =
    Dom.style input "height" "auto";
    Dom.style input "height" (Dom.px (Jv.to_float (Dom.get_prop input "scrollHeight") +. 2.));
    Dom.set_prop send "disabled" (Jv.of_bool (Jstr.is_empty (Jstr.trim (Jv.to_jstr (Dom.get_prop input "value"))))) in
  Dom.on' input Ev.input (fun _ -> fit ());
  Dom.on' input Ev.keydown (fun e ->
      let k = Ev.as_type e in
      if key e = "Enter" && not (Ev.Keyboard.shift_key k) && not (Js.truthy (Jv.get (Ev.to_jv e) "isComposing")) then begin
        prevent e;
        ignore (Jv.call (Dom.jv form) "requestSubmit" [||])
      end);
  Dom.on' form Dom.submit (fun e ->
      prevent e;
      let text = Jstr.trim (Jv.to_jstr (Dom.get_prop input "value")) in
      if not (Jstr.is_empty text) then begin
        Dom.set_prop input "value" (Jv.of_string "");
        fit ();
        deliver text
      end)

type panel = {
  enable : string -> bool -> unit;
  open_ : string option -> unit;
  restore : bool -> unit;
  refresh : unit -> unit;
}

let setup_panel dialog ~closed =
  let header = Option.get (Dom.query dialog "header") in
  let nav = Option.get (Dom.query header ".tabs") in
  let panes = List.map (fun p -> Option.value (Dom.data p "tab") ~default:(v "undefined") |> Jstr.to_string, p)
      (Dom.query_all dialog ".pane") in
  (* (a Map: the first pane of a tab's name kept in its place, the last one) *)
  let panes = List.fold_left (fun acc (n, p) ->
      if List.mem_assoc n acc then List.map (fun (m, q) -> m, if m = n then p else q) acc else acc @ [ (n, p) ]) [] panes in
  let enabled = ref [] in (* in the order enabled *)
  let is_enabled n = List.mem n !enabled in
  (* (wanted: the tab chosen last, shown once enabled) *)
  let tab = ref None and wanted = ref (Option.map Jstr.to_string (Dom.get_item tab_key)) in
  let geometry = ref (Dom.load geometry_key (Jv.obj [||])) in
  let small = Jv.call Jv.global "matchMedia" [| Jv.of_string "(max-width: 600px)" |] in
  let small_matches () = Js.truthy (Jv.get small "matches") in
  let grips = List.map (fun corner ->
      let grip = Dom.el ~cls:"grip" "div" in
      Jv.set (Dom.get_prop grip "dataset") "corner" (Jv.of_string corner);
      Dom.set_prop grip "title" (Jv.of_string "Drag to resize");
      El.append_children dialog [ grip ];
      grip, corner)
      [ "top-left"; "top-right"; "bottom-left"; "bottom-right" ] in
  let pane () = Option.bind !tab (fun t -> List.assoc_opt t panes) in
  let focus_input () = Option.iter (fun p -> Option.iter (El.set_has_focus true) (Dom.query p "textarea")) (pane ()) in
  let scroll () = Option.iter (fun p -> Option.iter (fun log ->
      Dom.set_prop log "scrollTop" (Dom.get_prop log "scrollHeight")) (Dom.query p ".log")) (pane ()) in
  let refresh () =
    let field k = match pane () with Some p -> Option.value (Dom.data p k) ~default:Jstr.empty | None -> Jstr.empty in
    Option.iter (fun s -> Dom.set_text s (field "title")) (Dom.query header "strong");
    Option.iter (fun s -> Dom.set_text s (field "subtitle")) (Dom.query header "small") in
  let clamp x lo hi = Float.max lo (Float.min x hi) in
  let opened () = Js.truthy (Dom.get_prop dialog "open") in
  (* Its place and size, as kept, within the window *)
  let place () =
    List.iter (fun p -> Dom.style dialog p "") [ "left"; "right"; "top"; "bottom"; "width"; "height" ];
    let corner = Jv.get !geometry "corner" in
    if not (small_matches ()) then begin
      let sizes = Jv.get !geometry "sizes" in
      let size = if Jv.is_none sizes then Jv.undefined
        else Jv.get sizes (match !tab with Some t -> t | None -> "null") in
      if Js.truthy size then begin
        Dom.style dialog "width" (Dom.px (clamp (Jv.to_float (Jv.get size "w")) min_width (Dom.inner_width () -. 2. *. margin)));
        Dom.style dialog "height" (Dom.px (clamp (Jv.to_float (Jv.get size "h")) min_height (Dom.inner_height () -. 2. *. margin)))
      end;
      if Js.truthy corner && opened () then begin
        let r = Dom.rect dialog in
        List.iter (fun p -> Dom.style dialog p "auto") [ "left"; "right"; "top"; "bottom" ];
        Dom.style dialog (Jv.to_string (Jv.get corner "x"))
          (Dom.px (clamp (Jv.to_float (Jv.get corner "dx")) margin (Dom.inner_width () -. r.width -. margin)));
        Dom.style dialog (Jv.to_string (Jv.get corner "y"))
          (Dom.px (clamp (Jv.to_float (Jv.get corner "dy")) margin (Dom.inner_height () -. r.height -. margin)))
      end
    end in
  let select ?(chosen = false) name =
    if chosen && (match name with Some n -> is_enabled n | None -> false) then begin
      wanted := name;
      Option.iter (fun n -> Dom.set_item tab_key (v n)) name
    end;
    let name = match name with
      | Some n when is_enabled n -> Some n
      | _ -> List.find_map (fun (n, _) -> if is_enabled n then Some n else None) panes in
    tab := name;
    List.iter (fun (n, p) -> Dom.set_prop p "hidden" (Jv.of_bool (Some n <> name))) panes;
    (* (String(b.dataset.tab === name)) *)
    List.iter (fun b ->
        let selected = match name, Dom.data b "tab" with Some n, Some t -> Jstr.equal t (v n) | _ -> false in
        El.set_at (v "aria-selected") (Some (v (string_of_bool selected))) b)
      (Dom.query_all nav "[data-tab]");
    Jv.set (Dom.get_prop dialog "dataset") "tab" (Jv.of_string (Option.value name ~default:""));
    refresh ();
    place () in
  ignore (Ev.listen Ev.resize (fun _ -> place ()) (Window.as_target G.window));
  ignore (Jv.call small "addEventListener" [| Jv.of_string "change"; Jv.callback ~arity:1 (fun _ -> place (); Jv.undefined) |]);
  let keep () = Dom.save geometry_key !geometry in
  (* Where it was left: kept to the nearest corner *)
  let keep_place () =
    let r = Dom.rect dialog in
    let x = if r.left +. r.width /. 2. < Dom.inner_width () /. 2. then "left" else "right" in
    let y = if r.top +. r.height /. 2. < Dom.inner_height () /. 2. then "top" else "bottom" in
    Jv.set !geometry "corner" (Jv.obj [| "x", Jv.of_string x; "y", Jv.of_string y;
                                         "dx", Jv.of_float (if x = "left" then r.left else Dom.inner_width () -. r.right);
                                         "dy", Jv.of_float (if y = "top" then r.top else Dom.inner_height () -. r.bottom) |]);
    keep ();
    place () in
  let pointer e = Ev.Pointer.as_mouse (Ev.as_type e) in
  let client e = Ev.Mouse.client_x (pointer e), Ev.Mouse.client_y (pointer e) in
  let pointer_id e = Jv.get (Ev.to_jv e) "pointerId" in
  let on_button e sel = match Dom.target e with Some t -> Dom.closest t sel <> None | None -> false in
  (* Dragged by the header: a click without moving still folds it *)
  let dragged = ref false in
  Dom.on' header Ev.pointerdown (fun e ->
      if Ev.Mouse.button (pointer e) <> 0 || small_matches () || on_button e "button" then ()
      else begin
        let sx, sy = client e and r = Dom.rect dialog in
        let moved = ref false in
        ignore (Jv.call (Dom.jv header) "setPointerCapture" [| pointer_id e |]);
        let keys = ref [] in
        let move e =
          let x, y = client e in
          let dx = x -. sx and dy = y -. sy in
          if !moved || Float.hypot dx dy >= drag_start then begin
            moved := true;
            El.set_class (v "moving") true dialog;
            Dom.style dialog "right" "auto"; Dom.style dialog "bottom" "auto";
            Dom.style dialog "left" (Dom.px (clamp (r.left +. dx) margin (Dom.inner_width () -. r.width -. margin)));
            Dom.style dialog "top" (Dom.px (clamp (r.top +. dy) margin (Dom.inner_height () -. r.height -. margin)))
          end in
        let up _ =
          List.iter Ev.unlisten !keys;
          El.set_class (v "moving") false dialog;
          if !moved then begin
            dragged := true;
            keep_place ()
          end in
        keys := [ Dom.on header Ev.pointermove move; Dom.on header Ev.pointerup up; Dom.on header Ev.pointercancel up ]
      end);
  Dom.on' header Ev.dblclick (fun e ->
      if not (on_button e "button") then begin
        geometry := Jv.obj [||];
        keep ();
        place ()
      end);
  (* Resized by a grip, the opposite corner staying in place *)
  List.iter (fun (grip, corner) ->
      Dom.on' grip Ev.pointerdown (fun e ->
          if Ev.Mouse.button (pointer e) = 0 then begin
            Ev.prevent_default e;
            Ev.stop_propagation e;
            let sx, sy = client e and r = Dom.rect dialog in
            let y, x = match String.split_on_char '-' corner with [ a; b ] -> a, b | _ -> "", "" in
            ignore (Jv.call (Dom.jv grip) "setPointerCapture" [| pointer_id e |]);
            El.set_class (v "moving") true dialog;
            let keys = ref [] in
            let move e =
              let cx, cy = client e in
              let dx = cx -. sx and dy = cy -. sy in
              let left = ref r.left and top = ref r.top and right = ref r.right and bottom = ref r.bottom in
              if x = "left" then left := clamp (!left +. dx) margin (!right -. min_width)
              else right := clamp (!right +. dx) (!left +. min_width) (Dom.inner_width () -. margin);
              if y = "top" then top := clamp (!top +. dy) margin (!bottom -. min_height)
              else bottom := clamp (!bottom +. dy) (!top +. min_height) (Dom.inner_height () -. margin);
              Dom.style dialog "right" "auto"; Dom.style dialog "bottom" "auto";
              Dom.style dialog "left" (Dom.px !left);
              Dom.style dialog "top" (Dom.px !top);
              Dom.style dialog "width" (Dom.px (!right -. !left));
              Dom.style dialog "height" (Dom.px (!bottom -. !top)) in
            let up _ =
              List.iter Ev.unlisten !keys;
              El.set_class (v "moving") false dialog;
              let r = Dom.rect dialog in
              (* (sizes = { ...sizes, [tab]: { w, h } }) *)
              let sizes = Jv.call (Jv.get Jv.global "Object") "assign" [| Jv.obj [||];
                                                                       (let s = Jv.get !geometry "sizes" in if Jv.is_none s then Jv.obj [||] else s) |] in
              Jv.set sizes (match !tab with Some t -> t | None -> "null")
                (Jv.obj [| "w", Jv.of_float (Js.round r.width); "h", Jv.of_float (Js.round r.height) |]);
              Jv.set !geometry "sizes" sizes;
              keep_place () in
            keys := [ Dom.on grip Ev.pointermove move; Dom.on grip Ev.pointerup up; Dom.on grip Ev.pointercancel up ]
          end))
    grips;
  let enable name on =
    if on then (if not (is_enabled name) then enabled := !enabled @ [ name ])
    else enabled := List.filter (( <> ) name) !enabled;
    List.iter (fun b -> Dom.set_prop b "hidden" (Jv.of_bool (match Dom.data b "tab" with
        | Some t -> not (is_enabled (Jstr.to_string t)) | None -> true))) (Dom.query_all nav "[data-tab]");
    Dom.set_prop nav "hidden" (Jv.of_bool (List.length !enabled < 2));
    select (match !wanted, !tab with
        | Some w, _ when is_enabled w -> Some w
        | _, Some t when is_enabled t -> Some t
        | _ -> Some name);
    if !enabled = [] && opened () then ignore (Jv.call (Dom.jv dialog) "close" [||]) in
  (* A panel, not a modal dialog: Esc and × close it, the header collapses
     and expands it; kept for the next visits *)
  let remember state = Dom.set_item panel_key (v state) in
  let close () =
    ignore (Jv.call (Dom.jv dialog) "close" [||]);
    remember "closed";
    Option.iter (fun f -> f ()) closed in
  let open_ name =
    select ~chosen:true (match name with Some n -> Some n | None -> !tab);
    if !tab <> None then begin
      El.set_class (v "collapsed") false dialog;
      remember "open";
      if not (opened ()) then ignore (Jv.call (Dom.jv dialog) "show" [||]);
      place ();
      scroll ();
      focus_input ()
    end in
  List.iter (fun b ->
      Dom.on' b Ev.click (fun e ->
          Ev.stop_propagation e;
          open_ (Option.map Jstr.to_string (Dom.data b "tab"))))
    (Dom.query_all nav "[data-tab]");
  Option.iter (fun c -> Dom.on' c Ev.click (fun e -> Ev.stop_propagation e; close ())) (Dom.query header ".close");
  Dom.on' header Ev.click (fun _ ->
      if !dragged then dragged := false
      else begin
        let collapsed = not (El.class' (v "collapsed") dialog) in
        El.set_class (v "collapsed") collapsed dialog;
        remember (if collapsed then "collapsed" else "open");
        if not collapsed then (scroll (); focus_input ())
      end);
  Dom.on' dialog Ev.keydown (fun e -> if key e = "Escape" then (Ev.prevent_default e; close ()));
  (* At start, without taking the focus from the editor *)
  let restore open_ =
    let state = Option.map Jstr.to_string (Dom.get_item panel_key) in
    if !tab = None || state = Some "closed" || (state = None && not open_) then ()
    else begin
      El.set_class (v "collapsed") (state = Some "collapsed") dialog;
      let focused = Document.active_el G.document in
      ignore (Jv.call (Dom.jv dialog) "show" [||]);
      place ();
      scroll ();
      Option.iter (fun f -> if not (Jv.is_none (Jv.get (El.to_jv f) "focus")) then El.set_has_focus true f) focused
    end in
  { enable; open_; restore; refresh }

(* The functions of feedback.js *)
let exports =
  let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k in
  Jv.obj [|
    "browserUid", Jv.callback ~arity:1 (fun _ -> Jv.of_jstr (browser_uid ()));
    "setupFeedback", Jv.callback ~arity:2 (fun pane o ->
        let settings = let s = opt o "settings" in if Js.truthy s then Some (fun () -> ignore (Jv.apply s [||])) else None in
        setup_feedback (El.of_jv pane) ~url:(Jv.to_string (opt o "url")) ~version:(Jv.to_string (Jv.call Jv.global "String" [| opt o "version" |]))
          ~bundle:(fun () -> str (Jv.apply (opt o "bundle") [||])) ~crashes:(Js.truthy (opt o "crashes")) ~settings;
        Jv.undefined);
    "setupPanel", Jv.callback ~arity:2 (fun dialog o ->
        let closed = let c = opt o "closed" in if Js.truthy c then Some (fun () -> ignore (Jv.apply c [||])) else None in
        let p = setup_panel (El.of_jv dialog) ~closed in
        Jv.obj [|
          "enable", Jv.callback ~arity:2 (fun t on -> p.enable (Jv.to_string t) (Js.truthy on); Jv.undefined);
          "open", Jv.callback ~arity:1 (fun t -> p.open_ (if Jv.is_undefined t then None else Some (Jv.to_string t)); Jv.undefined);
          "restore", Jv.callback ~arity:1 (fun o -> let x = opt o "open" in p.restore (Jv.is_undefined x || Js.truthy x); Jv.undefined);
          "refresh", Jv.callback ~arity:1 (fun _ -> p.refresh (); Jv.undefined);
        |]);
  |]
