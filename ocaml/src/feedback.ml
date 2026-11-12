(* What is kept in the browser (the contact, the messages sent, the place of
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
let browser_uid () = Feedback_data.browser_uid uid_key

let time = Js_date.time
let day = Js_date.day
let now = Js_date.now

let prop_bool name = El.Prop.bool (v name)
let set_hidden e b = El.set_prop El.Prop.hidden b e
let set_disabled e b = El.set_prop (prop_bool "disabled") b e
let value e = El.prop El.Prop.value e
let scroll_to_end log = El.set_prop (El.Prop.float (v "scrollTop")) (El.scroll_h log) log

let prevent e = Ev.prevent_default e
let key e = Jstr.to_string (Ev.Keyboard.key (Ev.as_type e))

let setup_feedback pane ~url ~version ~bundle ~crashes ~settings =
  let q sel = Option.get (Dom.query pane sel) in
  let log = q ".log" and form = q ".compose" in
  let input = Option.get (Dom.query form "[name=\"message\"]") in
  let website = Dom.query form "[name=\"website\"]" in
  let send = Option.get (Dom.query form ".send") in
  let from = ref (Feedback_data.load_contact from_key) in
  let has_email () = match !from.email with Some e -> not (Jstr.is_empty e) | None -> false in
  let asked = ref false in (* the contact question, once per page *)
  let last_day = ref None in
  let scroll () = scroll_to_end log in
  (* Below the messages: what is sent, and where answers go (kept in this
     browser, sent with each message: typed once) *)
  let foot = q ".foot" in
  let rec show_from () =
    Dom.set_text foot (v (Printf.sprintf "Sent with the app’s version (%s) and this project’s TeX Live, never your documents." version));
    match !from.email with
    | Some email when not (Jstr.is_empty email) ->
      let change = Dom.el ~text:(v "change") "a" in
      El.set_at At.Name.href (Some (v "#")) change;
      Dom.on' change Ev.click (fun e -> prevent e; ask_contact ~changing:true ());
      El.append_children foot [ El.br (); El.txt (Jstr.concat [ v "We answer at "; email; v " · " ]); change ]
    | _ -> ()

  and post ?(message = Jstr.empty) contact : Feedback_data.reply Fut.t =
    Feedback_data.post ~url
      { message; contact; uid = browser_uid (); version; bundle = bundle ();
        website = (match website with Some w -> value w | None -> Jstr.empty) }

  and day_mark at =
    let d = day at in
    if not (Option.equal Js.Str.equal (Some d) !last_day) then
      El.append_children log [ Dom.el ~cls:"day" ~text:(if Js.Str.equal d (day (now ())) then v "Today" else d) "div" ];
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
    Fut.await (post ~message:text !from) (fun reply ->
        if not reply.ok then begin
          El.set_class (v "failed") true m;
          Dom.set_text meta (Option.value reply.error ~default:(v "Not sent."));
          let retry = Dom.el ~text:(v "Retry") "button" in
          El.set_at At.Name.type' (Some (v "button")) retry;
          Dom.on' retry Ev.click (fun _ -> deliver ~bubble:(m, meta) text);
          El.append_children meta [ retry ]
        end else begin
          Dom.set_text meta (Jstr.append (time at) (v " ✓"));
          let sent = Feedback_data.load_log log_key @ [ text, at ] in
          let extra = List.length sent - log_max in
          Feedback_data.save_log log_key (List.filteri (fun i _ -> i >= extra) sent);
          if not (has_email ()) && not !asked then begin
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
      El.set_at At.Name.name (Some (v name)) i;
      Option.iter (fun t -> El.set_at At.Name.type' (Some (v t)) i) type_;
      El.set_at At.Name.placeholder (Some (v placeholder)) i;
      El.set_at (v "maxlength") (Some (v (string_of_int max))) i;
      El.set_at (v "autocomplete") (Some (v autocomplete)) i;
      let value = if String.equal name "name" then !from.name else !from.email in
      El.set_prop El.Prop.value (Option.value value ~default:Jstr.empty) i;
      i in
    let name = field "name" None "Name" 200 "name" in
    let email = field "email" (Some "email") "E-mail" 254 "email" in
    let buttons = Dom.el "div" in
    let ok = Dom.el ~text:(v "Save") "button" in
    El.append_children buttons [ ok ];
    El.append_children f [ name; email; buttons ];
    El.append_children m [ f ];
    scroll ();
    let value i = Jstr.trim (value i) in
    Dom.on' f Dom.submit (fun e ->
        prevent e;
        let given_name = value name and given_email = value email in
        if Jstr.is_empty given_email && Jstr.is_empty given_name && not (has_email ()) then
          El.set_has_focus true email
        else begin
          set_disabled ok true;
          let given = { Feedback_data.name = Some given_name; email = Some given_email } in
          Fut.await (post given) (fun reply ->
              set_disabled ok false;
              if not reply.ok then begin
                Dom.set_text ok (v "Save again");
                ignore (them (Option.value reply.error ~default:(v "Not saved.")))
              end else begin
                from := given;
                Feedback_data.save_contact from_key !from;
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
    El.set_at At.Name.href (Some (v "#")) link;
    Dom.on' link Ev.click (fun e -> prevent e; Option.iter (fun f -> f ()) settings);
    El.append_children note [ link; El.txt' "." ];
    El.append_children log [ note ]
  end;
  List.iter (fun (text, at) ->
      let _, meta = me text at in
      Dom.set_text meta (Jstr.append (time at) (v " ✓")))
    (Feedback_data.load_log log_key);
  let fit () =
    Dom.style input "height" "auto";
    Dom.style input "height" (Dom.px (El.scroll_h input +. 2.));
    set_disabled send (Jstr.is_empty (Jstr.trim (value input))) in
  Dom.on' input Ev.input (fun _ -> fit ());
  Dom.on' input Ev.keydown (fun e ->
      let k = Ev.as_type e in
      if key e = "Enter" && not (Ev.Keyboard.shift_key k) && not (Ev.Keyboard.is_composing k) then begin
        prevent e;
        Brr_io.Form.request_submit (Brr_io.Form.of_el form) None
      end);
  Dom.on' form Dom.submit (fun e ->
      prevent e;
      let text = Jstr.trim (value input) in
      if not (Jstr.is_empty text) then begin
        El.set_prop El.Prop.value Jstr.empty input;
        fit ();
        deliver text
      end)

type panel = {
  enable : string -> bool -> unit;
  open_ : string option -> unit;
  restore : bool -> unit;
  refresh : unit -> unit;
  tabs : unit -> string list;
}

let setup_panel dialog ~closed =
  let header = Option.get (Dom.query dialog "header") in
  let nav = Option.get (Dom.query header ".tabs") in
  let panes = List.map (fun p -> Option.value (Dom.data p "tab") ~default:(v "undefined") |> Jstr.to_string, p)
      (Dom.query_all dialog ".pane") in
  (* (a Map: the first pane of a tab's name kept in its place, the last one) *)
  let panes = List.fold_left (fun acc (n, p) ->
      if List.exists (fun (m, _) -> String.equal m n) acc then List.map (fun (m, q) -> m, if m = n then p else q) acc else acc @ [ (n, p) ]) [] panes in
  let enabled = ref [] in (* in the order enabled *)
  let is_enabled n = List.exists (String.equal n) !enabled in
  (* (wanted: the tab chosen last, shown once enabled) *)
  let tab = ref None and wanted = ref (Option.map Jstr.to_string (Local_storage.get_item tab_key)) in
  let geometry = ref (Feedback_data.load_geometry geometry_key) in
  let small = Dom_more.Media_query.v "(max-width: 600px)" in
  let small_matches () = Dom_more.Media_query.matches small in
  let current_tab () = match !tab with Some t -> t | None -> "null" in
  let grips = List.map (fun corner ->
      let grip = Dom.el ~cls:"grip" "div" in
      El.set_at (v "data-corner") (Some (v corner)) grip;
      El.set_prop El.Prop.title (v "Drag to resize") grip;
      El.append_children dialog [ grip ];
      grip, corner)
      [ "top-left"; "top-right"; "bottom-left"; "bottom-right" ] in
  let pane () = Option.bind !tab (fun t -> List.find_map (fun (n, p) -> if String.equal n t then Some p else None) panes) in
  let focus_input () = Option.iter (fun p -> Option.iter (El.set_has_focus true) (Dom.query p "textarea")) (pane ()) in
  let scroll () = Option.iter (fun p -> Option.iter scroll_to_end (Dom.query p ".log")) (pane ()) in
  let refresh () =
    let field k = match pane () with Some p -> Option.value (Dom.data p k) ~default:Jstr.empty | None -> Jstr.empty in
    Option.iter (fun s -> Dom.set_text s (field "title")) (Dom.query header "strong");
    Option.iter (fun s -> Dom.set_text s (field "subtitle")) (Dom.query header "small") in
  let clamp x lo hi = Float.max lo (Float.min x hi) in
  let opened () = Dom_more.is_open dialog in
  (* Its place and size, as kept, within the window *)
  let place () =
    List.iter (fun p -> Dom.style dialog p "") [ "left"; "right"; "top"; "bottom"; "width"; "height" ];
    let corner = !geometry.corner in
    if not (small_matches ()) then begin
      let tab = current_tab () in
      (match List.find_map (fun (k, s) -> if String.equal k tab then Some s else None) !geometry.sizes with
       | Some (size : Feedback_data.size) ->
         Dom.style dialog "width" (Dom.px (clamp size.w min_width (Dom.inner_width () -. 2. *. margin)));
         Dom.style dialog "height" (Dom.px (clamp size.h min_height (Dom.inner_height () -. 2. *. margin)))
       | None -> ());
      match corner with
      | Some corner when opened () ->
        let r = Dom.rect dialog in
        List.iter (fun p -> Dom.style dialog p "auto") [ "left"; "right"; "top"; "bottom" ];
        Dom.style dialog corner.x (Dom.px (clamp corner.dx margin (Dom.inner_width () -. r.width -. margin)));
        Dom.style dialog corner.y (Dom.px (clamp corner.dy margin (Dom.inner_height () -. r.height -. margin)))
      | _ -> ()
    end in
  let select ?(chosen = false) name =
    if chosen && (match name with Some n -> is_enabled n | None -> false) then begin
      wanted := name;
      Option.iter (fun n -> Local_storage.set_item tab_key (v n)) name
    end;
    let name = match name with
      | Some n when is_enabled n -> Some n
      | _ -> List.find_map (fun (n, _) -> if is_enabled n then Some n else None) panes in
    tab := name;
    List.iter (fun (n, p) -> set_hidden p (not (Option.equal String.equal (Some n) name))) panes;
    (* (String(b.dataset.tab === name)) *)
    List.iter (fun b ->
        let selected = match name, Dom.data b "tab" with Some n, Some t -> Js.Str.equal t (v n) | _ -> false in
        El.set_at (v "aria-selected") (Some (v (string_of_bool selected))) b)
      (Dom.query_all nav "[data-tab]");
    El.set_at (v "data-tab") (Some (v (Option.value name ~default:""))) dialog;
    refresh ();
    place () in
  ignore (Ev.listen Ev.resize (fun _ -> place ()) (Window.as_target G.window));
  Dom_more.Media_query.on_change small place;
  let keep () = Feedback_data.save_geometry geometry_key !geometry in
  (* Where it was left: kept to the nearest corner *)
  let keep_place () =
    let r = Dom.rect dialog in
    let x = if r.left +. r.width /. 2. < Dom.inner_width () /. 2. then "left" else "right" in
    let y = if r.top +. r.height /. 2. < Dom.inner_height () /. 2. then "top" else "bottom" in
    geometry := { !geometry with corner = Some {
        x; y; dx = (if x = "left" then r.left else Dom.inner_width () -. r.right);
        dy = (if y = "top" then r.top else Dom.inner_height () -. r.bottom) } };
    keep ();
    place () in
  let pointer e = Ev.Pointer.as_mouse (Ev.as_type e) in
  let client e = Ev.Mouse.client_x (pointer e), Ev.Mouse.client_y (pointer e) in
  let pointer_id e = Ev.Pointer.id (Ev.as_type e) in
  let on_button e sel = match Dom.target e with Some t -> Option.is_some (Dom.closest t sel) | None -> false in
  (* Dragged by the header: a click without moving still folds it *)
  let dragged = ref false in
  Dom.on' header Ev.pointerdown (fun e ->
      if Ev.Mouse.button (pointer e) <> 0 || small_matches () || on_button e "button" then ()
      else begin
        let sx, sy = client e and r = Dom.rect dialog in
        let moved = ref false in
        Dom_more.set_pointer_capture header (pointer_id e);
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
        geometry := { corner = None; sizes = [] };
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
            Dom_more.set_pointer_capture grip (pointer_id e);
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
              let tab = current_tab () and size = { Feedback_data.w = Js.round r.width; h = Js.round r.height } in
              let sizes = !geometry.sizes in
              let sizes = if List.exists (fun (k, _) -> String.equal k tab) sizes
                then List.map (fun (k, s) -> k, if String.equal k tab then size else s) sizes
                else sizes @ [ tab, size ] in
              geometry := { !geometry with sizes };
              keep_place () in
            keys := [ Dom.on grip Ev.pointermove move; Dom.on grip Ev.pointerup up; Dom.on grip Ev.pointercancel up ]
          end))
    grips;
  let enable name on =
    if on then (if not (is_enabled name) then enabled := !enabled @ [ name ])
    else enabled := List.filter (( <> ) name) !enabled;
    List.iter (fun b -> set_hidden b (match Dom.data b "tab" with
        | Some t -> not (is_enabled (Jstr.to_string t)) | None -> true)) (Dom.query_all nav "[data-tab]");
    set_hidden nav (List.length !enabled < 2);
    select (match !wanted, !tab with
        | Some w, _ when is_enabled w -> Some w
        | _, Some t when is_enabled t -> Some t
        | _ -> Some name);
    if List.is_empty !enabled && opened () then Dom_more.close dialog in
  (* A panel, not a modal dialog: Esc and × close it, the header collapses
     and expands it; kept for the next visits *)
  let remember state = Local_storage.set_item panel_key (v state) in
  let close () =
    Dom_more.close dialog;
    remember "closed";
    Option.iter (fun f -> f ()) closed in
  let open_ name =
    select ~chosen:true (match name with Some n -> Some n | None -> !tab);
    if Option.is_some !tab then begin
      El.set_class (v "collapsed") false dialog;
      remember "open";
      if not (opened ()) then Dom_more.show dialog;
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
    let state = Option.map Jstr.to_string (Local_storage.get_item panel_key) in
    if Option.is_none !tab || (match state with Some "closed" -> true | None -> not open_ | Some _ -> false) then ()
    else begin
      El.set_class (v "collapsed") (match state with Some "collapsed" -> true | _ -> false) dialog;
      let focused = Document.active_el G.document in
      Dom_more.show dialog;
      place ();
      scroll ();
      Option.iter (fun f -> if Dom_more.focusable f then El.set_has_focus true f) focused
    end in
  { enable; open_; restore; refresh; tabs = (fun () -> List.filter is_enabled (List.map fst panes)) }
