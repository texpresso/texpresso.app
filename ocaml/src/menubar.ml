(* (A port of ui/menubar.js.) *)

open Brr

type item =
  | Separator
  | Heading of Jstr.t
  | Item of {
      label : Jstr.t;
      action : (unit -> unit) option;
      shortcut : Jstr.t option;
      checked : bool option; (* None: not checkable *)
      radio : bool; (* one of a group of choices *)
      disabled : bool;
      hidden : bool;
      submenu : item list option;
    }

type menu = { label : Jstr.t; title : Jstr.t option; items : unit -> item list }

type opened = {
  index : int;
  panel : El.t;
  trigger : El.t;
  mutable sub : (El.t * El.t) option; (* the submenu open, its button *)
}

type t = {
  nav : El.t;
  mutable menus : menu list;
  compact : unit -> bool;
  mutable opened : opened option;
  mutable triggers : El.t array;
  mutable layer : El.t; (* where the panels go: the body, or the modal dialog of the trigger (the rest is inert) *)
}

let set_attr name value el = El.set_at (Jstr.v name) (Some (Jstr.v value)) el
let tag_name el = Jstr.to_string (El.tag_name el)
let focus el = El.set_has_focus true el
(* querySelectorAll, in the order of the document *)
let select ~root sel = List.rev (El.fold_find_by_selector ~root List.cons (Jstr.v sel) [])
let first_item root = El.find_first_by_selector ~root (Jstr.v "[role^=menuitem]:not(:disabled)")
let inner_width = Dom.inner_width
let inner_height = Dom.inner_height
let disabled = El.Prop.bool (Jstr.v "disabled")
let tab_index = El.Prop.int (Jstr.v "tabIndex")
let aria_label = El.Prop.jstr (Jstr.v "ariaLabel")
let px x = Jstr.v (Js.num_str x ^ "px")
let listen ev f el = ignore (Ev.listen ev f (El.as_target el))

(* The menus shown: all of them, or one ☰ with them all (compact) *)
let shown t =
  if t.compact () then
    [ { label = Jstr.v "☰"; title = Some (Jstr.v "Menu");
        items = (fun () -> List.concat (List.mapi (fun i (m : menu) ->
            (if i > 0 then [ Separator ] else []) @ [ Heading m.label ] @ m.items ()) t.menus)) } ]
  else t.menus

(* A panel at (x, y), kept in the window (or left of alt when it would go
   out on the right) *)
let place panel x y alt =
  El.set_inline_style El.Style.left (Jstr.v "0px") panel;
  El.set_inline_style El.Style.top (Jstr.v "0px") panel;
  let w, h = Page_dom.size panel in
  let x = if x +. w > inner_width () -. 4. then (match alt with Some a -> a -. w | None -> inner_width () -. 4. -. w) else x in
  El.set_inline_style El.Style.left (px (Float.max 4. x)) panel;
  El.set_inline_style El.Style.top (px (Float.max 4. (Float.min y (inner_height () -. h -. 4.)))) panel

let close_sub ?(refocus = false) t =
  match t.opened with
  | Some ({ sub = Some (sub, owner); _ } as o) ->
    El.remove sub;
    set_attr "aria-expanded" "false" owner;
    El.set_class (Jstr.v "open") false owner;
    if refocus then focus owner;
    o.sub <- None
  | _ -> ()

let close ?(refocus = false) t =
  match t.opened with
  | None -> ()
  | Some o ->
    Option.iter (fun (sub, _) -> El.remove sub) o.sub;
    El.remove o.panel;
    set_attr "aria-expanded" "false" o.trigger;
    El.set_class (Jstr.v "open") false o.trigger;
    t.opened <- None;
    if refocus then focus o.trigger

(* A panel of items; level 1: a submenu *)
let rec panel t items level =
  let panel = El.div [] in
  El.set_class (Jstr.v "menu-panel") true panel;
  set_attr "role" "menu" panel;
  let last_is_hr () = match El.children panel with [] -> false | l -> String.equal (tag_name (List.nth l (List.length l - 1))) "hr" in
  List.iter (function
      | Separator -> if not (List.is_empty (El.children panel)) && not (last_is_hr ()) then El.append_children panel [ El.hr () ]
      | Heading h ->
        let d = El.div [ El.txt h ] in
        El.set_class (Jstr.v "menu-heading") true d;
        El.append_children panel [ d ]
      | Item { hidden = true; _ } -> ()
      | Item item ->
        let b = El.button [] in
        set_attr "type" "button" b;
        set_attr "role" (match item.checked with
            | Some _ -> if item.radio then "menuitemradio" else "menuitemcheckbox" | None -> "menuitem") b;
        Option.iter (fun c -> set_attr "aria-checked" (string_of_bool c) b) item.checked;
        El.set_prop disabled item.disabled b;
        let span cls text = let s = El.span [ El.txt text ] in El.set_class (Jstr.v cls) true s; s in
        let mark = span "menu-check" (Jstr.v (if not (Option.value item.checked ~default:false) then ""
                                              else if item.radio then "●" else "✓")) in
        let label = span "menu-label" item.label in
        let right = El.kbd [ El.txt (match item.submenu with
            | Some _ -> Jstr.v "▸" | None -> Option.value item.shortcut ~default:Jstr.empty) ] in
        El.append_children b [ mark; label; right ];
        (match item.submenu with
         | Some sub ->
           set_attr "aria-haspopup" "menu" b;
           let open_ ?(focus = false) () = show_sub t b sub level focus in
           listen Ev.click (fun _ -> open_ ~focus:true ()) b;
           listen Ev.pointerenter (fun _ -> open_ ()) b;
           listen Ev.keydown (fun e ->
               if Js.Str.equal (Ev.Keyboard.key (Ev.as_type e)) (Jstr.v "ArrowRight") then begin
                 Ev.prevent_default e; Ev.stop_propagation e; open_ ~focus:true ()
               end) b
         | None ->
           listen Ev.pointerenter (fun _ -> if level = 0 then close_sub t) b;
           listen Ev.click (fun _ -> close t; Option.iter (fun f -> f ()) item.action) b);
        El.append_children panel [ b ])
    items;
  (match List.rev (El.children panel) with last :: _ when String.equal (tag_name last) "hr" -> El.remove last | _ -> ());
  listen Ev.keydown (fun e -> panel_key t e panel level) panel;
  El.append_children t.layer [ panel ];
  panel

and show_sub t button items level focus_ =
  match t.opened with
  | Some o when level = 0 ->
    if (match o.sub with Some (_, owner) -> owner != button | None -> true) then begin
      close_sub t;
      let sub = panel t items 1 in
      let rect = Dom.rect button in
      place sub (rect.right -. 2.) (rect.top -. 4.) (Some (rect.left +. 2.));
      o.sub <- Some (sub, button);
      List.iter (fun b -> El.set_class (Jstr.v "open") (b == button) b)
        (select ~root:o.panel "button");
      set_attr "aria-expanded" "true" button
    end;
    if focus_ then Option.iter (fun (sub, _) -> Option.iter focus (first_item sub)) o.sub
  | _ -> ()

(* Open menu i, below its trigger (focus: its first item) *)
and show ?(focus = false) t i =
  close t;
  let trigger = t.triggers.(i) in
  t.layer <- Option.value (Dom.closest trigger "dialog[open]") ~default:(Document.body G.document);
  let p = panel t ((List.nth (shown t) i).items ()) 0 in
  set_attr "aria-expanded" "true" trigger;
  El.set_class (Jstr.v "open") true trigger;
  let rect = Dom.rect trigger in
  (* (below it, scrolling when the window is too short) *)
  El.set_inline_style (Jstr.v "max-height") (px (inner_height () -. rect.bottom -. 4.)) p;
  place p rect.left rect.bottom None;
  t.opened <- Some { index = i; panel = p; trigger; sub = None };
  if focus then Option.iter (fun el -> El.set_has_focus true el) (first_item p)

and panel_key t e panel level =
  let items = select ~root:panel "[role^=menuitem]:not(:disabled)" in
  let active = Document.active_el G.document in
  let i = let rec go k = function [] -> -1 | x :: rest -> if (match active with Some a -> x == a | None -> false) then k else go (k + 1) rest in go 0 items in
  let n = List.length items in
  let key = Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) in
  let handled = match key with
    | "ArrowDown" | "ArrowUp" ->
      let d = if key = "ArrowDown" then 1 else -1 in
      let j = if i < 0 then (if d > 0 then 0 else n - 1) else (i + d + n) mod n in
      if j >= 0 && j < n then focus (List.nth items j);
      true
    | "Escape" -> if level > 0 then close_sub ~refocus:true t else close ~refocus:true t; true
    | "ArrowLeft" -> if level > 0 then close_sub ~refocus:true t else move t (-1); true
    | "ArrowRight" -> move t 1; true
    | "Enter" | " " -> Option.iter El.click active; true
    | "Tab" -> close ~refocus:true t; false
    | _ -> false in
  if handled then Ev.prevent_default e

(* The menu before or after the one open *)
and move t d =
  match t.opened with
  | None -> ()
  | Some o ->
    let n = Array.length t.triggers in
    let j = (o.index + d + n) mod n in
    show ~focus:true t j;
    El.set_prop tab_index 0 t.triggers.(j)

let trigger_key t e i =
  let n = Array.length t.triggers in
  let go j = focus t.triggers.((j + n) mod n); if Option.is_some t.opened then show t ((j + n) mod n) in
  let handled = match Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) with
    | "ArrowRight" -> go (i + 1); true
    | "ArrowLeft" -> go (i - 1); true
    | "ArrowDown" | "Enter" | " " -> show ~focus:true t i; true
    (* (only its own menu: Escape for another one open, or for the dialog, goes on) *)
    | "Escape" -> Option.is_some t.opened && (close t; true)
    | _ -> false in
  if handled then Ev.prevent_default e

let render t =
  close t;
  t.triggers <- Array.of_list (List.mapi (fun i (m : menu) ->
      let b = El.button [ El.txt m.label ] in
      set_attr "type" "button" b;
      El.set_class (Jstr.v "menu-trigger") true b;
      (* (b.title = b.ariaLabel = title: aria-label first) *)
      Option.iter (fun title ->
          El.set_prop aria_label title b;
          El.set_at At.Name.title (Some title) b) m.title;
      set_attr "role" "menuitem" b;
      set_attr "aria-haspopup" "menu" b;
      set_attr "aria-expanded" "false" b;
      El.set_prop tab_index (if i > 0 then -1 else 0) b;
      listen Ev.click (fun _ -> if (match t.opened with Some o -> o.index = i | None -> false) then close t else show t i) b;
      listen Ev.pointerenter (fun _ -> match t.opened with Some o when o.index <> i -> show t i | _ -> ()) b;
      listen Ev.keydown (fun e -> trigger_key t e i) b;
      b)
      (shown t));
  El.set_children t.nav (Array.to_list t.triggers)

let create ?(compact = fun () -> false) ?(f10 = true) nav menus =
  let t = { nav; menus; compact; opened = None; triggers = [||]; layer = Document.body G.document } in
  set_attr "role" "menubar" nav;
  let doc = Document.as_target G.document in
  ignore (Ev.listen ~opts:(Ev.listen_opts ~capture:true ()) Ev.pointerdown (fun e ->
      let target = Dom.target e in
      let rec inside el = el == t.nav || Array.exists (( == ) el) t.triggers || match El.parent el with Some p -> inside p | None -> false in
      if Option.is_some t.opened
      && not (match target with Some el -> inside el | None -> false)
      && not (match target with Some el -> Option.is_some (Dom.closest el ".menu-panel") | None -> false)
      then close t) doc);
  ignore (Ev.listen Ev.keydown (fun e ->
      let k = Ev.as_type e in
      if f10 && Js.Str.equal (Ev.Keyboard.key k) (Jstr.v "F10") && not (Ev.Keyboard.shift_key k)
         && not (Ev.Keyboard.ctrl_key k) && not (Ev.Keyboard.meta_key k) && not (Ev.Keyboard.alt_key k) then begin
        Ev.prevent_default e;
        if Array.length t.triggers > 0 then focus t.triggers.(0)
      end) doc);
  (* Escape closes a menu open without the focus in it: opened with the
     mouse where a click does not focus the button (Safari; Firefox on
     macOS). Those of the menu itself come first, and are taken (a
     submenu closes alone) *)
  ignore (Ev.listen Ev.keydown (fun e ->
      if Option.is_some t.opened && not (Ev.default_prevented e)
         && Js.Str.equal (Ev.Keyboard.key (Ev.as_type e)) (Jstr.v "Escape") then begin
        Ev.prevent_default e;
        close ~refocus:true t
      end) doc);
  ignore (Ev.listen Ev.resize (fun _ -> close t) (Window.as_target G.window));
  ignore (Ev.listen Ev.blur (fun _ -> close t) (Window.as_target G.window));
  render t;
  t

(* The class of menubar.js: new MenuBar(nav, menus, { compact, f10 }) *)

(* The menus of buttons of a list (the ⋯ of the rows of the projects): one
   bar with no triggers of its own, the button given when a menu opens *)
let popups = lazy (create ~f10:false (El.div []) [])

let popup ?(focus = false) button items =
  let t = Lazy.force popups in
  match t.opened with
  | Some o when o.trigger == button -> close t
  | _ ->
    t.menus <- [ { label = Jstr.empty; title = None; items } ];
    t.triggers <- [| button |];
    show ~focus t 0
