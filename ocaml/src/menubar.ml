(* The main menu: a bar of menus (Project, Edit, View...), as in desktop
   apps, so that the actions can be read rather than guessed from icons.

     let bar = Menubar.create nav menus ~compact ~f10
     menus: { label; title; items : unit -> item list }
     Menubar.render bar   (* after compact () changed (one ☰ menu of all the menus) *)
     (f10: false, a menu that is not the main one)

   The items are made when a menu opens (their state is that of the moment).
   A menu opens on a click, then the others on hover; the arrow keys move in
   and between the menus, Enter runs an item, Esc closes. F10 goes to the
   bar.

   (A port of ui/menubar.js.) *)

open Brr

type item =
  | Separator
  | Heading of Jstr.t
  | Item of {
      label : Jstr.t;
      action : (unit -> unit) option;
      shortcut : Jstr.t option;
      checked : bool option; (* None: not checkable *)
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
  menus : menu list;
  compact : unit -> bool;
  mutable opened : opened option;
  mutable triggers : El.t array;
}

let set_attr name value el = El.set_at (Jstr.v name) (Some (Jstr.v value)) el
let tag_name el = Jv.to_string (Jv.get (El.to_jv el) "tagName")
let focus el = El.set_has_focus true el
(* querySelectorAll, in the order of the document *)
let select ~root sel = List.rev (El.fold_find_by_selector ~root List.cons (Jstr.v sel) [])
let first_item root = El.find_first_by_selector ~root (Jstr.v "[role^=menuitem]:not(:disabled)")
let inner_width () = Jv.to_float (Jv.get Jv.global "innerWidth")
let inner_height () = Jv.to_float (Jv.get Jv.global "innerHeight")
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
  let w = Jv.to_float (Jv.get (El.to_jv panel) "offsetWidth") and h = Jv.to_float (Jv.get (El.to_jv panel) "offsetHeight") in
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
  let last_is_hr () = match El.children panel with [] -> false | l -> tag_name (List.nth l (List.length l - 1)) = "HR" in
  List.iter (function
      | Separator -> if El.children panel <> [] && not (last_is_hr ()) then El.append_children panel [ El.hr () ]
      | Heading h ->
        let d = El.div [ El.txt h ] in
        El.set_class (Jstr.v "menu-heading") true d;
        El.append_children panel [ d ]
      | Item { hidden = true; _ } -> ()
      | Item item ->
        let b = El.button [] in
        set_attr "role" (if item.checked <> None then "menuitemcheckbox" else "menuitem") b;
        Option.iter (fun c -> set_attr "aria-checked" (string_of_bool c) b) item.checked;
        Jv.set (El.to_jv b) "disabled" (Jv.of_bool item.disabled);
        let span cls text = let s = El.span [ El.txt text ] in El.set_class (Jstr.v cls) true s; s in
        let mark = span "menu-check" (Jstr.v (if item.checked = Some true then "✓" else "")) in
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
               if Jstr.equal (Ev.Keyboard.key (Ev.as_type e)) (Jstr.v "ArrowRight") then begin
                 Ev.prevent_default e; Ev.stop_propagation e; open_ ~focus:true ()
               end) b
         | None ->
           listen Ev.pointerenter (fun _ -> if level = 0 then close_sub t) b;
           listen Ev.click (fun _ -> close t; Option.iter (fun f -> f ()) item.action) b);
        El.append_children panel [ b ])
    items;
  (match List.rev (El.children panel) with last :: _ when tag_name last = "HR" -> El.remove last | _ -> ());
  listen Ev.keydown (fun e -> panel_key t e panel level) panel;
  El.append_children (Document.body G.document) [ panel ];
  panel

and show_sub t button items level focus_ =
  match t.opened with
  | Some o when level = 0 ->
    if (match o.sub with Some (_, owner) -> owner != button | None -> true) then begin
      close_sub t;
      let sub = panel t items 1 in
      let r = El.to_jv button in
      let rect = Jv.call r "getBoundingClientRect" [||] in
      let f k = Jv.to_float (Jv.get rect k) in
      place sub (f "right" -. 2.) (f "top" -. 4.) (Some (f "left" +. 2.));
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
  let p = panel t ((List.nth (shown t) i).items ()) 0 in
  set_attr "aria-expanded" "true" trigger;
  El.set_class (Jstr.v "open") true trigger;
  let rect = Jv.call (El.to_jv trigger) "getBoundingClientRect" [||] in
  let f k = Jv.to_float (Jv.get rect k) in
  (* (below it, scrolling when the window is too short) *)
  El.set_inline_style (Jstr.v "max-height") (px (inner_height () -. f "bottom" -. 4.)) p;
  place p (f "left") (f "bottom") None;
  t.opened <- Some { index = i; panel = p; trigger; sub = None };
  if focus then Option.iter (fun el -> El.set_has_focus true el) (first_item p)

and panel_key t e panel level =
  let items = select ~root:panel "[role^=menuitem]:not(:disabled)" in
  let active = Document.active_el G.document in
  let i = let rec go k = function [] -> -1 | x :: rest -> if Some x = active then k else go (k + 1) rest in go 0 items in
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
    Jv.set (El.to_jv t.triggers.(j)) "tabIndex" (Jv.of_int 0)

let trigger_key t e i =
  let n = Array.length t.triggers in
  let go j = focus t.triggers.((j + n) mod n); if t.opened <> None then show t ((j + n) mod n) in
  let handled = match Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) with
    | "ArrowRight" -> go (i + 1); true
    | "ArrowLeft" -> go (i - 1); true
    | "ArrowDown" | "Enter" | " " -> show ~focus:true t i; true
    | "Escape" -> close t; true
    | _ -> false in
  if handled then Ev.prevent_default e

let render t =
  close t;
  t.triggers <- Array.of_list (List.mapi (fun i (m : menu) ->
      let b = El.button [ El.txt m.label ] in
      El.set_class (Jstr.v "menu-trigger") true b;
      (* (b.title = b.ariaLabel = title: aria-label first) *)
      Option.iter (fun title ->
          Jv.set (El.to_jv b) "ariaLabel" (Jv.of_jstr title);
          El.set_at At.Name.title (Some title) b) m.title;
      set_attr "role" "menuitem" b;
      set_attr "aria-haspopup" "menu" b;
      set_attr "aria-expanded" "false" b;
      Jv.set (El.to_jv b) "tabIndex" (Jv.of_int (if i > 0 then -1 else 0));
      listen Ev.click (fun _ -> if (match t.opened with Some o -> o.index = i | None -> false) then close t else show t i) b;
      listen Ev.pointerenter (fun _ -> match t.opened with Some o when o.index <> i -> show t i | _ -> ()) b;
      listen Ev.keydown (fun e -> trigger_key t e i) b;
      b)
      (shown t));
  El.set_children t.nav (Array.to_list t.triggers)

let create ?(compact = fun () -> false) ?(f10 = true) nav menus =
  let t = { nav; menus; compact; opened = None; triggers = [||] } in
  set_attr "role" "menubar" nav;
  let doc = Document.as_target G.document in
  ignore (Ev.listen ~opts:(Ev.listen_opts ~capture:true ()) Ev.pointerdown (fun e ->
      let target = Jv.repr (Ev.target e) in
      let closest = Jv.get target "closest" in
      if t.opened <> None
      && not (Jv.to_bool (Jv.call (El.to_jv t.nav) "contains" [| target |]))
      && not (not (Jv.is_none closest) && Js.truthy (Jv.call target "closest" [| Jv.of_string ".menu-panel" |]))
      then close t) doc);
  ignore (Ev.listen Ev.keydown (fun e ->
      let k = Ev.as_type e in
      if f10 && Jstr.equal (Ev.Keyboard.key k) (Jstr.v "F10") && not (Ev.Keyboard.shift_key k)
         && not (Ev.Keyboard.ctrl_key k) && not (Ev.Keyboard.meta_key k) && not (Ev.Keyboard.alt_key k) then begin
        Ev.prevent_default e;
        if Array.length t.triggers > 0 then focus t.triggers.(0)
      end) doc);
  ignore (Ev.listen Ev.resize (fun _ -> close t) (Window.as_target G.window));
  ignore (Ev.listen Ev.blur (fun _ -> close t) (Window.as_target G.window));
  render t;
  t

(* The class of menubar.js: new MenuBar(nav, menus, { compact, f10 }) *)
(* An item as the JavaScript makes them (null: a separator) *)
let rec item_js = function
  | Separator -> Jv.null
  | Heading h -> Jv.obj [| "heading", Jv.of_jstr h |]
  | Item i ->
    let o = Jv.obj [| "label", Jv.of_jstr i.label |] in
    Option.iter (fun a -> Jv.set o "action" (Jv.callback ~arity:1 (fun _ -> a (); Jv.undefined))) i.action;
    Option.iter (fun s -> Jv.set o "shortcut" (Jv.of_jstr s)) i.shortcut;
    Option.iter (fun c -> Jv.set o "checked" (Jv.of_bool c)) i.checked;
    if i.disabled then Jv.set o "disabled" Jv.true';
    if i.hidden then Jv.set o "hidden" Jv.true';
    Option.iter (fun l -> Jv.set o "submenu" (Jv.of_list item_js l)) i.submenu;
    o

let exports =
  let rec item_of_js v =
    if Jv.is_null v then Separator
    else if Js.truthy (Jv.get v "heading") then Heading (Jv.to_jstr (Jv.get v "heading"))
    else
      let get k = Jv.get v k in
      let opt f k = if Jv.is_none (get k) then None else Some (f (get k)) in
      Item {
        label = (if Jv.is_none (get "label") then Jstr.empty else Jv.to_jstr (Jv.call Jv.global "String" [| get "label" |]));
        action = opt (fun a () -> ignore (Jv.apply a [||])) "action";
        shortcut = opt (fun s -> Jv.to_jstr (Jv.call Jv.global "String" [| s |])) "shortcut";
        checked = (if Jv.is_undefined (get "checked") then None else Some (Js.truthy (get "checked")));
        disabled = Js.truthy (get "disabled");
        hidden = Js.truthy (get "hidden");
        submenu = (if Js.truthy (get "submenu") then Some (Jv.to_list item_of_js (get "submenu")) else None);
      } in
  let menu_of_js m = {
    label = Jv.to_jstr (Jv.get m "label");
    title = (let t = Jv.get m "title" in if Js.truthy t then Some (Jv.to_jstr t) else None);
    items = (fun () -> Jv.to_list item_of_js (Jv.apply (Jv.get m "items") [||]));
  } in
  let constructor = Jv.callback ~arity:3 (fun nav menus opts ->
      let opt k = if Jv.is_none opts then Jv.undefined else Jv.get opts k in
      let compact = let c = opt "compact" in if Jv.is_undefined c then None else Some (fun () -> Js.truthy (Jv.apply c [||])) in
      let f10 = let f = opt "f10" in if Jv.is_undefined f then None else Some (Js.truthy f) in
      let t = create ?compact ?f10 (El.of_jv nav) (Jv.to_list menu_of_js menus) in
      Jv.obj [| "_ml", Jv.repr t; "render", Jv.callback ~arity:1 (fun _ -> render t; Jv.undefined) |]) in
  Jv.obj [| "MenuBar", constructor |]
