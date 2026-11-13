(* (see context_menu.mli) *)

open Brr

let v = Jstr.v

let place menu x y =
  El.set_prop El.Prop.hidden false menu;
  let r = Dom.rect menu in
  Dom.style menu "left" (Dom.px (Float.max 0. (Float.min x (Dom.inner_width () -. r.width))));
  Dom.style menu "top" (Dom.px (Float.max 0. (Float.min y (Dom.inner_height () -. r.height))));
  Option.iter (El.set_has_focus true) (Dom.query menu "button")

let attach menu ~close =
  Dom.on' menu Ev.keydown (fun e ->
      let items = Dom.query_all menu "button" in
      let n = List.length items in
      let active = Document.active_el G.document in
      let rec index i = function
        | [] -> -1
        | x :: r -> if (match active with Some a -> x == a | None -> false) then i else index (i + 1) r in
      let i = index 0 items in
      let focus k = El.set_has_focus true (List.nth items k) in
      let handled = match Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) with
        | "Escape" -> close (); true
        | "ArrowDown" when n > 0 -> focus ((i + 1) mod n); true
        | "ArrowUp" when n > 0 -> focus ((i - 1 + n) mod n); true
        | _ -> false in
      if handled then Ev.prevent_default e);
  ignore (Ev.listen Ev.pointerdown (fun e ->
      if not (El.prop El.Prop.hidden menu) && not (Dom_more.contains_target menu (Some (Ev.target e))) then close ())
      (Document.as_target G.document));
  ignore (Ev.listen Ev.blur (fun _ -> close ()) (Window.as_target G.window))

let menu () = App.el "file-menu"
let actions = ref [||]
let close () = El.set_prop El.Prop.hidden true (menu ())

let open_ items x y =
  let menu = menu () in
  let acts = ref [] in
  El.set_children menu (List.map (function
      | None -> Dom.el "hr"
      | Some (label, f) ->
        let b = Dom.el "button" in
        El.set_at (v "role") (Some (v "menuitem")) b;
        Dom.set_text b (v label);
        El.set_at (v "data-i") (Some (Jstr.of_int (List.length !acts))) b;
        acts := f :: !acts;
        b) items);
  actions := Array.of_list (List.rev !acts);
  place menu x y

let setup () =
  let menu = menu () in
  Dom.on' menu Ev.click (fun e ->
      let f = match Option.bind (Option.bind (Dom.target e) (fun t -> Dom.closest t "button")) (fun b -> Dom.data b "i") with
        | Some i -> (match int_of_string_opt (Jstr.to_string i) with
            | Some i when i >= 0 && i < Array.length !actions -> Some !actions.(i) | _ -> None)
        | None -> None in
      close ();
      Option.iter (fun f -> f ()) f);
  attach menu ~close
