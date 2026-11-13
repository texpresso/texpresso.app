open Brr
module D = Page_dom

type t = {
  prev : El.t; next : El.t; page_input : El.t; page_count : El.t;
  zoom : El.t; zoom_in : El.t; zoom_out : El.t;
}

let of_ids el =
  { prev = el "prev-page"; next = el "next-page"; page_input = el "page-input"; page_count = el "page-count";
    zoom = el "zoom"; zoom_in = el "zoom-in"; zoom_out = el "zoom-out" }

let zooms = [ "fit-width", "Fit width"; "fit-page", "Fit page"; "0.5", "50%"; "0.75", "75%"; "1", "100%";
              "1.25", "125%"; "1.5", "150%"; "2", "200%"; "3", "300%" ]

let make () =
  let at k v = At.v (Jstr.v k) (Jstr.v v) in
  let button id title text = El.button ~at:[ At.class' (Jstr.v "icon"); At.id (Jstr.v id); at "title" title ] [ El.txt' text ] in
  let prev = button "prev-page" "Previous page" "◀" and next = button "next-page" "Next page" "▶" in
  let page_input = El.input ~at:[ At.id (Jstr.v "page-input"); At.value (Jstr.v "0"); at "aria-label" "Page" ] () in
  let page_count = El.span ~at:[ At.id (Jstr.v "page-count") ] [ El.txt' "0" ] in
  let zoom_out = button "zoom-out" "Zoom out" "−" and zoom_in = button "zoom-in" "Zoom in" "+" in
  let zoom = El.select ~at:[ At.id (Jstr.v "zoom"); at "aria-label" "Zoom" ]
      (List.map (fun (value, label) -> El.option ~at:[ At.value (Jstr.v value) ] [ El.txt' label ]) zooms
       @ [ El.option ~at:[ At.value (Jstr.v "custom"); At.hidden ] [] ]) in
  [ prev; page_input; El.span [ El.txt' " / "; page_count ]; next; zoom_out; zoom; zoom_in ],
  { prev; next; page_input; page_count; zoom; zoom_in; zoom_out }

let value el = El.prop El.Prop.value el
let set_value el s = El.set_prop El.Prop.value s el

let attach preview t =
  let click el f = ignore (Ev.listen Ev.click (fun _ -> f ()) (El.as_target el)) in
  D.on (D.of_el t.zoom) "change" (fun _ ->
      let v = value t.zoom in
      if not (Jstr.equal v (Jstr.v "custom")) then Preview.set_zoom (preview ()) (Preview.mode_of_string v));
  click t.zoom_in (fun () -> Preview.zoom_step (preview ()) 1.);
  click t.zoom_out (fun () -> Preview.zoom_step (preview ()) (-1.));
  click t.prev (fun () -> let p = preview () in Preview.goto p (Preview.current p - 1));
  click t.next (fun () -> let p = preview () in Preview.goto p (Preview.current p + 1));
  D.on (D.of_el t.page_input) "keydown" (fun e ->
      if D.key e = "Enter" then begin
        let n = Js.number (value t.page_input) -. 1. in
        (* (not a number: the last page, as the comparisons of NaN made it) *)
        Preview.goto (preview ()) (if Float.is_nan n then max_int else int_of_float n);
        El.set_has_focus false t.page_input
      end);
  D.on (D.of_el t.page_input) "focus" (fun _ -> El.select_text t.page_input)

let show_page t current count =
  if not (D.is_focused t.page_input) then set_value t.page_input (Jstr.of_int (current + 1));
  El.set_children t.page_count [ El.txt (Jstr.of_int count) ]

let show_zoom t mode scale =
  let mode = Preview.mode_to_string mode in
  let options = El.children ~only_els:true t.zoom in
  let custom = List.find (fun o -> Jstr.equal (value o) (Jstr.v "custom")) options in
  let known = List.find_opt (fun o -> o != custom && Jstr.equal (value o) mode) options in
  El.set_at At.Name.hidden (if Option.is_some known then Some Jstr.empty else None) custom;
  El.set_children custom [ El.txt (Jstr.of_int (Float.to_int (Float.round (scale *. 100.)))); El.txt' "%" ];
  set_value t.zoom (match known with Some o -> value o | None -> Jstr.v "custom")

let web_re = lazy (Js.re ~flags:"i" "^(https?|mailto|ftp):")

let follow_link (preview : Preview.t) ~open_uri ~notify (action : Xdv.action option) : unit Fut.t =
  match action with
  | None -> Fut.return ()
  | Some (Uri uri) ->
    if Js.test (Lazy.force web_re) uri then open_uri uri
    else notify (Jstr.append (Jstr.v "Link to ") uri);
    Fut.return ()
  | Some (Dest dest) ->
    let viewer = Preview.viewer preview in
    let index = Render.dest_page viewer dest in
    if index < 0 then begin notify (Jstr.append (Jstr.v "Destination not found: ") dest); Fut.return () end
    else
      Fut.map (fun r ->
          let y = match r with
            | Ok (page : Xdv.result) ->
              (match List.find_opt (fun (name, _) -> Jstr.equal name dest) page.pdests with
               (* hyperref puts destinations a little above their material *)
               | Some (_, (d : Xdv.dest)) -> Float.max 0. (d.dy -. 10.)
               | None -> 0.)
            | Error _ -> 0. in
          Preview.goto_point preview index y)
        (Render.layout viewer index)
