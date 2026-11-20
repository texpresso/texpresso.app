(* The hints shown: in the completion, the hover of the editor, the
   problems (the tables: hint_tables.ml). *)

open Brr
include Hint_tables

let v = Jstr.v
let text = Json_value.text
let guard = Fut_result.guard
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let base = lazy (Uri.to_jstr (Js_error.get (Uri.of_jstr (v (Js.url "vendor/hints/")))))

(* A file of vendor/hints/, fetched (the app's page) *)
let fetch_text name : Jstr.t option Fut.t =
  Fut.map (function Ok x -> x | Error _ -> None)
    (guard (fun () ->
         let* url = Fut.return (Uri.of_jstr ~base:(Lazy.force base) name) in
         let* r = Fetch_now.url (Uri.to_jstr url) in
         if Brr_io.Fetch.Response.ok r then Fut.map (Result.map Option.some) (Brr_io.Fetch.Body.text (Brr_io.Fetch.Response.as_body r))
         else ok None))

let () = set_reader fetch_text

let word_re = Js.re {|^\w|}

let child parent ?cls tag =
  let e = Dom.el ?cls tag in
  El.append_children parent [ e ];
  e

let hint_element h =
  let box = Dom.el ~cls:"tex-hint" "div" in
  let symbol = match h.symbol with Some s -> s | None -> Json_value.undefined in
  let truthy = Json_value.truthy in
  if not (Jstr.is_empty h.name) && (truthy h.text || truthy h.args || truthy symbol) then begin
    let head = child box ~cls:"tex-hint-head" "div" in
    if truthy symbol then Dom.set_text (child head ~cls:"tex-hint-symbol" "span") (text symbol);
    let args = text h.args in
    Dom.set_text (child head "code") (Jstr.concat [ h.name; (if Js.test word_re args then v " " else Jstr.empty); args ])
  end;
  (* (the description of a symbol that is only the symbol: shown once) *)
  if truthy h.text && not (Json_value.equal h.text symbol) then Dom.set_text (child box "p") (text h.text);
  Option.iter (fun suggest ->
      let p = child box "p" in
      let code = Dom.el ~text:(Jstr.concat [ v "\\usepackage{"; List.hd suggest; v "}" ]) "code" in
      let rest = match suggest with
        | _ :: (_ :: _ as others) -> Jstr.concat [ v " (also "; Jstr.concat ~sep:(v ", ") others; v ")." ]
        | _ -> v "." in
      El.append_children p [ El.txt (v "Not defined here: "); code; El.txt (v " defines it"); El.txt rest ])
    h.suggest;
  Option.iter (fun pkg ->
      let links = child box ~cls:"tex-hint-links" "p" in
      let link href label =
        let a = Dom.el "a" in
        List.iter (fun (k, x) -> El.set_at k (Some x) a) [ v "href", href; v "target", v "_blank"; v "rel", v "noopener" ];
        Dom.set_text a (v label);
        a in
      El.append_children links [ El.txt (Jstr.append pkg.pname (v ": ")); link pkg.docs "documentation"; El.txt (v " · ");
                                 link pkg.ctan "CTAN" ])
    h.package;
  box

(* What a hint is about at pos: a control sequence (from: on the
   backslash), or the name of an environment *)
type target = { from : int; to_ : int; environment : Jstr.t option }

(* (flag g, for matchAll, which leaves their lastIndex alone) *)
let environment_re = Js.re ~flags:"g" {|\\(?:begin|end)\{([^{}\s]+)\}|}
let control_re = Js.re ~flags:"gu" {|\\(?:[\p{L}@]+|[^\p{L}\s])|}

let hint_target_at state pos =
  let doc = Cm.State.doc state in
  let line = Cm.Text.line_at doc pos in
  let line_from = line.from and line_text = Cm.Text.slice_string doc line.from line.to_ in
  let col = pos - line_from in
  let index = Regexp.Result.start_index in
  let group m i = Option.value (Js.group m i) ~default:Jstr.empty in
  let len = Js.Str.length in
  let env = Array.find_opt (fun m ->
      let whole = len (group m 0) and name = len (group m 1) in
      index m + whole - name - 1 <= col && col < index m + whole - 1)
      (Js.match_all environment_re line_text) in
  match env with
  | Some m ->
    let from = line_from + index m + len (group m 0) - len (group m 1) - 1 in
    Some { from; to_ = from + len (group m 1); environment = Some (group m 1) }
  | None ->
    Array.find_opt (fun m -> index m <= col && col < index m + len (group m 0)) (Js.match_all control_re line_text)
    |> Option.map (fun m -> { from = line_from + index m; to_ = line_from + index m + len (group m 0); environment = None })

type hover = {
  view : Cm.View.t;
  mutable timer : int;
  mutable shown : (El.t * target) option;
  mutable asked : int;
}

let hover_hints ?(delay = 1000) (hint_at : Cm.View.t -> target -> hint option Fut.t) =
  let contains = Dom_more.contains_target in
  let hide h =
    G.stop_timer h.timer;
    h.asked <- h.asked + 1;
    Option.iter (fun (box, _) -> El.remove box) h.shown;
    h.shown <- None in
  let ask h cs =
    h.asked <- h.asked + 1;
    let asked = h.asked in
    Fut.await (hint_at h.view cs) (function
    | Some hint when asked = h.asked -> begin
        match Cm.View.coords_at_pos h.view cs.from with
        | Some start ->
          let box = hint_element hint in
          El.set_class (v "tex-hint-hover") true box;
          Dom.on' box Ev.mouseleave (fun e ->
              if not (contains (Cm.View.content_dom h.view) (Ev.Mouse.related_target (Ev.as_type e))) then hide h);
          El.append_children (Document.body G.document) [ box ];
          let width = float (El.offset_w box) and height = float (El.offset_h box) in
          let left = Float.max 8. (Float.min start.left (Dom.inner_width () -. width -. 8.)) in
          let top = if start.bottom +. height +. 8. < Dom.inner_height () then start.bottom +. 2. else start.top -. height -. 2. in
          Dom.style box "left" (Dom.px left);
          Dom.style box "top" (Dom.px (Float.max 8. top));
          h.shown <- Some (box, cs)
        | None -> ()
      end
    | _ -> ()) in
  let move h e =
    match h.shown with
    | Some (box, _) when contains box (Some (Ev.target e)) -> ()
    | _ ->
      G.stop_timer h.timer;
      let m = Ev.as_type e in
      let pos = Cm.Editing.pos_near_coords h.view ~x:(Ev.Mouse.client_x m) ~y:(Ev.Mouse.client_y m) in
      let cs = hint_target_at (Cm.View.state h.view) pos in
      (match h.shown, cs with
       | Some (_, shown), Some cs when cs.from = shown.from -> ()
       | Some _, _ -> hide h
       | None, _ -> ());
      match cs with
      | Some cs when Option.is_none h.shown && Ev.Mouse.buttons m = 0 ->
        h.timer <- G.set_timeout ~ms:delay (fun () -> ask h cs)
      | _ -> () in
  Cm.Plugin.make
    ~create:(fun view -> { view; timer = 0; shown = None; asked = 0 })
    ~update:(fun h u -> if Cm.Update.doc_changed u || Cm.Update.viewport_changed u then hide h)
    ~destroy:hide
    ~handlers:[
      Cm.Plugin.handler Ev.mousemove move;
      Cm.Plugin.handler Ev.mouseleave (fun h e ->
          match h.shown with
          | Some (box, _) when contains box (Ev.Mouse.related_target (Ev.as_type e)) -> ()
          | _ -> hide h);
      Cm.Plugin.handler Ev.mousedown (fun h _ -> hide h);
      Cm.Plugin.handler Ev.keydown (fun h _ -> hide h);
      Cm.Plugin.handler Ev.wheel (fun h _ -> hide h) ]
    ()
