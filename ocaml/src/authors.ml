(* The marks are computed again a while after the edits.

   (A port of ui/authors.js.) *)

let refresh = lazy (Cm.Effect.define ())
let delay = 150 (* ms after an edit: the marks are computed again *)

let refresh_authors view = Cm.View.dispatch_effects view [ Cm.Effect.signal (Lazy.force refresh) ]

(* The text as runs of (from, to, client) *)
let runs ytext =
  let _, acc = Yjs.Text.fold_items (fun client length (pos, acc) ->
      let acc = match acc with
        | (from, to_, c) :: rest when Float.equal c client -> (from, to_ + length, c) :: rest
        | _ -> (pos, pos + length, client) :: acc in
      pos + length, acc) ytext (0, []) in
  List.rev acc

let marks = Js.Tbl.create 16 (* name and color → Decoration *)
let mark user =
  let name = Collab_protocol.User.name user and color = Collab_protocol.User.color user in
  let key = Jstr.concat ~sep:(Jstr.v " ") [ color; name ] in
  match Js.Tbl.find_opt marks key with
  | Some m -> m
  | None ->
    let m = Cm.Decoration.mark (Cm.Decoration.default ()) ~class_:"cm-author"
        ~attributes:[ "style", Jstr.append (Jstr.v "--author: ") color; "title", name ] in
    Js.Tbl.replace marks key m;
    m

type plugin = {
  mutable view : Cm.View.t;
  mutable timer : int;
  mutable known : int;
  mutable decorations : Cm.Decoration.set;
  mutable on_awareness : Yjs.listener option;
}

let authorship ytext (shared : Collab.shared) enabled =
  let authors () = Collab.authors shared in
  let awareness = (Collab.awareness shared) in
  let build p view =
    p.known <- Collab_protocol.Client_users.size (authors ());
    let decoration = Cm.Decoration.default () in
    (* Local edits reach the Y.Text after the editor: wait until both agree *)
    if not (enabled ()) || Yjs.Text.length ytext <> Cm.Text.length (Cm.State.doc (Cm.View.state view)) then
      Cm.Decoration.none decoration
    else begin
      let own = Yjs.Doc.client_id (Yjs.Text.doc ytext) in
      let ranges = List.filter_map (fun (from, to_, client) ->
          let user = if Float.equal client own then None else Collab_protocol.Client_users.find (authors ()) client in
          match user with
          | Some user when to_ > from -> Some (Cm.Decoration.range ~to_ (mark user) from)
          | _ -> None)
          (runs ytext) in
      Cm.Decoration.set decoration ranges
    end in
  let schedule p =
    Brr.G.stop_timer p.timer;
    p.timer <- Brr.G.set_timeout ~ms:delay (fun () -> refresh_authors p.view) in
  Cm.View_plugin.with_decorations (Cm.View_plugin.default ())
    ~create:(fun view ->
        let p = { view; timer = 0; known = 0; decorations = Cm.Decoration.none (Cm.Decoration.default ()); on_awareness = None } in
        p.decorations <- build p view;
        (* A new author: their text gets marked *)
        p.on_awareness <- Some (Yjs.Awareness.on_change awareness (fun () ->
            if Collab_protocol.Client_users.size (authors ()) <> p.known then schedule p));
        p)
    ~update:(fun p u ->
        if List.exists (fun tr -> List.exists (fun e -> Cm.Effect.is e (Lazy.force refresh)) (Cm.Transaction.effects tr))
            (Cm.Update.transactions u) then
          p.decorations <- build p (Cm.Update.view u)
        else if Cm.Update.doc_changed u then begin
          p.decorations <- Cm.Decoration.map p.decorations (Cm.Update.changes u);
          schedule p
        end)
    ~decorations:(fun p -> p.decorations)
    ~destroy:(fun p ->
        Brr.G.stop_timer p.timer;
        Option.iter (Yjs.Awareness.off_change awareness) p.on_awareness)
