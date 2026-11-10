(* Who wrote what, in a shared file: the text inserted by the other peers is
   underlined with their color. Yjs keeps the client that inserted each
   character, and the awareness of the peers tells whose client it is
   (Shared.authors). A client lasts as long as the page: only what the peers
   wrote since they opened the project is marked, and nothing is stored.

     authorship ytext shared enabled   (* an editor extension *)
     refresh_authors view               (* after enabled () changed *)

   The Y.Text (its items), the shared project (its awareness and authors)
   and the views are those of JavaScript.

   (A port of ui/authors.js.) *)

let refresh = lazy (Cm.Effect.define ())
let delay = 150 (* ms after an edit: the marks are computed again *)

let refresh_authors view = Cm.View.dispatch_effects view [ Cm.Effect.of_ (Lazy.force refresh) Jv.null ]

(* The text as runs of (from, to, client) *)
let runs ytext =
  let rec go item pos acc =
    if not (Js.truthy item) then List.rev acc
    else if Js.truthy (Jv.get item "deleted") || not (Js.truthy (Jv.get item "countable")) then go (Jv.get item "right") pos acc
    else begin
      let client = Jv.get (Jv.get item "id") "client" and length = Jv.to_int (Jv.get item "length") in
      let acc = match acc with
        | (from, to_, c) :: rest when Jv.strict_equal c client -> (from, to_ + length, c) :: rest
        | _ -> (pos, pos + length, client) :: acc in
      go (Jv.get item "right") (pos + length) acc
    end in
  go (Jv.get ytext "_start") 0 []

let marks = Hashtbl.create 16 (* name and color → Decoration *)
let mark user =
  let str k = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| Jv.get user k |]) in
  let name = str "name" and color = str "color" in
  let key = Jstr.to_string (Jstr.concat ~sep:(Jstr.v " ") [ color; name ]) in
  match Hashtbl.find_opt marks key with
  | Some m -> m
  | None ->
    let m = Cm.Decoration.mark (Cm.get "Decoration") ~class_:"cm-author"
        ~attributes:[ "style", Jstr.append (Jstr.v "--author: ") color; "title", name ] in
    Hashtbl.replace marks key m;
    m

type plugin = {
  mutable view : Cm.View.t;
  mutable timer : int;
  mutable known : int;
  mutable decorations : Cm.Decoration.set;
  mutable on_awareness : Jv.t;
}

let authorship ytext shared enabled =
  let authors () = Jv.get shared "authors" in
  let awareness = Jv.get shared "awareness" in
  let build p view =
    p.known <- Jv.to_int (Jv.get (authors ()) "size");
    let decoration = Cm.get "Decoration" in
    (* Local edits reach the Y.Text after the editor: wait until both agree *)
    if not (enabled ()) || Jv.to_int (Jv.get ytext "length") <> Cm.Text.length (Cm.State.doc (Cm.View.state view)) then
      Cm.Decoration.none decoration
    else begin
      let own = Jv.get (Jv.get ytext "doc") "clientID" in
      let ranges = List.filter_map (fun (from, to_, client) ->
          let user = if Jv.strict_equal client own then Jv.false' else Jv.call (authors ()) "get" [| client |] in
          if Js.truthy user && to_ > from then Some (Cm.Decoration.range ~to_ (mark user) from) else None)
          (runs ytext) in
      Cm.Decoration.set decoration ranges
    end in
  let schedule p =
    Brr.G.stop_timer p.timer;
    p.timer <- Brr.G.set_timeout ~ms:delay (fun () -> refresh_authors p.view) in
  Cm.View_plugin.with_decorations (Cm.get "ViewPlugin")
    ~create:(fun view ->
        let p = { view; timer = 0; known = 0; decorations = Jv.undefined; on_awareness = Jv.undefined } in
        p.decorations <- build p view;
        (* A new author: their text gets marked *)
        p.on_awareness <- Jv.callback ~arity:1 (fun _ ->
            if Jv.to_int (Jv.get (authors ()) "size") <> p.known then schedule p;
            Jv.undefined);
        ignore (Jv.call awareness "on" [| Jv.of_string "change"; p.on_awareness |]);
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
        ignore (Jv.call awareness "off" [| Jv.of_string "change"; p.on_awareness |]))

let exports =
  Jv.obj [|
    "authorship", Jv.callback ~arity:3 (fun ytext shared enabled ->
        authorship ytext shared (fun () -> Js.truthy (Jv.apply enabled [||])));
    "refreshAuthors", Jv.callback ~arity:1 (fun view -> refresh_authors view; Jv.undefined);
  |]
