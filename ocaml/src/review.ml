(* The changes of AI assistance under review in the editor. A change is
   made at once (the document compiles with it), and stays marked until the
   user accepts it (✓: the marks go) or rejects it (✕: the text before it
   comes back): the text inserted is green, the text removed shown struck
   out where it was.

     let review = Review.create ~decoration ~view_plugin ~path ~restore ~remove ~changed
       path () → the path of the file in the editor
       restore path from to text: put text back in place of from–to; → the line
         of from and the text that was there
       remove path: delete a file created (its change undone)
       changed (): the changes under review changed (to show their count)
     review.extension                  for the editor's states
     Review.add review path hunks      in the text now (created: the file, all of it)
     Review.accept review path id, Review.reject review path id, accept_all, reject_all
     Review.pending review             (path, id, from) in the order of the files
     Review.take_rejected review       rejected since last asked, for the model

   A change undone in the editor (undo) leaves the review.

   (A port of ui/review.js.) *)

type hunk = {
  id : int;
  mutable from : int;
  mutable to_ : int;
  deleted : Jstr.t;
  created : bool;
}

type rejected = { path : Jstr.t; line : int; deleted : Jstr.t; inserted : Jstr.t; created : bool }

type t = {
  hunks : (Jstr.t * hunk list) Dynarray.t; (* path → hunks, in the order of the files *)
  mutable rejected : rejected list; (* reversed *)
  path : unit -> Jstr.t;
  restore : Jstr.t -> int -> int -> Jstr.t -> int * Jstr.t;
  remove : Jstr.t -> unit;
  changed : unit -> unit;
  mutable extension : Jv.t;
}

let next_id = ref 1

let find t path =
  let rec go i = if i = Dynarray.length t.hunks then None
    else let p, h = Dynarray.get t.hunks i in if Jstr.equal p path then Some (i, h) else go (i + 1) in
  go 0
let hunks t path = match find t path with Some (_, h) -> h | None -> []

(* path's hunks set (none: removed; a Map: the others keep their order),
   changed after the update of the editor in progress, if any *)
let set t path hunks =
  let items = Dynarray.to_list t.hunks in
  let items =
    if List.exists (fun (p, _) -> Jstr.equal p path) items then
      List.filter_map (fun (p, h) -> if Jstr.equal p path then (if hunks = [] then None else Some (p, hunks)) else Some (p, h)) items
    else if hunks = [] then items
    else items @ [ (path, hunks) ] in
  Dynarray.clear t.hunks;
  List.iter (Dynarray.add_last t.hunks) items;
  Cm.queue_microtask t.changed

let add t path (added : hunk list) =
  let added = List.map (fun h -> let id = !next_id in incr next_id; { h with id }) added in
  set t path (List.stable_sort (fun a b -> compare a.from b.from) (hunks t path @ added))

let accept t path id = set t path (List.filter (fun h -> h.id <> id) (hunks t path))

let reject t path id =
  match List.find_opt (fun h -> h.id = id) (hunks t path) with
  | None -> ()
  | Some h when h.created ->
    (* (with the changes made in it since) *)
    set t path [];
    t.rejected <- { path; line = 1; deleted = Jstr.empty; inserted = Jstr.empty; created = true } :: t.rejected;
    t.remove path
  | Some h ->
    set t path (List.filter (fun x -> x != h) (hunks t path));
    let line, inserted = t.restore path h.from h.to_ h.deleted in
    t.rejected <- { path; line; deleted = h.deleted; inserted; created = false } :: t.rejected

let accept_all t =
  Dynarray.clear t.hunks;
  Cm.queue_microtask t.changed

let reject_all t =
  (* (from the end of each file: the places before stay) *)
  List.iter (fun (path, hunks) ->
      List.iter (fun h -> reject t path h.id) (List.stable_sort (fun a b -> compare b.from a.from) hunks))
    (Dynarray.to_list t.hunks)

let pending t =
  List.concat_map (fun (path, hunks) -> List.map (fun h -> path, h.id, h.from) hunks) (Dynarray.to_list t.hunks)

let take_rejected t =
  let r = List.rev t.rejected in
  t.rejected <- [];
  r

(* The widgets: the text removed, and the buttons after a change *)
let deleted_widget (hunk : hunk) =
  Cm.Widget.make ~kind:"review-deleted" ~eq:(fun a b -> a == b) hunk ~to_dom:(fun () ->
      let span = Brr.El.span [ Brr.El.txt hunk.deleted ] in
      Brr.El.set_class (Jstr.v "cm-ai-deleted") true span;
      Brr.El.set_at Brr.At.Name.title (Some (Jstr.v "Removed by AI assistance")) span;
      span)

let buttons_widget t path (hunk : hunk) =
  Cm.Widget.make ~kind:"review-buttons" ~eq:(fun a b -> a == b) hunk ~to_dom:(fun () ->
      let span = Brr.El.span [] in
      Brr.El.set_class (Jstr.v "cm-ai-review") true span;
      let button text title action =
        let b = Brr.El.button [ Brr.El.txt' text ] in
        Brr.El.set_at Brr.At.Name.type' (Some (Jstr.v "button")) b;
        Brr.El.set_at Brr.At.Name.title (Some (Jstr.v title)) b;
        ignore (Brr.Ev.listen Brr.Ev.mousedown (fun e -> Brr.Ev.prevent_default e) (Brr.El.as_target b));
        ignore (Brr.Ev.listen Brr.Ev.click (fun e -> Brr.Ev.prevent_default e; action path hunk.id) (Brr.El.as_target b));
        Brr.El.append_children span [ b ] in
      button "✓" "Keep this change" (fun p id -> accept t p id);
      button "✕" (if hunk.created then "Delete this file" else "Undo this change") (fun p id -> reject t p id);
      span)

let create ~decoration ~view_plugin ~path ~restore ~remove ~changed =
  let t = { hunks = Dynarray.create (); rejected = []; path; restore; remove; changed; extension = Jv.null } in
  let build view =
    let path = t.path () and length = Cm.Text.length (Cm.State.doc (Cm.View.state view)) in
    let ranges = List.concat_map (fun (h : hunk) ->
        let from = min h.from length in
        let to_ = min (max h.to_ from) length in
        (if to_ > from then [ Cm.Decoration.range ~to_ (Cm.Decoration.mark decoration ~class_:"cm-ai-inserted") from ] else [])
        @ (if not (Jstr.is_empty h.deleted)
           then [ Cm.Decoration.range (Cm.Decoration.widget decoration ~widget:(deleted_widget h) ~side:(-1)) from ] else [])
        @ [ Cm.Decoration.range (Cm.Decoration.widget decoration ~widget:(buttons_widget t path h) ~side:1) to_ ])
        (hunks t path) in
    Cm.Decoration.set decoration ~sort:true ranges in
  t.extension <- Cm.View_plugin.with_decorations view_plugin
      ~create:(fun view -> ref (build view))
      ~update:(fun decorations u ->
          let path = t.path () in
          let current = hunks t path in
          if Cm.Update.doc_changed u && current <> [] then begin
            let changes = Cm.Update.changes u in
            let undone = List.exists (fun tr -> Cm.Transaction.is_user_event tr "undo" || Cm.Transaction.is_user_event tr "redo")
                (Cm.Update.transactions u) in
            let kept = List.filter (fun (h : hunk) ->
                (* (undone: the change touched by an undo leaves) *)
                let touched = ref false in
                if undone then Cm.Changes.iter_changed_ranges changes (fun from_a to_a _ _ ->
                    if from_a <= h.to_ && to_a >= h.from then touched := true);
                if !touched then false
                else begin
                  let from = Cm.Changes.map_pos changes h.from (if h.to_ > h.from then 1 else -1) in
                  h.to_ <- max from (Cm.Changes.map_pos changes h.to_ (-1));
                  h.from <- from;
                  true
                end)
                current in
            if List.length kept <> List.length current then set t path kept
          end;
          decorations := build (Cm.Update.view u))
      ~decorations:(fun decorations -> !decorations);
  t

(* The class of review.js: new Review({ Decoration, ViewPlugin, path,
   restore, remove, changed }) *)
let exports =
  let pending_js (path, id, from) = Jv.obj [| "path", Jv.of_jstr path; "id", Jv.of_int id; "from", Jv.of_int from |] in
  let constructor = Jv.callback ~arity:1 (fun o ->
      let f k = Jv.get o k in
      let t = create ~decoration:(f "Decoration") ~view_plugin:(f "ViewPlugin")
          ~path:(fun () -> Jv.to_jstr (Jv.apply (f "path") [||]))
          ~restore:(fun path from to_ text ->
              let r = Jv.apply (f "restore") [| Jv.of_jstr path; Jv.of_int from; Jv.of_int to_; Jv.of_jstr text |] in
              Jv.to_int (Jv.get r "line"), Jv.to_jstr (Jv.get r "text"))
          ~remove:(fun path -> ignore (Jv.apply (f "remove") [| Jv.of_jstr path |]))
          ~changed:(fun () -> ignore (Jv.apply (f "changed") [||])) in
      let hunks_of v = Jv.to_list (fun h ->
          { id = 0; from = Jv.to_int (Jv.get h "from"); to_ = Jv.to_int (Jv.get h "to");
            deleted = (let d = Jv.get h "deleted" in if Js.truthy d then Jv.to_jstr d else Jstr.empty);
            created = Js.truthy (Jv.get h "created") }) v in
      let path v = Jv.to_jstr v and id v = Jv.to_int v in
      Jv.obj [|
        "_ml", Jv.repr t;
        "extension", t.extension;
        "add", Jv.callback ~arity:2 (fun p h -> add t (path p) (hunks_of h); Jv.undefined);
        "accept", Jv.callback ~arity:2 (fun p i -> accept t (path p) (id i); Jv.undefined);
        "reject", Jv.callback ~arity:2 (fun p i -> reject t (path p) (id i); Jv.undefined);
        "acceptAll", Jv.callback ~arity:1 (fun _ -> accept_all t; Jv.undefined);
        "rejectAll", Jv.callback ~arity:1 (fun _ -> reject_all t; Jv.undefined);
        "pending", Jv.callback ~arity:1 (fun _ -> Jv.of_list pending_js (pending t));
        "takeRejected", Jv.callback ~arity:1 (fun _ ->
            Jv.of_list (fun (r : rejected) ->
                let o = Jv.obj [| "path", Jv.of_jstr r.path; "line", Jv.of_int r.line;
                                  "deleted", Jv.of_jstr r.deleted; "inserted", Jv.of_jstr r.inserted |] in
                if r.created then Jv.set o "created" Jv.true';
                o)
              (take_rejected t));
      |]) in
  Jv.obj [| "Review", constructor |]
