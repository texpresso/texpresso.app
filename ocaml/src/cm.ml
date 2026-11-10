(* CodeMirror 6, as the bundle of vendor/codemirror exports it: typed views
   of its values, for the modules of the editor. The values of the bundle
   are given by the callers (index.html imports it), or set once in [bundle]
   by the shims of the modules that use it (texpresso_ocaml.codemirror(cm));
   the views grow with the modules ported. *)

let bundle = ref Jv.undefined
let get name = Jv.get !bundle name
let set_bundle = Jv.callback ~arity:1 (fun cm -> bundle := cm; Jv.undefined)

(* The text of a state (Text) *)
module Text = struct
  type t = Jv.t
  let length (d : t) = Jv.to_int (Jv.get d "length")
end

(* view.state *)
module State = struct
  type t = Jv.t
  let doc (s : t) : Text.t = Jv.get s "doc"
end

(* A StateEffect type: define () (StateEffect.define()), its effects of
   values, is effect type *)
module Effect = struct
  type t = Jv.t
  type type_ = Jv.t
  let define () : type_ = Jv.call (get "StateEffect") "define" [||]
  let of_ (ty : type_) v : t = Jv.call ty "of" [| v |]
  let is (e : t) (ty : type_) = Jv.to_bool (Jv.call e "is" [| ty |])
end

module View = struct
  type t = Jv.t
  let state (v : t) : State.t = Jv.get v "state"
  let dispatch_effects (v : t) (effects : Effect.t list) =
    ignore (Jv.call v "dispatch" [| Jv.obj [| "effects", Jv.of_list Fun.id effects |] |])
end

(* The changes of a transaction (ChangeSet) *)
module Changes = struct
  type t = Jv.t
  let map_pos (c : t) pos assoc = Jv.to_int (Jv.call c "mapPos" [| Jv.of_int pos; Jv.of_int assoc |])
  (* f from_a to_a from_b to_b, for each range changed *)
  let iter_changed_ranges (c : t) f =
    ignore (Jv.call c "iterChangedRanges" [| Jv.callback ~arity:4 (fun a b c d ->
        f (Jv.to_int a) (Jv.to_int b) (Jv.to_int c) (Jv.to_int d); Jv.undefined) |])
end

module Transaction = struct
  type t = Jv.t
  let is_user_event (t : t) event = Jv.to_bool (Jv.call t "isUserEvent" [| Jv.of_string event |])
  let effects (t : t) : Effect.t list = Jv.to_list Fun.id (Jv.get t "effects")
end

(* A ViewUpdate *)
module Update = struct
  type t = Jv.t
  let view (u : t) : View.t = Jv.get u "view"
  let doc_changed (u : t) = Jv.to_bool (Jv.get u "docChanged")
  let changes (u : t) : Changes.t = Jv.get u "changes"
  let transactions (u : t) : Transaction.t list = Jv.to_list Fun.id (Jv.get u "transactions")
end

(* A widget: an object with the methods of WidgetType (which the bundle
   does not export). Widgets made by [make] with the same [kind] compare with
   [eq] of their values. *)
module Widget = struct
  type t = Jv.t
  let make ~kind ~(eq : 'a -> 'a -> bool) ~(to_dom : unit -> Brr.El.t) (value : 'a) : t =
    let w = Jv.obj [||] in
    let same other = Jv.strict_equal (Jv.get other "widgetKind") (Jv.of_string kind)
                     && eq value (Obj.magic (Jv.get other "_ml") : 'a) in
    Jv.set w "widgetKind" (Jv.of_string kind);
    Jv.set w "_ml" (Jv.repr value);
    Jv.set w "eq" (Jv.callback ~arity:1 (fun other -> Jv.of_bool (same other)));
    Jv.set w "compare" (Jv.callback ~arity:1 (fun other -> Jv.of_bool (Jv.strict_equal w other || same other)));
    Jv.set w "updateDOM" (Jv.callback ~arity:1 (fun _ -> Jv.false'));
    Jv.set w "estimatedHeight" (Jv.of_int (-1));
    Jv.set w "lineBreaks" (Jv.of_int 0);
    Jv.set w "ignoreEvent" (Jv.callback ~arity:1 (fun _ -> Jv.true'));
    Jv.set w "coordsAt" (Jv.callback ~arity:3 (fun _ _ _ -> Jv.null));
    Jv.set w "isHidden" Jv.false';
    Jv.set w "editable" Jv.false';
    Jv.set w "destroy" (Jv.callback ~arity:1 (fun _ -> Jv.undefined));
    Jv.set w "toDOM" (Jv.callback ~arity:1 (fun _ -> Brr.El.to_jv (to_dom ())));
    w
end

(* Decorations, made with the Decoration of the bundle *)
module Decoration = struct
  type api = Jv.t (* Decoration *)
  type t = Jv.t
  type range = Jv.t
  type set = Jv.t
  let mark ?attributes (api : api) ~class_ : t =
    Jv.call api "mark" [| Jv.obj (Array.append [| "class", Jv.of_string class_ |]
                                    (match attributes with
                                     | Some a -> [| "attributes", Jv.obj (Array.of_list (List.map (fun (k, v) -> k, Jv.of_jstr v) a)) |]
                                     | None -> [||])) |]
  let none (api : api) : set = Jv.get api "none"
  let map (s : set) (changes : Changes.t) : set = Jv.call s "map" [| changes |]
  let widget (api : api) ~(widget : Widget.t) ~side : t =
    Jv.call api "widget" [| Jv.obj [| "widget", widget; "side", Jv.of_int side |] |]
  let range ?to_ (d : t) from : range =
    Jv.call d "range" (match to_ with Some t -> [| Jv.of_int from; Jv.of_int t |] | None -> [| Jv.of_int from |])
  let set (api : api) ?(sort = false) (ranges : range list) : set =
    Jv.call api "set" [| Jv.of_list Fun.id ranges; Jv.of_bool sort |]
end

(* A view plugin with decorations, made with the ViewPlugin of the bundle:
   create view → its state; update state u at each update; decorations
   state → those it shows now *)
module View_plugin = struct
  type api = Jv.t (* ViewPlugin *)
  let with_decorations ?(destroy = ignore) (api : api) ~(create : View.t -> 'a) ~(update : 'a -> Update.t -> unit)
      ~(decorations : 'a -> Decoration.set) : Jv.t =
    (* (a constructor: ViewPlugin.fromClass makes its instances with new) *)
    let cls = Jv.callback ~arity:1 (fun view ->
        let state = create view in
        Jv.obj [| "_ml", Jv.repr state;
                  "update", Jv.callback ~arity:1 (fun u -> update state u; Jv.undefined);
                  "destroy", Jv.callback ~arity:1 (fun _ -> destroy state; Jv.undefined) |]) in
    Jv.call api "fromClass" [| cls; Jv.obj [| "decorations", Jv.callback ~arity:1 (fun v ->
        decorations (Obj.magic (Jv.get v "_ml"))) |] |]
end

let queue_microtask f = ignore (Jv.apply (Jv.get Jv.global "queueMicrotask") [| Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |])
