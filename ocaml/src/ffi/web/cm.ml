(* (see cm.mli) *)
let get = Cm_bundle.get
let set_bundle = Cm_bundle.set

let int o k = Jv.to_int (Jv.get o k)
let bool o k = Jv.to_bool (Jv.get o k)

module Text = struct
  type t = Jv.t
  let length (d : t) = int d "length"
  let lines (d : t) = int d "lines"
  type line = { from : int; to_ : int; number : int }
  let line_of l = { from = int l "from"; to_ = int l "to"; number = int l "number" }
  let line (d : t) n = line_of (Jv.call d "line" [| Jv.of_int n |])
  let line_at (d : t) pos = line_of (Jv.call d "lineAt" [| Jv.of_int pos |])
  let slice_string (d : t) a b = Jv.to_jstr (Jv.call d "sliceString" [| Jv.of_int a; Jv.of_int b |])
  let to_string (d : t) = Jv.to_jstr (Jv.call d "toString" [||])
  let equal = Jv.strict_equal
end

module Changes = struct
  type t = Jv.t
  let map_pos (c : t) pos assoc = Jv.to_int (Jv.call c "mapPos" [| Jv.of_int pos; Jv.of_int assoc |])
  let iter_changed_ranges (c : t) f =
    ignore (Jv.call c "iterChangedRanges" [| Jv.callback ~arity:4 (fun a b c d ->
        f (Jv.to_int a) (Jv.to_int b) (Jv.to_int c) (Jv.to_int d); Jv.undefined) |])
  let iter_changes (c : t) f =
    ignore (Jv.call c "iterChanges" [| Jv.callback ~arity:5 (fun a b c d text ->
        f (Jv.to_int a) (Jv.to_int b) (Jv.to_int c) (Jv.to_int d) text; Jv.undefined) |])
  let compose (a : t) (b : t) : t = Jv.call a "compose" [| b |]
  let invert (c : t) (d : Text.t) : t = Jv.call c "invert" [| d |]
  let length (c : t) = int c "length"
  let empty (c : t) = bool c "empty"
end

type change = { from : int; to_ : int option; insert : Jstr.t }
let change_js (c : change) =
  match c.to_ with
  | Some t -> Jv.obj [| "from", Jv.of_int c.from; "to", Jv.of_int t; "insert", Jv.of_jstr c.insert |]
  | None -> Jv.obj [| "from", Jv.of_int c.from; "insert", Jv.of_jstr c.insert |]

module Effect = struct
  type t = Jv.t
  type type_ = Jv.t
  let define () : type_ = Jv.call (get "StateEffect") "define" [||]
  let signal (ty : type_) : t = Jv.call ty "of" [| Jv.null |]
  let is (e : t) (ty : type_) = Jv.to_bool (Jv.call e "is" [| ty |])
end

module Selection = struct
  type t = Jv.t
  type range = Jv.t
  let main (s : t) : range = Jv.get s "main"
  let ranges (s : t) : range list = Jv.to_list Fun.id (Jv.get s "ranges")
  let anchor r = int r "anchor"
  let head r = int r "head"
  let from r = int r "from"
  let to_ r = int r "to"
  let empty r = bool r "empty"
  let cursor pos : range = Jv.call (get "EditorSelection") "cursor" [| Jv.of_int pos |]
  let range a h : range = Jv.call (get "EditorSelection") "range" [| Jv.of_int a; Jv.of_int h |]
  let create ?(main = 0) ranges : t = Jv.call (get "EditorSelection") "create" [| Jv.of_list Fun.id ranges; Jv.of_int main |]
  let single ?head anchor : t =
    Jv.call (get "EditorSelection") "single"
      (match head with Some h -> [| Jv.of_int anchor; Jv.of_int h |] | None -> [| Jv.of_int anchor |])
end

module Extension = struct
  type t = Jv.t
  let empty = Jv.of_list Fun.id []
  let list l = Jv.of_list Fun.id l
  let highest e = Jv.call (get "Prec") "highest" [| e |]
  let export name =
    let x = get name in
    if Jv.is_undefined x then Jv.get (get "EditorView") name else x
end

module Compartment = struct
  type t = Jv.t
  let create () = Jv.new' (get "Compartment") [||]
  let of_ (c : t) (e : Extension.t) : Extension.t = Jv.call c "of" [| e |]
end

module State = struct
  type t = Jv.t
  let doc (s : t) : Text.t = Jv.get s "doc"
  let selection (s : t) : Selection.t = Jv.get s "selection"
  let slice_doc (s : t) a b = Jv.to_jstr (Jv.call s "sliceDoc" [| Jv.of_int a; Jv.of_int b |])
  let line_break (s : t) = Jv.to_jstr (Jv.get s "lineBreak")
  let create ?selection ~doc extensions : t =
    let config = Jv.obj [| "doc", Jv.of_jstr doc; "extensions", extensions |] in
    Option.iter (fun s -> Jv.set config "selection" s) selection;
    Jv.call (get "EditorState") "create" [| config |]
  let equal = Jv.strict_equal
end

module Transaction = struct
  type t = Jv.t
  let is_user_event (t : t) event = Jv.to_bool (Jv.call t "isUserEvent" [| Jv.of_string event |])
  let effects (t : t) : Effect.t list = Jv.to_list Fun.id (Jv.get t "effects")
  let doc_changed (t : t) = bool t "docChanged"
  let changes (t : t) : Changes.t = Jv.get t "changes"
  let start_state (t : t) : State.t = Jv.get t "startState"
  let state (t : t) : State.t = Jv.get t "state"
end

module View = struct
  type t = Jv.t
  let state (v : t) : State.t = Jv.get v "state"
  let dispatch ?changes ?selection ?anchor ?head ?effects ?scroll_into_view ?user_event (v : t) =
    let spec = Jv.obj [||] in
    Option.iter (fun l -> Jv.set spec "changes" (Jv.of_list change_js l)) changes;
    Option.iter (fun s -> Jv.set spec "selection" s) selection;
    (match anchor with
     | Some a -> Jv.set spec "selection" (match head with
         | Some h -> Jv.obj [| "anchor", Jv.of_int a; "head", Jv.of_int h |]
         | None -> Jv.obj [| "anchor", Jv.of_int a |])
     | None -> ());
    Option.iter (fun l -> Jv.set spec "effects" (Jv.of_list Fun.id l)) effects;
    Option.iter (fun b -> Jv.set spec "scrollIntoView" (Jv.of_bool b)) scroll_into_view;
    Option.iter (fun e -> Jv.set spec "userEvent" (Jv.of_string e)) user_event;
    ignore (Jv.call v "dispatch" [| spec |])
  let dispatch_effects (v : t) (effects : Effect.t list) =
    ignore (Jv.call v "dispatch" [| Jv.obj [| "effects", Jv.of_list Fun.id effects |] |])
  let set_state (v : t) (s : State.t) = ignore (Jv.call v "setState" [| s |])
  let focus (v : t) = ignore (Jv.call v "focus" [||])
  let has_focus (v : t) = bool v "hasFocus"
  let dom (v : t) = Brr.El.of_jv (Jv.get v "dom")
  let content_dom (v : t) = Brr.El.of_jv (Jv.get v "contentDOM")
  let scroll_dom (v : t) = Brr.El.of_jv (Jv.get v "scrollDOM")
  let pos_at_coords (v : t) ~x ~y =
    Jv.to_option Jv.to_int (Jv.call v "posAtCoords" [| Jv.obj [| "x", Jv.of_float x; "y", Jv.of_float y |] |])
  let coords_at_pos (v : t) pos =
    Jv.to_option (fun r ->
        let f k = Jv.to_float (Jv.get r k) in
        { Dom.left = f "left"; top = f "top"; right = f "right"; bottom = f "bottom"; width = 0.; height = 0. })
      (Jv.call v "coordsAtPos" [| Jv.of_int pos |])
  type block = { from : int; to_ : int; top : float; height : float }
  let line_block_at_height (v : t) h =
    let b = Jv.call v "lineBlockAtHeight" [| Jv.of_float h |] in
    { from = int b "from"; to_ = int b "to"; top = Jv.to_float (Jv.get b "top"); height = Jv.to_float (Jv.get b "height") }
  let document_top (v : t) = Jv.to_float (Jv.get v "documentTop")
  let read_layout (_ : t) f = try Some (f ()) with Jv.Error _ -> None
  let visible_ranges (v : t) = Jv.to_list (fun r -> int r "from", int r "to") (Jv.get v "visibleRanges")
  let scroll_snapshot (v : t) : Effect.t = Jv.call v "scrollSnapshot" [||]
  let scroll_into_view ?y ?y_margin pos : Effect.t =
    let o = Jv.obj [||] in
    Option.iter (fun y -> Jv.set o "y" (Jv.of_string y)) y;
    Option.iter (fun m -> Jv.set o "yMargin" (Jv.of_int m)) y_margin;
    Jv.call (get "EditorView") "scrollIntoView" [| Jv.of_int pos; o |]
  let reconfigure (c : Compartment.t) (e : Extension.t) : Effect.t = Jv.call c "reconfigure" [| e |]
  let create ?parent (s : State.t) : t =
    let config = Jv.obj [| "state", s |] in
    Option.iter (fun p -> Jv.set config "parent" (Brr.El.to_jv p)) parent;
    Jv.new' (get "EditorView") [| config |]
end

module Update = struct
  type t = Jv.t
  let view (u : t) : View.t = Jv.get u "view"
  let state (u : t) : State.t = Jv.get u "state"
  let start_state (u : t) : State.t = Jv.get u "startState"
  let doc_changed (u : t) = bool u "docChanged"
  let selection_set (u : t) = bool u "selectionSet"
  let viewport_changed (u : t) = bool u "viewportChanged"
  let focus_changed (u : t) = bool u "focusChanged"
  let changes (u : t) : Changes.t = Jv.get u "changes"
  let transactions (u : t) : Transaction.t list = Jv.to_list Fun.id (Jv.get u "transactions")
  let listener f : Extension.t =
    Jv.call (Jv.get (get "EditorView") "updateListener") "of" [| Jv.callback ~arity:1 (fun u -> f u; Jv.undefined) |]
end

module Keymap = struct
  type binding = { key : string; run : View.t -> bool; shift : (View.t -> bool) option; prevent_default : bool }
  let binding ?shift ?(prevent_default = false) key run = { key; run; shift; prevent_default }
  let command f = Jv.callback ~arity:1 (fun v -> Jv.of_bool (f v))
  let binding_js b =
    let o = Jv.obj [| "key", Jv.of_string b.key; "run", command b.run |] in
    Option.iter (fun s -> Jv.set o "shift" (command s)) b.shift;
    if b.prevent_default then Jv.set o "preventDefault" Jv.true';
    o
  let of_ bindings : Extension.t = Jv.call (get "keymap") "of" [| Jv.of_list binding_js bindings |]
end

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

module Decoration = struct
  type api = Jv.t (* Decoration *)
  type t = Jv.t
  type range = Jv.t
  type set = Jv.t
  let default () : api = get "Decoration"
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

module View_plugin = struct
  type api = Jv.t (* ViewPlugin *)
  let default () : api = get "ViewPlugin"
  let with_decorations ?(destroy = ignore) (api : api) ~(create : View.t -> 'a) ~(update : 'a -> Update.t -> unit)
      ~(decorations : 'a -> Decoration.set) : Extension.t =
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

(* B2 group 6: the view for the console, Vim keys *)

let view_jv (v : View.t) : Jv.t = v

module Vim = struct
  type t = Jv.t
  let load () = Js_error.await (Js.import "vendor/codemirror/vim.js")
  let define_ex m name prefix f =
    ignore (Jv.call (Jv.get m "Vim") "defineEx" [| Jv.of_string name; Jv.of_string prefix;
                                                  Jv.callback ~arity:1 (fun _ -> f (); Jv.undefined) |])
  let extension m : Extension.t = Jv.call m "vim" [| Jv.obj [| "status", Jv.true' |] |]
  type commands = Jv.t
  let commands m (view : View.t) =
    let cm = Jv.call m "getCM" [| view |] in
    let commands = if Jv.is_none cm then Jv.undefined else Jv.get (Jv.get cm "constructor") "commands" in
    if Js.truthy commands then Some commands else None
  let override commands name f =
    let original = Jv.get commands name in
    Jv.set commands name (Jv.callback ~arity:1 (fun cm ->
        match f () with Some b -> Jv.of_bool b | None -> Jv.apply original [| cm |]))
end

(* B2 group 5: the views (app_views, app_slides, app_outline, app_layout, app_preview) *)

let request_measure (v : View.t) = ignore (Jv.call v "requestMeasure" [||])
let read_only (s : State.t) = Js.truthy (Jv.get s "readOnly")
let change_by_range ?user_event ?scroll_into_view (v : View.t) f =
  let spec = Jv.call (Jv.get v "state") "changeByRange" [| Jv.callback ~arity:1 (fun range ->
      let changes, range = f range in
      Jv.obj [| "changes", Jv.of_list change_js changes; "range", range |]) |] in
  Option.iter (fun e -> Jv.set spec "userEvent" (Jv.of_string e)) user_event;
  Option.iter (fun b -> Jv.set spec "scrollIntoView" (Jv.of_bool b)) scroll_into_view;
  ignore (Jv.call v "dispatch" [| spec |])

(* B2 group 4: the chat, AI assistance *)

let state_read_only (s : State.t) = Js.truthy (Jv.get s "readOnly")
let state_changes (s : State.t) (l : change list) : Changes.t = Jv.call s "changes" [| Jv.of_list change_js l |]

(* B2 group 3: the editor (see cm.mli) *)

module Text_chunks = struct
  let iter (d : Text.t) f =
    let it = Jv.call d "iter" [||] in
    let rec go () =
      if not (Jv.to_bool (Jv.get (Jv.call it "next" [||]) "done")) && f (Jv.to_jstr (Jv.get it "value")) then go () in
    go ()

  (* The bytes of each node of the tree of texts (shared by the texts made
     from it: an edit makes only the nodes over it) *)
  let byte_lengths : (Jv.t, int) Weak_map.t Lazy.t = lazy (Weak_map.create ())
  let rec utf8_length (d : Text.t) =
    Weak_map.find_or_add (Lazy.force byte_lengths) d (fun _ ->
        let c = Jv.get d "children" in
        if Jv.is_null c then (let s = Text.to_string d in Utf.utf8_length s (Jstr.length s))
        else begin
          let n = Jv.Jarray.length c and b = ref 0 in
          for i = 0 to n - 1 do b := !b + utf8_length (Jv.Jarray.get c i) done;
          !b + n - 1
        end)
  let rec utf8_offset (d : Text.t) pos =
    let c = Jv.get d "children" in
    if Jv.is_null c then (let s = Text.to_string d in Utf.utf8_length s (Int.min pos (Jstr.length s)))
    else begin
      (* (the children: a line break between each two) *)
      let n = Jv.Jarray.length c in
      let rec go i off acc =
        let ch = Jv.Jarray.get c i in
        let len = Text.length ch in
        if pos <= off + len || i = n - 1 then acc + utf8_offset ch (pos - off)
        else go (i + 1) (off + len + 1) (acc + utf8_length ch + 1) in
      go 0 0 0
    end

  let rec units_of_utf8 (d : Text.t) b =
    let c = Jv.get d "children" in
    if Jv.is_null c then (let s = Text.to_string d in Utf.units_of_bytes s (Int.max 0 b))
    else begin
      let n = Jv.Jarray.length c in
      let rec go i units bytes =
        let ch = Jv.Jarray.get c i in
        let l = utf8_length ch in
        if b <= bytes + l || i = n - 1 then units + units_of_utf8 ch (b - bytes)
        else go (i + 1) (units + Text.length ch + 1) (bytes + l + 1) in
      go 0 0 0
    end

  let leaf_bytes : (Jv.t, Brr.Tarray.uint8) Weak_map.t Lazy.t = lazy (Weak_map.create ())
  let leaf_of d = Weak_map.find_or_add (Lazy.force leaf_bytes) d (fun d -> Js.encode (Text.to_string d))

  (* The leaf holding byte off: its bytes and where they start; or the line
     break between two children (`Break), or none *)
  let rec leaf_at (d : Text.t) off start =
    let c = Jv.get d "children" in
    if Jv.is_null c then `Leaf (leaf_of d, start)
    else begin
      let n = Jv.Jarray.length c in
      let rec go i off start =
        if i >= n then `Out
        else
          let ch = Jv.Jarray.get c i in
          let l = utf8_length ch in
          if off < l then leaf_at ch off start
          else if off = l && i < n - 1 then `Break
          else go (i + 1) (off - l - 1) (start + l + 1) in
      go 0 off start
    end

  let byte_reader (d : Text.t) =
    let leaf = ref (Brr.Tarray.create Brr.Tarray.Uint8 0) and from = ref 0 in
    let total = utf8_length d in
    fun off ->
      if off < 0 || off >= total then -1
      else if off >= !from && off < !from + Brr.Tarray.length !leaf then Js.byte !leaf (off - !from)
      else match leaf_at d off 0 with
        | `Leaf (b, start) -> leaf := b; from := start; Js.byte b (off - start)
        | `Break -> 10
        | `Out -> -1

  let rec byte_at (d : Text.t) off =
    let c = Jv.get d "children" in
    if off < 0 then -1
    else if Jv.is_null c then begin
      let b = Weak_map.find_or_add (Lazy.force leaf_bytes) d (fun d -> Js.encode (Text.to_string d)) in
      if off < Brr.Tarray.length b then Js.byte b off else -1
    end else begin
      let n = Jv.Jarray.length c in
      let rec go i off =
        if i >= n then -1
        else
          let ch = Jv.Jarray.get c i in
          let l = utf8_length ch in
          if off < l then byte_at ch off else if off = l && i < n - 1 then 10 else go (i + 1) (off - l - 1) in
      go 0 off
    end
end

module Editing = struct
  let read_only (s : State.t) = Js.truthy (Jv.get s "readOnly")
  let char_categorizer (s : State.t) pos =
    let f = Jv.call s "charCategorizer" [| Jv.of_int pos |] in
    fun c -> Jv.to_int (Jv.apply f [| Jv.of_jstr c |])
  let replace_selection (v : View.t) text ~user_event =
    let state = Jv.get v "state" in
    ignore (Jv.call v "dispatch" [| Jv.call state "replaceSelection" [| Jv.of_jstr text |];
                                    Jv.obj [| "userEvent", Jv.of_string user_event; "scrollIntoView", Jv.true' |] |])
  let run_bound (v : View.t) ~platform is_key =
    let facet = Jv.call (Jv.get v "state") "facet" [| get "keymap" |] in
    let key b = let k = Jv.get b platform in if Js.truthy k then k else Jv.get b "key" in
    let runs b =
      let k = key b in
      not (Jv.is_none k) && is_key (Jv.to_jstr k)
      && (let run = Jv.get b "run" in not (Jv.is_none run) && Js.truthy (Jv.apply run [| v |])) in
    List.exists (fun bindings -> List.exists runs (Jv.to_list Fun.id bindings)) (Jv.to_list Fun.id facet)
  let pos_near_coords (v : View.t) ~x ~y =
    Jv.to_int (Jv.call v "posAtCoords" [| Jv.obj [| "x", Jv.of_float x; "y", Jv.of_float y |]; Jv.false' |])
  let destroy (v : View.t) = ignore (Jv.call v "destroy" [||])
end

module Setup = struct
  let stex () : Extension.t = Jv.call (get "StreamLanguage") "define" [| get "stex" |]
  let read_only b : Extension.t = Jv.call (Jv.get (get "EditorState") "readOnly") "of" [| Jv.of_bool b |]
  let content_attributes attributes : Extension.t =
    Jv.call (Jv.get (get "EditorView") "contentAttributes") "of"
      [| Jv.obj (Array.of_list (List.map (fun (k, v) -> k, Jv.of_jstr v) attributes)) |]
  let base_theme spec : Extension.t =
    Jv.call (get "EditorView") "baseTheme"
      [| Jv.obj (Array.of_list (List.map (fun (sel, styles) ->
           sel, Jv.obj (Array.of_list (List.map (fun (k, v) -> k, Jv.of_string v) styles))) spec)) |]
  let keymap ~exports bindings : Extension.t =
    Jv.call (get "keymap") "of" [| Jv.of_list Fun.id (List.map get exports @ List.map Keymap.binding_js bindings) |]
  let y_collab text awareness ~undo_manager : Extension.t =
    Jv.apply (get "yCollab") [| Yjs.Text.to_jv text; Yjs.Awareness.to_jv awareness;
                                Jv.obj [| "undoManager", Yjs.Undo_manager.to_jv undo_manager |] |]
end

module Completion = struct
  type context = Jv.t
  let state (c : context) : State.t = Jv.get c "state"
  let pos (c : context) = int c "pos"
  let explicit (c : context) = Js.truthy (Jv.get c "explicit")
  let aborted (c : context) = Js.truthy (Jv.get c "aborted")
  type option_ = {
    label : Jstr.t;
    type_ : string;
    detail : Jstr.t;
    boost : float option;
    info : (unit -> Brr.El.t option Fut.or_error) option;
    picked : (unit -> unit) option;
  }
  type result = { from : int; to_ : int option; options : option_ list; valid_for : Brr.Regexp.t option }
  let option_js o =
    let x = Jv.obj [| "label", Jv.of_jstr o.label; "type", Jv.of_string o.type_; "detail", Jv.of_jstr o.detail |] in
    Option.iter (fun b -> Jv.set x "boost" (Jv.of_float b)) o.boost;
    Option.iter (fun f -> Jv.set x "info" (Jv.callback ~arity:1 (fun _ ->
        Fut.to_promise ~ok:(function Some e -> Brr.El.to_jv e | None -> Jv.null) (f ())))) o.info;
    (* (apply as a function: the label inserted here, then picked) *)
    Option.iter (fun f -> Jv.set x "apply" (Jv.callback ~arity:4 (fun view _ from to_ ->
        let len = Jstr.length o.label in
        ignore (Jv.call view "dispatch" [| Jv.obj [|
            "changes", Jv.obj [| "from", from; "to", to_; "insert", Jv.of_jstr o.label |];
            "selection", Jv.obj [| "anchor", Jv.of_int (Jv.to_int from + len) |];
            "userEvent", Jv.of_string "input.complete" |] |]);
        f ();
        Jv.undefined))) o.picked;
    x
  let result_js = function
    | None -> Jv.null
    | Some r ->
      let x = Jv.obj [| "from", Jv.of_int r.from |] in
      Option.iter (fun t -> Jv.set x "to" (Jv.of_int t)) r.to_;
      Jv.set x "options" (Jv.of_list option_js r.options);
      Option.iter (fun re -> Jv.set x "validFor" (Brr.Regexp.to_jv re)) r.valid_for;
      x
  let language_data source : Extension.t =
    let data = Jv.of_list Fun.id [ Jv.obj [| "autocomplete", Jv.callback ~arity:1 (fun context ->
        match source context with
        | Some fut -> Fut.to_promise ~ok:result_js fut
        | None -> Jv.null) |] ] in
    Jv.call (Jv.get (get "EditorState") "languageData") "of" [| Jv.callback ~arity:3 (fun _ _ _ -> data) |]
end

module Decorations = struct
  let mark_attributes (api : Decoration.api) attributes : Decoration.t =
    Jv.call api "mark" [| Jv.obj [| "attributes", Jv.obj (Array.of_list (List.map (fun (k, v) -> k, Jv.of_jstr v) attributes)) |] |]
  let between (s : Decoration.set) a b f =
    ignore (Jv.call s "between" [| Jv.of_int a; Jv.of_int b; Jv.callback ~arity:2 (fun from to_ ->
        f (Jv.to_int from) (Jv.to_int to_); Jv.undefined) |])
end

module Plugin = struct
  type 'a handler = string * ('a -> Jv.t -> unit)
  let handler ty f : 'a handler = Jstr.to_string (Brr.Ev.Type.name ty), (fun a e -> f a (Brr.Ev.of_jv e))
  let make ?decorations ?(handlers = []) ?provide ~(create : View.t -> 'a) ~(update : 'a -> Update.t -> unit)
      ~(destroy : 'a -> unit) () : Extension.t =
    let ml o : 'a = Obj.magic (Jv.get o "_ml") in
    (* (a constructor: ViewPlugin.fromClass makes its instances with new) *)
    let cls = Jv.callback ~arity:1 (fun view ->
        let state = create view in
        Jv.obj [| "_ml", Jv.repr state;
                  "update", Jv.callback ~arity:1 (fun u -> update state u; Jv.undefined);
                  "destroy", Jv.callback ~arity:1 (fun _ -> destroy state; Jv.undefined) |]) in
    let spec = ref Jv.undefined in
    let fields = ref [] in
    Option.iter (fun d -> fields := ("decorations", Jv.callback ~arity:1 (fun o -> d (ml o))) :: !fields) decorations;
    if not (List.is_empty handlers) then
      fields := ("eventHandlers", Jv.obj (Array.of_list (List.map (fun (name, f) ->
          (* (handlers of the plugin: its instance, from the view) *)
          name, Jv.callback ~arity:2 (fun e view ->
              let p = Jv.call view "plugin" [| !spec |] in
              if not (Jv.is_none p) then f (ml p) e;
              Jv.undefined)) handlers))) :: !fields;
    Option.iter (fun p -> fields := ("provide", Jv.callback ~arity:1 (fun _ -> p ())) :: !fields) provide;
    spec := Jv.call (get "ViewPlugin") "fromClass" [| cls; Jv.obj (Array.of_list (List.rev !fields)) |];
    !spec
end
