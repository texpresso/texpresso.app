type t = {
  viewer : unit -> Render.viewer;
  text_of : Jstr.t -> Brr.Tarray.uint8 option;
  clock : Output.t; files : Output.t; calls : Output.t;
  mutable tags : Tags.t option;
  mutable version : int * int * int;
  mutable bytes : Brr.Tarray.uint8 option; (* of the glyphs below *)
  cache : Tags.glyph array Fut.t Js.Ints.t;
  now : Tags.glyph array Js.Ints.t;
  mutable earlier : earlier option;
}
(* The output before a rollback, while the pages after the new end are
   drawn from it (see Preview.update): its document, its tags (made when
   needed, from the bytes of the channels then), the glyphs of its pages *)
and earlier = { doc : Xdv.doc; etags : Tags.t Lazy.t; glyphs : Tags.glyph array Fut.t Js.Ints.t;
                eglyphs : Tags.glyph array Js.Ints.t }

let create ~viewer ~text_of ~clock ~files ~calls () =
  { viewer; text_of; clock; files; calls; tags = None; version = (-1, -1, -1); bytes = None;
    cache = Js.Ints.create 64; now = Js.Ints.create 64; earlier = None }

let set_tags t tags = t.tags <- Some tags; t.version <- (-1, -1, -1)
let text_of t = t.text_of

let index t =
  match t.tags with
  | None -> None
  | Some tags ->
    let version = (t.clock.version, t.files.version, t.calls.version) in
    let a, b, c = version and a', b', c' = t.version in
    if a <> a' || b <> b' || c <> c' then begin
      (* (what changed since the last update: the entries before kept; all
         read with tags just set) *)
      let from o = let c = Output.take_changed o in if a' < 0 then 0 else if Float.is_finite c then int_of_float c else max_int in
      let clock_from = from t.clock and files_from = from t.files and calls_from = from t.calls in
      t.version <- version;
      Tags.update ~clock_from ~files_from ~calls_from tags (Output.data t.clock) (Output.data t.files) (Output.data t.calls)
    end;
    if Tags.empty tags then None else Some tags

(* The output before, while it has pages the output now does not have yet *)
let earlier t =
  match t.earlier with
  | Some e ->
    let doc = (t.viewer ()).doc in
    if doc.complete || Array.length doc.pages >= Array.length e.doc.pages then (t.earlier <- None; None)
    else Some e
  | None -> None

(* (only for the pages the preview draws from it: a page drawn from a later
   output, after another rollback, has no tags until the run reaches it,
   rather than those of another version of it) *)
let of_earlier t index =
  match earlier t with
  | Some e ->
    (match Render.earlier_source (t.viewer ()) index with
     | Some (_, d) when d == e.doc -> Some e
     | _ -> None)
  | None -> None

let keep_earlier t ~cut =
  match index t with
  | Some tags when Option.is_none (earlier t) ->
    let doc = (t.viewer ()).doc in
    let pages = doc.pages in
    (* Pages after the cut: kept until the run reaches the end of these (the
       channels then copied once, up to the cut, at their next write: see
       Output.snapshot; not at the rollbacks until then) *)
    let n = Array.length pages in
    if n > 0 && pages.(n - 1).end_ > cut then begin
      let clock = Output.snapshot t.clock and files = Output.snapshot t.files and calls = Output.snapshot t.calls in
      let etags = lazy (
        let e = Tags.create ~resolve:tags.resolve ?edits:tags.edits () in
        Tags.update e clock files calls;
        e) in
      t.earlier <- Some { doc; etags; glyphs = Js.Ints.create 8; eglyphs = Js.Ints.create 8 }
    end
  | _ -> ()

let earlier_page t index = Option.is_some (of_earlier t index)

let tags_of t index_ =
  match of_earlier t index_ with
  | Some e -> let tags = Lazy.force e.etags in if Tags.empty tags then None else Some tags
  | None -> index t

let glyphs_of_layout (r : Xdv.result) : Tags.glyph array =
  Array.map (fun (g : Xdv.tagged) ->
      { Tags.x0 = g.tx0; x1 = g.tx1; y0 = g.ty0; y1 = g.ty1; baseline = g.baseline; tag = g.tag; context = g.context })
    r.ptagged

let current_glyphs t =
  let bytes = (t.viewer ()).bytes in
  if not (match t.bytes with Some b -> b == bytes | None -> false) then begin
    t.bytes <- Some bytes;
    Js.Ints.reset t.cache;
    Js.Ints.reset t.now
  end

let glyphs_now t index =
  match of_earlier t index with
  | Some e -> Js.Ints.find_opt e.eglyphs index
  | None -> Js.Ints.find_opt t.now index
let has_glyphs t index = Option.is_some (glyphs_now t index)

let page_glyphs t index : Tags.glyph array Fut.t =
  current_glyphs t;
  match of_earlier t index with
  | Some e ->
    (match Js.Ints.find_opt e.glyphs index with
     | Some f -> f
     | None ->
       let f = Fut.map (fun r ->
           let glyphs = match r with Ok l -> glyphs_of_layout l | Error _ -> [||] in
           Js.Ints.replace e.eglyphs index glyphs;
           glyphs)
           (Render.layout ~doc:e.doc (t.viewer ()) index) in
       Js.Ints.replace e.glyphs index f;
       f)
  | None ->
  match Js.Ints.find_opt t.cache index with
  | Some f -> f
  | None ->
    let bytes = t.bytes in
    let f = Fut.map (fun r ->
        let glyphs = match r with Ok l -> glyphs_of_layout l | Error _ -> [||] in
        (match t.bytes, bytes with Some a, Some b when a == b -> Js.Ints.replace t.now index glyphs | _ -> ());
        glyphs)
        (Render.layout (t.viewer ()) index) in
    Js.Ints.replace t.cache index f;
    f

let drawn_glyphs t index (page : Xdv.result) =
  current_glyphs t;
  let glyphs = glyphs_of_layout page in
  Js.Ints.replace t.now index glyphs;
  Js.Ints.replace t.cache index (Fut.return glyphs)

let pages_showing t (path : Jstr.t) line0 line1 =
  match index t with
  | None -> []
  | Some tags ->
    let pages = Array.map (fun (p : Xdv.page) -> Some p.tags) (t.viewer ()).doc.pages in
    Tags.pages_of tags pages path line0 line1 t.text_of

let page_at t ~current path line =
  match index t with
  | None -> None
  | Some tags ->
    let pages = Array.map (fun (p : Xdv.page) -> Some p.tags) (t.viewer ()).doc.pages in
    Tags.page_near tags pages path line current t.text_of
