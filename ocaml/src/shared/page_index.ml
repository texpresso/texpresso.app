type t = {
  viewer : unit -> Render.viewer;
  text_of : Jstr.t -> Brr.Tarray.uint8 option;
  clock : Output.t; files : Output.t; calls : Output.t;
  mutable tags : Tags.t option;
  mutable version : int * int * int;
  mutable bytes : Brr.Tarray.uint8 option; (* of the glyphs below *)
  cache : Tags.glyph array Fut.t Js.Ints.t;
  now : Tags.glyph array Js.Ints.t;
}

let create ~viewer ~text_of ~clock ~files ~calls () =
  { viewer; text_of; clock; files; calls; tags = None; version = (-1, -1, -1); bytes = None;
    cache = Js.Ints.create 64; now = Js.Ints.create 64 }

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

let glyphs_now t index = Js.Ints.find_opt t.now index
let has_glyphs t index = Js.Ints.mem t.now index

let page_glyphs t index : Tags.glyph array Fut.t =
  current_glyphs t;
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
  match pages_showing t path line line with
  | [] -> None
  | first :: rest ->
    let current = Int.max 0 current in
    Some (List.fold_left (fun a b -> if abs (b - current) < abs (a - current) then b else a) first rest)
