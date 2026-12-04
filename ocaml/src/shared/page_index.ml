(* (see page_index.mli, ../../VERSIONS.md) *)

(* What a page refers to in the clock log: a view of the log that has its
   entries (a snapshot), the entries, what it shows of the files *)
type info = { view : Tags.t; entries : int array Lazy.t; summary : Tags.summary Lazy.t }

type t = {
  viewer : unit -> Render.viewer;
  text_of : Jstr.t -> Source_text.t option;
  log : Clock_log.t;
  progress : (unit -> int option) option;
  mutable live : Tags.t option; (* the view of the log now, at its version *)
  mutable live_version : int;
  infos : (Xdv.page_tags, info) Weak_map.t;
  mutable assigned : int; (* the first pages of the output now with their info (before_rollback) *)
  glyphs : (Xdv.page_tags, Tags.glyph array Fut.t) Weak_map.t; (* laid out, or being *)
  now : (Xdv.page_tags, Tags.glyph array) Weak_map.t; (* laid out or drawn *)
}

let create ~viewer ~text_of ~log ?progress () =
  { viewer; text_of; log; progress; live = None; live_version = -1; infos = Weak_map.create ();
    assigned = 0; glyphs = Weak_map.create (); now = Weak_map.create () }

let text_of t = t.text_of
let log t = t.log

let index t =
  if Clock_log.version t.log <> t.live_version then begin
    t.live_version <- Clock_log.version t.log;
    let tags = Tags.of_log t.log in
    t.live <- (if Tags.empty tags then None else Some tags);
    (* (the views kept for the pages before a rollback have entries read in
       versions no older than those of the log now: its versions grow) *)
    match t.live, tags.edits with
    | Some tags, Some edits -> Edits.prune edits (Tags.oldest tags)
    | _ -> ()
  end;
  t.live

(* ----------------------------------------------------------------
   The pages shown: those of the output now, then those of the outputs
   before the rollbacks drawn after them (Render.earlier) *)

let count t =
  let v = t.viewer () in
  List.fold_left (fun m (_, (d : Xdv.doc)) -> Int.max m (Array.length d.pages)) (Array.length v.doc.pages) v.earlier

(* The page i shown and the output it is of, and whether that is the output now *)
let page_of t i =
  let v = t.viewer () in
  if i < 0 then None
  else if i < Array.length v.doc.pages then Some (v.doc.pages.(i), v.doc, true)
  else match Render.earlier_source v i with
    | Some (_, d) when i < Array.length d.pages -> Some (d.pages.(i), d, false)
    | _ -> None

let make_info view (p : Xdv.page) =
  { view; entries = lazy (Tags.page_entries view p.tags);
    summary = lazy (Tags.summarize view p.tags (fun _ -> true)) }

(* The clock has the entries of a page of the output now: the engine read
   past its last tag (the clock is posted before the pages but when its
   buffer is full) *)
let covered t (p : Xdv.page) =
  match t.progress with
  | None -> true
  | Some progress ->
    let n = Array.length p.tags.runs in
    n = 0 || (match progress () with Some c -> p.tags.runs.(n - 1) <= c | None -> false)

(* The info of a page: given when first asked, or before a rollback, from
   the log then, once it has the entries of the page; None for a page
   before a rollback that never had it *)
let info_of t (p : Xdv.page) ~now =
  match Weak_map.find_opt t.infos p.tags with
  | Some _ as i -> i
  | None ->
    if now && covered t p then
      match index t with
      | Some view -> let i = make_info view p in Weak_map.replace t.infos p.tags i; Some i
      | None -> None
    else None

let before_rollback t =
  let doc = (t.viewer ()).doc in
  let pages = doc.pages in
  let n = Array.length pages in
  (* (the pages after the rollback before: new ones, from there) *)
  let i = ref (Int.min t.assigned n) in
  while !i > 0 && Option.is_none (Weak_map.find_opt t.infos pages.(!i - 1).tags) do decr i done;
  while !i < n && Option.is_some (info_of t pages.(!i) ~now:true) do incr i done;
  t.assigned <- !i

let info t i = match page_of t i with Some (p, _, now) -> info_of t p ~now | None -> None

let tags_of t i =
  match page_of t i with
  | Some (_, _, true) -> index t
  | Some (p, _, false) -> Option.map (fun i -> i.view) (info_of t p ~now:false)
  | None -> None

let earlier_page t i = match page_of t i with Some (_, _, now) -> not now | None -> false

(* ----------------------------------------------------------------
   The glyphs, by page (the same for the same page in any output) *)

let glyphs_of_layout (r : Xdv.result) : Tags.glyph array =
  Array.map (fun (g : Xdv.tagged) ->
      { Tags.x0 = g.tx0; x1 = g.tx1; y0 = g.ty0; y1 = g.ty1; baseline = g.baseline; tag = g.tag; context = g.context })
    r.ptagged

let glyphs_now t i =
  match page_of t i with Some (p, _, _) -> Weak_map.find_opt t.now p.tags | None -> None
let has_glyphs t i = Option.is_some (glyphs_now t i)

let page_glyphs t i : Tags.glyph array Fut.t =
  match page_of t i with
  | None -> Fut.return [||]
  | Some (p, doc, _) ->
    match Weak_map.find_opt t.glyphs p.tags with
    | Some f -> f
    | None ->
      let f = Fut.map (fun r ->
          match r with
          | Ok l -> let glyphs = glyphs_of_layout l in Weak_map.replace t.now p.tags glyphs; glyphs
          | Error _ -> Weak_map.remove t.glyphs p.tags; [||])
          (Render.layout ~doc (t.viewer ()) i) in
      Weak_map.replace t.glyphs p.tags f;
      f

let drawn_glyphs t i (r : Xdv.result) =
  match page_of t i with
  | Some (p, _, _) ->
    let glyphs = glyphs_of_layout r in
    Weak_map.replace t.now p.tags glyphs;
    Weak_map.replace t.glyphs p.tags (Fut.return glyphs)
  | None -> ()

let page t i =
  match glyphs_now t i, info t i with
  | Some glyphs, Some info -> Some { Tags.index = i; glyphs; entries = Lazy.force info.entries }
  | _ -> None

(* ----------------------------------------------------------------
   The pages of a place *)

(* Whether page i shows bytes [p0, p1) of file (offsets in the text now) *)
let shows t i file p0 p1 =
  match info t i with
  | None -> false
  | Some info ->
    let back = match info.view.edits with
      | Some edits -> fun version p0 p1 -> Edits.backward edits file version p0, Edits.backward edits file version p1
      | None -> fun _ p0 p1 -> p0, p1 in
    Tags.summary_shows (Lazy.force info.summary) file ~back p0 p1

let line_range t path line0 line1 =
  match t.text_of path with
  | None -> None
  | Some data ->
    (* (to the start of the line after, as Tags.stretches) *)
    let p0 = data.Source_text.line_start (Int.max 0 line0) in
    Some (p0, Int.max p0 (data.line_start (line1 + 1)))

let showing t ~from path line0 line1 : int Seq.t =
  match line_range t path line0 line1 with
  | None -> Seq.empty
  | Some (p0, p1) ->
    let n = count t in
    let from = Int.max 0 (Int.min from (n - 1)) in
    (* from, from - 1, from + 1, from - 2... (the lower of two as near):
       the k-th, out of the pages for some; a loop, no stack by page *)
    let at k = let d = (k + 1) / 2 in if k land 1 = 1 then from - d else from + d in
    let last = 2 * Int.max from (n - 1 - from) in
    let rec next k () =
      let k = ref k in
      while !k <= last && not (let i = at !k in i >= 0 && i < n && shows t i path p0 p1) do incr k done;
      if !k > last then Seq.Nil else Seq.Cons (at !k, next (!k + 1)) in
    if n = 0 then Seq.empty else next 0

let pages_showing t path line0 line1 =
  match line_range t path line0 line1 with
  | None -> []
  | Some (p0, p1) -> List.filter (fun i -> shows t i path p0 p1) (List.init (count t) Fun.id)

let around t ~from path line0 line1 =
  match line_range t path line0 line1 with
  | None -> []
  | Some (p0, p1) ->
    match showing t ~from path line0 line1 () with
    | Seq.Nil -> []
    | Seq.Cons (i, _) ->
      let n = count t in
      let rec before j acc = if j >= 0 && shows t j path p0 p1 then before (j - 1) (j :: acc) else acc in
      let rec after j acc = if j < n && shows t j path p0 p1 then after (j + 1) (j :: acc) else List.rev acc in
      before (i - 1) [] @ (i :: after (i + 1) [])

let page_at t ~current path line =
  match showing t ~from:current path line line () with
  | Seq.Cons (i, _) -> Some i
  | Seq.Nil -> None
