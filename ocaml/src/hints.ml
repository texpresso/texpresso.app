(* (A port of ui/hints.js.) *)

open Brr

let v = Jstr.v
let guard = Fut_result.guard
let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok
let text = Json_value.text

(* Where a name is defined, as the engine says *)
type where = {
  path : Jstr.t;      (* bundle://FILE for a file of the distribution, a
                         file of the project, "?" (not known there), or
                         empty: the format *)
  primitive : bool;
  undefined : bool;   (* undefined where it is used *)
  loaded : Jstr.t -> bool Fut.or_error; (* whether the document loads that package there *)
}
let defined_in path = { path; primitive = false; undefined = false; loaded = (fun _ -> Fut.return (Ok false)) }

let opt = Json_value.field
let opt' o k = if Json_value.is_none o then Json_value.undefined else Json_value.get' o k

let base = lazy (Uri.to_jstr (Js_error.get (Uri.of_jstr (v (Js.url "vendor/hints/")))))

(* A file of vendor/hints/, as text or JSON, or none (null) *)
let get name (read : Brr_io.Fetch.Body.t -> 'a Fut.or_error) : 'a option Fut.t =
  Fut.map (function Ok x -> x | Error _ -> None)
    (guard (fun () ->
         let* url = Fut.return (Uri.of_jstr ~base:(Lazy.force base) name) in
         let* r = Fetch_now.url (Uri.to_jstr url) in
         if Brr_io.Fetch.Response.ok r then Fut.map (Result.map Option.some) (read (Brr_io.Fetch.Response.as_body r))
         else ok None))
let get_text name = get name Brr_io.Fetch.Body.text
let get_json name =
  Fut.map (function Some j -> Json_value.of_json j | None -> Json_value.null) (get name Brr_io.Fetch.Body.json)

(* (futures shared, as the promises of JavaScript: made once) *)
let shared f = let x = ref None in fun () -> match !x with Some fut -> fut | None -> let fut = f () in x := Some fut; fut

type tables = { files : unit Js.Tbl.t; package_of : Jstr.t Js.Tbl.t; local : Json_value.t }

let load = shared (fun () ->
    let list = get_text (v "hints.lst") and packages = get_json (v "packages.json") and local = get_json (v "local.json") in
    Fut.bind list (fun list -> Fut.bind packages (fun packages -> Fut.map (fun local ->
        let files = Js.Tbl.create 256 in
        List.iter (fun f -> if not (Jstr.is_empty f) then Js.Tbl.replace files f ())
          (Jstr.cuts ~sep:(v "\n") (Option.value list ~default:Jstr.empty));
        let package_of = Js.Tbl.create 1024 in
        if not (Json_value.is_none packages) then
          List.iter (fun p ->
              List.iter (fun n -> Js.Tbl.replace package_of (Json_value.as_jstr n) p) (Json_value.to_list (Json_value.get' packages p)))
            (Json_value.keys packages);
        { files; package_of; local = (if Json_value.is_none local then Json_value.obj [] else local) })
        local)))

let described = Js.Tbl.create 64 (* file → its table (or null) *)
let table (file : Json_value.t) : Json_value.t Fut.t =
  Fut.bind (load ()) (fun { files; _ } ->
      if not (Json_value.is_string file && Js.Tbl.mem files (Json_value.as_jstr file)) then Fut.return Json_value.null
      else begin
        let file = Json_value.as_jstr file in
        if not (Js.Tbl.mem described file) then Js.Tbl.replace described file (get_json (Jstr.append file (v ".json")));
        Js.Tbl.find described file
      end)

type package = { pname : Jstr.t; docs : Jstr.t; ctan : Jstr.t }

(* The names of the packages of TeX Live that are not those on CTAN *)
let ctan_name = function "base" -> "latex-base" | "tools" -> "latex-tools" | "graphics" -> "latex-graphics" | n -> n
let latex = { pname = v "LaTeX"; docs = v "https://texdoc.org/pkg/latex2e"; ctan = v "https://ctan.org/pkg/latex2e-help-texinfo" }

let uri x = Js_error.get (Uri.encode_component x)
let ext_re = Js.re {|\.(sty|cls|code\.tex|ltx|def)$|}
let sty_cls_re = Js.re {|\.(sty|cls)$|}

(* The package of a file of the distribution. Its documentation: texdoc
   finds that of a package or class by its name (array.sty, of tools), that
   of another file by its package's (tikz.code.tex, of pgf) *)
let package_for file : package Fut.t =
  if Js.Str.equal file (v "latex.ltx") then Fut.return latex
  else Fut.map (fun { package_of; _ } ->
      let stem = Js.replace ext_re ~by:"" file in
      let name = Option.value (Js.Tbl.find_opt package_of file) ~default:stem in
      let docs = if Js.test sty_cls_re file then stem else name in
      { pname = (if Js.Str.equal name (v "base") then v "LaTeX" else name);
        docs = Jstr.append (v "https://texdoc.org/pkg/") (uri docs);
        ctan = Jstr.append (v "https://ctan.org/pkg/") (uri (v (ctan_name (Jstr.to_string name)))) })
      (load ())

type hint = {
  name : Jstr.t;
  args : Json_value.t;
  text : Json_value.t;
  file : Json_value.t; (* null: none *)
  package : package option;
  suggest : Jstr.t list option;
  symbol : Json_value.t option; (* None: no such field (a package) *)
}

let symbols = shared (fun () -> Fut.map (fun t -> if Json_value.is_none t then Json_value.obj [] else t) (get_json (v "symbols.json")))

let providers = shared (fun () -> get_json (v "providers.json"))
let backslash_re = Js.re {|^\\|}
let providers_of name : Jstr.t list Fut.t =
  Fut.map (fun p -> let x = opt' p (Js.replace backslash_re ~by:"" name) in if Json_value.is_none x then [] else Json_value.to_jstr_list x)
    (providers ())

let args_text entry =
  if Json_value.is_array entry then Json_value.nth entry 0, Json_value.nth entry 1
  else Json_value.of_string "", (if Json_value.is_none entry then Json_value.of_string "" else entry)

(* The first of the tables (names, or undefined) describing bare *)
let rec first_entry kind bare = function
  | [] -> Fut.return (Json_value.null, Json_value.null)
  | t :: rest ->
    if not (Json_value.truthy t) then first_entry kind bare rest
    else Fut.bind (table t) (fun tbl ->
        let entry = opt' (opt tbl kind) bare in
        if Json_value.truthy entry then Fut.return (entry, t) else first_entry kind bare rest)

(* An undefined command: the packages to load for it. None when one of them
   is loaded (the command is defined only in an environment, or later). *)
let suggestion bare where : hint option Fut.or_error =
  let* names = Fut.map (fun x -> Ok x) (providers_of bare) in
  let* answers =
    let asks = List.map where.loaded names in
    let rec all acc = function [] -> ok (List.rev acc) | f :: rest -> let* x = f in all (x :: acc) rest in
    all [] asks in
  if List.is_empty names || List.exists Fun.id answers then ok None
  else begin
    let* local = Fut.map (fun t -> Ok t) (load ()) in
    let candidates =
      List.map (fun n -> Json_value.of_jstr (Jstr.append n (v ".sty"))) names
      @ [ opt' (Json_value.get local.local "commands") bare; Json_value.of_string "latex.ltx" ] in
    let* entry, _ = Fut.map (fun x -> Ok x) (first_entry "commands" bare candidates) in
    let args, text = args_text entry in
    let first = List.hd names in
    let* pkg = Fut.map (fun x -> Ok x) (package_for (Jstr.append first (v ".sty"))) in
    let* symbols = Fut.map (fun x -> Ok x) (symbols ()) in
    ok (Some { name = Jstr.append (v "\\") bare; args; text; file = Json_value.null; package = Some { pkg with pname = first };
               suggest = Some names; symbol = Some (Json_value.get' symbols bare) })
  end

let hint_for ?(kind = "commands") name (where : where option) : hint option Fut.or_error =
  let commands = kind = "commands" in
  let bare = if commands then Js.replace backslash_re ~by:"" name else name in
  let path = match where with Some w -> w.path | None -> Jstr.empty in
  let prefix = v "bundle://" in
  let file = if Jstr.starts_with ~prefix path then Json_value.of_jstr (Jstr.slice ~start:(Jstr.length prefix) path) else Json_value.null in
  (* The tables where it is described: that of its file, else as LaTeX or
     the engine have it (a class or package redefining a command of LaTeX
     does the same thing). Not those of LaTeX for a command of the project.
     Where the definition is not known (path '?': \draw is defined only in
     a tikzpicture; no engine), that of the package defining it where it is
     (local.json). *)
  let* tables = Fut.map (fun x -> Ok x) (load ()) in
  let local = opt' (Json_value.get tables.local kind) bare in
  let* suggested = match where with
    | Some w when w.undefined && commands -> suggestion bare w
    | _ -> ok None in
  match suggested with
  | Some h -> ok (Some h)
  | None ->
    let s = Json_value.of_string in
    let primitive = match where with Some w -> w.primitive | None -> false in
    let order =
      if not (Json_value.equal file Json_value.null) then [ file; s "latex.ltx"; s "primitives" ]
      else if Js.Str.equal path (v "?") then [ local ]
      else if not (Jstr.is_empty path) then []
      else if primitive then [ s "primitives"; s "latex.ltx" ]
      else [ s "latex.ltx"; s "primitives" ] in
    let order = if Option.is_none where then order @ [ local ] else order in
    let* entry, found = Fut.map (fun x -> Ok x) (first_entry kind bare order) in
    let file = if Json_value.equal file Json_value.null && Json_value.equal found local && Json_value.truthy local then local else file in
    let* pkg =
      if Json_value.truthy file then Fut.map (fun p -> Ok (Some p)) (package_for (text file))
      else ok (if Json_value.equal found (s "latex.ltx") && not primitive then Some latex else None) in
    if not (Json_value.truthy entry) && Option.is_none pkg then ok None
    else begin
      let* symbol =
        if commands then Fut.map (fun t -> Ok (Json_value.get' t bare)) (symbols ()) else ok Json_value.undefined in
      let args, text = args_text entry in
      ok (Some { name = (if commands then Jstr.append (v "\\") bare else Jstr.concat [ v "\\begin{"; bare; v "}" ]);
                 args; text; file; package = pkg; suggest = None; symbol = Some symbol })
    end

let descriptions = shared (fun () -> get_json (v "packages.desc.json"))

let package_hint ?(kind = "package") name : hint Fut.t =
  let cls = kind = "class" in
  Fut.bind (package_for (Jstr.append name (v (if cls then ".cls" else ".sty")))) (fun pkg ->
      Fut.map (fun d ->
          let t = opt' (opt d (if cls then "classes" else "packages")) name in
          { name = Jstr.empty; args = Json_value.of_string ""; text = (if Json_value.is_none t then Json_value.of_string "" else t);
            file = Json_value.null; package = Some pkg; suggest = None; symbol = None })
        (descriptions ()))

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
