(* Hints on the commands, environments and packages: what they do, and the
   documentation of the package defining them (vendor/hints/, see its
   build.sh). The description of \frac and of align, defined in
   amsmath.sty, is in amsmath.sty.json ({ commands, environments }); those
   of LaTeX are in latex.ltx.json, the primitives of the engines in
   primitives.json; the packages and classes are described in
   packages.desc.json. The package of a file is its folder in TeX Live
   (packages.json), its documentation on texdoc.org and CTAN.

     hint_for name where kind: the hint of the control sequence name
       (\frac), or of the environment name (kind 'environments'), where
       { path, kind } it is defined, as the engine says (path: bundle://FILE
       for a file of the distribution, a file of the project, or none: the
       format; kind: macro or primitive), or None where it is not known.
       A command undefined where it is (where { path: '?', undefined: true,
       loaded }: loaded(package), a promise of whether the document loads
       it) gets the packages defining it (providers.json, the most used
       first) that the document does not load: suggest.
       The hint of a math symbol has its character (symbols.json): symbol.
     providers_of name: the packages defining the command
     symbols (): the characters of the math symbols, by name
     package_hint name kind: the hint of the package (or class) name
     hint_element hint: the hint shown, an element
     hover_hints hint_at delay: the hint of the control sequence or
       environment the mouse stays on (hint_at view target: a promise of a
       hint, or null; target, see hint_target_at)

   The tables (JSON), the where of the engine and the targets are values of
   JavaScript. Differences: a hint_at answering null (not a promise) gives
   no hint, where JavaScript throws (an unhandled rejection); the names of
   the properties of Object.prototype (\constructor) are looked up in the
   tables as JavaScript does, and fail for an undefined command, with
   another error.

   (A port of ui/hints.js.) *)

open Brr

let v = Jstr.v
let guard = Sync.guard
let ( let* ) = Sync.( let* )
let ok = Sync.ok
let text x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k
let opt' o k = if Jv.is_none o then Jv.undefined else Jv.get' o k

let base = lazy (Jv.new' (Jv.get Jv.global "URL") [| Jv.of_string (Js.url "vendor/hints/") |])

(* A file of vendor/hints/, as text or JSON, or null *)
let get name as_ : Jv.t Fut.t =
  let url = Jv.new' (Jv.get Jv.global "URL") [| Jv.of_jstr name; Lazy.force base |] in
  Fut.map (function Ok x -> x | Error _ -> Jv.null)
    (guard (fun () ->
         let* r = Sync.await_js (Jv.apply (Jv.get Jv.global "fetch") [| url |]) in
         if Js.truthy (Jv.get r "ok") then Sync.await_js (Jv.call r as_ [||]) else ok Jv.null))

(* (futures shared, as the promises of JavaScript: made once) *)
let shared f = let x = ref None in fun () -> match !x with Some fut -> fut | None -> let fut = f () in x := Some fut; fut

type tables = { files : unit Js.Tbl.t; package_of : Jstr.t Js.Tbl.t; local : Jv.t }

let load = shared (fun () ->
    let list = get (v "hints.lst") "text" and packages = get (v "packages.json") "json" and local = get (v "local.json") "json" in
    Fut.bind list (fun list -> Fut.bind packages (fun packages -> Fut.map (fun local ->
        let files = Js.Tbl.create 256 in
        List.iter (fun f -> if not (Jstr.is_empty f) then Js.Tbl.replace files f ())
          (Jstr.cuts ~sep:(v "\n") (if Jv.is_none list then Jstr.empty else Jv.to_jstr list));
        let package_of = Js.Tbl.create 1024 in
        let packages = if Jv.is_none packages then Jv.obj [||] else packages in
        List.iter (fun e ->
            let p = Jv.to_jstr (Jv.Jarray.get e 0) in
            List.iter (fun n -> Js.Tbl.replace package_of (Jv.to_jstr n) p) (Jv.to_list Fun.id (Jv.Jarray.get e 1)))
          (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| packages |]));
        { files; package_of; local = (if Jv.is_none local then Jv.obj [||] else local) })
        local)))

let described = Js.Tbl.create 64 (* file → its table (or null) *)
let table (file : Jv.t) : Jv.t Fut.t =
  Fut.bind (load ()) (fun { files; _ } ->
      if not (Jv.typeof file = v "string" && Js.Tbl.mem files (Jv.to_jstr file)) then Fut.return Jv.null
      else begin
        let file = Jv.to_jstr file in
        if not (Js.Tbl.mem described file) then Js.Tbl.replace described file (get (Jstr.append file (v ".json")) "json");
        Js.Tbl.find described file
      end)

type package = { pname : Jstr.t; docs : Jstr.t; ctan : Jstr.t }

(* The names of the packages of TeX Live that are not those on CTAN *)
let ctan_name = function "base" -> "latex-base" | "tools" -> "latex-tools" | "graphics" -> "latex-graphics" | n -> n
let latex = { pname = v "LaTeX"; docs = v "https://texdoc.org/pkg/latex2e"; ctan = v "https://ctan.org/pkg/latex2e-help-texinfo" }

let uri x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "encodeURIComponent") [| Jv.of_jstr x |])
let ext_re = Js.re {|\.(sty|cls|code\.tex|ltx|def)$|}
let sty_cls_re = Js.re {|\.(sty|cls)$|}

(* The package of a file of the distribution. Its documentation: texdoc
   finds that of a package or class by its name (array.sty, of tools), that
   of another file by its package's (tikz.code.tex, of pgf) *)
let package_for file : package Fut.t =
  if Jstr.equal file (v "latex.ltx") then Fut.return latex
  else Fut.map (fun { package_of; _ } ->
      let stem = Js.replace ext_re ~by:"" file in
      let name = Option.value (Js.Tbl.find_opt package_of file) ~default:stem in
      let docs = if Js.test sty_cls_re file then stem else name in
      { pname = (if Jstr.equal name (v "base") then v "LaTeX" else name);
        docs = Jstr.append (v "https://texdoc.org/pkg/") (uri docs);
        ctan = Jstr.append (v "https://ctan.org/pkg/") (uri (v (ctan_name (Jstr.to_string name)))) })
      (load ())

type hint = {
  name : Jstr.t;
  args : Jv.t;
  text : Jv.t;
  file : Jv.t; (* null: none *)
  package : package option;
  suggest : Jstr.t list option;
  symbol : Jv.t option; (* None: no such field (a package) *)
}

let symbols = shared (fun () -> Fut.map (fun t -> if Jv.is_none t then Jv.obj [||] else t) (get (v "symbols.json") "json"))

let providers = shared (fun () -> get (v "providers.json") "json")
let backslash_re = Js.re {|^\\|}
let providers_of name : Jv.t Fut.t =
  Fut.map (fun p -> let x = opt' p (Js.replace backslash_re ~by:"" name) in if Jv.is_none x then Jv.Jarray.create 0 else x)
    (providers ())

let args_text entry =
  if Jv.is_array entry then Jv.Jarray.get entry 0, Jv.Jarray.get entry 1
  else Jv.of_string "", (if Jv.is_none entry then Jv.of_string "" else entry)

(* The first of the tables (names, or undefined) describing bare *)
let rec first_entry kind bare = function
  | [] -> Fut.return (Jv.null, Jv.null)
  | t :: rest ->
    if not (Js.truthy t) then first_entry kind bare rest
    else Fut.bind (table t) (fun tbl ->
        let entry = opt' (opt tbl kind) bare in
        if Js.truthy entry then Fut.return (entry, t) else first_entry kind bare rest)

(* An undefined command: the packages to load for it. None when one of them
   is loaded (the command is defined only in an environment, or later). *)
let suggestion bare where : hint option Fut.or_error =
  let* names = Fut.map (fun x -> Ok x) (providers_of bare) in
  let names = Jv.to_list Jv.to_jstr names in
  let loaded = Jv.get where "loaded" in
  let* answers =
    let asks = List.map (fun p ->
        let a = if Jv.is_none loaded then Jv.undefined else Jv.apply loaded [| Jv.of_jstr p |] in
        if Jv.is_none a then ok Jv.false' else Sync.await_js (Jv.call (Jv.get Jv.global "Promise") "resolve" [| a |]))
        names in
    let rec all acc = function [] -> ok (List.rev acc) | f :: rest -> let* x = f in all (x :: acc) rest in
    all [] asks in
  if names = [] || List.exists Js.truthy answers then ok None
  else begin
    let* local = Fut.map (fun t -> Ok t) (load ()) in
    let candidates =
      List.map (fun n -> Jv.of_jstr (Jstr.append n (v ".sty"))) names
      @ [ opt' (Jv.get local.local "commands") bare; Jv.of_string "latex.ltx" ] in
    let* entry, _ = Fut.map (fun x -> Ok x) (first_entry "commands" bare candidates) in
    let args, text = args_text entry in
    let first = List.hd names in
    let* pkg = Fut.map (fun x -> Ok x) (package_for (Jstr.append first (v ".sty"))) in
    let* symbols = Fut.map (fun x -> Ok x) (symbols ()) in
    ok (Some { name = Jstr.append (v "\\") bare; args; text; file = Jv.null; package = Some { pkg with pname = first };
               suggest = Some names; symbol = Some (Jv.get' symbols bare) })
  end

let hint_for ?(kind = "commands") name where : hint option Fut.or_error =
  let commands = kind = "commands" in
  let bare = if commands then Js.replace backslash_re ~by:"" name else name in
  let path = let p = opt where "path" in if Jv.is_none p then Jstr.empty else text p in
  let prefix = v "bundle://" in
  let file = if Jstr.starts_with ~prefix path then Jv.of_jstr (Jstr.slice ~start:(Jstr.length prefix) path) else Jv.null in
  (* The tables where it is described: that of its file, else as LaTeX or
     the engine have it (a class or package redefining a command of LaTeX
     does the same thing). Not those of LaTeX for a command of the project.
     Where the definition is not known (path '?': \draw is defined only in
     a tikzpicture; no engine), that of the package defining it where it is
     (local.json). *)
  let* tables = Fut.map (fun x -> Ok x) (load ()) in
  let local = opt' (Jv.get tables.local kind) bare in
  let* suggested =
    if Js.truthy (opt where "undefined") && commands then suggestion bare where else ok None in
  match suggested with
  | Some h -> ok (Some h)
  | None ->
    let s = Jv.of_string in
    let primitive = Jv.strict_equal (opt where "kind") (s "primitive") in
    let order =
      if not (Jv.is_null file) then [ file; s "latex.ltx"; s "primitives" ]
      else if Jstr.equal path (v "?") then [ local ]
      else if not (Jstr.is_empty path) then []
      else if primitive then [ s "primitives"; s "latex.ltx" ]
      else [ s "latex.ltx"; s "primitives" ] in
    let order = if Jv.is_none where then order @ [ local ] else order in
    let* entry, found = Fut.map (fun x -> Ok x) (first_entry kind bare order) in
    let file = if Jv.is_null file && Jv.strict_equal found local && Js.truthy local then local else file in
    let* pkg =
      if Js.truthy file then Fut.map (fun p -> Ok (Some p)) (package_for (text file))
      else ok (if Jv.strict_equal found (s "latex.ltx") && not primitive then Some latex else None) in
    if not (Js.truthy entry) && pkg = None then ok None
    else begin
      let* symbol =
        if commands then Fut.map (fun t -> Ok (Jv.get' t bare)) (symbols ()) else ok Jv.undefined in
      let args, text = args_text entry in
      ok (Some { name = (if commands then Jstr.append (v "\\") bare else Jstr.concat [ v "\\begin{"; bare; v "}" ]);
                 args; text; file; package = pkg; suggest = None; symbol = Some symbol })
    end

let descriptions = shared (fun () -> get (v "packages.desc.json") "json")

let package_hint ?(kind = "package") name : hint Fut.t =
  let cls = kind = "class" in
  Fut.bind (package_for (Jstr.append name (v (if cls then ".cls" else ".sty")))) (fun pkg ->
      Fut.map (fun d ->
          let t = opt' (opt d (if cls then "classes" else "packages")) name in
          { name = Jstr.empty; args = Jv.of_string ""; text = (if Jv.is_none t then Jv.of_string "" else t);
            file = Jv.null; package = Some pkg; suggest = None; symbol = None })
        (descriptions ()))

(* Hints as objects of JavaScript, and back *)
let package_js p = Jv.obj [| "name", Jv.of_jstr p.pname; "docs", Jv.of_jstr p.docs; "ctan", Jv.of_jstr p.ctan |]
let hint_js h =
  Jv.obj (Array.concat [
      [| "name", Jv.of_jstr h.name; "args", h.args; "text", h.text; "file", h.file;
         "package", (match h.package with Some p -> package_js p | None -> Jv.null) |];
      (match h.suggest with Some s -> [| "suggest", Jv.of_list Jv.of_jstr s |] | None -> [||]);
      (match h.symbol with Some s -> [| "symbol", s |] | None -> [||]) ])
let hint_of_js o =
  let p = Jv.get o "package" in
  let s = Jv.get o "suggest" in
  { name = text (Jv.get o "name"); args = Jv.get o "args"; text = Jv.get o "text"; file = Jv.get o "file";
    package = (if Js.truthy p then Some { pname = text (Jv.get p "name"); docs = text (Jv.get p "docs"); ctan = text (Jv.get p "ctan") }
               else None);
    suggest = (if Js.truthy s then Some (Jv.to_list text s) else None);
    symbol = Some (Jv.get o "symbol") }

let word_re = Js.re {|^\w|}

let child parent ?cls tag =
  let e = Dom.el ?cls tag in
  El.append_children parent [ e ];
  e

let hint_element h =
  let box = Dom.el ~cls:"tex-hint" "div" in
  let symbol = match h.symbol with Some s -> s | None -> Jv.undefined in
  if not (Jstr.is_empty h.name) && (Js.truthy h.text || Js.truthy h.args || Js.truthy symbol) then begin
    let head = child box ~cls:"tex-hint-head" "div" in
    if Js.truthy symbol then Jv.set (El.to_jv (child head ~cls:"tex-hint-symbol" "span")) "textContent" symbol;
    let args = text h.args in
    Dom.set_text (child head "code") (Jstr.concat [ h.name; (if Js.test word_re args then v " " else Jstr.empty); args ])
  end;
  (* (the description of a symbol that is only the symbol: shown once) *)
  if Js.truthy h.text && not (Jv.strict_equal h.text symbol) then Jv.set (El.to_jv (child box "p")) "textContent" h.text;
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
        List.iter (fun (k, x) -> Jv.set (El.to_jv a) k (Jv.of_jstr x))
          [ "href", href; "target", v "_blank"; "rel", v "noopener"; "textContent", v label ];
        a in
      El.append_children links [ El.txt (Jstr.append pkg.pname (v ": ")); link pkg.docs "documentation"; El.txt (v " · ");
                                 link pkg.ctan "CTAN" ])
    h.package;
  box

(* What a hint is about at pos: a control sequence (from: on the
   backslash), or the name of an environment *)
type target = { from : int; to_ : int; environment : Jstr.t option }

let target_js t =
  Jv.obj (Array.append [| "from", Jv.of_int t.from; "to", Jv.of_int t.to_ |]
            (match t.environment with Some e -> [| "environment", Jv.of_jstr e |] | None -> [||]))

(* (flag g, for matchAll, which leaves their lastIndex alone) *)
let environment_re = Js.re ~flags:"g" {|\\(?:begin|end)\{([^{}\s]+)\}|}
let control_re = Js.re ~flags:"gu" {|\\(?:[\p{L}@]+|[^\p{L}\s])|}

let hint_target_at state pos =
  let line = Jv.call (Jv.get state "doc") "lineAt" [| Jv.of_int pos |] in
  let line_from = Jv.to_int (Jv.get line "from") and line_text = Jv.to_jstr (Jv.get line "text") in
  let col = pos - line_from in
  let index m = Jv.to_int (Jv.get (Regexp.Result.to_jv m) "index") in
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
  view : Jv.t;
  mutable timer : int;
  mutable shown : (El.t * target) option;
  mutable asked : int;
}

let hover_hints ?(delay = 1000) (hint_at : Jv.t -> Jv.t -> Jv.t) =
  let contains box node = Jv.to_bool (Jv.call (El.to_jv box) "contains" [| node |]) in
  let hide h =
    G.stop_timer h.timer;
    h.asked <- h.asked + 1;
    Option.iter (fun (box, _) -> El.remove box) h.shown;
    h.shown <- None in
  let ask h cs =
    h.asked <- h.asked + 1;
    let asked = h.asked in
    let answer = hint_at h.view (target_js cs) in
    let hint =
      if Jv.is_none answer then Fut.return Jv.null
      else Fut.map (function Ok x -> x | Error _ -> Jv.null)
          (Sync.await_js (Jv.call (Jv.get Jv.global "Promise") "resolve" [| answer |])) in
    Fut.await hint (fun hint ->
        if asked = h.asked && Js.truthy hint then begin
          let start = Jv.call h.view "coordsAtPos" [| Jv.of_int cs.from |] in
          if Js.truthy start then begin
            let box = hint_element (hint_of_js hint) in
            El.set_class (v "tex-hint-hover") true box;
            Dom.on' box Ev.mouseleave (fun e ->
                let related = Jv.get (Ev.to_jv e) "relatedTarget" in
                if not (Jv.to_bool (Jv.call (Jv.get h.view "contentDOM") "contains" [| related |])) then hide h);
            El.append_children (Document.body G.document) [ box ];
            let width = Jv.to_float (Dom.get_prop box "offsetWidth") and height = Jv.to_float (Dom.get_prop box "offsetHeight") in
            let f k = Jv.to_float (Jv.get start k) in
            let left = Float.max 8. (Float.min (f "left") (Dom.inner_width () -. width -. 8.)) in
            let top = if f "bottom" +. height +. 8. < Dom.inner_height () then f "bottom" +. 2. else f "top" -. height -. 2. in
            Dom.style box "left" (Dom.px left);
            Dom.style box "top" (Dom.px (Float.max 8. top));
            h.shown <- Some (box, cs)
          end
        end) in
  let move h e =
    let ev = Ev.to_jv e in
    match h.shown with
    | Some (box, _) when contains box (Jv.get ev "target") -> ()
    | _ ->
      G.stop_timer h.timer;
      let pos = Jv.call h.view "posAtCoords" [| Jv.obj [| "x", Jv.get ev "clientX"; "y", Jv.get ev "clientY" |]; Jv.false' |] in
      let cs = if Jv.is_null pos then None else hint_target_at (Jv.get h.view "state") (Jv.to_int pos) in
      (match h.shown, cs with
       | Some (_, shown), Some cs when cs.from = shown.from -> ()
       | Some _, _ -> hide h
       | None, _ -> ());
      match cs with
      | Some cs when h.shown = None && not (Js.truthy (Jv.get ev "buttons")) ->
        h.timer <- G.set_timeout ~ms:delay (fun () -> ask h cs)
      | _ -> () in
  let view_plugin = Cm.get "ViewPlugin" in
  let spec = ref Jv.undefined in
  let cls = Jv.callback ~arity:1 (fun view ->
      let h = { view; timer = 0; shown = None; asked = 0 } in
      Jv.obj [| "_ml", Jv.repr h;
                "update", Jv.callback ~arity:1 (fun u ->
                    if Js.truthy (Jv.get u "docChanged") || Js.truthy (Jv.get u "viewportChanged") then hide h;
                    Jv.undefined);
                "destroy", Jv.callback ~arity:1 (fun _ -> hide h; Jv.undefined) |]) in
  (* (handlers of the plugin: its instance, from the view) *)
  let handler f = Jv.callback ~arity:2 (fun e view ->
      let p = Jv.call view "plugin" [| !spec |] in
      if not (Jv.is_none p) then f (Obj.magic (Jv.get p "_ml") : hover) e;
      Jv.undefined) in
  spec := Jv.call view_plugin "fromClass" [| cls; Jv.obj [| "eventHandlers", Jv.obj [|
      "mousemove", handler (fun h e -> move h (Ev.of_jv e));
      "mouseleave", handler (fun h e ->
          match h.shown with
          | Some (box, _) when contains box (Jv.get e "relatedTarget") -> ()
          | _ -> hide h);
      "mousedown", handler (fun h _ -> hide h);
      "keydown", handler (fun h _ -> hide h);
      "wheel", handler (fun h _ -> hide h) |] |] |];
  !spec

let exports =
  let promise ok f = Fut.to_promise ~ok (guard f) in
  let plain ok f = Fut.to_promise ~ok (Fut.map (fun x -> Ok x) (f ())) in
  Jv.obj [|
    "hintFor", Jv.callback ~arity:3 (fun name where kind ->
        let kind = if Jv.is_undefined kind then "commands" else Jv.to_string kind in
        promise (function Some h -> hint_js h | None -> Jv.null) (fun () -> hint_for ~kind (text name) where));
    "symbols", Jv.callback ~arity:1 (fun _ -> plain Fun.id symbols);
    "providersOf", Jv.callback ~arity:1 (fun name -> plain Fun.id (fun () -> providers_of (text name)));
    "packageHint", Jv.callback ~arity:2 (fun name kind ->
        let kind = if Jv.is_undefined kind then "package" else Jv.to_string kind in
        plain hint_js (fun () -> package_hint ~kind (text name)));
    "hintElement", Jv.callback ~arity:1 (fun h -> El.to_jv (hint_element (hint_of_js h)));
    "hintTargetAt", Jv.callback ~arity:2 (fun state pos ->
        match hint_target_at state (Jv.to_int pos) with Some t -> target_js t | None -> Jv.null);
    "hoverHints", Jv.callback ~arity:2 (fun hint_at delay ->
        let delay = if Jv.is_undefined delay then 1000 else Jv.to_int delay in
        hover_hints ~delay (fun view target -> Jv.apply hint_at [| view; target |]));
  |]
