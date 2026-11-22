(* The tables of the hints (vendor/hints/, see its build.sh): what the
   commands, environments and packages do, the documentation of the
   packages defining them; read by the app (hints.ml, which shows them) and
   the VS Code extension (its hover and completion). The tables are read by
   a reader the app's page fetches with, the extension sets its own (from
   its files). (A port of ui/hints.js.) *)

open Brr

let v = Jstr.v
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

(* (the app's page fetches them: hints.ml; the VS Code extension reads its
   files) *)
let reader : (Jstr.t -> Jstr.t option Fut.t) ref = ref (fun _ -> Fut.return None)
let set_reader f = reader := f

(* A file of vendor/hints/, as text or JSON, or none (null) *)
let get_text name = !reader name
let get_json name =
  Fut.map (function Some t -> Option.value (Json_value.parse t) ~default:Json_value.null | None -> Json_value.null) (get_text name)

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

