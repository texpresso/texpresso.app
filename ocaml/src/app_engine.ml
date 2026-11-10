(* The engine: a menu in the header, and the other engine offered when the
   document seems to need it: its main file asks for it (a magic comment),
   or the errors of TeX are those of the other engine. Also: the files of
   the project as TeX names them, the first error, the tabs of the bottom
   pane.

   (A port of a section of the script of index.html.) *)

open Brr
open App

(* The engine a document asks for: "% !TEX program = lualatex" (or
   TS-program, of TeXShop) in its first lines, else None *)
let magic_re = lazy (Js.re ~flags:"im" {|^%\s*!TEX\s+(?:TS-)?program\s*=\s*(\w+)|})
let magic_engine text =
  let first = Jv.call (Jv.call (Jv.of_jstr text) "split" [| Jv.of_string "\n"; Jv.of_int 20 |]) "join" [| Jv.of_string "\n" |] in
  match Js.exec (Lazy.force magic_re) (Jv.to_jstr first) with
  | None -> None
  | Some m ->
    match Jstr.to_string (Js.Str.lower (Option.get (Js.group m 1))) with
    | "lualatex" | "luatex" -> Some (v "luatex")
    | "xelatex" | "xetex" -> Some (v "xetex")
    | _ -> None

(* A file of the project (or a value of a test) as text *)
let text_of_data data =
  if Jv.typeof data = v "string" then Jv.to_jstr data
  else if Jv.instanceof data ~cons:(Jv.get Jv.global "Uint8Array") then decode data
  else str (if Jv.is_none data then Jv.of_string "" else data)

(* In the error messages of the log ("! ..." and the lines after it): the
   commands or the words of the packages that need an engine *)
let needs = function
  | "luatex" -> lazy (Js.re ~flags:"i" {|\\(?:directlua|luaexec|luadirect|luaescapestring|latelua|luafunction)\b|LuaTeX is required|requires LuaTeX|(?:works|runs) only (?:with|under) LuaTeX|only (?:works|runs) (?:with|under) LuaTeX|with LuaLaTeX|})
  | _ -> lazy (Js.re ~flags:"i" {|\\XeTeX[a-zA-Z]+|XeTeX is required|requires XeTeX|(?:works|runs) only (?:with|under) XeTeX|only (?:works|runs) (?:with|under) XeTeX|with XeLaTeX|})
let needs_luatex = needs "luatex" and needs_xetex = needs "xetex"
let error_block_re = lazy (Js.re ~flags:"gm" {|^! .*(?:\n.+){0,8}|})

let fix_dismissed = ref false

type suggestion = { engine : Jstr.t; why : Jstr.t }

let suggestion () =
  let engine = App.engine () in
  let other = if Jstr.equal engine (v "xetex") then v "luatex" else v "xetex" in
  if !fix_dismissed || not (List.exists (Jstr.equal other) (engines ())) then None
  else begin
    let p = project () in
    let main = Jv.get p "main" in
    let data = if Js.truthy main then Jv.call (files ()) "get" [| main |] else main in
    if not (Jv.is_undefined data) && (match magic_engine (text_of_data data) with Some e -> Jstr.equal e other | None -> false)
    then Some { engine = other; why = Jstr.append (str main) (v " asks for it (% !TEX program)") }
    else
      let re = Lazy.force (if Jstr.equal other (v "luatex") then needs_luatex else needs_xetex) in
      List.find_map (fun block ->
          let block = Option.get (Js.group block 0) in
          Option.map (fun m ->
              { engine = other;
                why = Jstr.concat [ Jstr.trim (Option.get (Js.group m 0)); v " in an error, which ";
                                    engine_title engine; v " does not know" ] })
            (Js.exec re block))
        (Array.to_list (Js.match_all (Lazy.force error_block_re) (decode (log_shown ()))))
  end

let rec show_fix () =
  let fix = suggestion () in
  let menu = el "engine-menu" in
  El.set_class (v "suggest") (fix <> None) menu;
  Dom.set_prop menu "title" (Jv.of_jstr (match fix with
      | Some f -> Jstr.append (v "This document seems to need ") (engine_title f.engine)
      | None -> Jstr.empty));
  let problems = el "problems" in
  Option.iter El.remove (Dom.query problems ".engine-fix");
  match fix with
  | None -> ()
  | Some fix ->
    Option.iter El.remove (Dom.query problems ".empty");
    let li = Dom.el "li" in
    Dom.set_prop li "className" (Jv.of_string "engine-fix info");
    Dom.set_prop li "innerHTML" (Jv.of_string "<span class=\"sev\">ⓘ</span><span class=\"msg\"></span>\
                                               <button class=\"switch\"></button><button class=\"icon\" title=\"Not now\">✕</button>");
    let q sel = Option.get (Dom.query li sel) in
    let title = engine_title fix.engine in
    Dom.set_text (q ".msg") (Jstr.concat [ v "This document seems to need "; title; v ": "; fix.why; v "." ]);
    Dom.set_text (q ".switch") (Jstr.append (v "Switch to ") title);
    Dom.on' (q ".switch") Ev.click (fun _ -> change_engine fix.engine);
    Dom.on' (q ".icon") Ev.click (fun _ -> fix_dismissed := true; show_fix ());
    El.prepend_children problems [ li ]

let items () =
  let engine = App.engine () and engines = engines () in
  List.map (fun name ->
      Menubar.Item { label = engine_title name; action = Some (fun () -> if not (Jstr.equal name engine) then change_engine name);
                     shortcut = None; checked = Some (Jstr.equal name engine);
                     disabled = not (List.exists (Jstr.equal name) engines); hidden = false; submenu = None })
    (engine_names ())

(* File names as TeX opened them: "chapter" for "chapter.tex" *)
let project_file name =
  if has_file name then name
  else
    match List.find_opt (fun ext -> has_file (Jstr.append name (v ext))) [ ".tex"; ".sty"; ".cls"; ".bib" ] with
    | Some ext -> Jstr.append name (v ext)
    | None -> name

(* The first error of the problems, and where *)
let first_error () =
  match List.find_opt (fun (_, (p : Diagnostics.problem)) -> p.severity = Error) !problems with
  | None -> None
  | Some (_, p) ->
    let where = match p.line with
      | Some line when line <> 0 ->
        Jstr.concat [ v " (";
                      (match p.file with
                       | Some f when not (Jstr.is_empty f) && not (Jv.strict_equal (Jv.of_jstr f) (Jv.get (project ()) "main")) ->
                         Jstr.append f (v ", ")
                       | _ -> Jstr.empty);
                      v "line "; v (string_of_int line); v ")" ]
      | _ -> Jstr.empty in
    Some (Jstr.append p.message where)

let setup () =
  let engine = App.engine () in
  ignore (Menubar.create ~f10:false (el "engine-menu")
            [ { label = engine_title engine;
                title = Some (Jstr.append (engine_title engine) (v ": the engine of this project"));
                items = (fun () -> Menubar.Heading (v "Engine") :: items ()) } ]);
  let tabs = Dom.query_all (G.document |> Document.body) "#bottom .tab" in
  List.iter (fun tab ->
      Dom.on' tab Ev.click (fun _ ->
          List.iter (fun t -> El.set_class (v "active") (t == tab) t) (Dom.query_all (Document.body G.document) "#bottom .tab");
          let shown = Dom.data tab "tab" in
          let is s = match shown with Some t -> Jstr.equal t (v s) | None -> false in
          Dom.set_prop (el "problems") "hidden" (Jv.of_bool (not (is "problems")));
          Dom.set_prop (el "stdout") "hidden" (Jv.of_bool (not (is "stdout")));
          El.set_class (v "collapsed") false (el "bottom");
          Dom.set_text (el "toggle-bottom") (v "▾")))
    tabs;
  Dom.on' (el "toggle-bottom") Ev.click (fun _ ->
      let collapsed = Jv.to_bool (Jv.call (Jv.get (El.to_jv (el "bottom")) "classList") "toggle" [| Jv.of_string "collapsed" |]) in
      Dom.set_text (el "toggle-bottom") (v (if collapsed then "▴" else "▾")))

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "magicEngine", Jv.callback ~arity:1 (fun t -> Js.nullable Jv.of_jstr (magic_engine (Jv.to_jstr t)));
    "textOfData", Jv.callback ~arity:1 (fun d -> Jv.of_jstr (text_of_data d));
    "showEngineFix", Jv.callback ~arity:1 (fun _ -> show_fix (); Jv.undefined);
    "engineItems", Jv.callback ~arity:1 (fun _ -> Jv.of_list Menubar.item_js (items ()));
    "projectFile", Jv.callback ~arity:1 (fun n -> if Js.truthy n then Jv.of_jstr (project_file (Jv.to_jstr n)) else n);
    "firstError", Jv.callback ~arity:1 (fun _ -> Js.nullable Jv.of_jstr (first_error ()));
  |]
