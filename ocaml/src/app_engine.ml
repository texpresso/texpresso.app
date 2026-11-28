(* (A port of a section of the script of index.html.) *)

open Brr
open App

(* The engine a document asks for: "% !TEX program = lualatex" (or
   TS-program, of TeXShop) in its first lines, else None *)
let magic_re = lazy (Js.re ~flags:"im" {|^%\s*!TEX\s+(?:TS-)?program\s*=\s*(\w+)|})
let newline = Jstr.v "\n"
let magic_engine text =
  (* (its first 20 lines: text.split('\n', 20).join('\n')) *)
  let rec cut n from =
    let i = Js.Str.index_of text newline from in
    if i < 0 then text else if n = 1 then Js.Str.slice text 0 i else cut (n - 1) (i + 1) in
  match Js.exec (Lazy.force magic_re) (cut 20 0) with
  | None -> None
  | Some m ->
    match Jstr.to_string (Js.Str.lower (Option.get (Js.group m 1))) with
    | "lualatex" | "luatex" -> Some (v "luatex")
    | "xelatex" | "xetex" -> Some (v "xetex")
    | _ -> None

(* In the error messages of the log ("! ..." and the lines after it): the
   commands or the words of the packages that need an engine *)
let needs = function
  | "luatex" -> lazy (Js.re ~flags:"i" {|\\(?:directlua|luaexec|luadirect|luaescapestring|latelua|luafunction)\b|LuaTeX is required|requires LuaTeX|(?:works|runs) only (?:with|under) LuaTeX|only (?:works|runs) (?:with|under) LuaTeX|with LuaLaTeX|})
  | _ -> lazy (Js.re ~flags:"i" {|\\XeTeX[a-zA-Z]+|XeTeX is required|requires XeTeX|(?:works|runs) only (?:with|under) XeTeX|only (?:works|runs) (?:with|under) XeTeX|with XeLaTeX|})
let needs_luatex = needs "luatex" and needs_xetex = needs "xetex"
let error_block_re = lazy (Js.re ~flags:"gm" {|^! .*(?:\n.+){0,8}|})

(* The bytes of the first 20 lines of a file (64 KB at most): where its
   magic comment is, not the whole file decoded *)
let head_bytes data =
  let n = Int.min (Brr.Tarray.length data) 65536 in
  let rec go k lines =
    if k >= n then k
    else if Js.byte data k = 10 then (if lines = 1 then k else go (k + 1) (lines - 1))
    else go (k + 1) lines in
  Brr.Tarray.sub ~start:0 ~stop:(go 0 20) data

let fix_dismissed = ref false
let set_jstr k x e = El.set_prop (El.Prop.jstr (v k)) x e

type suggestion = { engine : Jstr.t; why : Jstr.t }

(* The engine the errors of the log ask for, by engine: kept while the log
   is the same (version of the output) *)
let log_needs : (int * Jstr.t * suggestion option) ref = ref (-1, Jstr.empty, None)

let suggestion () =
  let engine = App.engine () in
  let other = if Js.Str.equal engine (v "xetex") then v "luatex" else v "xetex" in
  if !fix_dismissed || not (List.exists (Js.Str.equal other) (engines ())) then None
  else begin
    let magic = match main () with
      | Some main when not (Jstr.is_empty main) ->
        Option.bind (file main) (fun data -> Option.map (fun e -> main, e) (magic_engine (decode (head_bytes data))))
      | _ -> None in
    match magic with
    | Some (main, e) when Js.Str.equal e other ->
      Some { engine = other; why = Jstr.append main (v " asks for it (% !TEX program)") }
    | _ ->
      match !log_needs with
      | version, e, found when version = App.log.version && Js.Str.equal e other -> found
      | _ ->
        let re = Lazy.force (if Js.Str.equal other (v "luatex") then needs_luatex else needs_xetex) in
        let found = List.find_map (fun block ->
            let block = Option.get (Js.group block 0) in
            Option.map (fun m ->
                { engine = other;
                  why = Jstr.concat [ Jstr.trim (Option.get (Js.group m 0)); v " in an error, which ";
                                      engine_title engine; v " does not know" ] })
              (Js.exec re block))
            (Array.to_list (Js.match_all (Lazy.force error_block_re) (decode (log_shown ())))) in
        log_needs := (App.log.version, other, found);
        found
  end

let rec show_fix () =
  let fix = suggestion () in
  let menu = el "engine-menu" in
  El.set_class (v "suggest") (Option.is_some fix) menu;
  set_jstr "title" (match fix with
      | Some f -> Jstr.append (v "This document seems to need ") (engine_title f.engine)
      | None -> Jstr.empty) menu;
  let problems = el "problems" in
  Option.iter El.remove (Dom.query problems ".engine-fix");
  match fix with
  | None -> ()
  | Some fix ->
    Option.iter El.remove (Dom.query problems ".empty");
    let li = Dom.el "li" in
    set_jstr "className" (v "engine-fix info") li;
    set_jstr "innerHTML" (v "<span class=\"sev\">ⓘ</span><span class=\"msg\"></span>\
                             <button class=\"switch\"></button><button class=\"icon\" title=\"Not now\">✕</button>") li;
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
      Menubar.Item { label = engine_title name; action = Some (fun () -> if not (Js.Str.equal name engine) then change_engine name);
                     shortcut = None; checked = Some (Js.Str.equal name engine); radio = true;
                     disabled = not (List.exists (Js.Str.equal name) engines); hidden = false; submenu = None })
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
                       | Some f when not (Jstr.is_empty f) && not (is_main f) ->
                         Jstr.append f (v ", ")
                       | _ -> Jstr.empty);
                      v "line "; v (string_of_int line); v ")" ]
      | _ -> Jstr.empty in
    Some (Jstr.append p.message where)

(* The problems and outputs below, shown or collapsed (the button and the menu) *)
let toggle_bottom () =
  let bottom = el "bottom" in
  let collapsed = not (El.class' (v "collapsed") bottom) in
  El.set_class (v "collapsed") collapsed bottom;
  Dom.set_text (el "toggle-bottom") (v (if collapsed then "▴" else "▾"))

(* Another main file, which asks for the other engine (% !TEX program):
   the project takes it, and the page opens again with it *)
let main_changed () =
  match main () with
  | Some main when not (Jstr.is_empty main) ->
    (match Option.bind (file main) (fun data -> magic_engine (decode data)) with
     | Some e when not (Js.Str.equal e (App.engine ())) && List.exists (Js.Str.equal e) (engines ()) ->
       ignore (App_projects.use_engine e
                 (Jstr.concat [ main; v " asks for "; engine_title e; v " (% !TEX program): it is compiled with it. Without the line, the engine menu chooses." ]))
     | _ -> ())
  | _ -> ()

let setup () =
  Dom.on' (el "engine-pause") Ev.click (fun _ -> pause_engine (not (engine_paused ())));
  Project.on_change (project ()) (fun (change : Project.change) -> if change.main_changed then main_changed ());
  let engine = App.engine () in
  ignore (Menubar.create ~f10:false (el "engine-menu")
            [ { label = engine_title engine;
                title = Some (Jstr.append (engine_title engine)
                                (v ": the engine of this project (a line % !TEX program = ... of the main file chooses it when the project opens)"));
                items = (fun () -> Menubar.Heading (v "Engine") :: items ()) } ]);
  let tabs = Dom.query_all (G.document |> Document.body) "#bottom .tab" in
  List.iter (fun tab ->
      Dom.on' tab Ev.click (fun _ ->
          List.iter (fun t -> El.set_class (v "active") (t == tab) t) (Dom.query_all (Document.body G.document) "#bottom .tab");
          let shown = Dom.data tab "tab" in
          let is s = match shown with Some t -> Js.Str.equal t (v s) | None -> false in
          set_hidden (el "problems") (not (is "problems"));
          set_hidden (el "stdout") (not (is "stdout"));
          El.set_class (v "collapsed") false (el "bottom");
          Dom.set_text (el "toggle-bottom") (v "▾")))
    tabs;
  Dom.on' (el "toggle-bottom") Ev.click (fun _ -> toggle_bottom ())
