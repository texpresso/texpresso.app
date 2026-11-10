(* The settings (the ⚙ dialog): the theme, the keys of vim, the form that
   shows the settings and applies them at a change, the provider of AI
   assistance, the bundle and the engine of the project.

   (A port of a section of the script of index.html; the place of the
   cursor in the preview, at its end, stays in the script for now.) *)

open Brr
open App

let ( let* ) = Sync.( let* )
let ok = Sync.ok

let s () = settings ()
let setting k = Jv.get (s ()) k
let save_settings () = ignore (call "saveSettings" [||])
let is_dark () = Js.truthy (call "isDark" [||])
let form () = Option.get (Dom.query (el "settings-dialog") "form")
let field name = Jv.get (El.to_jv (form ())) name
let checked f = Js.truthy (Jv.get f "checked")
let set_checked f b = Jv.set f "checked" (Jv.of_bool b)
let value f = Jv.get f "value"
let trimmed f = Jv.of_jstr (Jstr.trim (Jv.to_jstr (value f)))
let option ?value text = match value with
  | Some v -> Jv.new' (Jv.get Jv.global "Option") [| text; v |]
  | None -> Jv.new' (Jv.get Jv.global "Option") [| text |]
let replace_children e children = ignore (Jv.call (El.to_jv e) "replaceChildren" (Array.of_list children))
let strict = Jv.strict_equal

let set_theme () =
  let dark = is_dark () in
  let root = Jv.get (Jv.get Jv.global "document") "documentElement" in
  Jv.set (Jv.get root "dataset") "theme" (Jv.of_string (if dark then "dark" else "light"));
  Jv.set (Jv.call (Jv.get Jv.global "document") "querySelector" [| Jv.of_string "meta[name=theme-color]" |])
    "content" (Jv.of_string (if dark then "#1c1d20" else "#ffffff"));
  ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [|
      "effects", Jv.call (get "editorTheme") "reconfigure" [| (if dark then Cm.get "oneDark" else Jv.of_list Fun.id []) |] |] |]);
  ignore (call "pageColors" [||])

(* Vim keys (vendor/codemirror/vim.js, loaded the first time they are
   turned on), before the other keys of the editor. :w saves the edits. *)
let keys = ref (Jv.of_list Fun.id [])
let vim_module = ref None

(* u, Ctrl-R, :undo and :redo use the history of CodeMirror, which the files
   of a shared project do not have (their undo history is a Y.UndoManager,
   see collab.ml): there, those of the keys (Ctrl-Z), as the Edit menu
   does *)
let vim_undo_set = ref false
let vim_shared_undo m =
  let cm = Jv.call m "getCM" [| editor () |] in
  let commands = if Jv.is_none cm then Jv.undefined else Jv.get (Jv.get cm "constructor") "commands" in
  if not (!vim_undo_set || not (Js.truthy commands)) then begin
    vim_undo_set := true;
    let undo = Jv.get commands "undo" and redo = Jv.get commands "redo" in
    let shared_file () =
      let path = get "openPath" in
      Js.truthy path && Js.truthy (Jv.call (get "stateTexts") "get" [| path |]) in
    let run_key ks = call "runKey" [| Jv.of_list Jv.of_string ks |] in
    Jv.set commands "undo" (Jv.callback ~arity:1 (fun cm ->
        if shared_file () then run_key [ "Mod-z" ] else Jv.apply undo [| cm |]));
    Jv.set commands "redo" (Jv.callback ~arity:1 (fun cm ->
        if shared_file () then run_key [ "Mod-y"; "Mod-Shift-z"; "Ctrl-Shift-z" ] else Jv.apply redo [| cm |]))
  end

let set_keys () : unit Fut.t =
  let loaded =
    if Js.truthy (setting "vim") && !vim_module = None then
      Fut.map (function
          | Ok m ->
            vim_module := Some m;
            ignore (Jv.call (Jv.get m "Vim") "defineEx" [| Jv.of_string "write"; Jv.of_string "w"; Jv.callback ~arity:1 (fun _ ->
                save_edits ();
                ignore (Jv.call (project ()) "flush" [||]);
                notify (v "Saved.");
                Jv.undefined) |]);
            true
          | Error err ->
            Console.warn [ Jv.repr err ];
            ignore (call "notify" [| Jv.of_string "Vim keys could not be loaded: check the connection."; Jv.true' |]);
            false)
        (Sync.await_js (Js.import' (Jv.of_string "vendor/codemirror/vim.js")))
    else Fut.return true in
  Fut.map (fun go ->
      if go then begin
        let vim = Js.truthy (setting "vim") in
        keys := (if vim then
                   let m = Option.get !vim_module in
                   Jv.call (Cm.get "Prec") "highest" [| Jv.call m "vim" [| Jv.obj [| "status", Jv.true' |] |] |]
                 else Jv.of_list Fun.id []);
        ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [| "effects", Jv.call (get "editorKeys") "reconfigure" [| !keys |] |] |]);
        if vim then vim_shared_undo (Option.get !vim_module)
      end)
    loaded

(* The form shows the settings (it applies them all at a change) *)

(* Licenses whose works come with their sources *)
let copyleft = Js.re "GPL|MPL|EPL|EUPL|CC-BY-SA|OFL"

let spell_mode () = call "spellMode" [||]
let spell_langs_enabled () =
  let custom = not (strict (spell_mode ()) (Jv.of_string "custom")) in
  List.iter (fun i -> Dom.set_prop i "disabled" (Jv.of_bool custom)) (Dom.query_all (el "spell-langs") "input")

let spell_langs () = let l = setting "spellLangs" in if Jv.is_none l then Jv.of_list Fun.id [] else l
let includes a x = Jv.to_bool (Jv.call a "includes" [| x |])

let ai_status ?(error = false) text =
  Dom.set_text (el "ai-status") text;
  El.set_class (v "error") error (el "ai-status")

(* AI assistance on or off (Settings): its tab in the panel, its button in
   the sidebar *)
let enable_ai () =
  let enabled = Js.truthy (Jv.get (Jv.get (settings ()) "ai") "enabled") in
  Option.iter (fun (p : Feedback.panel) -> p.enable "ai" enabled) !the_panel;
  El.set_class (v "ai") enabled (Document.body G.document);
  Dom.set_prop (el "ai-sidebar") "hidden" (Jv.of_bool (not enabled));
  Dom.set_prop (el "feedback-box") "hidden" (Jv.of_bool (not (Js.truthy (Config.get "FEEDBACK_URL")) && not enabled));
  Option.iter (fun (a : Assist.t) -> a.configured ()) !the_assist

let fill_ai_provider () =
  let provider = Jv.to_string (value (field "aiProvider")) in
  let ai = setting "ai" in
  let preset = (Ai.settings_config ai).preset in
  Dom.set_prop (el "ai-custom") "hidden" (Jv.of_bool (provider <> Ai.custom));
  Jv.set (field "aiKey") "value" (Jv.of_string (Ai.load_key provider));
  Jv.set (field "aiKey") "placeholder" (Jv.of_string (match preset with
      | Some p when p.local -> "None needed"
      | Some _ -> ""
      | None -> "If the endpoint asks for one"));
  set_checked (field "aiRemember") (Ai.key_remembered provider);
  let models = Jv.get ai "models" in
  let model = if Jv.is_none models then Jv.undefined else Jv.get models provider in
  Jv.set (field "aiModel") "value" (if Jv.is_none model then Jv.of_string "" else model);
  let hint = el "ai-key-hint" in
  replace_children hint [];
  Option.iter (fun (p : Ai.provider) ->
      Option.iter (fun note -> if note <> "" then El.append_children hint [ El.txt' note ]) p.note;
      Option.iter (fun url ->
          if url <> "" then begin
            let a = Dom.el "a" in
            Dom.set_prop a "textContent" (Jv.get (Jv.new' (Jv.get Jv.global "URL") [| Jv.of_string url |]) "host");
            Dom.set_prop a "href" (Jv.of_string url);
            Dom.set_prop a "target" (Jv.of_string "_blank");
            Dom.set_prop a "rel" (Jv.of_string "noopener");
            El.append_children hint [ El.txt' "From "; a; El.txt' "; it may cost per use." ]
          end) p.key_url)
    preset;
  Dom.set_prop hint "hidden" (Jv.of_bool (Jv.to_int (Jv.get (Dom.get_prop hint "childNodes") "length") = 0));
  replace_children (el "ai-models") [];
  ai_status Jstr.empty;
  let enabled = Js.truthy (Jv.get ai "enabled") in
  List.iter (fun i -> Dom.set_prop i "disabled" (Jv.of_bool (not enabled))) (Dom.query_all (el "ai-options") "input, select, button")

(* The provider of AI assistance: a preset, or a custom endpoint (its URL
   and format); the key and the model of each provider are kept apart, so
   that coming back to one finds them *)
let fill_ai () =
  let ai = setting "ai" in
  set_checked (field "aiEnabled") (Js.truthy (Jv.get ai "enabled"));
  let select = field "aiProvider" in
  let choice name id = option (Jv.of_string name) ~value:(Jv.of_string id) in
  ignore (Jv.call select "replaceChildren" (Array.of_list (
      List.map (fun (p : Ai.provider) -> choice p.name p.id) Ai.providers @ [ choice "Custom…" Ai.custom ])));
  Jv.set select "value" (Jv.get ai "provider");
  if not (Js.truthy (value select)) then begin
    let id = Jv.of_string (List.hd Ai.providers).id in
    Jv.set ai "provider" id;
    Jv.set select "value" id
  end;
  ignore (Jv.call (field "aiFormat") "replaceChildren"
            (Array.of_list (List.map (fun (f : Ai.format) -> choice f.name f.id) Ai.formats)));
  let or_ k d = let x = Jv.get ai k in if Jv.is_none x then Jv.of_string d else x in
  Jv.set (field "aiFormat") "value" (or_ "format" "openai");
  Jv.set (field "aiUrl") "value" (or_ "url" "");
  fill_ai_provider ()

let engine_title name = Jv.call (Config.get "ENGINES") "get" [| name |]

(* The bundle of the project: compiling with another one may change the
   document, so it is asked first, and can be undone the same way *)
let render_bundles () =
  let bundles = Config.get "BUNDLES" in
  let size = Jv.to_int (Jv.get bundles "size") in
  let bundle = get "bundle" and project = project () and shared = Js.truthy (shared ()) in
  let select = field "bundle" in
  ignore (Jv.call select "replaceChildren" (Array.of_list (List.map (fun b -> option (Jv.get b "title") ~value:(Jv.get b "name"))
      (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.call bundles "values" [||] |])))));
  Jv.set select "value" (Jv.get bundle "name");
  Jv.set select "disabled" (Jv.of_bool (size < 2));
  let everyone = if shared then v " Changed for everyone editing the project." else Jstr.empty in
  Dom.set_text (el "bundle-hint")
    (if not (strict (Jv.get bundle "name") (Jv.get project "bundle")) then
       Jstr.concat [ v "This project used "; str (Jv.get project "bundle"); v ", which this version of the app does not have." ]
     else if size < 2 then v "The only version of TeX Live of this version of the app."
     else Jstr.append (v "Another version of TeX Live may typeset the document differently.") everyone);
  let engines = get "engines" and engine = get "engine" in
  let n = Jv.to_int (Jv.get engines "length") in
  let select = field "engine" in
  ignore (Jv.call select "replaceChildren" (Array.of_list (List.map (fun name -> option (engine_title name) ~value:name)
      (Jv.to_list Fun.id engines))));
  Jv.set select "value" engine;
  Jv.set select "disabled" (Jv.of_bool (n < 2));
  let title = str (Jv.get bundle "title") in
  Dom.set_text (el "engine-hint")
    (if not (strict engine (Jv.get project "engine")) then
       Jstr.concat [ v "This project used "; str (engine_title (Jv.get project "engine")); v ", which "; title; v " does not have here." ]
     else if n < 2 then Jstr.concat [ title; v " has only "; str (engine_title engine); v " here." ]
     else Jstr.append (v "LuaLaTeX and XeLaTeX may typeset the document differently.") everyone)

let fill_form () =
  let f = field in
  let or_true k = let x = setting k in Jv.is_none x || Js.truthy x in
  set_checked (f "cursor") (or_true "cursor");
  set_checked (f "predict") (or_true "predict");
  Jv.set (f "predict") "disabled" (Jv.of_bool (not (checked (f "cursor"))));
  Jv.set (f "swap") "checked" (setting "swap");
  Jv.set (f "vim") "checked" (setting "vim");
  Jv.set (f "spell") "value" (spell_mode ());
  set_checked (f "spellAuto") (or_true "spellAuto");
  ignore (Jv.call (call "dictionaryList" [||]) "then" [| Jv.callback ~arity:1 (fun dicts ->
      let chosen d = if includes (spell_langs ()) (Jv.get d "file") then 0 else 1 in
      let dicts = List.stable_sort (fun a b -> compare (chosen a) (chosen b))
          (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| dicts |])) in
      replace_children (el "spell-dicts") (List.map (fun d ->
          let row = Dom.el "div" in
          Dom.set_prop row "className" (Jv.of_string "dict");
          Dom.set_prop row "innerHTML" (Jv.of_string "<label><input type=\"checkbox\" name=\"spellLang\"> </label><small></small>");
          let input = Option.get (Dom.query row "input") in
          Dom.set_prop input "value" (Jv.get d "file");
          Dom.set_prop input "checked" (Jv.of_bool (includes (spell_langs ()) (Jv.get d "file")));
          ignore (Jv.call (El.to_jv (Option.get (Dom.query row "label"))) "append" [| Jv.get d "name" |]);
          (* Its license, and its sources when the license asks for them *)
          let link text href title =
            let a = Dom.el "a" in
            List.iter (fun (k, x) -> Dom.set_prop a k x)
              [ "textContent", text; "href", href; "title", title; "target", Jv.of_string "_blank"; "rel", Jv.of_string "noopener" ];
            El.to_jv a in
          let small = El.to_jv (Option.get (Dom.query row "small")) in
          let license = Jv.get d "license" and homepage = Jv.get d "homepage" in
          ignore (Jv.call small "append" [| link (if Js.truthy license then license else Jv.of_string "license")
                                               (Jv.of_jstr (Jstr.concat [ v "vendor/dictionaries/"; str (Jv.get d "file"); v ".license.txt" ]))
                                               (Jv.of_jstr (Jstr.append (v "The license of the dictionary")
                                                              (if Js.truthy homepage then Jstr.concat [ v " ("; str homepage; v ")" ] else Jstr.empty))) |]);
          if Js.truthy (Jv.get d "source") && Js.test copyleft (if Jv.is_none license then Jstr.empty else str license) then
            ignore (Jv.call small "append" [| Jv.of_string " · "; link (Jv.of_string "sources") (Jv.get d "source") (Jv.of_string "The sources of the dictionary") |]);
          El.to_jv row) dicts);
      spell_langs_enabled ();
      Jv.undefined) |]);
  Jv.set (f "crashes") "checked" (setting "crashes");
  Jv.set (f "lowPower") "checked" (setting "lowPower");
  let no_crashes = Jv.of_bool (not (Js.truthy (Config.get "CRASH_URL"))) in
  Dom.set_prop (el "crashes-hint") "hidden" no_crashes;
  Jv.set (Jv.call (f "crashes") "closest" [| Jv.of_string "label" |]) "hidden" no_crashes;
  Jv.set (f "theme") "value" (setting "theme");
  Jv.set (f "darkPages") "checked" (setting "darkPages");
  render_bundles ();
  fill_ai ();
  List.iter (fun topic ->
      Dom.set_prop topic "open" (Jv.of_bool (includes (setting "open") (Jv.get (Dom.get_prop topic "dataset") "topic"))))
    (Dom.query_all (form ()) "details")

let show_settings topic =
  fill_form ();
  if Js.truthy topic then
    Dom.set_prop (Option.get (Dom.query (form ()) (Printf.sprintf "details[data-topic=%s]" (Jv.to_string topic)))) "open" Jv.true';
  ignore (Jv.call (El.to_jv (el "settings-dialog")) "showModal" [||])

let change_ai target =
  let f = field in
  let ai = setting "ai" and provider = value (f "aiProvider") in
  if strict target (f "aiKey") || strict target (f "aiRemember") then begin
    Ai.save_key (Jv.to_string provider) (Jv.to_string (trimmed (f "aiKey"))) ~remember:(checked (f "aiRemember"));
    Option.iter (fun (a : Assist.t) -> a.configured ()) !the_assist;
    ai_status Jstr.empty
  end else begin
    (* (the model field is still that of the provider before) *)
    let model = Jv.obj [||] in
    Jv.set' model (str (Jv.get ai "provider")) (trimmed (f "aiModel"));
    Jv.set ai "models" (Js.merge (Jv.get ai "models") model);
    Jv.set ai "enabled" (Jv.of_bool (checked (f "aiEnabled")));
    Jv.set ai "provider" provider;
    Jv.set ai "url" (trimmed (f "aiUrl"));
    Jv.set ai "format" (value (f "aiFormat"));
    save_settings ();
    enable_ai ();
    if not (strict target (f "aiModel")) then fill_ai_provider ()
  end

(* A setting changed elsewhere (the main menu): as from the form *)
let change_setting name value =
  fill_form ();
  let fld = field (Jv.to_string name) in
  let input =
    if Jv.instanceof fld ~cons:(Jv.get Jv.global "RadioNodeList") then
      Option.get (List.find_opt (fun r -> strict (Jv.get r "value") value) (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| fld |])))
    else fld in
  let type_ = Jv.to_string (Jv.get input "type") in
  if type_ = "checkbox" then Jv.set input "checked" value
  else if type_ = "radio" then Jv.set input "checked" Jv.true'
  else Jv.set input "value" value;
  ignore (Jv.call input "dispatchEvent" [| Jv.new' (Jv.get Jv.global "Event") [| Jv.of_string "change"; Jv.obj [| "bubbles", Jv.true' |] |] |])

let confirm text = Jv.to_bool (Jv.call Jv.global "confirm" [| Jv.of_jstr text |])
let project_name () = str (Jv.get (project ()) "name")

let change_engine name : unit Fut.or_error =
  if not (confirm (Jstr.concat [ v "Compile \""; project_name (); v "\" with "; str (engine_title name);
                                 v "? The document may change; you can come back to "; str (engine_title (get "engine")); v " here." ]))
  then (render_bundles (); ok ())
  else begin
    let sh = shared () in
    if not (Jv.is_none sh) then ignore (Jv.call sh "setEngine" [| name |]);
    App_projects.use_engine name (Jstr.concat [ v "\""; project_name (); v "\" is now compiled with "; str (engine_title name); v "." ])
  end

let change_bundle name : unit Fut.or_error =
  let title = bundle_title (str name) in
  if not (confirm (Jstr.concat [ v "Compile \""; project_name (); v "\" with "; title;
                                 v "? The document may change; you can come back to "; str (Jv.get (get "bundle") "title"); v " here." ]))
  then (render_bundles (); ok ())
  else begin
    let sh = shared () in
    if not (Jv.is_none sh) then ignore (Jv.call sh "setBundle" [| name |]);
    App_projects.use_bundle (str name) (Jstr.concat [ v "\""; project_name (); v "\" is now compiled with "; title; v "." ])
  end

let json x = Jv.to_jstr (Jv.call (Jv.get Jv.global "JSON") "stringify" [| x |])

(* Changes apply at once *)
let changed e =
  let f = field in
  let target = Jv.get e "target" and s = s () in
  if strict target (f "bundle") then ignore (change_bundle (value target))
  else if strict target (f "engine") then ignore (change_engine (value target))
  else
    let name = Jv.get target "name" in
    if not (Jv.is_none name) && Jstr.starts_with ~prefix:(v "ai") (Jv.to_jstr name) then change_ai target
    else begin
      if strict target (f "cursor") then Jv.set s "cursor" (Jv.of_bool (checked (f "cursor")));
      (* (typing is shown at the cursor) *)
      Jv.set (f "predict") "disabled" (Jv.of_bool (not (checked (f "cursor"))));
      if strict target (f "predict") then Jv.set s "predict" (Jv.of_bool (checked (f "predict")));
      Jv.set s "swap" (Jv.get (f "swap") "checked");
      let vim_changed = not (strict (Jv.get s "vim") (Jv.get (f "vim") "checked")) in
      Jv.set s "vim" (Jv.get (f "vim") "checked");
      let spell_state () = json (Jv.of_list Fun.id [ spell_mode (); Jv.get s "spellAuto"; Jv.get s "spellLangs" ]) in
      let spell = spell_state () in
      Jv.set s "spell" (value (f "spell"));
      Jv.set s "spellAuto" (Jv.get (f "spellAuto") "checked");
      Jv.set s "spellLangs" (Jv.of_list (fun i -> Dom.get_prop i "value") (Dom.query_all (form ()) "[name=spellLang]:checked"));
      spell_langs_enabled ();
      let spell_changed = not (Jstr.equal spell (spell_state ())) in
      Jv.set s "crashes" (Jv.get (f "crashes") "checked");
      let power_changed = not (strict (Jv.get s "lowPower") (Jv.get (f "lowPower") "checked")) in
      Jv.set s "lowPower" (Jv.get (f "lowPower") "checked");
      Jv.set s "theme" (value (f "theme"));
      Jv.set s "darkPages" (Jv.get (f "darkPages") "checked");
      save_settings ();
      El.set_class (v "swap") (Js.truthy (Jv.get s "swap")) (Document.body G.document);
      App_layout.apply_layout ();
      set_theme ();
      if vim_changed then ignore (set_keys ());
      if spell_changed then ignore (call "setSpell" [||]);
      if power_changed then ignore (call "sendPower" [||]);
      Option.iter Overlay.update !the_overlay;
      ignore (call "markCursor" [| Jv.obj [| "scroll", Jv.true' |] |])
    end

let setup () =
  ignore (Jv.call (get "systemDark") "addEventListener" [| Jv.of_string "change"; Jv.callback ~arity:1 (fun _ ->
      if strict (setting "theme") (Jv.of_string "auto") then set_theme (); Jv.undefined) |]);
  if Js.truthy (setting "vim") then ignore (set_keys ());
  (* The topics open stay open *)
  List.iter (fun topic -> Dom.on' topic (Ev.Type.create (v "toggle")) (fun _ ->
      Jv.set (s ()) "open" (Jv.of_list (fun d -> Jv.get (Dom.get_prop d "dataset") "topic") (Dom.query_all (form ()) "details[open]"));
      save_settings ()))
    (Dom.query_all (form ()) "details");
  (* (Enter in a field would close the dialog) *)
  List.iter (fun name -> ignore (Jv.call (field name) "addEventListener" [| Jv.of_string "keydown"; Jv.callback ~arity:1 (fun e ->
      if strict (Jv.get e "key") (Jv.of_string "Enter") then begin
        ignore (Jv.call e "preventDefault" [||]);
        ignore (Jv.call (Jv.get e "target") "dispatchEvent"
                  [| Jv.new' (Jv.get Jv.global "Event") [| Jv.of_string "change"; Jv.obj [| "bubbles", Jv.true' |] |] |])
      end;
      Jv.undefined) |]))
    [ "aiUrl"; "aiKey"; "aiModel" ];
  (* The models of the endpoint, to choose from: tells whether the URL, the
     format and the key work *)
  Dom.on' (el "ai-test") Ev.click (fun _ ->
      let provider = value (field "aiProvider") in
      ai_status (v "Asking…");
      let same () = strict (value (field "aiProvider")) provider in
      ignore (Fut.map (function
          | Ok models ->
            if same () then begin
              let n = List.length models in
              replace_children (el "ai-models") (List.map (fun id -> option (Jv.of_string id)) models);
              ai_status (if n > 0 then v (Printf.sprintf "%d models: choose one in the Model field." n)
                         else v "It works, but lists no models: type the name of one.");
              if n > 0 then ignore (Jv.call (field "aiModel") "focus" [||])
            end
          | Error message -> if same () then ai_status ~error:true (v message))
          (Ai.list_models (Ai.settings_config (setting "ai")) (Ai.load_key (Jv.to_string provider)))));
  Dom.on' (el "settings") Ev.click (fun _ -> show_settings Jv.undefined);
  ignore (Jv.call (El.to_jv (form ())) "addEventListener" [| Jv.of_string "change"; Jv.callback ~arity:1 (fun e -> changed e; Jv.undefined) |])

let exports =
  let promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) f in
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "setTheme", Jv.callback ~arity:1 (fun _ -> set_theme (); Jv.undefined);
    "setKeys", Jv.callback ~arity:1 (fun _ -> promise (Fut.map (fun () -> Ok ()) (set_keys ())));
    "keys", Jv.callback ~arity:1 (fun _ -> !keys);
    "showSettings", Jv.callback ~arity:1 (fun topic -> show_settings topic; Jv.undefined);
    "changeSetting", Jv.callback ~arity:2 (fun name value -> change_setting name value; Jv.undefined);
    "changeEngine", Jv.callback ~arity:1 (fun name -> promise (change_engine name));
    "changeBundle", Jv.callback ~arity:1 (fun name -> promise (change_bundle name));
  |]
