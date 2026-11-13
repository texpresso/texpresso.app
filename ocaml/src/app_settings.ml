(* (A port of a section of the script of index.html.) *)

open Brr
open App

let ok = Fut_result.ok

let s () = settings ()
let flag = function Some true -> true | _ -> false
let vim_on () = Settings.get (s ()) Settings.vim
let ai_settings () = Settings.ai_or_new (s ())
let ai_json () = Json_value.to_json (Settings.ai_json (Settings.ai (s ())))
let ai_enabled () = match Settings.ai (s ()) with Some a -> flag a.enabled | None -> false
let form () = Option.get (Dom.query (el "settings-dialog") "form")
let field name = Form_field.get (form ()) name
let control name = match field name with Form_field.Control e -> e | Radios _ -> invalid_arg name

let open_ = El.Prop.bool (v "open")
let prop name = El.Prop.jstr (v name)
let set_props e = List.iter (fun (k, x) -> El.set_prop (prop k) x e)
let value e = El.prop El.Prop.value e
let set_value e x = El.set_prop El.Prop.value x e
let checked name = El.prop El.Prop.checked (control name)
let set_checked name b = El.set_prop El.Prop.checked b (control name)
(* The checkbox of a flag (named as it is in the settings): checked, set
   from the settings, taken into them *)
let control_of k = control (Settings.name k)
let box k = checked (Settings.name k)
let show k = set_checked (Settings.name k) (Settings.get (settings ()) k)
let take k = Settings.set (settings ()) k (box k)
let trimmed name = Jstr.trim (value (control name))

(* The value of a field of radio buttons (RadioNodeList.value) *)
let radio_value name = match field name with
  | Radios rs ->
    (match List.find_opt (El.prop El.Prop.checked) rs with Some r -> value r | None -> Jstr.empty)
  | Control e -> value e
let set_radio_value name x = match field name with
  | Radios rs -> Option.iter (El.set_prop El.Prop.checked true) (List.find_opt (fun r -> Js.Str.equal (value r) x) rs)
  | Control e -> set_value e x

(* new Option(text, value) *)
let option ?value text =
  El.option ~at:(match value with Some x -> [ At.value x ] | None -> [])
    (if Jstr.is_empty text then [] else [ El.txt text ])

let set_theme () =
  let dark = is_dark () in
  El.set_at (v "data-theme") (Some (v (if dark then "dark" else "light"))) (Document.root G.document);
  El.set_prop (prop "content") (v (if dark then "#1c1d20" else "#ffffff"))
    (Option.get (El.find_first_by_selector (v "meta[name=theme-color]")));
  Cm.View.dispatch_effects (editor ())
    [ Cm.View.reconfigure (Lazy.force editor_theme) (if dark then Cm.Extension.export "oneDark" else Cm.Extension.empty) ];
  App_preview.page_colors ()

(* Vim keys (vendor/codemirror/vim.js, loaded the first time they are
   turned on), before the other keys of the editor. :w saves the edits. *)
let keys = ref Cm.Extension.empty
let vim_module = ref None

(* u, Ctrl-R, :undo and :redo use the history of CodeMirror, which the files
   of a shared project do not have (their undo history is a Y.UndoManager,
   see collab.ml): there, those of the keys (Ctrl-Z), as the Edit menu
   does *)
let vim_undo_set = ref false
let vim_shared_undo m =
  let commands = Cm.Vim.commands m (editor ()) in
  match commands with
  | Some commands when not !vim_undo_set ->
    vim_undo_set := true;
    let shared_file () =
      match open_path () with
      | Some path -> Option.is_some (Js_map.find_opt state_texts path)
      | None -> false in
    let run_key ks () = if shared_file () then Some (App_tags.run_key ks) else None in
    Cm.Vim.override commands "undo" (run_key [ "Mod-z" ]);
    Cm.Vim.override commands "redo" (run_key [ "Mod-y"; "Mod-Shift-z"; "Ctrl-Shift-z" ])
  | _ -> ()

let set_keys () : unit Fut.t =
  let loaded =
    if vim_on () && Option.is_none !vim_module then
      Fut.map (function
          | Ok m ->
            vim_module := Some m;
            Cm.Vim.define_ex m "write" "w" (fun () ->
                save_edits ();
                ignore (Project.flush (project ()));
                notify (v "Saved."));
            true
          | Error err ->
            Console.warn [ err ];
            notify ~is_error:true ((v "Vim keys could not be loaded: check the connection."));
            false)
        (Cm.Vim.load ())
    else Fut.return true in
  Fut.map (fun go ->
      if go then begin
        let vim = vim_on () in
        keys := (if vim then Cm.Extension.highest (Cm.Vim.extension (Option.get !vim_module)) else Cm.Extension.empty);
        Cm.View.dispatch_effects (editor ()) [ Cm.View.reconfigure (Lazy.force editor_keys) !keys ];
        if vim then vim_shared_undo (Option.get !vim_module)
      end)
    loaded

(* Licenses whose works come with their sources *)
let copyleft = Js.re "GPL|MPL|EPL|EUPL|CC-BY-SA|OFL"

let spell_mode () = hooks.spell_mode ()
let spell_langs_enabled () =
  let custom = not (String.equal (spell_mode ()) "custom") in
  List.iter (El.set_prop disabled custom) (Dom.query_all (el "spell-langs") "input")

let spell_langs () = Settings.get (s ()) Settings.spell_langs
let includes l x = List.exists (Js.Str.equal x) l

let ai_status ?(error = false) text =
  Dom.set_text (el "ai-status") text;
  El.set_class (v "error") error (el "ai-status")

(* AI assistance on or off (Settings): its tab in the panel (and the
   buttons of the panel, see app_assistance.ml) *)
let enable_ai () =
  let enabled = ai_enabled () in
  Option.iter (fun (p : Panel.t) -> p.enable "ai" enabled) !the_panel;
  El.set_class (v "ai") enabled (Document.body G.document);
  Option.iter (fun (a : Assist.t) -> a.configured ()) !the_assist

let url_host url = v (Option.value (Ai.url_host url) ~default:"")

let fill_ai_provider () =
  let provider = Jstr.to_string (value (control "aiProvider")) in
  let preset = (Ai.settings_config (ai_json ())).preset in
  let models = match Settings.ai (s ()) with Some a -> a.models | None -> None in
  El.set_prop El.Prop.hidden (not (String.equal provider Ai.custom)) (el "ai-custom");
  set_value (control "aiKey") (v (Ai.load_key provider));
  El.set_prop (prop "placeholder") (v (match preset with
      | Some p when p.local -> "None needed"
      | Some _ -> ""
      | None -> "If the endpoint asks for one")) (control "aiKey");
  set_checked "aiRemember" (Ai.key_remembered provider);
  let model = Option.bind models (List.find_map (fun (k, m) -> if Js.Str.equal k (v provider) then Some m else None)) in
  set_value (control "aiModel") (Option.value ~default:Jstr.empty model);
  let hint = el "ai-key-hint" in
  El.set_children hint [];
  Option.iter (fun (p : Ai.provider) ->
      Option.iter (fun note -> if not (String.equal note "") then El.append_children hint [ El.txt' note ]) p.note;
      Option.iter (fun url ->
          if not (String.equal url "") then begin
            let a = Dom.el "a" in
            set_props a [ "textContent", url_host url; "href", v url; "target", v "_blank"; "rel", v "noopener" ];
            El.append_children hint [ El.txt' "From "; a; El.txt' "; it may cost per use." ]
          end) p.key_url)
    preset;
  El.set_prop El.Prop.hidden (match El.children hint with [] -> true | _ -> false) hint;
  El.set_children (el "ai-models") [];
  ai_status Jstr.empty;
  let enabled = ai_enabled () in
  List.iter (El.set_prop disabled (not enabled)) (Dom.query_all (el "ai-options") "input, select, button")

(* The provider of AI assistance: a preset, or a custom endpoint (its URL
   and format); the key and the model of each provider are kept apart, so
   that coming back to one finds them *)
let fill_ai () =
  let a = ai_settings () in
  let format = a.format and url = a.url in
  set_checked "aiEnabled" (flag a.enabled);
  let select = control "aiProvider" in
  let choice name id = option (v name) ~value:(v id) in
  El.set_children select (List.map (fun (p : Ai.provider) -> choice p.name p.id) Ai.providers @ [ choice "Custom…" Ai.custom ]);
  set_value select (Option.value ~default:Jstr.empty a.provider);
  if Jstr.is_empty (value select) then begin
    let id = v (List.hd Ai.providers).id in
    Settings.set_ai_provider a id;
    set_value select id
  end;
  El.set_children (control "aiFormat") (List.map (fun (f : Ai.format) -> choice f.name f.id) Ai.formats);
  set_value (control "aiFormat") (Option.value ~default:(v "openai") format);
  set_value (control "aiUrl") (Option.value ~default:Jstr.empty url);
  fill_ai_provider ()

(* The title of an engine: as the text of an option (none: empty), and as
   String() has it in a text *)
let engine_option name = Option.value ~default:Jstr.empty (Config.engine_title name)
let engine_title name = match Config.engine_title name with Some t -> t | None -> v "undefined"

(* The bundle of the project: compiling with another one may change the
   document, so it is asked first, and can be undone the same way *)
let render_bundles () =
  let bundles = Config.bundles () in
  let size = List.length bundles in
  let bundle = (bundle ()) and project = project () and shared = Option.is_some (shared ()) in
  let select = el "project-bundle" in
  El.set_children select (List.map (fun (b : Engine_messages.bundle) -> option (v b.title) ~value:(v b.name)) bundles);
  set_value select (v bundle.name);
  El.set_prop disabled (size < 2) select;
  let everyone = if shared then v " Changed for everyone editing the project." else Jstr.empty in
  Dom.set_text (el "bundle-hint")
    (if not (Js.Str.equal (v bundle.name) (Project.bundle project)) then
       Jstr.concat [ v "This project used "; Project.bundle project; v ", which this version of the app does not have." ]
     else if size < 2 then v "The only version of TeX Live of this version of the app."
     else Jstr.append (v "Another version of TeX Live may typeset the document differently.") everyone);
  let engines = engines () and engine = engine () in
  let n = List.length engines in
  let select = el "project-engine" in
  El.set_children select (List.map (fun name -> option (engine_option name) ~value:name) engines);
  set_value select engine;
  El.set_prop disabled (n < 2) select;
  let title = v bundle.title in
  Dom.set_text (el "engine-hint")
    (if not (Js.Str.equal engine (Project.engine project)) then
       Jstr.concat [ v "This project used "; engine_title (Project.engine project); v ", which "; title; v " does not have here." ]
     else if n < 2 then Jstr.concat [ title; v " has only "; engine_title engine; v " here." ]
     else Jstr.append (v "LuaLaTeX and XeLaTeX may typeset the document differently.") everyone)

let fill_form () =
  let st = s () in
  show Settings.cursor;
  show Settings.predict;
  show Settings.justify;
  El.set_prop disabled (not (box Settings.cursor)) (control_of Settings.predict);
  El.set_prop disabled (not (box Settings.cursor && box Settings.predict)) (control_of Settings.justify);
  show Settings.swap;
  show Settings.vim;
  set_radio_value "spell" (v (spell_mode ()));
  show Settings.spell_auto;
  Fut.await (hooks.dictionary_list ()) (fun dicts ->
      let get = Json_value.get and text = Json_value.text and truthy = Json_value.truthy in
      let in_langs d = List.exists (Json_value.equal_jstr (get d "file")) (spell_langs ()) in
      let chosen d = if in_langs d then 0 else 1 in
      let dicts = List.stable_sort (fun a b -> Int.compare (chosen a) (chosen b)) dicts in
      El.set_children (el "spell-dicts") (List.map (fun d ->
          let row = Dom.el "div" in
          set_props row [ "className", v "dict";
                          "innerHTML", v "<label><input type=\"checkbox\" name=\"spellLang\"> </label><small></small>" ];
          let input = Option.get (Dom.query row "input") in
          set_value input (text (get d "file"));
          El.set_prop El.Prop.checked (in_langs d) input;
          El.append_children (Option.get (Dom.query row "label")) [ El.txt (text (get d "name")) ];
          (* Its license, and its sources when the license asks for them *)
          let link text href title =
            let a = Dom.el "a" in
            set_props a [ "textContent", text; "href", href; "title", title; "target", v "_blank"; "rel", v "noopener" ];
            a in
          let small = Option.get (Dom.query row "small") in
          let license = get d "license" and homepage = get d "homepage" in
          El.append_children small [ link (if truthy license then text license else v "license")
                                       (Jstr.concat [ v "vendor/dictionaries/"; text (get d "file"); v ".license.txt" ])
                                       (Jstr.append (v "The license of the dictionary")
                                          (if truthy homepage then Jstr.concat [ v " ("; text homepage; v ")" ] else Jstr.empty)) ];
          if truthy (get d "source") && Js.test copyleft (if Json_value.is_none license then Jstr.empty else text license) then
            El.append_children small [ El.txt' " · "; link (v "sources") (text (get d "source")) (v "The sources of the dictionary") ];
          row) dicts);
      spell_langs_enabled ());
  show Settings.crashes;
  show Settings.low_power;
  let no_crashes = Option.is_none (Config.crash_url ()) in
  El.set_prop El.Prop.hidden no_crashes (el "crashes-hint");
  El.set_prop El.Prop.hidden no_crashes (Option.get (Dom.closest (control_of Settings.crashes) "label"));
  set_radio_value "theme" (match Settings.find st Settings.theme with Some t -> t | None -> v "undefined");
  show Settings.dark_pages;
  fill_ai ();
  let topics = Settings.get (s ()) Settings.open_ in
  List.iter (fun topic ->
      El.set_prop open_ (match Dom.data topic "topic" with Some t -> includes topics t | None -> false) topic)
    (Dom.query_all (form ()) "details")

let show_settings topic =
  fill_form ();
  (match topic with
   | Some topic when not (String.equal topic "") ->
     El.set_prop open_ true (Option.get (Dom.query (form ()) (Printf.sprintf "details[data-topic=%s]" topic)))
   | _ -> ());
  Dom_more.show_modal (el "settings-dialog")

let change_ai target =
  let provider = value (control "aiProvider") in
  if target == control "aiKey" || target == control "aiRemember" then begin
    Ai.save_key (Jstr.to_string provider) (Jstr.to_string (trimmed "aiKey")) ~remember:(checked "aiRemember");
    Option.iter (fun (a : Assist.t) -> a.configured ()) !the_assist;
    ai_status Jstr.empty
  end else begin
    (* (the model field is still that of the provider before) *)
    let a = ai_settings () in
    let key = match a.provider with Some p -> p | None -> v "undefined" and model = trimmed "aiModel" in
    let models = Option.value ~default:[] a.models in
    Settings.set_ai_models a
      (if List.exists (fun (k, _) -> Js.Str.equal k key) models
       then List.map (fun (k, m) -> k, if Js.Str.equal k key then model else m) models
       else models @ [ key, model ]);
    Settings.set_ai_enabled a (checked "aiEnabled");
    Settings.set_ai_provider a provider;
    Settings.set_ai_url a (trimmed "aiUrl");
    Settings.set_ai_format a (value (control "aiFormat"));
    save_settings ();
    enable_ai ();
    if not (target == control "aiModel") then fill_ai_provider ()
  end

type value = Checked of bool | Value of Jstr.t

let change_event () = Ev.create ~init:(Ev.init ~bubbles:true ()) Ev.change

(* A setting changed elsewhere (the main menu): as from the form *)
let change_setting name x =
  fill_form ();
  let input = match field name, x with
    | Radios rs, Value x -> Option.get (List.find_opt (fun r -> Js.Str.equal (value r) x) rs)
    | Radios _, Checked _ -> raise Not_found
    | Control e, _ -> e in
  (match Jstr.to_string (El.prop (prop "type") input), x with
   | "checkbox", Checked b -> El.set_prop El.Prop.checked b input
   | "checkbox", Value x -> El.set_prop El.Prop.checked (not (Jstr.is_empty x)) input
   | "radio", _ -> El.set_prop El.Prop.checked true input
   | _, Checked b -> set_value input (v (string_of_bool b))
   | _, Value x -> set_value input x);
  ignore (Ev.dispatch (change_event ()) (El.as_target input))

let project_name () = Project.name (project ())

let change_engine name : unit Fut.or_error =
  if not (Dom_more.confirm (Jstr.concat [ v "Compile \""; project_name (); v "\" with "; engine_title name;
                                          v "? The document may change; you can come back to "; engine_title (engine ()); v " here." ]))
  then (render_bundles (); ok ())
  else begin
    Option.iter (fun sh -> Collab.set_engine sh name) (shared ());
    App_projects.use_engine name (Jstr.concat [ v "\""; project_name (); v "\" is now compiled with "; engine_title name; v "." ])
  end

let change_bundle name : unit Fut.or_error =
  let title = bundle_title name in
  if not (Dom_more.confirm (Jstr.concat [ v "Compile \""; project_name (); v "\" with "; title;
                                          v "? The document may change; you can come back to "; v (bundle ()).title; v " here." ]))
  then (render_bundles (); ok ())
  else begin
    Option.iter (fun sh -> Collab.set_bundle sh name) (shared ());
    App_projects.use_bundle name (Jstr.concat [ v "\""; project_name (); v "\" is now compiled with "; title; v "." ])
  end

(* Whether a setting is not this boolean (=== of JavaScript) *)
let differs x b = match x with Some x -> not (Bool.equal x b) | None -> true

(* Changes apply at once *)
let changed e =
  match Dom.target e with
  | None -> ()
  | Some target ->
    let st = s () in
    if Jstr.starts_with ~prefix:(v "ai") (El.prop El.Prop.name target) then change_ai target
    else begin
      if target == control_of Settings.cursor then take Settings.cursor;
      (* (typing is shown at the cursor) *)
      El.set_prop disabled (not (box Settings.cursor)) (control_of Settings.predict);
      El.set_prop disabled (not (box Settings.cursor && box Settings.predict)) (control_of Settings.justify);
      if target == control_of Settings.predict then take Settings.predict;
      if target == control_of Settings.justify then take Settings.justify;
      take Settings.swap;
      let vim_changed = differs (Settings.find st Settings.vim) (box Settings.vim) in
      take Settings.vim;
      let spell_auto = Settings.find st Settings.spell_auto and spell_langs = Settings.find st Settings.spell_langs and mode = spell_mode () in
      Settings.set_spell st (radio_value "spell");
      take Settings.spell_auto;
      Settings.set st Settings.spell_langs (List.map value (Dom.query_all (form ()) "[name=spellLang]:checked"));
      spell_langs_enabled ();
      let spell_changed =
        not (String.equal mode (spell_mode ()) && Option.equal Bool.equal spell_auto (Settings.find st Settings.spell_auto)
             && Option.equal (List.equal Js.Str.equal) spell_langs (Settings.find st Settings.spell_langs)) in
      take Settings.crashes;
      let power_changed = differs (Settings.find st Settings.low_power) (box Settings.low_power) in
      take Settings.low_power;
      Settings.set st Settings.theme (radio_value "theme");
      take Settings.dark_pages;
      save_settings ();
      El.set_class (v "swap") (Settings.get st Settings.swap) (Document.body G.document);
      App_layout.apply_layout ();
      set_theme ();
      if vim_changed then ignore (set_keys ());
      if spell_changed then hooks.set_spell ();
      if power_changed then App_compile.send_power ();
      Option.iter Overlay.update !the_overlay;
      App_tags.mark_cursor ~scroll:true ()
    end

let setup () =
  (* The settings of this project: in the dialog of the projects *)
  App_projects.on_show := render_bundles;
  Dom.on' (el "project-bundle") Ev.change (fun _ -> ignore (change_bundle (value (el "project-bundle"))));
  Dom.on' (el "project-engine") Ev.change (fun _ -> ignore (change_engine (value (el "project-engine"))));
  Dom_more.Media_query.on_change (Lazy.force system_dark) (fun () ->
      match Settings.find (s ()) Settings.theme with Some t when Js.Str.equal t (v "auto") -> set_theme () | _ -> ());
  if vim_on () then ignore (set_keys ());
  (* The topics open stay open *)
  List.iter (fun topic -> Dom.on' topic (Ev.Type.create (v "toggle")) (fun _ ->
      Settings.set (s ()) Settings.open_ (List.filter_map (fun d -> Dom.data d "topic") (Dom.query_all (form ()) "details[open]"));
      save_settings ()))
    (Dom.query_all (form ()) "details");
  (* (Enter in a field would close the dialog) *)
  List.iter (fun name -> Dom.on' (control name) Ev.keydown (fun e ->
      if Js.Str.equal (Ev.Keyboard.key (Ev.as_type e)) (v "Enter") then begin
        Ev.prevent_default e;
        ignore (Ev.dispatch (change_event ()) (Ev.target e))
      end))
    [ "aiUrl"; "aiKey"; "aiModel" ];
  (* The models of the endpoint, to choose from: tells whether the URL, the
     format and the key work *)
  Dom.on' (el "ai-test") Ev.click (fun _ ->
      let provider = value (control "aiProvider") in
      ai_status (v "Asking…");
      let same () = Js.Str.equal (value (control "aiProvider")) provider in
      ignore (Fut.map (function
          | Ok models ->
            if same () then begin
              let n = List.length models in
              El.set_children (el "ai-models") (List.map (fun id -> option (v id)) models);
              ai_status (if n > 0 then v (Printf.sprintf "%d models: choose one in the Model field." n)
                         else v "It works, but lists no models: type the name of one.");
              if n > 0 then El.set_has_focus true (control "aiModel")
            end
          | Error message -> if same () then ai_status ~error:true (v message))
          (Ai.list_models (Ai.settings_config (ai_json ())) (Ai.load_key (Jstr.to_string provider)))));
  Dom.on' (el "settings") Ev.click (fun _ -> show_settings None);
  Dom.on' (form ()) Ev.change changed

let () = hooks.change_engine <- (fun name -> ignore (change_engine name))
