(* (A port of a section of the script of index.html.) *)

open Brr
open App

let spell_kinds = [ "tex", "latex"; "ltx", "latex"; "txt", "prose"; "md", "prose"; "markdown", "prose" ]

(* (a boolean before: the browser's, or none) *)
let spell_mode () =
  match Settings.spell (settings ()) with
  | Some (Spell_bool false) -> "off"
  | Some (Spell_mode s) ->
    (match Jstr.to_string s with
     | ("off" | "browser" | "custom") as m -> m
     | _ -> "browser")
  | _ -> "browser"

let on_recheck : (unit -> unit) list ref = ref []
let speller = lazy (Spell.speller (fun () ->
    Cm.View.dispatch_effects (editor ()) [ Cm.Effect.signal (Lazy.force Spell.recheck) ];
    List.iter (fun f -> f ()) !on_recheck))

(* The dictionaries there are (of vendor/dictionaries/index.json:
   [{ file, code, name, license... }]), fetched once *)
let dictionaries = ref None
let dictionary_list () =
  match !dictionaries with
  | Some f -> f
  | None ->
    let f = Fut.map (function Ok d -> Json_value.to_list d | Error _ -> [])
        (Fut.bind (Fetch_now.url (v "vendor/dictionaries/index.json")) (function
             | Ok r when Brr_io.Fetch.Response.ok r ->
               Fut.map (Result.map Json_value.of_json) (Brr_io.Fetch.Body.json (Brr_io.Fetch.Response.as_body r))
             | Ok _ -> Fut.return (Ok (Json_value.array []))
             | Error e -> Fut.return (Error e))) in
    dictionaries := Some f;
    f

let main_source () =
  match Option.bind (main ()) (fun m -> Option.map (fun d -> m, d) (file m)) with
  | None -> Jstr.empty
  | Some (main, data) ->
    if is_open main then Cm.Text.to_string (Cm.State.doc (Cm.View.state (editor ())))
    else Project.decode_text data

(* The dictionaries to use: those of the languages of the document, and
   those chosen; else the browser's language *)
let spell_files () : Jstr.t list Fut.t =
  Fut.map (fun dicts ->
      let code d = Json_value.as_jstr (Json_value.get d "code") and file d = Json_value.as_jstr (Json_value.get d "file") in
      let lower s = Js.Str.lower s in
      let base c = lower (List.hd (Jstr.cuts ~sep:(v "-") c)) in
      let pick c = match List.find_opt (fun d -> Js.Str.equal (lower (code d)) (lower c)) dicts with
        | Some d -> Some d
        | None -> List.find_opt (fun d -> Js.Str.equal (base (code d)) (base c)) dicts in
      let s = settings () in
      let auto = Settings.get s Settings.spell_auto in
      let files = if auto then List.filter_map (fun l -> Option.map file (pick (v l))) (Spell.languages_of (main_source ())) else [] in
      let langs = Settings.get s Settings.spell_langs in
      let files = files @ List.filter (fun f -> List.exists (fun d -> Js.Str.equal (file d) f) dicts) langs in
      let files =
        if not (List.is_empty files) then files
        else
          let langs = Navigator.languages G.navigator in
          match List.find_map pick (langs @ [ v "en-US" ]) with
          | Some d -> [ file d ]
          | None -> (match dicts with d :: _ -> [ file d ] | [] -> []) in
      List.fold_left (fun acc f -> if List.exists (Js.Str.equal f) acc then acc else acc @ [ f ]) [] files)
    (dictionary_list ())

let no_dictionaries = ref false
let use_spell_languages () =
  ignore (Fut.bind (spell_files ()) (fun files ->
      if List.is_empty files then begin
        if not !no_dictionaries then notify ~is_error:true ((v "Spelling: this version has no dictionaries."));
        no_dictionaries := true;
        Fut.return ()
      end else
        Fut.map (fun missing ->
            if not (List.is_empty missing) then
              notify ~is_error:true ((Jstr.concat [ v "Spelling: could not load "; Jstr.concat ~sep:(v ", ") missing; v "." ])))
          (Spell.use (Lazy.force speller) files)))

let kind_of path =
  if Jstr.is_empty path then None
  else
    let ext = Jstr.to_string (Path.extension path) in
    List.find_map (fun (e, kind) -> if String.equal e ext then Some kind else None) spell_kinds

let spell_for path =
  let kind = Option.bind path kind_of in
  let mode = spell_mode () in
  match kind with
  | None -> Cm.Extension.empty
  | Some _ when String.equal mode "off" -> Cm.Extension.empty
  | Some kind when String.equal mode "browser" -> Spell.spell_checking kind (Spell.language_of (main_source ()))
  | Some kind ->
    use_spell_languages ();
    Spell.custom_spelling (Lazy.force speller) kind

let set_spell () =
  Cm.View.dispatch_effects (editor ()) [ Cm.View.reconfigure (Lazy.force editor_spell) (spell_for (open_path ())) ];
  List.iter (fun f -> f ()) !on_recheck


let setup () =
  (* Suggestions for the word under the pointer *)
  let ed = editor () in
  Dom.on' (Cm.View.content_dom ed) contextmenu (fun e ->
      if String.equal (spell_mode ()) "custom" then begin
        let m = Ev.as_type e in
        let x = Ev.Mouse.client_x m and y = Ev.Mouse.client_y m in
        match Option.bind (Cm.View.pos_at_coords ed ~x ~y) (Spell.misspelled_at ed) with
        | None -> ()
        | Some hit ->
          Ev.prevent_default e;
          let speller = Lazy.force speller in
          ignore (Fut.map (fun words ->
              let replace word () =
                if Js.Str.equal (Cm.State.slice_doc (Cm.View.state ed) hit.from hit.to_) hit.word then
                  Cm.View.dispatch ed ~changes:[ { Cm.from = hit.from; to_ = Some hit.to_; insert = word } ]
                    ~user_event:"input.spell" in
              Context_menu.open_
                ((if List.is_empty words then [ Some ("(no suggestions)", fun () -> ()) ]
                  else List.map (fun w -> Some (Jstr.to_string w, replace w)) words)
                 @ [ None;
                     Some (Printf.sprintf "Add “%s” to the dictionary" (Jstr.to_string hit.word), fun () -> Spell.add_word speller hit.word);
                     Some ("Spelling settings…", fun () -> App_settings.show_settings (Some "spelling")) ])
                x y)
              (Spell.suggest speller hit.word))
      end)

let () =
  hooks.spell_mode <- spell_mode;
  hooks.dictionary_list <- dictionary_list;
  hooks.set_spell <- set_spell
