(* (A port of a section of the script of index.html.) *)

open App
open App_jv

let spell_kinds = [ "tex", "latex"; "ltx", "latex"; "txt", "prose"; "md", "prose"; "markdown", "prose" ]

(* (a boolean before: the browser's, or none) *)
let spell_mode () =
  match (settings ()).spell with
  | Some (Spell_bool false) -> "off"
  | Some (Spell_mode s) ->
    (match Jstr.to_string s with
     | ("off" | "browser" | "custom") as m -> m
     | _ -> "browser")
  | _ -> "browser"

let speller = lazy (Spell.speller (fun () ->
    ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [| "effects", Cm_jv.effect_ (Cm.Effect.signal (Lazy.force Spell.recheck)) |] |])))

let dictionaries = ref None (* a promise of [{ file, code, name }] *)
let dictionary_list () =
  match !dictionaries with
  | Some p -> p
  | None ->
    let p = Jv.call (Jv.call (Jv.call Jv.global "fetch" [| Jv.of_string "vendor/dictionaries/index.json" |]) "then" [|
        Jv.callback ~arity:1 (fun r -> if Js.truthy (Jv.get r "ok") then Jv.call r "json" [||] else Jv.of_list Fun.id []) |])
        "catch" [| Jv.callback ~arity:1 (fun _ -> Jv.of_list Fun.id []) |] in
    dictionaries := Some p;
    p

let dictionaries_fut = ref None
let dictionary_fut () =
  match !dictionaries_fut with
  | Some f -> f
  | None ->
    let f = Fut.map (function Ok d -> List.map Json_value.of_json (Jv.to_list Fun.id d) | Error _ -> [])
        (Js_error.await (dictionary_list ())) in
    dictionaries_fut := Some f;
    f

let main_source () =
  match Option.bind (main ()) (fun m -> Option.map (fun d -> m, d) (file m)) with
  | None -> Jstr.empty
  | Some (main, data) ->
    if is_open main then
      Jv.to_jstr (Jv.call (Jv.get (Jv.get (editor ()) "state") "doc") "toString" [||])
    else Project.decode_text data

(* The dictionaries to use: those of the languages of the document, and
   those chosen; else the browser's language *)
let spell_files () : Jstr.t list Fut.t =
  Fut.map (function
      | Error _ -> []
      | Ok dicts ->
        let dicts = Jv.to_list Fun.id dicts in
        let code d = Jv.to_jstr (Jv.get d "code") and file d = Jv.to_jstr (Jv.get d "file") in
        let lower s = Js.Str.lower s in
        let base c = lower (List.hd (Jstr.cuts ~sep:(v "-") c)) in
        let pick c = match List.find_opt (fun d -> Js.Str.equal (lower (code d)) (lower c)) dicts with
          | Some d -> Some d
          | None -> List.find_opt (fun d -> Js.Str.equal (base (code d)) (base c)) dicts in
        let s = settings () in
        let auto = Option.value ~default:true s.spell_auto in
        let files = if auto then List.filter_map (fun l -> Option.map file (pick (v l))) (Spell.languages_of (main_source ())) else [] in
        let langs = Option.value ~default:[] s.spell_langs in
        let files = files @ List.filter (fun f -> List.exists (fun d -> Js.Str.equal (file d) f) dicts) langs in
        let files =
          if not (List.is_empty files) then files
          else
            let langs = let l = Jv.get (Jv.get Jv.global "navigator") "languages" in if Jv.is_none l then [] else Jv.to_list Jv.to_jstr l in
            match List.find_map pick (langs @ [ v "en-US" ]) with
            | Some d -> [ file d ]
            | None -> (match dicts with d :: _ -> [ file d ] | [] -> []) in
        List.fold_left (fun acc f -> if List.exists (Js.Str.equal f) acc then acc else acc @ [ f ]) [] files)
    (Js_error.await (dictionary_list ()))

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

let spell_for path =
  let kind = if Jv.is_none path || not (Js.truthy path) then None
    else
      let ext = Jstr.to_string (Project.extension (Jv.to_jstr path)) in
      List.find_map (fun (e, kind) -> if String.equal e ext then Some kind else None) spell_kinds in
  let mode = spell_mode () in
  match kind with
  | None -> Jv.of_list Fun.id []
  | Some _ when mode = "off" -> Jv.of_list Fun.id []
  | Some kind when mode = "browser" ->
    Cm_jv.extension (Spell.spell_checking kind (Spell.language_of (main_source ())))
  | Some kind ->
    use_spell_languages ();
    Cm_jv.extension (Spell.custom_spelling (Lazy.force speller) kind)

let set_spell () =
  ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [| "effects", Jv.call (Lazy.force editor_spell) "reconfigure" [| spell_for (Js.nullable Jv.of_jstr (open_path ())) |] |] |])

let setup () =
  (* Suggestions for the word under the pointer *)
  let ed = editor () in
  ignore (Jv.call (Jv.get ed "contentDOM") "addEventListener" [| Jv.of_string "contextmenu"; Jv.callback ~arity:1 (fun e ->
      if spell_mode () = "custom" then begin
        let pos = Jv.call ed "posAtCoords" [| Jv.obj [| "x", Jv.get e "clientX"; "y", Jv.get e "clientY" |] |] in
        let hit = if Jv.is_null pos then None else Spell.misspelled_at (Cm_jv.to_view ed) (Jv.to_int pos) in
        match hit with
        | None -> ()
        | Some hit ->
          ignore (Jv.call e "preventDefault" [||]);
          let speller = Lazy.force speller in
          ignore (Fut.map (fun words ->
              let replace word () =
                let state = Jv.get ed "state" in
                if Js.Str.equal (Jv.to_jstr (Jv.call state "sliceDoc" [| Jv.of_int hit.from; Jv.of_int hit.to_ |])) hit.word then
                  ignore (Jv.call ed "dispatch" [| Jv.obj [|
                      "changes", Jv.obj [| "from", Jv.of_int hit.from; "to", Jv.of_int hit.to_; "insert", Jv.of_jstr word |];
                      "userEvent", Jv.of_string "input.spell" |] |]) in
              App_files.open_file_menu
                ((if List.is_empty words then [ Some ("(no suggestions)", fun () -> ()) ]
                  else List.map (fun w -> Some (Jstr.to_string w, replace w)) words)
                 @ [ None;
                     Some (Printf.sprintf "Add “%s” to the dictionary" (Jstr.to_string hit.word), fun () -> Spell.add_word speller hit.word);
                     Some ("Spelling settings…", fun () -> App_settings.show_settings (Jv.of_string "spelling")) ])
                (Jv.to_float (Jv.get e "clientX")) (Jv.to_float (Jv.get e "clientY")))
              (Spell.suggest speller hit.word))
      end;
      Jv.undefined) |])

let () =
  hooks.spell_mode <- spell_mode;
  hooks.dictionary_list <- dictionary_fut;
  hooks.set_spell <- set_spell
