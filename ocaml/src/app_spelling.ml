(* Spell checking (spell.ml): off, by the browser, or by TeXpresso with the
   dictionaries of vendor/dictionaries (in the languages of the document,
   and those chosen). The prose of LaTeX sources, plain text files.

   (A port of a section of the script of index.html.) *)

open Brr
open App

let spell_kinds = [ "tex", "latex"; "ltx", "latex"; "txt", "prose"; "md", "prose"; "markdown", "prose" ]

(* (a boolean before: the browser's, or none) *)
let spell_mode () =
  let s = Jv.get (settings ()) "spell" in
  if Jv.strict_equal s Jv.false' then "off"
  else match if Jv.typeof s = v "string" then Jv.to_string s else "" with
    | ("off" | "browser" | "custom") as m -> m
    | _ -> "browser"

let speller = lazy (Spell.speller (fun () ->
    ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [| "effects", Cm.Effect.of_ (Lazy.force Spell.recheck) Jv.null |] |])))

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

let main_source () =
  let p = project () in
  let main = Jv.get p "main" in
  if not (Js.truthy main) || not (Jv.to_bool (Jv.call (files ()) "has" [| main |])) then Jstr.empty
  else if Jv.strict_equal main (get "openPath") then Jv.to_jstr (Jv.call (Jv.get (Jv.get (editor ()) "state") "doc") "toString" [||])
  else Project.decode_text (Tarray.of_jv (Jv.call (files ()) "get" [| main |]))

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
        let pick c = match List.find_opt (fun d -> Jstr.equal (lower (code d)) (lower c)) dicts with
          | Some d -> Some d
          | None -> List.find_opt (fun d -> Jstr.equal (base (code d)) (base c)) dicts in
        let s = settings () in
        let auto = let a = Jv.get s "spellAuto" in Jv.is_none a || Js.truthy a in
        let files = if auto then List.filter_map (fun l -> Option.map file (pick (v l))) (Spell.languages_of (main_source ())) else [] in
        let langs = let l = Jv.get s "spellLangs" in if Jv.is_none l then [] else Jv.to_list Jv.to_jstr l in
        let files = files @ List.filter (fun f -> List.exists (fun d -> Jstr.equal (file d) f) dicts) langs in
        let files =
          if files <> [] then files
          else
            let langs = let l = Jv.get (Jv.get Jv.global "navigator") "languages" in if Jv.is_none l then [] else Jv.to_list Jv.to_jstr l in
            match List.find_map pick (langs @ [ v "en-US" ]) with
            | Some d -> [ file d ]
            | None -> (match dicts with d :: _ -> [ file d ] | [] -> []) in
        List.fold_left (fun acc f -> if List.exists (Jstr.equal f) acc then acc else acc @ [ f ]) [] files)
    (Sync.await_js (dictionary_list ()))

let no_dictionaries = ref false
let use_spell_languages () =
  ignore (Fut.bind (spell_files ()) (fun files ->
      if files = [] then begin
        if not !no_dictionaries then ignore (call "notify" [| Jv.of_string "Spelling: this version has no dictionaries."; Jv.true' |]);
        no_dictionaries := true;
        Fut.return ()
      end else
        Fut.map (fun missing ->
            let missing = Jv.to_list Jv.to_jstr missing in
            if missing <> [] then
              ignore (call "notify" [| Jv.of_jstr (Jstr.concat [ v "Spelling: could not load "; Jstr.concat ~sep:(v ", ") missing; v "." ]); Jv.true' |]))
          (Spell.use (Lazy.force speller) (Jv.of_list Jv.of_jstr files))))

let spell_for path =
  let kind = if Jv.is_none path || not (Js.truthy path) then None
    else List.assoc_opt (Jstr.to_string (Project.extension (Jv.to_jstr path))) spell_kinds in
  let mode = spell_mode () in
  match kind with
  | None -> Jv.of_list Fun.id []
  | Some _ when mode = "off" -> Jv.of_list Fun.id []
  | Some kind when mode = "browser" ->
    Spell.spell_checking kind (Js.nullable Jv.of_string (Spell.language_of (main_source ())))
  | Some kind ->
    use_spell_languages ();
    Spell.custom_spelling (Lazy.force speller) kind

let set_spell () =
  ignore (Jv.call (editor ()) "dispatch" [| Jv.obj [| "effects", Jv.call (get "editorSpell") "reconfigure" [| spell_for (get "openPath") |] |] |])

let setup () =
  (* Suggestions for the word under the pointer *)
  let ed = editor () in
  ignore (Jv.call (Jv.get ed "contentDOM") "addEventListener" [| Jv.of_string "contextmenu"; Jv.callback ~arity:1 (fun e ->
      if spell_mode () = "custom" then begin
        let pos = Jv.call ed "posAtCoords" [| Jv.obj [| "x", Jv.get e "clientX"; "y", Jv.get e "clientY" |] |] in
        let hit = if Jv.is_null pos then None else Spell.misspelled_at ed (Jv.to_int pos) in
        match hit with
        | None -> ()
        | Some hit ->
          ignore (Jv.call e "preventDefault" [||]);
          let speller = Lazy.force speller in
          ignore (Fut.map (fun words ->
              let words = Jv.to_list Jv.to_jstr words in
              let replace word () =
                let state = Jv.get ed "state" in
                if Jstr.equal (Jv.to_jstr (Jv.call state "sliceDoc" [| Jv.of_int hit.from; Jv.of_int hit.to_ |])) hit.word then
                  ignore (Jv.call ed "dispatch" [| Jv.obj [|
                      "changes", Jv.obj [| "from", Jv.of_int hit.from; "to", Jv.of_int hit.to_; "insert", Jv.of_jstr word |];
                      "userEvent", Jv.of_string "input.spell" |] |]) in
              App_files.open_file_menu
                ((if words = [] then [ Some ("(no suggestions)", fun () -> ()) ]
                  else List.map (fun w -> Some (Jstr.to_string w, replace w)) words)
                 @ [ None;
                     Some (Printf.sprintf "Add “%s” to the dictionary" (Jstr.to_string hit.word), fun () -> Spell.add_word speller hit.word);
                     Some ("Spelling settings…", fun () -> App_settings.show_settings (Jv.of_string "spelling")) ])
                (Jv.to_float (Jv.get e "clientX")) (Jv.to_float (Jv.get e "clientY")))
              (Spell.suggest speller hit.word))
      end;
      Jv.undefined) |])

let exports =
  Jv.obj [|
    "setup", Jv.callback ~arity:1 (fun _ -> setup (); Jv.undefined);
    "spellMode", Jv.callback ~arity:1 (fun _ -> Jv.of_string (spell_mode ()));
    "dictionaryList", Jv.callback ~arity:1 (fun _ -> dictionary_list ());
    "spellFor", Jv.callback ~arity:1 spell_for;
    "setSpell", Jv.callback ~arity:1 (fun _ -> set_spell (); Jv.undefined);
  |]
