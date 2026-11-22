(* The bibliography of the project from Zotero (see app_zotero.mli) *)

open Brr
open App

module J = Json_value

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let link : Zotero.link option ref = ref None (* if linked *)
let busy = ref false
let last_refresh = ref 0.
let focus_ms = 30000. (* the least time between two refreshes on focus *)
let title = "Make a .bib file of the project from a Zotero library, kept up to date"

let message = error_text
let refused err code = match Js_error.status err with Some s -> s = code | None -> false
let error text = Js_error.v (v text)
let value id = Jstr.trim (El.prop El.Prop.value (el id))
let state_key () = "zotero:" ^ Jstr.to_string (Project.id (project ()))

let linked () = Option.is_some !link

let show () =
  let button = el "link-zotero" in
  El.set_at (v "aria-pressed") (Some (v (string_of_bool (linked ())))) button;
  El.set_prop El.Prop.title (match !link with
      | Some l -> Jstr.concat [ l.file; v " from Zotero: "; Zotero.where l; v ". Press to unlink (the file stays)" ]
      | None -> v title) button

let start json =
  link := Zotero.link_of_json (J.of_json json);
  show ()

let save l =
  link := Some l;
  show ();
  Project.set_state (state_key ()) (Some (Idb.Value.of_json (Zotero.link_to_json l)))

let refresh ?(force = false) () : unit Fut.t =
  match !link with
  | None -> Fut.return ()
  | Some _ when !busy -> Fut.return ()
  | Some l ->
    busy := true;
    last_refresh := Js_date.now ();
    Fut.map (fun r ->
        busy := false;
        match r with
        | Ok None -> ()
        | Ok (Some (e : Zotero.export)) ->
          notify (Jstr.concat [ l.file; v (Printf.sprintf " made from Zotero: %d entr%s" e.entries (if e.entries = 1 then "y" else "ies")) ])
        | Error err -> notify_error (Jstr.append (v "Zotero: ") (message err)))
      (Fut_result.guard (fun () ->
           let* e = Zotero.export ~force l in
           match e with
           | None -> ok None
           | Some e ->
             (* (unchanged text: no change of the project, no passes) *)
             let same = match Project.file (project ()) l.file with
               | Some old -> Jstr.equal (Text_decoder.decode old) e.text
               | None -> false in
             if not same then Project.put_text (project ()) l.file e.text;
             let* () = save { l with version = Some e.version } in
             ok (if same then None else Some e)))

(* The API key asked for, checked and kept: connected? *)
let ask_key ?(why = "") () : bool Fut.or_error =
  let dialog = el "zotero-key-dialog" in
  let* r = Fut.map (fun r -> Ok r) (App_github.ask_dialog dialog (fun () ->
      Fut.map (function
          | Ok x -> Ok x
          | Error err -> Error (if refused err 403 || refused err 401 then error "Zotero refused this key" else err))
        (Fut_result.guard (fun () -> Zotero.connect (value "zotero-key"))))
      (fun () ->
         El.set_prop El.Prop.value Jstr.empty (el "zotero-key");
         Dom.set_text (Option.get (Dom.query dialog ".dlg-error")) (v why))) in
  ok (Option.is_some r)

let option ?(selected = false) value text =
  let o = Dom.el "option" in
  El.set_prop El.Prop.value value o;
  Dom.set_text o text;
  if selected then El.set_at (v "selected") (Some Jstr.empty) o;
  o

(* The library, collection, file and format, chosen in a dialog *)
let choose () : Zotero.link option Fut.or_error =
  let* libraries = Zotero.libraries () in
  let dialog = el "zotero-dialog" in
  let lib_in = el "zotero-library" and coll_in = el "zotero-collection" in
  let collections = ref [] in
  let load_collections () =
    El.set_children coll_in [ option Jstr.empty (v "The whole library") ];
    collections := [];
    let lib = El.prop El.Prop.value lib_in in
    ignore (Fut.map (function
        | Ok cs when Jstr.equal lib (El.prop El.Prop.value lib_in) ->
          collections := cs;
          El.set_children coll_in (option Jstr.empty (v "The whole library")
                                   :: List.map (fun (c : Zotero.collection) -> option c.key c.path) cs)
        | Ok _ -> ()
        | Error err -> notify_error (Jstr.append (v "Zotero: ") (message err)))
        (Zotero.collections lib)) in
  let change = Dom.on lib_in Ev.change (fun _ -> load_collections ()) in
  let* r = Fut.map (fun r -> Ok r) (App_github.ask_dialog dialog (fun () ->
      let lib = El.prop El.Prop.value lib_in and coll = El.prop El.Prop.value coll_in in
      let file = value "zotero-file" in
      if Jstr.is_empty file || not (Jstr.ends_with ~suffix:(v ".bib") file) then Fut.return (Error (error "The file must end with .bib"))
      else
        let library_name = match List.find_opt (fun (l : Zotero.library) -> Jstr.equal l.lib lib) libraries with
          | Some l -> l.name | None -> lib in
        let collection, collection_name =
          if Jstr.is_empty coll then None, None
          else Some coll, Option.map (fun (c : Zotero.collection) -> c.path)
                 (List.find_opt (fun (c : Zotero.collection) -> Jstr.equal c.key coll) !collections) in
        ok { Zotero.library = lib; library_name; collection; collection_name; file;
             format = El.prop El.Prop.value (el "zotero-format"); version = None })
      (fun () ->
         El.set_children lib_in (List.map (fun (l : Zotero.library) -> option l.lib l.name) libraries);
         El.set_prop El.Prop.value (v "references.bib") (el "zotero-file");
         load_collections ())) in
  Ev.unlisten change;
  ok r

let unlink () =
  link := None;
  show ();
  Project.set_state (state_key ()) None

let link_clicked () : unit Fut.or_error =
  match !link with
  | Some l ->
    if Dom_more.confirm (Jstr.concat [ v "Unlink "; l.file; v " from Zotero ("; Zotero.where l; v ")? (the file stays)" ])
    then unlink () else ok ()
  | None ->
    Fut.bind (Fut_result.guard (fun () ->
        let* c = Zotero.connected () in
        if c then ok true else ask_key ()))
      (function
        | Error err -> notify_error (Jstr.append (v "Not connected to Zotero: ") (message err)); ok ()
        | Ok false -> ok ()
        | Ok true ->
          Fut.bind (Fut_result.guard choose) (function
              | Error err when refused err 403 || refused err 401 ->
                (* (a key revoked since) *)
                let* () = Zotero.disconnect () in
                notify_error (v "Zotero refused the key kept here: link again with another one"); ok ()
              | Error err -> notify_error (Jstr.append (v "Zotero: ") (message err)); ok ()
              | Ok None -> ok ()
              | Ok (Some l) ->
                if Option.is_some (Project.file (project ()) l.file)
                && not (Dom_more.confirm (Jstr.concat [ l.file; v " is in the project: replace it with the bibliography from Zotero?" ]))
                then ok ()
                else
                  let* () = save l in
                  Fut.map (fun () -> Ok ()) (refresh ~force:true ())))

let setup () =
  Dom.on' (el "link-zotero") Ev.click (fun _ -> ignore (link_clicked ()));
  ignore (Ev.listen Ev.focus (fun _ ->
      if linked () && Js_date.now () -. !last_refresh > focus_ms then ignore (refresh ()))
      (Window.as_target G.window))
