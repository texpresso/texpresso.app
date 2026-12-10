(* Zotero in the app (see app_zotero.mli) *)

open Brr
open App

module J = Json_value

let ( let* ) = Fut_result.( let* )
let ok = Fut_result.ok

let message = error_text
let refused err code = match Js_error.status err with Some s -> s = code | None -> false
let error text = Js_error.v (v text)
let focus_ms = 60000. (* the least time between two updates on focus *)
let shown = 50 (* the most items listed by Insert citation *)

(* Connected (as last known: the menus and the problems ask it at once) *)
let is_connected = ref false
let last_update = ref 0.

(* {1 The text of the files} *)

(* As in the editor (open, or opened before), else as kept *)
let text_of path =
  if is_open path then Some (Cm.Text.to_string (Cm.State.doc (Cm.View.state (editor ()))))
  else match Js_map.find_opt states path with
    | Some st -> Some (Cm.Text.to_string (Cm.State.doc st))
    | None -> Option.map Project.decode_text (Project.file (project ()) path)

let ends_with ext path = Jstr.ends_with ~suffix:(v ext) (Jstr.lowercased path)
let paths ext = List.filter (ends_with ext) (Project.paths (project ()))

(* The .bib of the document: the first of \bibliography{a,b} or
   \addbibresource{a.bib} in its sources, else references.bib; and whether
   the document names it *)
let bib_re = Js.re ~flags:"g" {|\\(bibliography|addbibresource)\s*(?:\[[^\]]*\]\s*)?\{([^}]+)\}|}
let comment_re = Js.re ~flags:"gm" {|(^|[^\\])%.*$|}

let bib_target () =
  let main = Project.main (project ()) in
  let sources = List.sort (fun a b ->
      (* (the main file first) *)
      let m p = match main with Some m -> Jstr.equal m p | None -> false in
      Bool.compare (m b) (m a)) (paths ".tex") in
  let rec find = function
    | [] -> None
    | path :: rest ->
      let text = Js.replace comment_re ~by:"$1" (Option.value ~default:Jstr.empty (text_of path)) in
      match Array.to_list (Js.match_all bib_re text) with
      | m :: _ ->
        let first = Jstr.trim (List.hd (Jstr.cuts ~sep:(v ",") (Option.get (Js.group m 2)))) in
        if Jstr.is_empty first then find rest
        else Some (if ends_with ".bib" first then first else Jstr.append first (v ".bib"))
      | [] -> find rest in
  match find sources with
  | Some path -> path, true
  | None -> v "references.bib", false

(* The keys of the entries of a .bib *)
let key_re = Js.re ~flags:"g" {|@\s*[A-Za-z]+\s*[{(]\s*([^,\s]+)\s*,|}

(* The entry of a key in a .bib text: its start and end (after its closing
   brace) *)
let entry_span text key =
  let rec find from =
    match Jstr.find_sub ~start:from ~sub:key text with
    | None -> None
    | Some i ->
      (* @type{ before it, a comma after *)
      let before = Jstr.slice ~stop:i text in
      let at = match Jstr.find_last_sub ~sub:(v "@") before with Some a -> a | None -> -1 in
      let head = if at < 0 then Jstr.empty else Jstr.slice ~start:at ~stop:i text in
      let after = Jstr.trim (Jstr.slice ~start:(i + Jstr.length key) ~stop:(Int.min (Jstr.length text) (i + Jstr.length key + 8)) text) in
      if at >= 0 && Js.test (Js.re {|^@\s*[A-Za-z]+\s*[{(]\s*$|}) head && Jstr.starts_with ~prefix:(v ",") after then begin
        (* (to the brace closing the first one) *)
        let n = Jstr.length text in
        let rec close k depth =
          if k >= n then n
          else match Char.chr (Int.min 255 (Uchar.to_int (Jstr.get text k))) with
            | '{' | '(' -> close (k + 1) (depth + 1)
            | '}' | ')' -> if depth = 1 then k + 1 else close (k + 1) (depth - 1)
            | _ -> close (k + 1) depth in
        Some (at, close at 0)
      end
      else find (i + 1) in
  find 0

(* {1 The entries added, by project: their item and their text then} *)

let origins_key () = "zotero-entries:" ^ Jstr.to_string (Project.id (project ()))
let origins () : J.t Fut.or_error =
  let* s = Project.state (origins_key ()) in
  ok (match s with Some s when Idb.Value.truthy s -> Idb.Value.to_json s | _ -> J.obj [])
let save_origins o = Project.set_state (origins_key ()) (Some (Idb.Value.of_json o))

(* The text of a .bib changed: in the editor if it is open (undone there),
   else in the project *)
let replace_text path text =
  if is_open path then
    let view = editor () in
    let doc = Cm.State.doc (Cm.View.state view) in
    Cm.View.dispatch view ~changes:[ { Cm.from = 0; to_ = Some (Cm.Text.length doc); insert = text } ]
      ~user_event:"zotero"
  else begin
    save_edits ();
    Project.put_text (project ()) path text
  end

let append path added =
  if is_open path then
    let view = editor () in
    let doc = Cm.State.doc (Cm.View.state view) in
    let n = Cm.Text.length doc in
    let before = Cm.Text.slice_string doc (Int.max 0 (n - 2)) n in
    let sep = if n = 0 then Jstr.empty else if Jstr.ends_with ~suffix:(v "\n\n") before then Jstr.empty
      else if Jstr.ends_with ~suffix:(v "\n") before then v "\n" else v "\n\n" in
    Cm.View.dispatch view ~changes:[ { Cm.from = n; to_ = None; insert = Jstr.concat [ sep; added; v "\n" ] } ]
      ~user_event:"zotero"
  else begin
    let old = Option.value ~default:Jstr.empty (text_of path) in
    let sep = if Jstr.is_empty old || Jstr.ends_with ~suffix:(v "\n\n") old then Jstr.empty
      else if Jstr.ends_with ~suffix:(v "\n") old then v "\n" else v "\n\n" in
    save_edits ();
    Project.put_text (project ()) path (Jstr.concat [ old; sep; added; v "\n" ])
  end

(* The entries of the .bib files: their key, their title (normalized) *)
let title_re = Js.re ~flags:"i" {|(?:^|[,\s])title\s*=\s*[{"]((?:[^{}"]|\{[^{}]*\})*)|}
let not_alnum = Js.re ~flags:"g" "[^a-z0-9]"
let norm title = Js.replace not_alnum ~by:"" (Jstr.lowercased title)
let bib_entries () =
  List.concat_map (fun path ->
      match text_of path with
      | None -> []
      | Some t ->
        List.filter_map (fun m ->
            Option.map (fun key ->
                let title = match entry_span t key with
                  | Some (a, b) -> Option.bind (Js.exec title_re (Jstr.slice ~start:a ~stop:b t)) (fun m -> Js.group m 1)
                  | None -> None in
                key, norm (Option.value ~default:Jstr.empty title))
              (Js.group m 1))
          (Array.to_list (Js.match_all key_re t))) (paths ".bib")

(* An item where the .bib has it: [`Has key] (an entry of its key and its
   title), else [`Add item], under its key, or that key with a suffix (a,
   b...) when the .bib has another work under it *)
let place entries (i : Zotero.item) =
  let title = norm i.title in
  let suffix n = if n <= 26 then String.make 1 (Char.chr (Char.code 'a' + n - 1)) else string_of_int n in
  let rec go n =
    let k = if n = 0 then i.citekey else Jstr.append i.citekey (v (suffix n)) in
    match List.assoc_opt k entries with
    | None -> `Add (if n = 0 then i else { i with citekey = k; entry = Zotero.with_key i.entry k })
    | Some t when Jstr.equal t title -> `Has k
    | Some _ -> go (n + 1) in
  go 0

let key_of = function `Has k -> k | `Add (i : Zotero.item) -> i.citekey

(* Items added to the .bib of the document: placed (above), or, exact, under
   their key only, unless the .bib has it (a citation undefined: the text
   has that key) → how many *)
let add ?(exact = false) (items : Zotero.item list) : int Fut.or_error =
  let entries = ref (bib_entries ()) in
  let items = List.filter_map (fun (i : Zotero.item) ->
      let p = if exact then (if List.mem_assoc i.citekey !entries then `Has i.citekey else `Add i) else place !entries i in
      match p with
      | `Has _ -> None
      | `Add (i : Zotero.item) -> entries := (i.citekey, norm i.title) :: !entries; Some i) items in
  if List.is_empty items then ok 0
  else begin
    let path, named = bib_target () in
    let existed = has_file path in
    append path (Jstr.concat ~sep:(v "\n\n") (List.map (fun (i : Zotero.item) -> i.entry) items));
    let* o = origins () in
    List.iter (fun (i : Zotero.item) ->
        J.set' o i.citekey (J.obj [ "lib", J.of_jstr i.lib; "key", J.of_jstr i.ikey; "entry", J.of_jstr i.entry ])) items;
    let* () = save_origins o in
    let n = List.length items in
    let what = if n = 1 then (List.hd items).citekey else v (Printf.sprintf "%d entries" n) in
    notify (Jstr.concat [ what; v " added to "; path; v " from Zotero";
                          (if named then Jstr.empty
                           else if existed then v ": the document names no .bib file (\\bibliography)"
                           else Jstr.concat [ v ": cite it with \\bibliography{";
                                              Jstr.slice ~stop:(Jstr.length path - 4) path; v "}" ]) ]);
    ok n
  end

let add_one ?exact i = ignore (Fut.map (function Error err -> notify_error (message err) | Ok _ -> ()) (add ?exact [ i ]))

(* {1 The account, the copies} *)

let update ?(quiet = true) () : unit Fut.t =
  last_update := Js_date.now ();
  Fut.map (function
      | Ok n -> if not quiet then notify (v (if n = 0 then "Zotero: up to date"
                                             else Printf.sprintf "Zotero: %d item%s updated" n (if n = 1 then "" else "s")))
      | Error err when refused err 403 || refused err 401 ->
        notify_error (v "Zotero refused the key kept here: connect again (Settings ▸ Zotero)")
      | Error err -> if not quiet then notify_error (message err))
    (Zotero.update ())

(* The API key asked for, checked and kept: connected? *)
let ask_key () : bool Fut.or_error =
  let dialog = el "zotero-key-dialog" in
  let* r = Fut.map (fun r -> Ok r) (App_github.ask_dialog dialog (fun () ->
      Fut.map (function
          | Ok x -> Ok x
          | Error err -> Error (if refused err 403 || refused err 401 then error "Zotero refused this key" else err))
        (Fut_result.guard (fun () -> Zotero.connect (Jstr.trim (El.prop El.Prop.value (el "zotero-key"))))))
      (fun () ->
         El.set_prop El.Prop.value Jstr.empty (el "zotero-key");
         Dom.set_text (Option.get (Dom.query dialog ".dlg-error")) Jstr.empty)) in
  ok (Option.is_some r)

let ago t =
  let s = (Js_date.now () -. t) /. 1000. in
  let n x = Float.to_int x in
  v (if s < 60. then "just now"
     else if s < 3600. then Printf.sprintf "%d min ago" (n (s /. 60.))
     else if s < 86400. then Printf.sprintf "%d h ago" (n (s /. 3600.))
     else Printf.sprintf "%d days ago" (n (s /. 86400.)))

(* Settings ▸ Zotero *)
let rec render () : unit Fut.or_error =
  let* user = Zotero.username () in
  is_connected := Option.is_some user;
  let hide id h = El.set_prop El.Prop.hidden h (el id) in
  hide "zotero-connect" (Option.is_some user);
  hide "zotero-disconnect" (Option.is_none user);
  hide "zotero-update" (Option.is_none user);
  let status = el "zotero-status" and list = el "zotero-libraries" in
  match user with
  | None ->
    Dom.set_text status (v "Not connected.");
    El.set_children list [];
    ok ()
  | Some name ->
    let* () = Zotero.load () in
    let copies = Zotero.copies_now () in
    let n = List.fold_left (fun n (_, _, k, _) -> n + k) 0 copies in
    let last = List.fold_left (fun m (_, _, _, t) -> Float.max m t) 0. copies in
    Dom.set_text status (Jstr.concat [
        v "Connected as "; (if Jstr.is_empty name then v "?" else name);
        v (Printf.sprintf ": %d item%s kept here" n (if n = 1 then "" else "s"));
        (if last > 0. then Jstr.append (v ", updated ") (ago last) else Jstr.empty); v "." ]);
    (* (the libraries: asked of Zotero) *)
    let* libs = Zotero.libraries () in
    let* used = Zotero.used () in
    El.set_children list (List.map (fun (l : Zotero.library) ->
        let box = El.input ~at:[ At.type' (v "checkbox") ] () in
        El.set_prop El.Prop.checked (match used with Some u -> List.exists (Jstr.equal l.lib) u | None -> true) box;
        Dom.on' box Ev.change (fun _ ->
            let checked = List.filter_map (fun b ->
                if El.prop El.Prop.checked b then Dom.data b "lib" else None)
                (Dom.query_all list "input") in
            let used = if List.length checked = List.length libs then None else Some checked in
            ignore (Fut.bind (Zotero.set_used used) (fun _ ->
                Fut.bind (update ~quiet:false ()) (fun () -> render ()))));
        El.set_at (v "data-lib") (Some l.lib) box;
        El.label [ box; El.txt' " "; El.txt l.name ]) libs);
    ok ()

let render_now () =
  ignore (Fut.map (function Error err -> Dom.set_text (el "zotero-status") (message err) | Ok () -> ()) (render ()))

(* Not connected: Settings ▸ Zotero *)
let connected_or_settings f =
  if !is_connected then f () else App_settings.show_settings (Some "zotero")

(* {1 Citations} *)

(* \cite{: the items not in the .bib yet, offered *)
let citations prefix =
  if not !is_connected then []
  else
    let prefix = Jstr.lowercased prefix in
    let items = List.filter (fun (i : Zotero.item) ->
        Jstr.is_empty prefix || Option.is_some (Jstr.find_sub ~sub:prefix (Jstr.lowercased i.citekey)))
        (Zotero.items ()) in
    let entries = bib_entries () in
    List.filteri (fun k _ -> k < 500) items
    |> List.map (fun (i : Zotero.item) ->
        key_of (place entries i),
        Jstr.concat ~sep:(v ", ") (List.filter (fun s -> not (Jstr.is_empty s)) [ v "Zotero"; i.creators; i.year; i.title ]),
        (fun () -> add_one i))

(* A citation inserted at the cursor: its key in a \cite{ open there, else
   \cite{key} *)
let open_cite_re = Js.re {|\\[A-Za-z]*cite[A-Za-z]*\*?(?:\[[^\]]*\])*\{([^}]*)$|}
let insert_citation (i : Zotero.item) =
  let view = editor () in
  let state = Cm.View.state view in
  let doc = Cm.State.doc state in
  let pos = Cm.Selection.head (Cm.Selection.main (Cm.State.selection state)) in
  let line = Cm.Text.line_at doc pos in
  let before = Cm.Text.slice_string doc line.from pos in
  let key = key_of (place (bib_entries ()) i) in
  let insert = match Js.exec open_cite_re before with
    | Some m ->
      let inside = Option.value ~default:Jstr.empty (Js.group m 1) in
      if Jstr.is_empty (Jstr.trim inside) || Jstr.ends_with ~suffix:(v ",") (Jstr.trim inside) then key
      else Jstr.append (v ",") key
    | None -> Jstr.concat [ v "\\cite{"; key; v "}" ] in
  Cm.View.dispatch view ~changes:[ { Cm.from = pos; to_ = None; insert } ] ~anchor:(pos + Jstr.length insert)
    ~user_event:"input.zotero";
  Cm.View.focus view;
  add_one i

(* Edit ▸ Insert citation…: the items found as the words are typed *)
let ask_citation () =
  let dialog = el "zotero-cite-dialog" and input = el "zotero-search" and list = el "zotero-results" in
  let found = ref [] and selected = ref 0 in
  let mark () =
    List.iteri (fun k li -> El.set_class (v "selected") (k = !selected) li;
                 if k = !selected then Dom_views.scroll_into_view ~block:"nearest" li)
      (El.children ~only_els:true list) in
  let pick k =
    match List.nth_opt !found k with
    | Some i -> Dom_more.close dialog; insert_citation i
    | None -> () in
  let search () =
    let items = Zotero.search (El.prop El.Prop.value input) in
    found := List.filteri (fun k _ -> k < shown) items;
    selected := 0;
    El.set_children list (List.mapi (fun k (i : Zotero.item) ->
        let li = Dom.el "li" in
        let head = Dom.el ~cls:"head" "span" in
        Dom.set_text head (Jstr.concat ~sep:(v " · ") (List.filter (fun s -> not (Jstr.is_empty s)) [ i.creators; i.year; i.citekey ]));
        let title = Dom.el ~cls:"title" "span" in
        Dom.set_text title i.title;
        El.append_children li [ title; head ];
        Dom.on' li Ev.click (fun _ -> pick k);
        li) !found);
    Dom.set_text (el "zotero-cite-note")
      (v (match List.length items with
           | 0 -> if List.is_empty (Zotero.items ()) then "No items: update the copy in Settings ▸ Zotero." else "No item has all these words."
           | n when n > shown -> Printf.sprintf "%d items: the first %d." n shown
           | _ -> ""));
    mark () in
  let on_input = Dom.on input Ev.input (fun _ -> search ()) in
  let on_key = Dom.on input Ev.keydown (fun e ->
      let n = List.length !found in
      match Jstr.to_string (Ev.Keyboard.key (Ev.as_type e)) with
      | "ArrowDown" -> Ev.prevent_default e; if n > 0 then (selected := (!selected + 1) mod n; mark ())
      | "ArrowUp" -> Ev.prevent_default e; if n > 0 then (selected := (!selected - 1 + n) mod n; mark ())
      | "Enter" -> Ev.prevent_default e; pick !selected
      | _ -> ()) in
  let rec on_close = lazy (Dom.on dialog (Ev.Type.void (v "close")) (fun _ ->
      Ev.unlisten on_input; Ev.unlisten on_key; Ev.unlisten (Lazy.force on_close))) in
  ignore (Lazy.force on_close);
  El.set_prop El.Prop.value Jstr.empty input;
  search ();
  Dom_more.show_modal dialog;
  El.set_has_focus true input

(* {1 The problems: citations undefined} *)

let undefined_re = Js.re {|^Citation [`'"]([^'"]+)['"].*undefined|}
let undefined_key (p : Diagnostics.problem) = Option.bind (Js.exec undefined_re p.message) (fun m -> Js.group m 1)

(* A button "Add from Zotero" in the row of a citation undefined that
   Zotero has *)
let citation_fix li (p : Diagnostics.problem) =
  if !is_connected then
    match Option.bind (undefined_key p) Zotero.find with
    | Some i ->
      let fix = Dom.el ~cls:"fix" "span" and b = Dom.el "button" in
      El.set_at (v "type") (Some (v "button")) b;
      Dom.set_text b (v "Add from Zotero");
      El.set_at At.Name.title (Some (Jstr.concat [ i.creators; v ", "; i.title; v " ("; i.year; v ")" ])) b;
      Dom.on' b Ev.click (fun e -> Ev.stop_propagation e; add_one ~exact:true i);
      El.append_children fix [ b ];
      Option.iter (fun m -> El.append_children m [ fix ]) (Dom.query li ".msg")
    | None -> ()

(* Edit ▸ Add the missing citations from Zotero: those undefined *)
let add_missing () =
  let keys = List.filter_map (fun (_, p) -> undefined_key p) !problems in
  let items = List.filter_map Zotero.find keys in
  if List.is_empty items then
    notify (v (if List.is_empty keys then "No citation is undefined."
               else Printf.sprintf "None of the %d undefined citations is in Zotero (by its key)." (List.length keys)))
  else ignore (Fut.map (function Error err -> notify_error (message err) | Ok _ -> ()) (add ~exact:true items))

(* {1 Edit ▸ Update the entries from Zotero} *)

(* The entries added from Zotero whose item changed since: replaced, those
   changed in the .bib since too once confirmed *)
let update_entries () : unit Fut.or_error =
  let* () = Fut.map Result.ok (update ()) in
  let* o = origins () in
  let changes = List.filter_map (fun key ->
      let rec_ = J.get' o key in
      let added = J.text (J.get rec_ "entry") in
      match List.find_opt (fun (i : Zotero.item) -> Jstr.equal i.ikey (J.text (J.get rec_ "key"))) (Zotero.items ()) with
      | Some i when not (Jstr.equal i.entry added) -> Some (key, added, i)
      | _ -> None) (J.keys o) in
  (* (where each is now) *)
  let placed = List.filter_map (fun (key, added, (i : Zotero.item)) ->
      List.find_map (fun path ->
          Option.bind (text_of path) (fun text ->
              Option.map (fun (a, b) -> path, key, added, i, Jstr.equal (Jstr.slice ~start:a ~stop:b text) added)
                (entry_span text key))) (paths ".bib")) changes in
  let edited = List.filter (fun (_, _, _, _, same) -> not same) placed in
  let replace_edited = edited <> [] && Dom_more.confirm (v (Printf.sprintf
      "%d entr%s changed in Zotero %s edited in the .bib since: replace %s with Zotero's?"
      (List.length edited) (if List.length edited = 1 then "y" else "ies")
      (if List.length edited = 1 then "was" else "were") (if List.length edited = 1 then "it" else "them"))) in
  let todo = List.filter (fun (_, _, _, _, same) -> same || replace_edited) placed in
  (* (file by file, the last entries first: the offsets before stay) *)
  let files = List.sort_uniq Jstr.compare (List.map (fun (p, _, _, _, _) -> p) todo) in
  List.iter (fun path ->
      match text_of path with
      | None -> ()
      | Some text ->
        let spans = List.filter_map (fun (p, key, _, (i : Zotero.item), _) ->
            if Jstr.equal p path then Option.map (fun (a, b) -> a, b, i.entry) (entry_span text key) else None) todo in
        let spans = List.sort (fun (a, _, _) (b, _, _) -> Int.compare b a) spans in
        let text = List.fold_left (fun t (a, b, e) ->
            Jstr.concat [ Jstr.slice ~stop:a t; e; Jstr.slice ~start:b t ]) text spans in
        replace_text path text) files;
  List.iter (fun (_, key, _, (i : Zotero.item), _) -> J.set (J.get' o key) "entry" (J.of_jstr i.entry)) todo;
  let* () = save_origins o in
  let n = List.length todo in
  notify (v (if List.is_empty changes then "The entries from Zotero are up to date."
             else Printf.sprintf "%d entr%s updated from Zotero%s." n (if n = 1 then "y" else "ies")
                 (if List.length placed < List.length changes then " (others are no longer in a .bib)" else "")));
  ok ()

let setup () =
  App_definitions.citations := citations;
  App_problems.citation_fix := citation_fix;
  Dom.on' (el "zotero-connect") Ev.click (fun _ ->
      ignore (Fut.bind (ask_key ()) (function
          | Ok true -> is_connected := true; Fut.bind (update ~quiet:false ()) (fun () -> render ())
          | Ok false -> ok ()
          | Error err -> notify_error (message err); ok ())));
  Dom.on' (el "zotero-disconnect") Ev.click (fun _ ->
      if Dom_more.confirm (v "Disconnect from Zotero? The key and the copy of the libraries are forgotten in this browser (the .bib files stay).")
      then ignore (Fut.bind (Zotero.disconnect ()) (fun _ -> is_connected := false; render ())));
  Dom.on' (el "zotero-update") Ev.click (fun _ -> ignore (Fut.bind (update ~quiet:false ()) (fun () -> render ())));
  Option.iter (fun d -> Dom.on' d (Ev.Type.void (v "toggle")) (fun _ -> if El.prop (El.Prop.bool (v "open")) d then render_now ()))
    (Dom.query (el "settings-dialog") "details[data-topic=zotero]");
  (* The copies: read, then brought up to date when the typing pauses, and
     when the page gets the focus back (a minute apart at least) *)
  ignore (Fut.map (function
      | Ok (Some _) ->
        is_connected := true;
        ignore (Zotero.load ());
        App_outline.when_idle "zotero" (fun () -> ignore (update ()))
      | _ -> ())
      (Zotero.username ()));
  ignore (Ev.listen Ev.focus (fun _ ->
      if !is_connected && Js_date.now () -. !last_update > focus_ms then
        App_outline.when_idle "zotero" (fun () -> ignore (update ())))
      (Window.as_target G.window))
