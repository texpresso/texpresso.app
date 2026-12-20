(* The pages of the VS Code extension (vscode/), in its webview: the
   engine's worker of the app (worker.ml) compiles the files the extension
   sends, and the pages are shown as in the app: drawn (render.ml,
   preview.ml), with their bar and links (page_bar.ml), the cursor and the
   selection of the editor, the selection made from them, their menu
   (page_select.ml), here with the editor of VS Code (through the
   extension: vscode_protocol.ml). The engine and the scripts are the
   extension's (media/app/, from vscode/pack.sh); the TeX Live files come
   from where its bundle says, kept in a cache (vscode_webview.ml). *)

open Brr
module P = Vscode_protocol
module W = Vscode_webview
module E = Page_editor

let status text = W.tell (P.Status text)

(* The files: path → a text (string) or contents (Uint8Array) *)
let files : P.file Js.Strings.t = Js.Strings.create 16
(* The offsets of the starts of the lines (from 0) of the files, as far as
   asked (past the last line: the length + 1); an edit keeps those up to
   its first line *)
let line_starts : int Dynarray.t Js.Strings.t = Js.Strings.create 16
(* (texts kept as their bytes: the edits patch them, see apply_patch) *)
let put l = List.iter (fun (path, f) ->
    let path = Jstr.to_string path in
    Js.Strings.remove line_starts path;
    Js.Strings.replace files path (match f with P.Text t -> P.Bytes (Js.encode t) | f -> f)) l
let all_files () = P.files_js (Js.Strings.fold (fun k x acc -> (Jstr.v k, x) :: acc) files [])
let bytes_of : P.file -> Tarray.uint8 = function Bytes b -> b | Text t -> Js.encode t
(* (=== of their values of JavaScript) *)
let same (a : P.file) (b : P.file) = match a, b with
  | Text x, Text y -> Js.Str.equal x y
  | Bytes x, Bytes y -> x == y
  | _ -> false
(* The bytes of a file as last sent to the engine (for the tags) *)
let encoded : (P.file * Tarray.uint8) Js.Strings.t = Js.Strings.create 16
(* The version of the texts sent, for the tags: a text read again after an
   edit is another one (Outline: a call at the same position of the clock) *)
let version = ref 0
let next_version () = incr version; !version

let text_of path =
  let path = Jstr.to_string path in
  match Js.Strings.find_opt files path with
  | None -> None
  | Some x ->
    match Js.Strings.find_opt encoded path with
    | Some (y, b) when same x y -> Some b
    | _ -> let b = bytes_of x in Js.Strings.replace encoded path (x, b); Some b
let source path = Option.map Source_text.of_bytes (text_of path)

(* The offset in bytes of a place of the text of [path] (bytes [b]): line
   from 0, column in UTF-16 units (VS Code's) or code points (the tags');
   clamped to its line and to the text *)
let byte_offset ~utf16 path b line column =
  let n = Tarray.length b in
  let starts = match Js.Strings.find_opt line_starts path with
    | Some d -> d
    | None -> let d = Dynarray.make 1 0 in Js.Strings.replace line_starts path d; d in
  while Dynarray.length starts <= line && Dynarray.get_last starts <= n do
    let i = Uint8.index_of b 10 ~from:(Dynarray.get_last starts) in
    Dynarray.add_last starts (if i < 0 then n + 1 else i + 1)
  done;
  if line < 0 then 0
  else if Dynarray.length starts <= line then n
  else begin
    let pos = ref (Int.min (Dynarray.get starts line) n) and col = ref 0 in
    while !col < column && !pos < n && Uint8.get b !pos <> 10 do
      let c = Uint8.get b !pos in
      let len = if c < 0x80 then 1 else if c < 0xe0 then 2 else if c < 0xf0 then 3 else 4 in
      col := !col + (if utf16 && len = 4 then 2 else 1);
      pos := Int.min n (!pos + len)
    done;
    !pos
  end

(* The changes of an edit of VS Code applied to the bytes of the file: the
   edit in bytes (in order, as Uint8.splice), None if the file is not a
   text the view has *)
let apply_patch path (changes : P.change list) =
  let path = Jstr.to_string path in
  match Js.Strings.find_opt files path with
  | Some (P.Bytes b) when changes <> [] ->
    let changes = List.sort (fun (a : P.change) (c : P.change) ->
        compare (a.start_line, a.start_unit) (c.start_line, c.start_unit)) changes in
    let edits = List.map (fun (c : P.change) ->
        byte_offset ~utf16:true path b c.start_line c.start_unit,
        byte_offset ~utf16:true path b c.stop_line c.stop_unit,
        Js.encode c.text) changes in
    Js.Strings.replace files path (P.Bytes (Uint8.splice b edits));
    (match Js.Strings.find_opt line_starts path with
     | Some starts ->
       let first = (List.hd changes).start_line + 1 in
       if Dynarray.length starts > first then Dynarray.truncate starts (Int.max 1 first)
     | None -> ());
    Some edits
  | _ -> None
(* (the tags place the head of the selection at its offset in bytes) *)
let head_offset (e : P.editor) =
  match Js.Strings.find_opt files (Jstr.to_string e.selection.path) with
  | Some (P.Bytes b) ->
    byte_offset ~utf16:false (Jstr.to_string e.selection.path) b (e.selection.head.line - 1) e.selection.head.column
  | _ -> e.offset
(* The edits to the engine, once it runs *)
let patch_engine : (Jstr.t -> (int * int * Tarray.uint8) list -> unit) ref = ref (fun _ _ -> ())

(* A name TeX was given, as a path of the workspace (chapter → chapter.tex) *)
let dots = lazy (Js.re {|^(?:\.\/+)+|})
let project_file name =
  let name = Jstr.to_string (Js.replace (Lazy.force dots) ~by:"" name) in
  let has n = Js.Strings.mem files n in
  Jstr.v (if has name then name
          else match List.find_opt (fun ext -> has (name ^ ext)) [ ".tex"; ".sty"; ".cls"; ".bib" ] with
            | Some ext -> name ^ ext
            | None -> name)

(* The outputs of the engine, by channel (see App.channels) *)
let dvi = Output.create ()
let log = Output.create ~separator:10 ()
let diag = Output.create ~separator:0 ()
let progress_out = Output.create ()
let progress () =
  let d = Output.data progress_out in
  if Tarray.length d < 4 then None
  else Some (Js.byte d 0 lor (Js.byte d 1 lsl 8) lor (Js.byte d 2 lsl 16) lor (Js.byte d 3 lsl 24))
let channels = [ 0, dvi; 1, log; 4, diag; 8, progress_out ]
(* (the clock: the tags) *)
let clock_log = Clock_log.create ()
let clock_channels = [ 5, Clock_log.write_clock; 6, Clock_log.write_files; 7, Clock_log.write_calls ]

(* The editor of VS Code, as the extension says it is: its selection
   marked on the pages, and what is made from them asked of it *)
let editor_state : P.editor option ref = ref None
let editor : E.t = {
  selection = (fun () -> Option.map (fun (e : P.editor) -> e.selection) !editor_state);
  (* (the extension shows the file of a selection) *)
  is_open = (fun _ -> true);
  open_file = (fun file -> W.tell (P.Open_file file));
  go_to = (fun file pos -> W.tell (P.Go_to (file, pos)));
  place_caret = (fun file pos -> W.tell (P.Place_caret (file, pos)));
  select = (fun file anchor head by -> W.tell (P.Select { file; anchor; head; by }));
  selected_text = (fun () -> match !editor_state with Some e -> e.selected | None -> Jstr.empty);
  read_only = (fun () -> match !editor_state with Some e -> e.read_only | None -> true);
  replace_selection = (fun text kind -> W.tell (P.Replace_selection (text, kind)));
  edit = (fun action -> W.tell (P.Edit action));
  focus = (fun () -> W.tell P.Focus);
}

let outline = Outline.create ()

(* The stack of a glyph (Tags.stack), for the extension: the places of the
   frames in files of the distribution found in them (fetched), the frame a
   click goes to (target) *)
let stack_of ~bundle_file (frames : Tags.frame list) (target : Tags.place option) : P.stack Fut.t =
  let in_folder file = Js.Strings.mem files (Jstr.to_string file) in
  let wanted = List.sort_uniq Js.Str.compare (List.filter_map (fun (f : Tags.frame) ->
      match f.at, f.file with
      | None, Some file when f.offset >= 0 && not (in_folder file) -> Some file
      | _ -> None) frames) in
  let rec fetch acc = function
    | [] -> Fut.return acc
    | file :: rest ->
      Fut.bind (bundle_file (Jstr.to_string file)) (fun data ->
          fetch (match data with Some d -> (file, d) :: acc | None -> acc) rest) in
  Fut.map (fun texts ->
      let place (f : Tags.frame) = match f.at, f.file with
        | Some p, _ -> Some p
        | None, Some file ->
          Option.bind (List.find_opt (fun (n, _) -> Js.Str.equal n file) texts)
            (fun (_, data) -> Tags.place_at file (Source_text.of_bytes data) f.offset)
        | None, None -> None in
      let places = List.map place frames in
      let same (p : Tags.place) (q : Tags.place) = Js.Str.equal p.file q.file && p.line = q.line && p.column = q.column in
      let rec index i = function
        | [] -> None
        | Some p :: _ when (match target with Some q -> same p q | None -> false) -> Some i
        | _ :: rest -> index (i + 1) rest in
      let kind = function Tags.Glyph -> "text" | Call -> "macro" | Input -> "input" in
      { P.frames = List.map2 (fun (f : Tags.frame) p -> match p with
            | Some (p : Tags.place) ->
              { P.kind = kind f.kind; file = Some p.file; dist = not (in_folder p.file); line = p.line; column = p.column }
            | None -> { P.kind = kind f.kind; file = None; dist = false; line = 0; column = 0 }) frames places;
        target = index 0 places })
    (fetch [] wanted)

(* The passes at the end of the document (as the app's, app_compile.ml):
   on when the pages open, until they settle; by themselves as the setting
   says (when the bibliography changes, the engine turns them on; whenever
   typing pauses: 1.5 s after a run following an edit) *)
let passes_mode = ref P.Bibliography
let passes_on = ref true
let edited_since_passes = ref false
let idle_passes = ref None
let idle_passes_ms = 1500

(* The files the engine looks up, asked of the extension: the worker's
   question, by the id of the extension's *)
let needs : W.need Js.Ints.t = Js.Ints.create 16
let next_need = ref 0

let start ~main ~engine ~bundle ~app =
  let field k = P.bundle_field bundle k in
  (* Bundle files of the renderer (fonts, pictures), as in app_preview.ml *)
  let list = Prefetch.load_list ~delays:Prefetch.startup_delays ~list:(field "list") ~files:(field "files") () in
  let bundle_files = Prefetch.create ~jobs:6 (fun name _ ->
      Fut.bind list (function
          | Ok (list : Prefetch.list) when Js.Strings.mem list.folders name ->
            Fut.map (fun { Prefetch.data; _ } -> Ok data)
              (Prefetch.fetch_file list name) (* (a file of a pack: cut from it) *)
          | _ -> Fut.return (Ok None))) in
  let load name =
    match Js.Strings.find_opt files name with
    | Some x -> Fut.return (Some (bytes_of x))
    | None -> Prefetch.get bundle_files name in
  let viewer = Render.create load in
  let pages = Option.get (Document.find_el_by_id G.document (Jstr.v "pages")) in
  Clock_log.set_resolve clock_log project_file;
  let index = Page_index.create ~viewer:(fun () -> viewer) ~text_of:source ~log:clock_log ~progress () in
  (* The bar of the pages, above them *)
  let bar_els, bar = Page_bar.make () in
  El.insert_siblings `Before pages [ El.div ~at:[ At.class' (Jstr.v "bar") ] bar_els ];
  let select = ref None in
  let mark () = Option.iter (fun t -> Page_select.mark t) !select in
  let preview_ref = ref None in
  let on_page = ref (fun () -> ()) in
  let preview = Preview.create pages viewer
      ~on_page:(fun current count -> Page_bar.show_page bar current count; !on_page ())
      ~on_zoom:(fun mode scale -> Page_bar.show_zoom bar mode scale)
      ~on_link:(fun action ->
          ignore (Page_bar.follow_link (Option.get !preview_ref) ~open_uri:(fun uri -> W.tell (P.Open_uri uri))
                    ~notify:(fun text -> status (Jstr.to_string text)) action))
      ~on_draw:(fun page drawn ->
          (* the mark moves with the page drawn *)
          Option.iter (fun layout -> Page_index.drawn_glyphs index page layout; mark ()) drawn)
      ~on_draw_earlier:(fun page layout _ -> Page_index.drawn_glyphs index page layout; mark ()) () in
  preview_ref := Some preview;
  Page_bar.attach (fun () -> preview) bar;
  (* The engine: busy from the files sent to the end of the run; the tags
     are those of the text before until it has them (stale) *)
  let worker = ref None in
  let running = ref false and stale = ref false in
  (* What was edited: the engine runs again *)
  let edited () =
    running := true;
    stale := true;
    edited_since_passes := true;
    Option.iter G.stop_timer !idle_passes;
    idle_passes := None in
  (* The page shown and the last one in the viewport, to the engine: it
     computes them first, and stops after them while typing (worker.ml) *)
  let view_sent = ref (-1, -1.) in
  let send_view () =
    Option.iter (fun w ->
        let v = Preview.current preview, Preview.last preview in
        if v <> !view_sent then begin
          view_sent := v;
          W.view w ~page:(float (fst v)) ~last:(snd v)
        end) !worker in
  on_page := send_view;
  let bundle_file name = Prefetch.get bundle_files name in
  select := Some (Page_select.create ~preview ~index ~editor ~pages ~resolve:project_file
                    ~stale:(fun _ -> !stale) ~pending:(fun () -> !running)
                    ~menu:(Page_select.edit_items editor)
                    ~on_mark:(fun m -> W.tell (P.Mark m))
                    ~on_stack:(fun frames target _ _ ->
                        Fut.await (stack_of ~bundle_file frames target) (fun s -> W.tell (P.Stack_clicked (Ok s)))) ());
  (* The problems, for VS Code's *)
  let tell_problems () =
    let problems = Diagnostics.collect_problems (Output.shown diag) (Js.decode (Output.shown log)) None in
    W.tell (P.Problems (List.map (fun (_, (p : Diagnostics.problem)) ->
        { P.severity = Diagnostics.severity_name p.severity; file = Option.map project_file p.file;
          line = p.line; column = p.column; message = p.message }) problems)) in
  (* The outline, for VS Code's (the sections as TeX ran them): its scan in
     slices of 30 ms (millions of calls in a book, all of them after the
     passes) *)
  let outline_slice = ref None in
  let rec tell_outline () =
    Option.iter G.stop_timer !outline_slice;
    outline_slice := None;
    let until = Performance.now_ms G.performance +. 30. in
    let entries = match Page_index.index index with
      | Some tags -> Outline.entries_within outline tags source ~stop:(fun () -> Performance.now_ms G.performance > until)
      | None -> Some [] in
    match entries with
    | None -> outline_slice := Some (G.set_timeout ~ms:0 tell_outline)
    | Some entries ->
      W.tell (P.Outline (List.map (fun (e : Outline.entry) ->
          { P.level = e.level; kind = e.kind; file = e.file; line = e.line; column = e.column; title = e.title }) entries)) in
  (* The questions to the engine: the extension's, by the number of the
     worker's *)
  let queries : int Js.Ints.t = Js.Ints.create 8 and next_query = ref 0 in
  let reply id answer = W.tell (P.Reply { id; answer }) in
  let set_passes w on =
    if on then begin
      edited_since_passes := false;
      Option.iter G.stop_timer !idle_passes;
      idle_passes := None
    end;
    passes_on := on;
    W.converge w on;
    W.tell (P.Passes_running on) in
  (* (the first offset changed since the last update: the scanner does not
     compare the bytes, written in place, Output.data) *)
  let update_preview () =
    let changed = Output.take_changed dvi in
    let changed_from = if Float.is_integer changed then Some (int_of_float changed) else Some max_int in
    Preview.update ?changed_from preview (Output.data dvi) in
  (* Drawn as the DVI grows, one update at a time, the chunks of 16 ms
     together (as the app: the pages shown are compared at each update);
     the page the engine waits for at once *)
  let drawing = ref false and again = ref false and timer = ref None in
  let rec draw ?(delay = 16) () =
    if !drawing then again := true
    else if delay > 0 && Option.is_some !timer then ()
    else begin
      Option.iter G.stop_timer !timer;
      timer := Some (G.set_timeout ~ms:delay (fun () ->
          timer := None;
          drawing := true;
          again := false;
          Fut.await (update_preview ()) (fun r ->
              (match r with Error e -> Console.error [ Jstr.v "view:"; e ] | Ok () -> ());
              drawing := false;
              Option.iter W.drawn !worker;
              if !again then draw ())))
    end in
  let heard (said : W.said) =
    match said, !worker with
    | Output { channel; offset; data }, _ ->
      (match List.assoc_opt channel clock_channels with
       | Some write ->
         (* (a rollback: see Page_index.before_rollback) *)
         if channel = 5 && Tarray.byte_length data = 0 then Page_index.before_rollback index;
         write clock_log offset data;
         if channel = 5 then stale := false
       | None ->
         match List.assoc_opt channel channels with
         | Some output ->
           Output.write output offset data;
           if output == dvi then draw ()
         | None -> ())
    | Ready, Some w ->
      status (if engine = "luatex" then "engine ready: LuaLaTeX" else "engine ready: XeLaTeX");
      W.converge w !passes_on;
      W.bibliography w (!passes_mode = P.Bibliography);
      W.send_files w ~version:(next_version ()) (all_files ());
      running := true;
      W.start w main
    | Console { level; text }, _ -> W.tell (P.Log { level; text })
    | Load { id; path }, Some w -> Fut.await (W.fetch_text (app ^ path)) (W.loaded w id)
    | File { name; data }, _ -> Prefetch.put bundle_files name data
    | Need { id; paths }, Some w ->
      (match List.find_opt (fun p -> Js.Strings.mem files (Jstr.to_string p)) paths with
       | Some p -> W.provided w id (Option.map (fun b -> p, b) (text_of p))
       | None ->
         incr next_need;
         let need = !next_need in
         Js.Ints.replace needs need id;
         (* (whether the distribution has one: TEXINPUTS after its default
            entry come after it) *)
         Fut.await list (fun l ->
             let in_bundle = match l with
               | Ok (l : Prefetch.list) -> List.exists (fun p -> Js.Strings.mem l.folders (Jstr.to_string p)) paths
               | Error _ -> false in
             W.tell (P.Need { id = need; paths; in_bundle })))
    | Answer { qid; fields }, _ ->
      Option.iter (fun id -> Js.Ints.remove queries qid; reply id (P.Fields fields)) (Js.Ints.find_opt queries qid)
    | Converged, _ -> passes_on := false; W.tell (P.Passes_running false)
    | Passes, _ -> passes_on := true; W.tell (P.Passes_running true)
    | Page, _ -> draw ~delay:0 ()
    | Done, _ ->
      List.iter (fun (_, o) -> Output.finish o) channels;
      running := false;
      stale := false;
      Fut.await (update_preview ()) (fun _ ->
          (* (the pages the document no longer has; the page shown) *)
          Preview.trim preview;
          tell_problems ();
          tell_outline ();
          mark ();
          status (Printf.sprintf "%d page(s), %d bytes" (Preview.count preview) (Tarray.length (Output.data dvi))));
      (* (passes whenever typing pauses) *)
      if !passes_mode = P.Idle && !edited_since_passes && not !passes_on then begin
        Option.iter G.stop_timer !idle_passes;
        idle_passes := Some (G.set_timeout ~ms:idle_passes_ms (fun () ->
            idle_passes := None;
            match !worker with
            | Some w when !passes_mode = P.Idle && !edited_since_passes && not !passes_on && not !running -> set_passes w true
            | _ -> ()))
      end
    | Failed message, _ -> running := false; tell_problems (); status ("error: " ^ message)
    | (Ready | Load _ | Need _ | Other), _ -> () in
  Fut.map (Result.map (fun w ->
      worker := Some w;
      patch_engine := (fun path edits -> edited (); W.patch w ~version:(next_version ()) path edits);
      view_sent := (-1, -1.);
      send_view ();
      function
      | P.Files put ->
        edited ();
        W.send_files w ~version:(next_version ()) (P.files_js put)
      | P.Ask { id; question } ->
        (match question with
         | P.Query { kind; path; line; column; arg; flag } ->
           incr next_query;
           Js.Ints.replace queries !next_query id;
           W.query w ~qid:!next_query ~kind ~path ~line ~column ~arg ~flag
         | P.Caret_stack ->
           Fut.await (match !select with Some t -> Page_select.caret_stack t | None -> Fut.return None) (function
               | Some (frames, target) -> Fut.await (stack_of ~bundle_file frames target) (fun s -> reply id (P.Stack (Ok s)))
               | None ->
                 reply id (P.Stack (Error (if Option.is_none (Page_index.index index) then "no tags" else "not in the pages"))))
         | P.Bundle_file name -> Fut.await (bundle_file (Jstr.to_string name)) (fun d -> reply id (P.Data d))
         | P.Packages ->
           Fut.await list (fun l ->
               let names = match l with
                 | Ok (l : Prefetch.list) ->
                   Array.fold_left (fun acc n ->
                       if Filename.check_suffix n ".sty" || Filename.check_suffix n ".cls" then Jstr.v n :: acc else acc)
                     [] l.names
                 | Error _ -> [] in
               reply id (P.Names (List.rev names))))
      | P.Passes mode ->
        passes_mode := mode;
        W.bibliography w (mode = P.Bibliography)
      | P.Run_passes -> set_passes w true
      | P.Editor e ->
        editor_state := e;
        Option.iter (fun (e : P.editor) -> W.cursor w e.selection.path (head_offset e)) e;
        Option.iter Page_select.cursor_moved !select;
        mark ()
      | P.Provided { id; file } ->
        Option.iter (fun wid -> Js.Ints.remove needs id;
                      W.provided w wid (Option.map (fun (path, _) -> path, Option.get (text_of path)) file))
          (Js.Ints.find_opt needs id)
      (* (patches: applied as they come, see below) *)
      | P.Init _ | P.Count_cache | P.Patch _ -> ()))
    (W.start_worker ~app ~engine ~bundle heard)

let () =
  Pdfjs.in_page := true;
  W.expose_files (fun path -> Option.map bytes_of (Js.Strings.find_opt files path));
  W.on_error (fun text -> status ("view error: " ^ text));
  let started = ref None in
  let pending = ref [] in
  W.on_message (function
      | P.Init i when Option.is_none !started ->
        put i.files;
        (* (the page's imports, as vendor/opentype.module.js: from there) *)
        W.set_base i.app;
        started := Some None;
        Fut.await (Fut.bind (W.use_cache ())
                     (fun () -> start ~main:i.main ~engine:i.engine ~bundle:i.bundle ~app:(Jstr.to_string i.app)))
          (function
            | Ok handle ->
              started := Some (Some handle);
              List.iter handle (List.rev !pending);
              pending := []
            | Error e -> status ("error: loading the engine: " ^ Jstr.to_string (Js_error.message e)))
      | P.Init _ -> ()
      | P.Count_cache ->
        (* (how many files are kept: for the tests) *)
        Fut.await (W.count_cache ()) (function
            | Ok n -> status (Printf.sprintf "cache: %d files" n)
            | Error e -> status ("cache: " ^ Jstr.to_string (Js_error.message e)))
      (* (the bytes patched now: the engine has them all when it starts) *)
      | P.Patch { path; changes } ->
        (match apply_patch path changes with
         | Some edits -> !patch_engine path edits
         | None -> Console.error [ Jstr.v "view: an edit of a file not sent:"; path ])
      | (P.Files _ | P.Editor _ | P.Provided _ | P.Ask _ | P.Passes _ | P.Run_passes) as m ->
        (match m with P.Files f -> put f | P.Provided { file = Some f; _ } -> put [ f ] | _ -> ());
        match !started with
        | Some (Some handle) -> handle m
        | _ -> pending := m :: !pending);
  W.tell P.Loaded
