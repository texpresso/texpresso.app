(* (see console_api.mli) *)

type output = {
  shown : unit -> Brr.Tarray.uint8;
  data : unit -> Brr.Tarray.uint8;
  version : unit -> int;
}

type action = Uri of Jstr.t | Dest of Jstr.t

type preview = {
  goto : int -> unit;
  point_at : float -> float -> (int * float * float) option;
  link_at : float -> float -> action option option;
  count : unit -> int;
  current : unit -> int;
  last : unit -> float;
  scale : unit -> float;
  mode : unit -> Brr.Json.t;
  set_mode : Brr.Json.t -> unit;
  glyphs : int -> (int * (int * float * float) array) option;
}

type layout = { mode : string; orient : string; view : string option }

type shared = {
  peers : int;
  users : Collab_protocol.User.t list;
  kept : Collab_protocol.Room.t option;
}

type run_end = Success of bool | Fatal of Jstr.t

type export = { pdf : Brr.Tarray.uint8 option; log : Jstr.t; left : Jstr.t list }

type problem = {
  i : int;
  severity : string;
  file : Jstr.t option;
  line : int option;
  column : int option;
  message : Jstr.t;
  error : int option;
  of_log : bool;
}

type t = {
  project : Exports.t;
  share : unit -> Idb.value option;
  share_link : Collab_protocol.Share.t -> Jstr.t;
  open_file : Jstr.t option -> int option -> int option -> unit;
  compile : unit -> unit Fut.t;
  idle : unit -> unit Fut.t;
  get_text : unit -> Jstr.t;
  caret_state : unit -> Jstr.t;
  set_text : Jstr.t -> unit;
  editor : Cm.View.t;
  preview : preview;
  render_pages : unit -> int Fut.t;
  run : Jstr.t -> run_end Fut.or_error;
  add_files : into:Jstr.t -> (Jstr.t * Brr.Tarray.uint8) list -> unit Fut.or_error;
  project_zip : unit -> Brr.Blob.t Fut.or_error;
  slides : unit -> bool;
  project_class : Exports.t;
  open_project : Jstr.t -> unit;
  layout : unit -> layout;
  set_view : string -> unit;
  set_keyboard : float -> unit;
  settings : Json_value.t;
  shared : unit -> shared option;
  start_sharing : unit -> unit Fut.or_error;
  stop_sharing : unit -> unit Fut.or_error;
  dvi : unit -> Brr.Tarray.uint8;
  log : output;
  terminal : output;
  diag : output;
  dvi_output : output;
  preview_at : Jstr.t -> int -> int option;
  pages_showing : Jstr.t -> int -> int -> int list;
  show_in_preview : unit -> bool;
  ask_engine : Engine_messages.Page.question -> Jstr.t list option Fut.t;
  go_to_definition : int option -> unit Fut.t;
  go_back : unit -> bool;
  outline : unit -> Json_value.t list;
  go_to_source : int * float * float -> unit;
  problems : unit -> problem list;
  worker : unit -> Brr_webworkers.Worker.t option;
  pause_engine : bool -> unit;
  engine_paused : unit -> bool;
  written : unit -> Brr.Tarray.uint8 Js_map.t;
  kept : unit -> Idb.value;
  folder_sync : unit -> bool;
  github : unit -> Jstr.t option;
  seeds : unit -> (Jstr.t * Brr.Tarray.uint8) list;
  export_pdf : download:bool -> export option Fut.t;
}

let thunk f = Jv.callback ~arity:1 (fun _ -> f ())
let undefined_promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) f
let value_promise f = Fut.to_promise ~ok:Fun.id (Fut.map Result.ok f)
let opt_int x = if Jv.is_none x then None else Some (Jv.to_int x)

(* An output for the tests (texpresso.outputs()) *)
let output_js o =
  let js = Jv.obj [| "shown", Jv.callback ~arity:1 (fun _ -> Brr.Tarray.to_jv (o.shown ())) |] in
  Js.getter js "data" (fun () -> Brr.Tarray.to_jv (o.data ()));
  Js.getter js "version" (fun () -> Jv.of_int (o.version ()));
  js

(* The preview for the tests (texpresso.preview) *)
let preview_js p =
  let o = Jv.obj [|
      "goto", Jv.callback ~arity:1 (fun i -> p.goto (Jv.to_int i); Jv.undefined);
      "pointAt", Jv.callback ~arity:2 (fun x y ->
          match p.point_at (Jv.to_float x) (Jv.to_float y) with
          | Some (index, x, y) -> Jv.obj [| "index", Jv.of_int index; "x", Jv.of_float x; "y", Jv.of_float y |]
          | None -> Jv.null);
      "linkAt", Jv.callback ~arity:2 (fun x y ->
          match p.link_at (Jv.to_float x) (Jv.to_float y) with
          | Some action ->
            Jv.obj [| "action", (match action with
                | Some (Uri u) -> Jv.obj [| "uri", Jv.of_jstr u |]
                | Some (Dest d) -> Jv.obj [| "dest", Jv.of_jstr d |]
                | None -> Jv.null) |]
          | None -> Jv.null);
    |] in
  Js.getter o "count" (fun () -> Jv.of_int (p.count ()));
  Js.getter o "current" (fun () -> Jv.of_int (p.current ()));
  Js.getter o "last" (fun () -> Jv.of_float (p.last ()));
  Js.property o "mode" ~get:p.mode ~set:(fun m -> p.set_mode m; Jv.undefined);
  Js.getter o "scale" (fun () -> Jv.of_float (p.scale ()));
  Jv.set o "glyphs" (Jv.callback ~arity:1 (fun i ->
      match p.glyphs (if Jv.is_undefined i then -1 else Jv.to_int i) with
      | Some (index, gs) ->
        Jv.obj [| "index", Jv.of_int index;
                  "glyphs", Jv.of_array (fun (c, x, y) -> Jv.of_array Jv.of_float [| float c; x; y |]) gs |]
      | None -> Jv.null));
  o

(* A question of the console: its fields as they are (kind, line, column
   as integers); Invalid_argument without a kind (of tex_query) or a path *)
let question q : Engine_messages.Page.question =
  let get k = Jv.get q k in
  let opt k f = let x = get k in if Jv.is_undefined x then None else Some (f x) in
  if not (Jv.is_some (get "kind") && Jv.is_some (get "path")) then invalid_arg "question";
  { kind = Engine_messages.Page.kind_of_number (Jv.to_int (get "kind")); path = Jv.to_jstr (get "path"); line = Jv.to_int (get "line");
    column = Jv.to_int (get "column"); arg = opt "arg" Jv.to_jstr; flag = opt "flag" Jv.to_int }

(* A problem as the problems pane had it in JavaScript *)
let problem_js p =
  let open Jv in
  let fields =
    [ "severity", of_string p.severity;
      "file", Js.nullable of_jstr p.file;
      "line", Js.nullable of_int p.line ]
    @ (if p.of_log then [ "message", of_jstr p.message ]
       else [ "column", Js.nullable of_int p.column;
              "message", of_jstr p.message;
              "error", Js.nullable of_int p.error ])
    @ [ "i", of_int p.i ] in
  obj (Array.of_list fields)

let register a =
  let project = Exports.to_jv a.project in
  let api = Jv.obj [|
      "project", project;
      "openFile", Jv.callback ~arity:3 (fun path line column ->
          a.open_file (if Jv.is_none path then None else Some (Jv.to_jstr path)) (opt_int line) (opt_int column);
          Jv.undefined);
      "compile", thunk (fun () -> undefined_promise (Fut.map Result.ok (a.compile ())));
      "idle", thunk (fun () -> undefined_promise (Fut.map Result.ok (a.idle ())));
      "getText", thunk (fun () -> Jv.of_jstr (a.get_text ()));
      "caretState", thunk (fun () -> Jv.of_jstr (a.caret_state ()));
      "setText", Jv.callback ~arity:1 (fun text -> a.set_text (Jv.to_jstr text); Jv.undefined);
      "editor", Cm.view_jv a.editor; "preview", preview_js a.preview;
      "renderPages", thunk (fun () -> Fut.to_promise ~ok:Jv.of_int (Fut.map Result.ok (a.render_pages ())));
      "run", Jv.callback ~arity:1 (fun name ->
          Fut.to_promise ~ok:(function Success b -> Jv.of_bool b | Fatal f -> Jv.obj [| "fatal", Jv.of_jstr f |])
            (a.run (Jv.to_jstr name)));
      "setFile", Jv.callback ~arity:2 (fun path contents -> Jv.call project "put" [| path; contents |]);
      "removeFile", Jv.callback ~arity:1 (fun path -> Jv.call project "remove" [| path |]);
      "addFiles", Jv.callback ~arity:2 (fun entries o ->
          let into = if Jv.is_none o then Jstr.empty else let i = Jv.get o "into" in if Jv.is_none i then Jstr.empty else Jv.to_jstr i in
          undefined_promise (a.add_files ~into (Jv.to_list (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), Project_api.bytes_of (Jv.Jarray.get e 1)) entries)));
      "projectZip", thunk (fun () -> Fut.to_promise ~ok:Brr.Blob.to_jv (a.project_zip ()));
      "slides", thunk (fun () -> Jv.of_bool (a.slides ()));
      "Project", Exports.to_jv a.project_class;
      "openProject", Jv.callback ~arity:1 (fun id -> a.open_project (Jv.to_jstr id); Jv.undefined);
      "layout", thunk (fun () ->
          let l = a.layout () in
          Jv.obj [| "mode", Jv.of_string l.mode; "orient", Jv.of_string l.orient;
                    "view", Js.nullable Jv.of_string l.view |]);
      "setView", Jv.callback ~arity:1 (fun x -> a.set_view (Jv.to_string x); Jv.undefined);
      "setKeyboard", Jv.callback ~arity:1 (fun h -> a.set_keyboard (Jv.to_float h); Jv.undefined);
      "settings", Json_value.to_json a.settings;
      "shared", thunk (fun () -> match a.shared () with
        | Some sh -> Jv.obj [| "peers", Jv.of_int sh.peers; "users", Jv.of_list Collab_protocol.User.to_jv sh.users;
                               "kept", Js.nullable Collab_protocol.Room.to_jv sh.kept |]
        | None -> Jv.null);
      "startSharing", thunk (fun () -> undefined_promise (a.start_sharing ()));
      "stopSharing", thunk (fun () -> undefined_promise (a.stop_sharing ()));
      "shareLink", thunk (fun () ->
          let share = Idb.Value.nullable_to_jv (a.share ()) in
          match Collab_protocol.Share.of_jv share with Some s -> Jv.of_jstr (a.share_link s) | None -> share);
      "dvi", thunk (fun () -> Brr.Tarray.to_jv (a.dvi ()));
      "outputs", thunk (fun () -> Jv.obj [| "log", output_js a.log; "terminal", output_js a.terminal;
                                          "diag", output_js a.diag; "dvi", output_js a.dvi_output |]);
      "previewAt", Jv.callback ~arity:2 (fun path line ->
          Js.nullable Jv.of_int (if Js.truthy path then a.preview_at (Jv.to_jstr path) (Jv.to_int line) else None));
      "pagesShowing", Jv.callback ~arity:3 (fun path l0 l1 ->
          Jv.of_list Jv.of_int (if Js.truthy path then a.pages_showing (Jv.to_jstr path) (Jv.to_int l0) (Jv.to_int l1) else []));
      "showInPreview", thunk (fun () -> Jv.of_bool (a.show_in_preview ()));
      "askEngine", Jv.callback ~arity:1 (fun q ->
          (* (a kind tex_query does not have: no answer, as from the engine) *)
          let answer = match question q with q -> a.ask_engine q | exception Invalid_argument _ -> Fut.return None in
          value_promise (Fut.map (Js.nullable (Jv.of_list Jv.of_jstr)) answer));
      "goToDefinition", Jv.callback ~arity:1 (fun pos ->
          undefined_promise (Fut.map Result.ok (a.go_to_definition (opt_int pos))));
      "goBack", thunk (fun () -> Jv.of_bool (a.go_back ()));
      "outline", thunk (fun () -> Jv.of_list Json_value.to_json (a.outline ()));
      "goToSource", Jv.callback ~arity:1 (fun p ->
          a.go_to_source (Jv.to_int (Jv.get p "index"), Jv.to_float (Jv.get p "x"), Jv.to_float (Jv.get p "y"));
          Jv.undefined);
      "problems", thunk (fun () -> Jv.of_list problem_js (a.problems ()));
      "worker", thunk (fun () -> Js.nullable Brr_webworkers.Worker.to_jv (a.worker ()));
      "pauseEngine", Jv.callback ~arity:1 (fun on ->
          a.pause_engine (Jv.is_undefined on || Js.truthy on); Jv.of_bool (a.engine_paused ()));
      "written", thunk (fun () -> Js_map.to_jv (a.written ()));
      "kept", thunk (fun () -> Idb.Value.to_jv (a.kept ()));
      "folderSync", thunk (fun () -> if a.folder_sync () then Jv.obj [||] else Jv.null);
      "github", thunk (fun () -> match a.github () with
        | Some where -> Jv.obj [| "where", Jv.of_jstr where |]
        | None -> Jv.null);
      "seeds", thunk (fun () -> Jv.obj' (Array.of_list (List.map (fun (p, d) -> p, Brr.Tarray.to_jv d) (a.seeds ()))));
      "exportPdf", Jv.callback ~arity:1 (fun o ->
          let download = Jv.is_none o || (let d = Jv.get o "download" in Jv.is_undefined d || Js.truthy d) in
          value_promise (Fut.map (function
              | Some { pdf; log; left } ->
                Jv.obj [| "pdf", Js.nullable Brr.Tarray.to_jv pdf; "log", Jv.of_jstr log; "left", Jv.of_list Jv.of_jstr left |]
              | None -> Jv.null)
              (a.export_pdf ~download)));
    |] in
  Jv.set Jv.global "texpresso" api
