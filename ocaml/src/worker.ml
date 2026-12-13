(* (A module worker, loaded with type "module".)

   File lookups are resolved here, without involving the main thread:
   1. user files, pushed by the driver with 'files' messages;
   2. the bundle of the project (`worker.js?bundle=NAME`, the default
      otherwise): the files of its list, fetched where config.js says.

   The engine runs synchronously: it is linked with JSPI (dxetex-bin-jspi.js),
   so lookups return Promises and the wasm stack is suspended while they are
   pending (the page requires JSPI, see app_main.ml).

   Runs are incremental: when the document is finished, the engine waits
   (suspended) for changes to the user files, rolls back to the latest
   snapshot before the first change, and continues from there. File changes
   are also applied while the engine runs: it polls regularly, yielding to the
   event loop.

   worker.js calls main with the bundles of config.js (which a deployment
   replaces: it stays JavaScript). The engine (its Emscripten module) calls
   the functions of Module.host, and reads and writes Module.session.given
   and fatal: objects of JavaScript made here.

   (A port of worker.js.) *)

type bytes = Brr.Tarray.uint8

module M = Engine_module
module Msg = Engine_messages

let console_log s = Brr.Console.log [ Jstr.v s ]

(* For the reports of crashes: the last files the engine opened (those of
   the project by their extension and size only: a report never holds the
   documents), and its memory now and then *)
let recent_files : string Queue.t = Queue.create ()
let note_file what =
  Queue.push what recent_files;
  if Queue.length recent_files > 8 then ignore (Queue.pop recent_files)
let memory_samples : string Queue.t = Queue.create ()
(* The memory limit of the engine as it grew (a document holding more than
   the limit: tex_memory_limit, memory_grow in rmain.c), in MB: each run is
   a new instance, given it *)
let memory_grown_mb = ref 0
let now () = Brr.Performance.now_ms Brr.G.performance
let date_now = Js_date.now
let post = Msg.post

(* (or those of texpresso_params: a worker made from a blob, as in the VS
   Code extension, has no query) *)
let param = Msg.param


(* A Map of JavaScript: its keys in the order they were first set *)
module Ordered = struct
  type 'a t = { tbl : (int * 'a) Js.Strings.t; mutable next : int }
  let create () = { tbl = Js.Strings.create 64; next = 0 }
  let find t k = Option.map snd (Js.Strings.find_opt t.tbl k)
  let mem t k = Js.Strings.mem t.tbl k
  let set t k v =
    match Js.Strings.find_opt t.tbl k with
    | Some (i, _) -> Js.Strings.replace t.tbl k (i, v)
    | None -> Js.Strings.replace t.tbl k (t.next, v); t.next <- t.next + 1
  let remove t k = Js.Strings.remove t.tbl k
  let to_list t =
    List.map snd (List.sort (fun (a, _) (b, _) -> compare a b) (Js.Strings.fold (fun k (i, v) acc -> (i, (k, v)) :: acc) t.tbl []))
  let keys t = List.map fst (to_list t)
end

(* ---------------------------------------------------------------
   File sources *)

(* User files: path → contents, looked up by the engine when it first
   needs them. Changes made during a session are also pushed to the engine. *)
let user_files : bytes Ordered.t = Ordered.create ()

(* The version of the texts in user_files (of the last 'files' or 'patch') *)
let files_version = ref 0

let contents : Msg.contents -> bytes = function Text t -> Js.encode t | Bytes b -> b

(* The paths of the project asked for and not found (Scripts.project_file),
   until a file of theirs is sent *)
let missing : unit Js.Strings.t = Js.Strings.create 64

let update_files put remove =
  List.iter (fun (path, c) -> Js.Strings.remove missing path; Ordered.set user_files path (contents c)) put;
  List.iter (Ordered.remove user_files) remove

(* Edits of a text file: (from, to, bytes) replacing byte ranges of the
   current contents, in increasing order. *)
type edit = Msg.edit

let patch_file path (edits : edit list) =
  match Ordered.find user_files path with
  | None -> Js_error.throw (Jstr.v ("patch of an unknown file: " ^ path))
  | Some old -> Ordered.set user_files path (Uint8.splice old edits)

(* An answer to the engine: now, or a promise of it (JSPI) *)
type answer = M.answer = Now of int | Later of int M.Promise.t

let promise_of = function Now n -> M.Promise.resolve n | Later p -> p
let then_ p f = Later (M.Promise.bind p (fun v -> promise_of (f v)))

(* Yields without the 4 ms clamping of nested timers. *)
let yield_task = M.Promise.next_task

(* ---------------------------------------------------------------
   The engine's memory *)

let alloc = M.alloc_buffer
let free = M.free_buffer

let set_u32 (b : bytes) p v =
  for i = 0 to 3 do Uint8.set b (p + i) ((v lsr (8 * i)) land 255) done

(* f of a copy of bytes in the engine's memory (at least a byte) *)
let with_bytes m (data : bytes) f =
  let n = Brr.Tarray.length data in
  let ptr = alloc m (Int.max 1 n) in
  M.write m ptr data;
  Fun.protect ~finally:(fun () -> free m ptr) (fun () -> f ptr n)

(* f of a C string *)
let with_string m s f =
  let bytes = Js.encode (Jstr.v s) in
  let n = Brr.Tarray.length bytes in
  let ptr = alloc m (n + 1) in
  M.write m ptr bytes;
  M.write_byte m (M.ptr_add ptr n) 0;
  Fun.protect ~finally:(fun () -> free m ptr) (fun () -> f ptr)

(* ---------------------------------------------------------------
   Running the engine *)

(* enum poll_reason in driver/src/rmain.c *)
let poll_expansion = 1 and poll_done = 2 and poll_failed = 3 and poll_page = 4
(* enum unwind_reason of dmain.c, the former driver (rmain.c never unwinds:
   its steps return) *)
let unwind_fatal = 3
(* Results of tex_start *)
let tex_failed = 0 and tex_done = 1 and tex_restart = 2

(* Yield to the event loop at most this often while the engine runs. *)
let yield_ms = 4.
(* A single cycle expanding for longer than this is likely an infinite loop. *)
let loop_ms = 500.

(* Typing in a burst, each edit rolls the engine back before it finishes the
   page shown: the page would only come back once the typing pauses. With
   hold_in_bursts, once edits have kept the page shown from being finished
   for burst_ms, the next ones are held until it is (it shows the text of a
   moment ago, whole), or the document is, or for hold_max_ms at most; then
   they are given to the engine at once. false: every edit at once. *)
let hold_in_bursts = true
let burst_ms = 300.
let hold_max_ms = 2000.

(* While the user types, the engine stops after the last page in the
   viewport, until the edits stop for typing_idle_ms: the pages after it
   would be thrown away by the next edit. In low power mode, it stops there
   always, until a later page is shown (or the whole document is asked for:
   the PDF). *)
let typing_idle_ms = 300.

(* The page shown by the UI (index), whose display comes first, and the last
   page in the viewport (infinity: the space after the pages too) *)
let view = ref (-1.) and view_last = ref Float.infinity
(* (to the engine: the snapshots stay close in view, see snapshot_at_page) *)
let set_engine_view m =
  if !view < 0. then M.tex_set_view m (-1) (-1)
  else M.tex_set_view m (int_of_float !view) (if Float.is_finite !view_last then int_of_float !view_last else 1_000_000_000)
(* The passes at the end of the document (see converge in rmain.c): on
   until they settle, as the page asks; the times they settled in the engine
   running (its count), to tell the page *)
let converge_on = ref true and converge_settled = ref 0
(* The passes off, they turn on by themselves when the bibliography
   changes, as the page asks *)
let converge_bibliography = ref true
let low_power = ref false
let page_wait_ms = 150

(* Edits of a 'patch' message; version: of the texts with it *)
type patch = { path : string; edits : edit list; version : int option }

(* The engine side of a run: answers polls and forwards file changes. *)
type session = {
  m : M.t;
  mutable id : Msg.id;
  mutable live : bool;                       (* tex_start is running (possibly suspended) *)
  mutable state : string;                    (* running, done, paused, failed, typing, shown *)
  mutable wake : (int -> unit) option;       (* resolves a suspended poll *)
  mutable stop_requested : bool;
  mutable last_yield : float;
  mutable loop : int * float;                (* cycle, since *)
  mutable fatal : string option;             (* message of the last fatal error *)
  mutable held : patch list;                 (* patches not given to the engine yet (bursts), reversed *)
  held_base : bytes Js.Strings.t;            (* path → its text before them: the engine's *)
  mutable held_since : float;
  mutable held_cursor : (string * int) option; (* the cursor in the text with them *)
  mutable last_edit : float;                 (* when the last change came *)
  mutable recheck : (unit -> unit) option;   (* waiting after the pages shown: whether to go on *)
  mutable recheck_timer : Brr.G.timer_id;
  mutable whole : bool;                      (* the whole document wanted, low power or not *)
  mutable changed_since : float option;      (* first change given since the page shown was finished *)
  mutable outputs : bytes Ordered.t option;  (* path → contents of the files TeX wrote, as last posted *)
  (* The version of the texts given to the engine (not those held): the
     output posted after it is made of them (rmain.c: post_output) *)
  mutable given : int;
  mutable drawn : unit -> unit;
  (* The queries the engine answers later (at the place they are about):
     their numbers there, and here *)
  mutable pending : (int * Msg.id) list;
}

let new_session m = {
  m; id = Msg.no_id; live = false; state = "running"; wake = None; stop_requested = false; last_yield = now ();
  loop = (-1, 0.); fatal = None; held = []; held_base = Js.Strings.create 8; held_since = 0.; held_cursor = None;
  last_edit = 0.; recheck = None; recheck_timer = 0; whole = false; changed_since = None; outputs = None;
  given = !files_version; drawn = (fun () -> ());
  pending = [];
}

(* Files written by an earlier session (kept by the page): before tex_start *)
let seed_outputs s seeds =
  List.iter (fun (path, data) ->
      with_string s.m path (fun path_ptr ->
          with_bytes s.m data (fun ptr n -> M.tex_seed_output s.m path_ptr ptr n)))
    seeds

(* The files TeX wrote, as they are now: f path data, data a view of the
   memory of the engine *)
let read_outputs s f =
  let p = ref (M.tex_outputs s.m) in
  let next () = let n = M.read_u32 s.m !p in p := M.ptr_add !p 4; n in
  for _ = 1 to next () do
    let n = next () in
    let path = Jstr.to_string (Js.decode (M.view s.m !p n)) in
    p := M.ptr_add !p n;
    let len = next () in
    let data = M.view s.m !p len in
    p := M.ptr_add !p len;
    f path data
  done

let same = Uint8.equal

(* The caches LuaTeX made, kept across sessions in a database of the worker
   (those of the fonts the archive does not have, luaotfload's names when it
   made them again): a session starts with them. By archive ([key], the
   luatex_cache of the bundle), whose name has the hash of its deployment,
   as LuaTeX's bytecode is that of its build: the others are deleted. Only
   the .luc of a cache that has one, as in the archive (luaotfload and
   luatexja read it instead). *)
module Made_caches = struct
  let key : string option ref = ref None

  let db = lazy (Indexed_db.open_ "texpresso-luatex-caches" 1 ~stores:[ "files" ])

  (* The store of the files, in a transaction of its own *)
  let store mode =
    Fut.map (fun db -> Result.bind db (fun db ->
        try Ok (Indexed_db.store db "files" mode)
        with Js_error.Error e -> Error e))
      (Lazy.force db)

  let warn what e = Brr.Console.warn [ Jstr.v ("Worker: " ^ what ^ ":"); e ]
  let file_key key path : Indexed_db.key = Arr [ Str key; path ]

  (* [key, path] → contents, into [files] (not over theirs) *)
  let load files =
    match !key with
    | None -> Fut.return ()
    | Some key ->
      Fut.bind (store `Readwrite) (function
          | Error e -> warn "the caches of LuaTeX of earlier sessions" e; Fut.return ()
          | Ok st ->
            try
              (* ([key, []]: after the keys [key, path]) *)
              let after = file_key key (Arr []) in
              Indexed_db.delete st (Indexed_db.upper_bound (Arr [ Str key ]) ~open_:true);
              Indexed_db.delete st (Indexed_db.lower_bound after ~open_:true);
              let r = Indexed_db.bound (file_key key (Str "")) after ~lower_open:false ~upper_open:true in
              let keys = Indexed_db.get_all_keys st r and values = Indexed_db.get_all st r in
              Fut.bind keys (fun keys -> Fut.map (fun values ->
                  match keys, values with
                  | Ok keys, Ok values ->
                    let n = Array.length keys in
                    for i = 0 to n - 1 do
                      let path = match keys.(i) with Arr [ _; Str path ] -> path | _ -> "" in
                      if not (Js.Strings.mem files path) then
                        Js.Strings.replace files path values.(i)
                    done;
                    if n > 0 then console_log (Printf.sprintf "Worker: %d caches of LuaTeX from earlier sessions" n)
                  | Error e, _ | _, Error e -> warn "the caches of LuaTeX of earlier sessions" e) values)
            with Js_error.Error e -> warn "the caches of LuaTeX of earlier sessions" e; Fut.return ())

  (* The caches a run made, already in [files] *)
  let save files made =
    let kept (path, _) =
      (* (not the files lualibs writes to see if it can) *)
      not (Filename.check_suffix path ".tmp") &&
      let stem = if Filename.check_suffix path ".lua" then Some (Filename.chop_suffix path ".lua")
        else if Filename.check_suffix path ".lua.gz" then Some (Filename.chop_suffix path ".lua.gz")
        else None in
      match stem with
      | Some stem -> List.exists (String.equal "names") (String.split_on_char '/' path) || not (Js.Strings.mem files (stem ^ ".luc"))
      | None -> true in
    match !key, List.filter kept made with
    | None, _ | _, [] -> ()
    | Some key, made ->
      Fut.await (store `Readwrite) (function
          | Error e -> warn "the caches of LuaTeX not kept" e
          | Ok st ->
            try List.iter (fun (path, data) -> Indexed_db.put st data (file_key key (Str path))) made
            with Js_error.Error e -> warn "the caches of LuaTeX not kept" e)
end

(* The files TeX wrote (.aux, .toc...), to the page each time the document
   is finished: those that changed, all of them the first time. The caches
   luaotfload and luatexja made go to [engine_files], for the next runs,
   which would make them again (see Made_caches). *)
let post_outputs engine_files s =
  let first = Option.is_none s.outputs and outputs = Ordered.create () and put = ref [] and made = ref [] in
  read_outputs s (fun path data ->
      if String.starts_with ~prefix:"luatex-cache/" path && not (Js.Strings.mem engine_files path) then
        made := (path, Brr.Tarray.slice data) :: !made;
      match Option.bind s.outputs (fun o -> Ordered.find o path) with
      | Some old when same old data -> Ordered.set outputs path old
      | _ ->
        let copy = Brr.Tarray.slice data in
        put := (path, copy) :: !put;
        Ordered.set outputs path copy);
  let remove = match s.outputs with
    | Some o -> List.filter (fun path -> not (Ordered.mem outputs path)) (Ordered.keys o)
    | None -> [] in
  List.iter (fun (path, data) -> Js.Strings.replace engine_files path data) !made;
  Made_caches.save engine_files !made;
  s.outputs <- Some outputs;
  post (Outputs { id = s.id; put = List.rev !put; remove; all = first })

(* Returns 1 if the change invalidates part of the run. *)
let set_file s path data =
  with_string s.m path (fun path_ptr ->
      with_bytes s.m data (fun ptr n -> M.tex_set_file s.m path_ptr ptr n))

(* Returns 1 if the edits invalidate part of the run. They are applied from
   the last one, so that offsets stay valid; if the engine cannot patch the
   file, it gets the whole new contents (then whole ()). *)
let patch_engine_file ?(whole = fun () -> ()) s path (edits : edit list) =
  with_string s.m path (fun path_ptr ->
      let rec go invalidated = function
        | [] -> invalidated
        | (from, to_, text) :: rest ->
          let r = with_bytes s.m text (fun ptr n -> M.tex_patch_file s.m path_ptr from to_ ptr n) in
          if r < 0 then begin
            whole ();
            set_file s path (Option.get (Ordered.find user_files path))
          end
          else go (invalidated lor r) rest in
      go 0 (List.rev edits))

(* An answer of the engine at [p]: its fields, or the number of the query
   it answers later (see tex_query in driver/src/rmain.c) *)
let answer_at s p =
  let n = M.read_u32 s.m p in
  (* (0xFFFFFFFF: -1 in 32 bits) *)
  if n < 0 then Error (M.read_u32 s.m (M.ptr_add p 4))
  else begin
    let fields = Jstr.cuts ~sep:(Jstr.v "\000") (Js.decode (M.view s.m (M.ptr_add p 4) n)) in
    (* (after the last NUL) *)
    Ok (List.rev (List.tl (List.rev fields)))
  end

(* A question of the editor about the document, at a place of it: the
   fields of the answer, or its number when it comes later, as the engine
   reaches the place *)
let query s ~kind ~path ~line ~column ~arg ~flag =
  with_string s.m path (fun path_ptr ->
      with_string s.m arg (fun arg_ptr ->
          answer_at s (M.tex_query s.m kind path_ptr line column arg_ptr flag)))

(* The answers of the queries that came, posted *)
let answer_pending s =
  if s.pending <> [] then
    s.pending <- List.filter (fun (id, qid) ->
        match answer_at s (M.tex_query_answer s.m id) with
        | Ok fields -> post (Answer { qid; fields = Some fields }); false
        | Error _ -> true) s.pending

(* No answer for the queries waiting: the run is over *)
let drop_pending s =
  List.iter (fun (_, qid) -> post (Answer { qid; fields = None })) s.pending;
  s.pending <- []

(* The version of the texts the engine has now: that of the places of the
   clock it reads in them (tex_set_version, ui/edits.js) *)
let give s version =
  s.given <- version;
  M.tex_set_version s.m version

(* Whether a new edit waits: the engine is running, and edits have kept the
   page shown from being finished for a while *)
let holding s =
  if not hold_in_bursts || Option.is_some s.wake || !view < 0. then false
  else not (List.is_empty s.held) || (match s.changed_since with Some t -> now () -. t > burst_ms | None -> false)

(* While edits are held, the cursor too: it is in the text with them, and
   in the engine's text it would be further, past the line it is on (the
   engine keeps a snapshot before that line, for the next edits) *)
let rec set_cursor s path offset =
  if not (List.is_empty s.held) || holding s then s.held_cursor <- Some (path, offset)
  else with_string s.m path (fun ptr -> M.tex_set_cursor s.m ptr offset)

(* The held edits, to the engine: true if they invalidate part of the run.
   A file patched whole has the later edits already. *)
and release s =
  let held = List.rev s.held and whole = Js.Strings.create 4 in
  s.held <- [];
  Js.Strings.reset s.held_base;
  s.held_since <- 0.;
  let invalidated = ref false in
  List.iter (fun { path; edits; version } ->
      if not (Js.Strings.mem whole path)
      && patch_engine_file ~whole:(fun () -> Js.Strings.replace whole path ()) s path edits <> 0 then
        invalidated := true;
      Option.iter (give s) version)
    held;
  let cursor = s.held_cursor in
  s.held_cursor <- None;
  Option.iter (fun (path, offset) -> set_cursor s path offset) cursor;
  if !invalidated then s.changed_since <- Some (now ());
  !invalidated

(* The text of a file of the project as the engine has it: before the edits
   held (a file it opens while they are held is patched with them when they
   are given; its places are read in the version given) *)
let text_of s path =
  match Js.Strings.find_opt s.held_base path with Some b -> Some b | None -> Ordered.find user_files path

(* The page shown, or the document, is finished: the edits held go on *)
let finished_shown s =
  s.changed_since <- None;
  release s

let resume s value =
  let wake = s.wake in
  s.wake <- None;
  s.recheck <- None;
  Brr.G.stop_timer s.recheck_timer;
  s.state <- "running";
  Option.iter (fun w -> w value) wake

let stop s =
  s.stop_requested <- true;
  resume s 1

let wait s state message =
  s.state <- state;
  post (message s.id);
  Later (M.Promise.create (fun resolve _ -> s.wake <- Some resolve))

(* Changes from the page. The engine rolls back when it next polls; a
   waiting engine is woken up only if the change affects the run. In a
   burst, edits are held (see hold_in_bursts).
   before: the text of the file patched before the patch *)
let update s ?(put = []) ?patch ?before () =
  s.last_edit <- now ();
  let files = List.map fst put in
  match patch, before with
  | Some p, Some before when List.is_empty files && holding s ->
    if not (Js.Strings.mem s.held_base p.path) then Js.Strings.replace s.held_base p.path before;
    s.held <- p :: s.held;
    if s.held_since = 0. then s.held_since <- now ()
  | _ ->
    (* (held edits first: they come before) *)
    let invalidated = ref (release s) in
    List.iter (fun path ->
        match Ordered.find user_files path with
        | Some data -> if set_file s path data <> 0 then invalidated := true
        | None -> ())
      files;
    (match patch with
     | Some p -> if patch_engine_file s p.path p.edits <> 0 then invalidated := true
     | None -> ());
    give s !files_version;
    if !invalidated && Option.is_none s.changed_since then s.changed_since <- Some (now ());
    if Option.is_some s.wake then begin
      if !invalidated then resume s 0
      (* Waiting after the pages shown, for the typing to stop: longer *)
      else if s.state = "typing" then Option.iter (fun f -> f ()) s.recheck
      else post (Unchanged s.id)
    end

(* After page, the last in the viewport: waits while the user types, and in
   low power mode until a later page is shown (said with 'shown'). 1: stop. *)
let wait_shown s page =
  if s.stop_requested then Now 1
  else begin
    let stays () = !low_power && not s.whole && float page >= !view_last in
    let typing () = s.last_edit +. typing_idle_ms -. now () in
    if not (stays ()) && typing () <= 0. then Now 0
    else begin
      let said = ref false and idle_since = ref None in
      Later (M.Promise.create (fun resolve _ ->
          s.wake <- Some resolve;
          let recheck () =
            Brr.G.stop_timer s.recheck_timer;
            let left = typing () in
            if left > 0. then begin
              s.state <- "typing";
              if Option.is_none !idle_since then begin
                idle_since := Some (now ());
                post (Typing { id = s.id; page })
              end;
              s.recheck_timer <- Brr.G.set_timeout ~ms:(int_of_float (Float.ceil left))
                  (fun () -> Option.iter (fun f -> f ()) s.recheck)
            end else if stays () then begin
              s.state <- "shown";
              if not !said then post (Shown { id = s.id; page });
              said := true
            end else begin
              Option.iter (fun since ->
                  post (Idled { id = s.id; ms = now () -. since }))
                !idle_since;
              resume s 0
            end in
          s.recheck <- Some recheck;
          recheck ()))
    end
  end

let wait_drawn s page =
  post (Page { id = s.id; page });
  M.Promise.create (fun resolve _ ->
      let timer = ref 0 in
      s.drawn <- (fun () ->
          Brr.G.stop_timer !timer;
          s.drawn <- (fun () -> ());
          s.last_yield <- now ();
          (* Shown: the edits held go on (the engine rolls back for them) *)
          ignore (finished_shown s);
          resolve (if s.stop_requested then 1 else 0));
      timer := Brr.G.set_timeout ~ms:page_wait_ms (fun () -> s.drawn ()))

(* ---------------------------------------------------------------
   The worker *)

let main bundles default_bundle =
  let bundle : Msg.bundle =
    match Msg.bundle bundles (param "bundle") with
    | Some b -> b
    | None -> Option.get (Msg.bundle bundles (Some default_bundle)) in
  (* The engine (`worker.js?engine=luatex`: LuaLaTeX, with the format of the
     bundle for it; XeLaTeX otherwise) *)
  let luatex = (match param "engine" with Some "luatex" -> true | _ -> false) && Option.is_some bundle.luatex_format in
  console_log (Printf.sprintf "🟢 Worker: bundle %s, %s, %s" bundle.name (if luatex then "LuaLaTeX" else "XeLaTeX")
                 (if M.threaded () then "the engine in a thread (no JSPI)" else "JSPI"));

  let files = Worker_bundle.create bundle in
  let bundle_set = Worker_bundle.set files in
  let prefetch_preambles = Worker_bundle.prefetch_preambles files in
  let fetch_bundle_file = Worker_bundle.fetch files in

  (* name → contents: the files given to the engine before those of the
     bundle, the caches of luaotfload and luatexja made with the LuaTeX
     format (luatex_cache, an ustar archive: see deploy/luatex-format.sh),
     and those the runs of this session and of the earlier ones made (see
     post_outputs, Made_caches) *)
  let engine_files : bytes Js.Strings.t = Js.Strings.create 16 in

  (* -------------------------------------------------------------
     Host interface used by the engine (see fs_lookup/fs_fetch in
     driver/src/rmain.c)

     lookup returns the index of the first matching candidate, user files
     first ([0, n)), then bundle ([n, 2n)), or -1. The contents are kept
     until the engine fetches them, so each bundle file is downloaded once. *)

  (* (/fonts/NAME: a font of the bundle, as the LuaTeX engine names them in
     the DVI, for xdvipdfmx; see lio.c) *)
  let candidates path exts =
    let path = if String.starts_with ~prefix:"/fonts/" path then String.sub path 7 (String.length path - 7) else path in
    Array.of_list (path :: List.map (fun ext -> path ^ ext) exts) in
  let lower s = Jstr.to_string (Jstr.lowercased (Jstr.v s)) in
  (* Lower-case name → name, for case-insensitive lookups in the bundle *)
  let bundle_nocase = ref None in

  (* Called by the engine (host_poll): non-zero to stop it, or a promise of
     that. *)
  let last_sample = ref 0. in
  let poll s reason cycle =
    answer_pending s;
    Option.iter (fun l -> if l > !memory_grown_mb then memory_grown_mb := l) (M.tex_memory_limit s.m);
    (* (the memory, every 2 s at most) *)
    let t = now () in
    if t -. !last_sample > 2000. then begin
      last_sample := t;
      Queue.push (Printf.sprintf "%d MB at step %d" (M.tex_memory s.m) cycle) memory_samples;
      if Queue.length memory_samples > 6 then ignore (Queue.pop memory_samples)
    end;
    (* (the passes turned on by the engine: the bibliography changed) *)
    if not !converge_on && not s.stop_requested && M.tex_converge_on s.m then begin
      converge_on := true;
      post (Passes s.id)
    end;
    if reason = poll_done then begin
      post_outputs engine_files s;
      let n = M.tex_converge_settled s.m in
      (* (not those of a run stopped: a new one starts with its own) *)
      if n > !converge_settled && not s.stop_requested then begin
        converge_settled := n;
        converge_on := false;
        post (Converged s.id)
      end
    end;
    if s.stop_requested then Now 1
    else begin
      let now_ = now () in
      if not (List.is_empty s.held) && now_ -. s.held_since > hold_max_ms then ignore (release s);
      (* Held edits instead of waiting: the engine goes on with them *)
      if reason = poll_done then begin
        s.whole <- false;
        if finished_shown s then Now 0 else wait s "done" (fun id -> Done id)
      end
      else if reason = poll_failed then
        (if finished_shown s then Now 0
         else wait s "failed" (fun id -> Failed { id; message = s.fatal }))
      else begin
        let looping =
          if reason <> poll_expansion then None
          else if fst s.loop <> cycle then (s.loop <- (cycle, now_); None)
          else if now_ -. snd s.loop > loop_ms then
            Some (if finished_shown s then Now 0 else wait s "paused" (fun id -> Paused { id; cycle }))
          else None in
        match looping with
        | Some a -> a
        | None ->
          (* At the end of the page being looked at, wait for the page to
             show it before computing the next ones (at most page_wait_ms) *)
          let at_page =
            if reason <> poll_page then None
            else begin
              let page = cycle - 1 in
              let drawn = if float page = !view then Some (wait_drawn s page) else None in
              (* After the last page in the viewport: maybe a wait *)
              if float page >= !view_last && !view >= 0. && (!low_power || now_ -. s.last_edit < typing_idle_ms) then
                Some (match drawn with
                    | Some d -> then_ d (fun stop -> if stop <> 0 then Now stop else wait_shown s page)
                    | None -> wait_shown s page)
              else Option.map (fun d -> Later d) drawn
            end in
          match at_page with
          | Some a -> a
          | None ->
            (* At the end of another page, its outputs are posted: yield
               anyway, so that edits made meanwhile are seen before the next
               page *)
            if reason <> poll_page && now_ -. s.last_yield < yield_ms then Now 0
            else then_ (yield_task ()) (fun _ ->
                s.last_yield <- now ();
                Now (if s.stop_requested then 1 else 0))
      end
    end in

  let make_host m (set : Prefetch.list) (session : session option) =
    let found = ref None and minted_answer = ref None in
    (* (the export of the PDF has no session) *)
    let text_of path = match session with Some s -> text_of s path | None -> Ordered.find user_files path in
    let rec try_bundle candidates i =
      let n = Array.length candidates in
      let i = ref i in
      while !i < n && not (Js.Strings.mem set.folders candidates.(!i)) do incr i done;
      if !i = n then Now (-1)
      else begin
        let i = !i in
        let on_data = function
          | None -> try_bundle candidates (i + 1)
          | Some data -> found := Some data; note_file candidates.(i); Now (n + i) in
        then_ (M.Promise.of_fut (fetch_bundle_file candidates.(i))) on_data
      end in
    let lookup path exts =
      found := None;
      let candidates = candidates path exts in
      let n = Array.length candidates in
      let rec user i = if i = n then None else match text_of candidates.(i) with
          | Some data ->
            found := Some data;
            note_file (Printf.sprintf "(a file of the project, %s, %d KB)"
                         (Jstr.to_string (Path.extension (Jstr.v candidates.(i)))) (Brr.Tarray.length data lsr 10));
            Some (Now i)
          | _ -> user (i + 1) in
      (* (the engine's files, as files of the bundle) *)
      let rec engine i = if i = n then None else match Js.Strings.find_opt engine_files candidates.(i) with
          | Some data -> found := Some data; note_file candidates.(i); Some (Now (n + i))
          | None -> engine (i + 1) in
      let others () = match engine 0 with Some a -> a | None -> try_bundle candidates 0 in
      match user 0 with
      | Some a -> a
      | None ->
        (* (a project whose files are read as they are looked up: asked
           for, those not asked yet) *)
        let ask = List.filter (fun c -> not (Js.Strings.mem missing c)) (Array.to_list candidates) in
        match Scripts.project_file (), ask with
        | Some get, _ :: _ ->
          then_ (M.Promise.of_fut (get ask)) (function
              | Some (path, data) ->
                Ordered.set user_files path data;
                (match user 0 with Some a -> a | None -> others ())
              | None -> List.iter (fun c -> Js.Strings.replace missing c ()) ask; others ())
        | _ -> others () in
    (* After lookup failed: the name of a file matching a candidate when
       ignoring case, user files first, or null. *)
    let lookup_nocase path exts =
      let candidates = Array.map lower (candidates path exts) in
      let user = Js.Strings.create 16 in
      List.iter (fun name -> let l = lower name in if not (Js.Strings.mem user l) then Js.Strings.replace user l name)
        (Ordered.keys user_files);
      match Array.find_map (Js.Strings.find_opt user) candidates with
      | Some name -> Some name
      | None ->
        let nocase = match !bundle_nocase with
          | Some t -> t
          | None ->
            let t = Js.Strings.create 4096 in
            Array.iter (fun name -> let l = lower name in if not (Js.Strings.mem t l) then Js.Strings.replace t l name) set.names;
            bundle_nocase := Some t;
            t in
        Array.find_map (Js.Strings.find_opt nocase) candidates in
    let fetch ptr size =
      (* The engine always fetches the file it just looked up. *)
      match !found with
      | None -> 0
      | Some data ->
        M.write m ptr (Brr.Tarray.sub ~start:0 ~stop:(Int.min size (Brr.Tarray.length data)) data);
        found := None;
        1 in
    (* latexminted (lio_system, minted.ml): the size of the answer, which
       minted_fetch copies: the status, the number of files, then each name,
       contents and places (lengths in 4 bytes, little-endian). The places
       (those of a highlight): the number of runs of the code in the data
       file, then each (offset in the code, length, offset there); the
       number of runs of the contents, then each (offset, length, offset in
       the code, exact); all in 4 bytes *)
    let slash_re = Js.re {|^\.\/|} in
    let minted args data =
      let status, files = Minted.run args data (fun name ->
          Option.map Js.decode (text_of (Jstr.to_string (Js.replace slash_re ~by:"" name)))) in
      let places_of = function
        | None -> Brr.Tarray.create Brr.Tarray.Uint8 0
        | Some (p : Minted.places) ->
          let words = List.length p.code :: List.concat_map (fun (a, b, c) -> [ a; b; c ]) p.code
                      @ List.length p.text :: List.concat_map (fun (o, n, c, e) -> [ o; n; c; if e then 1 else 0 ]) p.text in
          let b = Brr.Tarray.create Brr.Tarray.Uint8 (4 * List.length words) in
          List.iteri (fun i w -> set_u32 b (4 * i) w) words;
          b in
      let parts = List.concat_map (fun (name, text, places) -> [ Js.encode name; Js.encode text; places_of places ]) files in
      let out = Brr.Tarray.create Brr.Tarray.Uint8 (8 + List.fold_left (fun n p -> n + 4 + Brr.Tarray.length p) 0 parts) in
      set_u32 out 0 status;
      set_u32 out 4 (List.length files);
      let at = ref 8 in
      List.iter (fun p ->
          set_u32 out !at (Brr.Tarray.length p);
          Brr.Tarray.set_tarray out ~dst:(!at + 4) p;
          at := !at + 4 + Brr.Tarray.length p)
        parts;
      minted_answer := Some out;
      Brr.Tarray.length out in
    let minted_fetch ptr size =
      Option.iter (fun a -> M.write m ptr (Brr.Tarray.sub ~start:0 ~stop:size a)) !minted_answer;
      minted_answer := None in
    { M.lookup; lookup_nocase;
      lookup_size = (fun () -> match !found with Some d -> Brr.Tarray.length d | None -> 0);
      fetch;
      poll = (fun reason cycle ->
          match session with
          | Some s -> poll s reason cycle
          | None -> Js_error.throw (Jstr.v "poll without a session"));
      minted = (fun args data ->
          (* (a source missing: the engine waits for it, then runs again) *)
          let rec answer () =
            match minted args data with
            | n -> Now n
            | exception Minted.Need path ->
              Later (M.Promise.create_from (fun resolve reject ->
                  Fut.await (Minted.load path) (fun () ->
                      (* (another error: thrown to the engine, as before) *)
                      match answer () with
                      | a -> resolve (promise_of a)
                      | exception e -> reject e))) in
          answer ());
      minted_fetch;
    } in


  (* -------------------------------------------------------------
     Initialise the WASM module (factory returns a promise) *)

  (* What the engine cannot start without is tried again for longer: over
     an unstable connection, the first attempts may fail (see
     startup_delays) *)
  let format_url = if luatex then Option.get bundle.luatex_format else bundle.format in
  let fetch_required url =
    Fut.map (fun { Prefetch.data; detail } ->
        match data with
        | Some d -> Ok d
        | None -> Error (Js_error.v (Jstr.v (Printf.sprintf "%s: %s" url (Option.value detail ~default:"not found")))))
      (Prefetch.fetch_retrying ~delays:Prefetch.startup_delays url) in
  let format = fetch_required format_url in

  let untar (tar : bytes) files =
    let text at n =
      let s = Jstr.to_string (Js.decode (Brr.Tarray.sub ~start:at ~stop:(Int.min (Brr.Tarray.length tar) (at + n)) tar)) in
      match String.index_opt s '\000' with Some i -> String.sub s 0 i | None -> s in
    let at = ref 0 in
    while !at + 512 <= Brr.Tarray.length tar && Js.byte tar !at <> 0 do
      let prefix = text (!at + 345) 155 and name = text !at 100 in
      let size = let s = String.trim (text (!at + 124) 12) in
        Js.parse_int ~radix:8 (Jstr.v (if s = "" then "0" else s)) in
      let size = if Float.is_nan size then 0 else int_of_float size in
      let typ = Js.byte tar (!at + 156) in
      if typ = Char.code '0' || typ = 0 then
        Js.Strings.replace files (if prefix <> "" then prefix ^ "/" ^ name else name)
          (Brr.Tarray.slice ~start:(!at + 512) ~stop:(Int.min (Brr.Tarray.length tar) (!at + 512 + size)) tar);
      at := !at + 512 + (size + 511) / 512 * 512
    done in
  let engine_cache : unit Fut.or_error =
    match luatex, bundle.luatex_cache with
    | true, Some url ->
      Made_caches.key := Some url;
      Fut.bind (fetch_required url) (function
          | Ok data -> untar data engine_files; Fut.map (fun () -> Ok ()) (Made_caches.load engine_files)
          | Error e -> Fut.return (Error e))
    | _ -> Fut.return (Ok ()) in

  let compile_retrying url : M.compiled Fut.or_error =
    (* (next to this script, as its imports: also when the worker is made
       from a blob, as in the webview of the VS Code extension) *)
    let url = Js.url url in
    let n = List.length Prefetch.startup_delays in
    let rec attempt k =
      Fut.bind (M.compile_streaming (Prefetch.retry_url url k)) (function
          | Ok m -> Fut.return (Ok m)
          | Error e ->
            (* Not the network: the same again *)
            if M.is_compile_error e || k = n then Fut.return (Error e)
            else begin
              Brr.Console.warn [ Jstr.v (Printf.sprintf "%s: %s, trying again" url (Jstr.to_string (Js_error.message e))) ];
              Fut.bind (Fut.tick ~ms:(List.nth Prefetch.startup_delays k)) (fun () -> attempt (k + 1))
            end) in
    attempt 0 in

  (* tex_start can only run once per instance, so each run gets a fresh one.
     The compiled module is shared: only instantiation is repeated. The last
     lines of the engine's stderr: when it aborts, the reason (in crash
     reports, see start). *)
  let stderr_tail = Queue.create () and memory_events = Queue.create () in
  let engine_build = if luatex then "dluatex-bin" else "dxetex-bin" in
  let build = engine_build ^ "-jspi" in
  let ( let* ) = Fut.Result_syntax.( let* ) in
  (* (an exception in a future would leave it pending: an error instead) *)
  let guard f = try f () with e -> Fut.return (Error (Js_error.of_any e)) in
  let wasm : (unit -> (M.t * session) Fut.or_error) Fut.or_error =
    let init =
      let factory = M.import_factory (Printf.sprintf "./%s.js" build) in
      let compiled = compile_retrying (build ^ ".wasm") in
      let* factory = factory in
      let* compiled = compiled in
      let* set = bundle_set in
      let* _ = format in (* ready when the engine is *)
      let* () = engine_cache in
      let instantiate () =
        let print_err text =
          (* (what the engine says as it runs: not errors, those are in
             its log) *)
          Brr.Console.log [ text ];
          Queue.push (Jstr.slice ~stop:200 text) stderr_tail;
          if Queue.length stderr_tail > 12 then ignore (Queue.pop stderr_tail);
          (* (what the engine did of its memory: kept apart, for the report) *)
          if Jstr.starts_with ~prefix:(Jstr.v "Memory:") text then begin
            Queue.push (Jstr.slice ~stop:200 text) memory_events;
            if Queue.length memory_events > 4 then ignore (Queue.pop memory_events)
          end in
        Fut.map (Result.map (fun m ->
            let s = new_session m in
            M.set_session m ~fatal:(fun () -> s.fatal) ~set_fatal:(fun f -> s.fatal <- f) ~given:(fun () -> s.given);
            M.set_host m (make_host m set (Some s));
            m, s))
          (M.instantiate ~print_err factory compiled) in
      console_log "🟢 Worker: WASM runtime ready";
      (* Tell the main thread we are ready *)
      post Ready;
      Fut.return (Ok instantiate) in
    Fut.map (fun r ->
        (match r with
         | Error e ->
           Brr.Console.error [ Jstr.v "❌ Worker: WASM init failed"; e ];
           post (Init_failed e)
         | Ok _ -> ());
        r)
      init in

  (* -------------------------------------------------------------
     PDF export: xdvipdfmx (driver/src/xdvipdfmx), a module of its own,
     downloaded the first time. It keeps global state: an instance per
     export. Files are looked up as TeX's: it is linked with JSPI too, its
     export suspended while bundle files download. *)
  let xdvipdfmx = ref None in
  let export_pdf (xdv : bytes) : (bytes option * Jstr.t) Fut.or_error =
    let module_ = match !xdvipdfmx with
      | Some m -> m
      | None ->
        let m =
          let factory = M.import_factory "./xdvipdfmx.js" in
          let compiled = compile_retrying "xdvipdfmx.wasm" in
          let* factory = factory in
          let* compiled = compiled in
          Fut.return (Ok (factory, compiled)) in
        let m = Fut.map (fun r -> (match r with Error _ -> xdvipdfmx := None | Ok _ -> ()); r) m in
        xdvipdfmx := Some m;
        m in
    let* (factory, compiled) = module_ in
    let* set = bundle_set in
    let* m = M.instantiate factory compiled in
    guard @@ fun () ->
    M.set_host m (make_host m set None);
    let n = Brr.Tarray.length xdv in
    let ptr = M.malloc m n in
    M.write m ptr xdv;
    let* failed = M.xdvipdfmx_export m ptr n (date_now () /. 1000.) 1 in
    let log = M.utf8_to_string m (M.xdvipdfmx_log m) in
    let at = M.xdvipdfmx_pdf m in
    let pdf = if failed <> 0 then None
      else Some (M.copy m at (M.xdvipdfmx_pdf_size m)) in
    Fut.return (Ok (pdf, log)) in

  (* -------------------------------------------------------------
     Running the engine *)

  (* The current session, while tex_start runs. *)
  let session = ref None in
  let cursor = ref None in (* last (path, offset), applied to new sessions *)

  (* The engine aborted for lack of memory (retcon_trail's fail: the arena
     could not grow): a fresh instance starts with none of it *)
  let out_of_memory = Js.re "^retcon_trail: (out of memory|the arena is full)" in

  (* Above this memory (MB of its arena), the engine releases the history
     kept for backtracking and goes on as a run without it: an edit before
     that point restarts the run from scratch. The wasm memory has 2 GB at
     most, the tables of the arena and its growth included. *)
  (* (the history kept up to it: higher where the device has the memory,
     the engine growing to 4 GB) *)
  let memory_limit_mb = (match M.device_memory_gb () with Some g when g >= 8. -> 2400 | _ -> 1400)
  and max_restarts = 3 in

  (* (tests: worker.js?ballast=MB, that much of the memory taken first, so
     that the engine's blocks are past it, past 2 GB; the history kept as
     without it) *)
  let ballast_mb = match param "ballast" with Some b -> Option.value (int_of_string_opt b) ~default:0 | None -> 0 in
  let run m s fmt name : (int * bool * string option) Fut.or_error =
    for _ = 1 to ballast_mb / 256 do ignore (alloc m (256 lsl 20)) done;
    let n = Brr.Tarray.length fmt in
    let fmt_ptr = alloc m n in
    if M.is_null fmt_ptr then Fut.return (Error (Js_error.v (Jstr.v "Failed to allocate buffer for format.")))
    else begin
      M.write m fmt_ptr fmt;
      let time = int_of_float (Float.floor (date_now () /. 1000.)) in
      (* Returns a promise. When the engine unwinds (fatal error, or changes during a cycle), the stack
         pointer is restored and the engine resumes on the same heap: it
         rolls back to a snapshot, after waiting for a change in case of
         fatal error. *)
      (* (thrown through the wasm frames when the engine abandons the
         current cycle (dmain.c, the former driver); the run continues with
         tex_resume) *)
      M.set_unwind m;
      let sp = M.stack_save m in
      let name_bytes = Js.encode (Jstr.v name) in
      let name_ptr = alloc m (Brr.Tarray.length name_bytes + 1) in
      M.write m name_ptr name_bytes;
      M.write_byte m (M.ptr_add name_ptr (Brr.Tarray.length name_bytes)) 0;
      (* (the engine reads the texts as they are now) *)
      give s !files_version;
      (* (the engine keeps the format, fmt_ptr: not freed) *)
      let rec loop call =
        Fut.bind (call ()) (function
            | Ok result -> Fut.return (Ok result)
            | Error e ->
              match M.unwind_reason e with
              | Some reason ->
                M.stack_restore m sp;
                s.fatal <- (if reason = unwind_fatal then Some (M.unwind_message e) else None);
                loop (fun () -> M.tex_resume m)
              | None -> Fut.return (Error e)) in
      Fut.map (Result.map (fun result ->
          let fatal = if result = tex_failed then s.fatal else None in
          console_log (Printf.sprintf "Start function returned: %d%s" result
                         (match fatal with Some f -> Printf.sprintf " (fatal: %s)" f | None -> ""));
          result, result = tex_done, fatal))
        (loop (fun () -> M.tex_start m fmt_ptr n name_ptr time))
    end in

  let start instantiate fmt name id seeds : (bool * string option) Fut.or_error =
    (* restarts in a row without an edit (passes of the document) *)
    let rec go ~restarted ~passes ~version seeds =
      let* (m, s) = instantiate () in
      guard @@ fun () ->
      session := Some s;
      s.id <- id;
      s.live <- true;
      seed_outputs s seeds;
      converge_settled := 0;
      M.tex_set_converge m !converge_on;
      M.tex_set_converge_bibliography m !converge_bibliography;
      Option.iter (fun (path, offset) -> set_cursor s path offset) !cursor;
      set_engine_view m;
      M.tex_set_memory_limit m (max !memory_grown_mb (match param "memlimit" with
          | Some l -> Option.value (int_of_string_opt l) ~default:memory_limit_mb (* (tests) *)
          | None -> memory_limit_mb + ballast_mb));
      Queue.clear stderr_tail;
      Queue.clear memory_events;
      Queue.clear recent_files;
      Queue.clear memory_samples;
      Fut.bind (guard (fun () -> run m s fmt name)) (function
          | Error err ->
            s.live <- false;
            drop_pending s;
            let runtime = M.is_runtime_error err in
            if not runtime then Fut.return (Error err)
            else begin
              let memory = Queue.fold (fun acc l -> acc || Js.test out_of_memory l) false stderr_tail in
              let mb = M.memory_mb m in
              if memory && not restarted then begin
                console_log (Printf.sprintf "Worker: out of memory (%d MB), restarting from scratch" mb);
                go ~restarted:true ~passes ~version seeds
              end else begin
                let failure = Js_error.v (if memory then Jstr.v "The engine ran out of memory" else Js_error.message err) in
                let tail = Jstr.concat ~sep:(Jstr.v "\n") (List.of_seq (Queue.to_seq stderr_tail)) in
                let lines q = String.concat "; " (List.of_seq (Queue.to_seq q)) in
                (* (what holds the memory, as the engine counts it) *)
                let parts = match List.map (M.tex_memory_part m) [ 0; 1; 2; 3; 4; 5; 6 ] with
                  | [ Some a; Some f; Some l; Some h; Some d; Some o; Some i ] ->
                    Printf.sprintf "arena %d MB, used %d MB (freed, kept by size: %d MB), history %d MB, %d checkpoint(s), outputs %d MB, inputs %d MB"
                      a f l h d o i
                  | _ -> "?" in
                let events = String.concat "; " (List.map Jstr.to_string (List.of_seq (Queue.to_seq memory_events))) in
                Js_error.set_stack failure
                  (Jstr.concat [ Js_error.stack err;
                                 Jstr.v (Printf.sprintf "\nmemory: %d MB (before: %s)\nparts: %s\nreleases: %s\nfiles: %s\nstderr:\n" mb
                                           (lines memory_samples) parts (if events = "" then "none" else events)
                                           (lines recent_files)); tail ]);
                Fut.return (Error failure)
              end
            end
          | Ok (result, success, fatal) ->
            s.live <- false;
            drop_pending s;
            if result <> tex_restart then Fut.return (Ok (success, fatal))
            else begin
              (* (the engine released its history, see memory_limit_mb: the
                 files written so far are those of the previous pass for the
                 new run) *)
              let seeds = ref seeds in
              read_outputs s (fun path data ->
                  let data = Brr.Tarray.slice data in
                  seeds := if List.exists (fun (p, _) -> String.equal p path) !seeds
                    then List.map (fun (p, d) -> p, if p = path then data else d) !seeds
                    else !seeds @ [ (path, data) ]);
              (* A document whose outputs do not settle: done as it is, the
                 next edit runs it again *)
              let passes = if !files_version = version then passes + 1 else 0 in
              let version = !files_version in
              if passes > max_restarts then begin
                console_log "Worker: the outputs do not settle, stopping";
                post_outputs engine_files s;
                Fut.return (Ok (true, None))
              end else begin
                console_log "Worker: restarting from scratch";
                go ~restarted ~passes ~version !seeds
              end
            end) in
    go ~restarted:false ~passes:0 ~version:!files_version seeds in

  (* -------------------------------------------------------------
     Message handling from the UI thread

     - { cmd: 'files', put: { path: string | Uint8Array }, remove: [path], version }
     - { cmd: 'patch', path, edits, version }  (version: of the texts with it,
       in the output made of them: the 'output' messages of the engine)
     - { cmd: 'cursor', path, offset }  (offset in bytes)
     - { cmd: 'start', id, name, seeds: { path: Uint8Array } }  (seeds: files
       written by TeX in an earlier session, as if by a previous pass)
     - { cmd: 'stop' }
     - { cmd: 'view', page, last }  the page shown, the last in the viewport
     - { cmd: 'power', low }    low power mode (see typing_idle_ms)
     - { cmd: 'whole' }         the whole document, low power or not, once

     Replies, for the run started with id:
     - { cmd: 'done', id }       the document is finished (again)
     - { cmd: 'paused', id, cycle }  the engine seems to loop, waiting for a change
     - { cmd: 'failed', id, message }  fatal error, waiting for a change
     - { cmd: 'unchanged', id }  a change did not affect the finished run
     - { cmd: 'shown', id, page }  low power mode: stopped after page, the last
       in the viewport, until a later one is shown
     - { cmd: 'typing', id, page }  stopped after page, the last in the viewport,
       until the edits pause (typing_idle_ms)
     - { cmd: 'idled', id, ms }  then going on, after waiting ms
     - { cmd: 'outputs', id, put: { path: Uint8Array }, remove: [path], all }
       when the document is finished: the files written by TeX that changed
       (all: every one, the first time)
     - { cmd: 'result', id, success, fatal }  the run is over
     - { cmd: 'exported', id, pdf, log, message }  after { cmd: 'export', id, xdv }:
       the PDF (null if it failed), the messages of xdvipdfmx, or an error *)
  let live () = match !session with Some s when s.live -> Some s | _ -> None in
  let onmessage : Msg.message -> unit = function
    | Files { put; remove; version } ->
      update_files put remove;
      Option.iter (fun v -> files_version := v) version;
      if not (List.is_empty put) then prefetch_preambles put;
      Option.iter (fun s -> update s ~put ()) (live ())
    | Patch { path; edits; version } ->
      let before = Ordered.find user_files path in
      patch_file path edits;
      Option.iter (fun v -> files_version := v) version;
      Option.iter (fun s -> update s ~patch:{ path; edits; version } ?before ()) (live ())
    (* The page shown, and the end of its display after a 'page' message *)
    | View { page; last } ->
      view := page;
      view_last := last;
      Option.iter (fun s -> set_engine_view s.m) !session;
      Option.iter (fun s -> Option.iter (fun f -> f ()) s.recheck) !session
    (* Low power mode: the engine stops after the pages shown *)
    | Power low ->
      low_power := low;
      Option.iter (fun s -> Option.iter (fun f -> f ()) s.recheck) !session
    (* The passes on (at once if the run is finished) or off *)
    | Bibliography on ->
      converge_bibliography := on;
      Option.iter (fun s -> M.tex_set_converge_bibliography s.m on) (live ())
    | Converge on ->
      converge_on := on;
      Option.iter (fun s ->
          if not s.stop_requested then begin
            M.tex_set_converge s.m on;
            if on && String.equal s.state "done" then resume s 0
          end) (live ())
    (* The whole document wanted (the PDF), until it is finished *)
    | Whole ->
      Option.iter (fun s -> s.whole <- true; Option.iter (fun f -> f ()) s.recheck) !session
    | Drawn -> Option.iter (fun s -> s.drawn ()) !session
    | Cursor { path; offset } ->
      cursor := Some (path, offset);
      Option.iter (fun s -> set_cursor s path offset) (live ())
    | Start { id; name; seeds } ->
      if Option.is_some (live ()) then post (Refused { id; message = "Engine is already running" })
      else begin
        let ready =
          let* instantiate = wasm in
          let* fmt = format in
          Fut.return (Ok (instantiate, fmt)) in
        Fut.await (Fut.bind ready (function
            | Ok (instantiate, fmt) -> start instantiate fmt name id seeds
            | Error e -> Fut.return (Error e)))
          (function
            | Ok (success, fatal) -> post (Result { id; success; fatal })
            | Error err ->
              Option.iter (fun s -> s.live <- false) !session;
              post (Error { id; error = err }))
      end
    | Stop -> Option.iter stop (live ())
    (* Completions and definitions (null: no engine to ask) *)
    | Query { qid; kind; path; line; column; arg; flag } ->
      let answer =
        try match live () with
          | Some s when M.has_tex_query s.m -> Some (s, query s ~kind ~path ~line ~column ~arg ~flag)
          | _ -> None
        with e -> Brr.Console.warn [ Jstr.v "query:"; Js_error.of_any e ]; None in
      (match answer with
       | Some (_, Ok fields) -> post (Answer { qid; fields = Some fields })
       | Some (s, Error id) ->
         (* (the engine goes on to the place, if it waits) *)
         s.pending <- (id, qid) :: s.pending;
         if Option.is_some s.wake then resume s 0
       | None -> post (Answer { qid; fields = None }))
    | Export { id; xdv } ->
      Fut.await (try export_pdf xdv with e -> Fut.return (Error (Js_error.of_any e))) (function
          | Ok (pdf, log) -> post (Exported { id; pdf; log })
          | Error e -> post (Export_failed { id; message = Js_error.message e }))
    | Unknown data -> Brr.Console.warn [ Jstr.v "Worker: unknown command"; data ] in
  Msg.on_message onmessage
