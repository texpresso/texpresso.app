(* (A module worker, loaded with type "module".)

   File lookups are resolved here, without involving the main thread:
   1. user files, pushed by the driver with 'files' messages;
   2. the bundle of the project (`worker.js?bundle=NAME`, the default
      otherwise): the files of its list, fetched where config.js says.

   The engine runs synchronously, so bundle fetches need one of:
   - "jspi": the engine is linked with JSPI (dxetex-bin-jspi.js). Lookups
     return Promises and the wasm stack is suspended while they are pending.
   - "sync": the plain build, fetching with synchronous XHR (allowed in
     workers). Works everywhere, but blocks the worker during fetches.

   The backend can be forced with `worker.js?backend=jspi|sync`.

   With JSPI, runs are incremental: when the document is finished, the engine
   waits (suspended) for changes to the user files, rolls back to the latest
   snapshot before the first change, and continues from there. File changes
   are also applied while the engine runs: it polls regularly, yielding to the
   event loop. With the sync backend, each run starts from scratch.

   worker.js calls main with the bundles of config.js (which a deployment
   replaces: it stays JavaScript). The engine (its Emscripten module) calls
   the functions of Module.host, and reads and writes Module.session.given
   and fatal: objects of JavaScript made here.

   (A port of worker.js.) *)

type bytes = Brr.Tarray.uint8

let global = Jv.global
let console_log s = Brr.Console.log [ Jstr.v s ]
let now () = Jv.to_float (Jv.call (Jv.get global "performance") "now" [||])
let date_now () = Jv.to_float (Jv.call (Jv.get global "Date") "now" [||])

(* postMessage({ fields }, transfer) *)
let post ?(transfer = []) fields =
  ignore (Jv.apply (Jv.get global "postMessage") [| Jv.obj fields; Jv.of_list Fun.id transfer |])

let param name =
  let params = Jv.new' (Jv.get global "URLSearchParams") [| Jv.get (Jv.get global "location") "search" |] in
  Jv.to_option Jv.to_string (Jv.call params "get" [| Jv.of_string name |])

let pick_backend () =
  match param "backend" with
  | Some forced when forced <> "" -> forced
  | _ -> if Js.Str.equal (Jv.typeof (Jv.get (Jv.get global "WebAssembly") "Suspending")) (Jstr.v "function") then "jspi" else "sync"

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

(* Object.entries of a message's object *)
let entries o = Jv.to_list (fun e -> Jv.to_string (Jv.Jarray.get e 0), Jv.Jarray.get e 1)
    (Jv.call (Jv.get global "Object") "entries" [| o |])
let contents v : bytes = if Js.Str.equal (Jv.typeof v) (Jstr.v "string") then Js.encode (Jv.to_jstr v) else Brr.Tarray.of_jv v

let update_files data =
  let put = Jv.get data "put" and remove = Jv.get data "remove" in
  if not (Jv.is_none put) then List.iter (fun (path, c) -> Ordered.set user_files path (contents c)) (entries put);
  if not (Jv.is_none remove) then List.iter (Ordered.remove user_files) (Jv.to_list Jv.to_string remove)

(* Edits of a text file: (from, to, bytes) replacing byte ranges of the
   current contents, in increasing order. *)
type edit = int * int * bytes
let edits_of v : edit list =
  Jv.to_list (fun e -> Jv.to_int (Jv.Jarray.get e 0), Jv.to_int (Jv.Jarray.get e 1), Brr.Tarray.of_jv (Jv.Jarray.get e 2)) v

let patch_file path (edits : edit list) =
  match Ordered.find user_files path with
  | None -> Jv.throw (Jstr.v ("patch of an unknown file: " ^ path))
  | Some old ->
    let len = List.fold_left (fun n (from, to_, text) -> n + Brr.Tarray.length text - (to_ - from)) (Brr.Tarray.length old) edits in
    let data = Brr.Tarray.create Brr.Tarray.Uint8 len in
    let src = ref 0 and dst = ref 0 in
    List.iter (fun (from, to_, text) ->
        Brr.Tarray.set_tarray data ~dst:!dst (Brr.Tarray.sub ~start:!src ~stop:from old);
        dst := !dst + (from - !src);
        Brr.Tarray.set_tarray data ~dst:!dst text;
        dst := !dst + Brr.Tarray.length text;
        src := to_)
      edits;
    Brr.Tarray.set_tarray data ~dst:!dst (Brr.Tarray.sub ~start:!src old);
    Ordered.set user_files path data

(* A bundle of config.js: its addresses resolved *)
type bundle = {
  name : string;
  files : string;
  list : string;
  deps : string option;
  format : string;
  luatex_format : string option;
  luatex_cache : string option;
}

let bundle_of_js b =
  let s k = Jv.to_string (Jv.get b k) and o k = Jv.to_option Jv.to_string (Jv.get b k) in
  { name = s "name"; files = s "files"; list = s "list"; deps = o "deps"; format = s "format";
    luatex_format = o "luatexFormat"; luatex_cache = o "luatexCache" }

let page_only name = Filename.check_suffix name ".pfb" || Filename.check_suffix name ".enc" || name = "pdftex.map"
let font name =
  let l = String.lowercase_ascii name in
  List.exists (Filename.check_suffix l) [ ".tfm"; ".otf"; ".ttf"; ".ttc"; ".otc" ]

let share_font name data =
  if font name then post [| "cmd", Jv.of_string "file"; "name", Jv.of_string name; "data", Brr.Tarray.to_jv data |]

(* Waiting in the synchronous backend: the worker has nothing else to do *)
let sleeper = lazy (Jv.new' (Jv.get global "Int32Array") [| Jv.new' (Jv.get global "SharedArrayBuffer") [| Jv.of_int 4 |] |])
let sleep_sync ms =
  ignore (Jv.call (Jv.get global "Atomics") "wait" [| Lazy.force sleeper; Jv.of_int 0; Jv.of_int 0; Jv.of_int ms |])

(* An error of JavaScript, its message and stack *)
let error_fields (e : Jv.Error.t) =
  [| "message", Jv.of_jstr (Jv.Error.message e); "stack", Jv.of_jstr (Jv.Error.stack e) |]
let error_of_exn = function
  | Jv.Error e -> e
  | e -> Jv.Error.v (Jstr.v (Printexc.to_string e))

(* An answer to the engine: now, or a promise of it (JSPI) *)
type answer = Now of int | Later of Jv.Promise.t

let answer_jv = function Now n -> Jv.of_int n | Later p -> p
let promise_of = function Now n -> Jv.Promise.resolve (Jv.of_int n) | Later p -> p
let then_ p f = Later (Jv.Promise.bind p (fun v -> promise_of (f v)))
let promise_of_fut (fut : 'a Fut.t) : Jv.Promise.t =
  Jv.Promise.create (fun resolve _ -> Fut.await fut (fun x -> resolve (Jv.repr x)))

(* Yields without the 4 ms clamping of nested timers. *)
let yielded : (unit -> unit) Queue.t = Queue.create ()
let channel = lazy (
  let c = Jv.new' (Jv.get global "MessageChannel") [||] in
  Jv.set (Jv.get c "port1") "onmessage" (Jv.callback ~arity:1 (fun _ -> (Queue.pop yielded) ()));
  c)
let yield_task () =
  Jv.Promise.create (fun resolve _ ->
      Queue.push (fun () -> resolve Jv.undefined) yielded;
      ignore (Jv.call (Jv.get (Lazy.force channel) "port2") "postMessage" [| Jv.of_int 0 |]))

(* ---------------------------------------------------------------
   The engine's memory *)

let heap m : bytes = Brr.Tarray.of_jv (Jv.get m "HEAPU8")
let mcall m f args = Jv.call m f (Array.map Jv.of_int args)
let mint m f args = Jv.to_int (mcall m f args)
let alloc m n = mint m "_alloc_buffer" [| n |]
let free m p = ignore (mcall m "_free_buffer" [| p |])

let u32 (h : bytes) p = Js.byte h p lor (Js.byte h (p + 1) lsl 8) lor (Js.byte h (p + 2) lsl 16) lor (Js.byte h (p + 3) lsl 24)
let set_u32 (b : bytes) p v =
  let a = Brr.Tarray.to_jv b in
  for i = 0 to 3 do Jv.Jarray.set a (p + i) (Jv.of_int ((v lsr (8 * i)) land 255)) done

(* f of a copy of bytes in the engine's memory (at least a byte) *)
let with_bytes m (data : bytes) f =
  let n = Brr.Tarray.length data in
  let ptr = alloc m (Int.max 1 n) in
  Brr.Tarray.set_tarray (heap m) ~dst:ptr data;
  Fun.protect ~finally:(fun () -> free m ptr) (fun () -> f ptr n)

(* f of a C string *)
let with_string m s f =
  let bytes = Js.encode (Jstr.v s) in
  let n = Brr.Tarray.length bytes in
  let ptr = alloc m (n + 1) in
  let h = heap m in
  Brr.Tarray.set_tarray h ~dst:ptr bytes;
  Jv.Jarray.set (Brr.Tarray.to_jv h) (ptr + n) (Jv.of_int 0);
  Fun.protect ~finally:(fun () -> free m ptr) (fun () -> f ptr)

(* ---------------------------------------------------------------
   Running the engine *)

(* enum poll_reason in engine/src/rmain.c *)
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
let low_power = ref false
let page_wait_ms = 150

(* Edits of a 'patch' message; version: of the texts with it *)
type patch = { path : string; edits : edit list; version : int option }

(* The engine side of a run: answers polls and forwards file changes. *)
type session = {
  m : Jv.t;
  mutable id : Jv.t;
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
}

let new_session m = {
  m; id = Jv.null; live = false; state = "running"; wake = None; stop_requested = false; last_yield = now ();
  loop = (-1, 0.); fatal = None; held = []; held_base = Js.Strings.create 8; held_since = 0.; held_cursor = None;
  last_edit = 0.; recheck = None; recheck_timer = 0; whole = false; changed_since = None; outputs = None;
  given = !files_version; drawn = (fun () -> ());
}

(* Files written by an earlier session (kept by the page): before tex_start *)
let seed_outputs s seeds =
  List.iter (fun (path, data) ->
      with_string s.m path (fun path_ptr ->
          with_bytes s.m data (fun ptr n -> ignore (mcall s.m "_tex_seed_output" [| path_ptr; ptr; n |]))))
    seeds

(* The files TeX wrote, as they are now: f path data, data a view of the
   memory of the engine *)
let read_outputs s f =
  let h = heap s.m in
  let p = ref (mint s.m "_tex_outputs" [||]) in
  let next () = let n = u32 h !p in p := !p + 4; n in
  for _ = 1 to next () do
    let n = next () in
    let path = Jstr.to_string (Js.decode (Brr.Tarray.sub ~start:!p ~stop:(!p + n) h)) in
    p := !p + n;
    let len = next () in
    let data = Brr.Tarray.sub ~start:!p ~stop:(!p + len) h in
    p := !p + len;
    f path data
  done

let same (a : bytes) (b : bytes) =
  let n = Brr.Tarray.length a in
  n = Brr.Tarray.length b && (let rec go i = i = n || (Js.byte a i = Js.byte b i && go (i + 1)) in go 0)

(* The caches LuaTeX made, kept across sessions in a database of the worker
   (those of the fonts the archive does not have, luaotfload's names when it
   made them again): a session starts with them. By archive ([key], the
   luatex_cache of the bundle), whose name has the hash of its deployment,
   as LuaTeX's bytecode is that of its build: the others are deleted. Only
   the .luc of a cache that has one, as in the archive (luaotfload and
   luatexja read it instead). *)
module Made_caches = struct
  let key : string option ref = ref None

  let request req : (Jv.t, Jv.t) result Fut.t =
    let fut, set = Fut.create () and settled = ref false in
    let set x = if not !settled then begin settled := true; set x end in
    Jv.set req "onsuccess" (Jv.callback ~arity:1 (fun _ -> set (Ok (Jv.get req "result")); Jv.undefined));
    Jv.set req "onerror" (Jv.callback ~arity:1 (fun _ -> set (Error (Jv.get req "error")); Jv.undefined));
    fut

  let db = lazy (
    match Jv.call (Jv.get global "indexedDB") "open" [| Jv.of_string "texpresso-luatex-caches"; Jv.of_int 1 |] with
    | exception Jv.Error e -> Fut.return (Error (Jv.of_error e))
    | req ->
      Jv.set req "onupgradeneeded" (Jv.callback ~arity:1 (fun _ ->
          ignore (Jv.call (Jv.get req "result") "createObjectStore" [| Jv.of_string "files" |]);
          Jv.undefined));
      request req)

  (* The store of the files, in a transaction of its own *)
  let store mode =
    Fut.map (fun db -> Result.bind db (fun db ->
        try Ok (Jv.call (Jv.call db "transaction" [| Jv.of_string "files"; Jv.of_string mode |])
                  "objectStore" [| Jv.of_string "files" |])
        with Jv.Error e -> Error (Jv.of_error e)))
      (Lazy.force db)

  let warn what e = Brr.Console.warn [ Jstr.v ("Worker: " ^ what ^ ":"); e ]
  let range f args = Jv.call (Jv.get global "IDBKeyRange") f args
  let file_key key path = Jv.of_jv_array [| Jv.of_string key; path |]

  (* [key, path] → contents, into [files] (not over theirs) *)
  let load files =
    match !key with
    | None -> Fut.return ()
    | Some key ->
      Fut.bind (store "readwrite") (function
          | Error e -> warn "the caches of LuaTeX of earlier sessions" e; Fut.return ()
          | Ok st ->
            try
              (* ([key, []]: after the keys [key, path]) *)
              let after = file_key key (Jv.Jarray.create 0) in
              ignore (Jv.call st "delete" [| range "upperBound" [| Jv.of_jv_array [| Jv.of_string key |]; Jv.true' |] |]);
              ignore (Jv.call st "delete" [| range "lowerBound" [| after; Jv.true' |] |]);
              let r = range "bound" [| file_key key (Jv.of_string ""); after; Jv.false'; Jv.true' |] in
              let keys = request (Jv.call st "getAllKeys" [| r |]) and values = request (Jv.call st "getAll" [| r |]) in
              Fut.bind keys (fun keys -> Fut.map (fun values ->
                  match keys, values with
                  | Ok keys, Ok values ->
                    let n = Jv.Jarray.length keys in
                    for i = 0 to n - 1 do
                      let path = Jv.to_string (Jv.Jarray.get (Jv.Jarray.get keys i) 1) in
                      if not (Js.Strings.mem files path) then
                        Js.Strings.replace files path (Brr.Tarray.of_jv (Jv.Jarray.get values i))
                    done;
                    if n > 0 then console_log (Printf.sprintf "Worker: %d caches of LuaTeX from earlier sessions" n)
                  | Error e, _ | _, Error e -> warn "the caches of LuaTeX of earlier sessions" e) values)
            with Jv.Error e -> warn "the caches of LuaTeX of earlier sessions" (Jv.of_error e); Fut.return ())

  (* The caches a run made, already in [files] *)
  let save files made =
    let kept (path, _) =
      (* (not the files lualibs writes to see if it can) *)
      not (Filename.check_suffix path ".tmp") &&
      let stem = if Filename.check_suffix path ".lua" then Some (Filename.chop_suffix path ".lua")
        else if Filename.check_suffix path ".lua.gz" then Some (Filename.chop_suffix path ".lua.gz")
        else None in
      match stem with
      | Some stem -> List.mem "names" (String.split_on_char '/' path) || not (Js.Strings.mem files (stem ^ ".luc"))
      | None -> true in
    match !key, List.filter kept made with
    | None, _ | _, [] -> ()
    | Some key, made ->
      Fut.await (store "readwrite") (function
          | Error e -> warn "the caches of LuaTeX not kept" e
          | Ok st ->
            try List.iter (fun (path, data) ->
                ignore (Jv.call st "put" [| Brr.Tarray.to_jv data; file_key key (Jv.of_string path) |])) made
            with Jv.Error e -> warn "the caches of LuaTeX not kept" (Jv.of_error e))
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
        put := (path, Brr.Tarray.to_jv copy) :: !put;
        Ordered.set outputs path copy);
  let remove = match s.outputs with
    | Some o -> List.filter (fun path -> not (Ordered.mem outputs path)) (Ordered.keys o)
    | None -> [] in
  List.iter (fun (path, data) -> Js.Strings.replace engine_files path data) !made;
  Made_caches.save engine_files !made;
  s.outputs <- Some outputs;
  post [| "cmd", Jv.of_string "outputs"; "id", s.id; "put", Jv.obj (Array.of_list (List.rev !put));
          "remove", Jv.of_list Jv.of_string remove; "all", Jv.of_bool first |]

(* Returns 1 if the change invalidates part of the run. *)
let set_file s path data =
  with_string s.m path (fun path_ptr ->
      with_bytes s.m data (fun ptr n -> mint s.m "_tex_set_file" [| path_ptr; ptr; n |]))

(* Returns 1 if the edits invalidate part of the run. They are applied from
   the last one, so that offsets stay valid; if the engine cannot patch the
   file, it gets the whole new contents (then whole ()). *)
let patch_engine_file ?(whole = fun () -> ()) s path (edits : edit list) =
  with_string s.m path (fun path_ptr ->
      let rec go invalidated = function
        | [] -> invalidated
        | (from, to_, text) :: rest ->
          let r = with_bytes s.m text (fun ptr n -> mint s.m "_tex_patch_file" [| path_ptr; from; to_; ptr; n |]) in
          if r < 0 then begin
            whole ();
            set_file s path (Option.get (Ordered.find user_files path))
          end
          else go (invalidated lor r) rest in
      go 0 (List.rev edits))

(* A question of the editor about the document, at a place of it (see
   tex_query in engine/src/rmain.c): the fields of the answer *)
let query s data =
  let get k = Jv.get data k in
  let arg = if Jv.is_undefined (get "arg") then "" else Jv.to_string (get "arg") in
  let flag = if Jv.is_undefined (get "flag") then 0 else Jv.to_int (get "flag") in
  with_string s.m (Jv.to_string (get "path")) (fun path_ptr ->
      with_string s.m arg (fun arg_ptr ->
          let p = mint s.m "_tex_query" [| Jv.to_int (get "kind"); path_ptr; Jv.to_int (get "line");
                                           Jv.to_int (get "column"); arg_ptr; flag |] in
          let h = heap s.m in
          let n = u32 h p in
          let fields = Jstr.cuts ~sep:(Jstr.v "\000") (Js.decode (Brr.Tarray.sub ~start:(p + 4) ~stop:(p + 4 + n) h)) in
          (* (after the last NUL) *)
          List.rev (List.tl (List.rev fields))))

(* The version of the texts the engine has now: that of the places of the
   clock it reads in them (tex_set_version, ui/edits.js) *)
let give s version =
  s.given <- version;
  if not (Jv.is_none (Jv.get s.m "_tex_set_version")) then ignore (mcall s.m "_tex_set_version" [| version |])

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
  else with_string s.m path (fun ptr -> ignore (mcall s.m "_tex_set_cursor" [| ptr; offset |]))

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
  post (Array.append message [| "id", s.id |]);
  Later (Jv.Promise.create (fun resolve _ -> s.wake <- Some (fun v -> resolve (Jv.of_int v))))

(* Changes from the page. The engine rolls back when it next polls; a
   waiting engine is woken up only if the change affects the run. In a
   burst, edits are held (see hold_in_bursts).
   before: the text of the file patched before the patch *)
let update s ?(put = Jv.undefined) ?patch ?before () =
  s.last_edit <- now ();
  let files = if Jv.is_none put then [] else List.map fst (entries put) in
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
      else post [| "cmd", Jv.of_string "unchanged"; "id", s.id |]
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
      Later (Jv.Promise.create (fun resolve _ ->
          s.wake <- Some (fun v -> resolve (Jv.of_int v));
          let recheck () =
            Brr.G.stop_timer s.recheck_timer;
            let left = typing () in
            if left > 0. then begin
              s.state <- "typing";
              if Option.is_none !idle_since then begin
                idle_since := Some (now ());
                post [| "cmd", Jv.of_string "typing"; "id", s.id; "page", Jv.of_int page |]
              end;
              s.recheck_timer <- Brr.G.set_timeout ~ms:(int_of_float (Float.ceil left))
                  (fun () -> Option.iter (fun f -> f ()) s.recheck)
            end else if stays () then begin
              s.state <- "shown";
              if not !said then post [| "cmd", Jv.of_string "shown"; "id", s.id; "page", Jv.of_int page |];
              said := true
            end else begin
              Option.iter (fun since ->
                  post [| "cmd", Jv.of_string "idled"; "id", s.id; "ms", Jv.of_float (now () -. since) |])
                !idle_since;
              resume s 0
            end in
          s.recheck <- Some recheck;
          recheck ()))
    end
  end

let wait_drawn s page =
  post [| "cmd", Jv.of_string "page"; "id", s.id; "page", Jv.of_int page |];
  Jv.Promise.create (fun resolve _ ->
      let timer = ref 0 in
      s.drawn <- (fun () ->
          Brr.G.stop_timer !timer;
          s.drawn <- (fun () -> ());
          s.last_yield <- now ();
          (* Shown: the edits held go on (the engine rolls back for them) *)
          ignore (finished_shown s);
          resolve (Jv.of_int (if s.stop_requested then 1 else 0)));
      timer := Brr.G.set_timeout ~ms:page_wait_ms (fun () -> s.drawn ()))

(* ---------------------------------------------------------------
   The worker *)

let main bundles default_bundle =
  let bundle =
    let get name = Jv.to_option Fun.id (Jv.call bundles "get" [| name |]) in
    bundle_of_js (match get (match param "bundle" with Some b -> Jv.of_string b | None -> Jv.null) with
        | Some b -> b
        | None -> Option.get (get default_bundle)) in
  (* The engine (`worker.js?engine=luatex`: LuaLaTeX, with the format of the
     bundle for it; XeLaTeX otherwise) *)
  let luatex = (match param "engine" with Some "luatex" -> true | _ -> false) && Option.is_some bundle.luatex_format in
  console_log (Printf.sprintf "🟢 Worker: bundle %s, %s" bundle.name (if luatex then "LuaLaTeX" else "XeLaTeX"));

  (* name → address of its folder. Files are downloaded once it is known:
     TeX starts after it, prefetching waits for it. *)
  let bundle_list = ref (match Prefetch.parse_list "" "" with Ok l -> l | Error _ -> assert false) in
  let bundle_set : (Prefetch.list, Jv.Error.t) result Fut.t =
    Fut.map (function
        | Ok l -> bundle_list := l; Ok l
        | Error msg -> Error (Jv.Error.v (Jstr.v msg)))
      (Prefetch.load_list ~delays:Prefetch.startup_delays ~list:bundle.list ~files:bundle.files ()) in
  let file_url name = Prefetch.file_url !bundle_list name in

  (* Bundle files are listed in the bundle: a failure to download one is a
     network problem, not a missing file. Failures are tried again (see
     fetch_retrying); then the page is told, and the engine sees the file as
     missing. *)
  let download_failed name detail =
    Brr.Console.error [ Jstr.v (Printf.sprintf "Bundle: %s: %s, after %d attempts" (file_url name) detail
                                  (List.length Prefetch.retry_delays + 1)) ];
    post [| "cmd", Jv.of_string "network"; "name", Jv.of_string name; "detail", Jv.of_string detail |] in

  (* Downloads ahead (see ui/prefetch.js and make-prefetch.py): the startup
     set, the packages named in the preamble, and with each file the files it
     leads TeX to read.

     The page draws, with fonts: those TeX reads too are passed to it as
     they arrive, it downloads the others (Type 1 fonts, encodings,
     pdftex.map). *)
  let prefetcher = Prefetch.create ~jobs:32 (fun name background ->
      Fut.map (fun { Prefetch.data; detail } ->
          (* In the background, a failure is reported when TeX asks *)
          (match detail with Some d when not background -> download_failed name d | _ -> ());
          Option.iter (share_font name) data;
          Ok data)
        (Prefetch.fetch_retrying ~hashed:(!bundle_list).hashed (file_url name))) in
  (* The page shows downloads in progress: at once when the file TeX waits
     for changes, or when they start or end; counts at most every report_ms *)
  let report_ms = 200 in
  let reported = ref (None, 0) and report_timer = ref None in
  let downloads (name, count) =
    [| "cmd", Jv.of_string "downloads"; "name", Js.nullable Jv.of_string name; "count", Jv.of_int count |] in
  let report_downloads ~name ~count =
    let now_ = not (Option.equal String.equal name (fst !reported)) || (count = 0) <> (snd !reported = 0) in
    reported := (name, count);
    if now_ then begin
      Option.iter Brr.G.stop_timer !report_timer;
      report_timer := None;
      post (downloads (name, count))
    end else if Option.is_none !report_timer then
      report_timer := Some (Brr.G.set_timeout ~ms:report_ms (fun () ->
          report_timer := None;
          post (downloads !reported))) in
  prefetcher.on_change <- Some report_downloads;

  let deps : string list Js.Strings.t ref = ref (Js.Strings.create 1) in
  let prefetch_list files =
    if not (List.is_empty files) then
      Fut.await bundle_set (function
          | Error _ -> ()
          | Ok set ->
            let files = List.filter (Js.Strings.mem set.folders) files in
            Prefetch.want prefetcher (List.filter (fun f -> not (page_only f)) files);
            let page = List.filter page_only files in
            if not (List.is_empty page) then post [| "cmd", Jv.of_string "prefetch"; "names", Jv.of_list Jv.of_string page |]) in
  let bundle_deps : unit Fut.t =
    let text = match bundle.deps with
      | None -> Fut.return ""
      | Some url ->
        Fut.map (function Ok t -> t | Error _ -> "")
          (Fut.bind (Js.await_js (Jv.apply (Jv.get global "fetch") [| Jv.of_string url |])) (function
               | Ok resp when Jv.to_bool (Jv.get resp "ok") ->
                 Fut.map (Result.map Jv.to_string) (Js.await_js (Jv.call resp "text" [||]))
               | Ok _ -> Fut.return (Ok "")
               | Error e -> Fut.return (Error e))) in
    Fut.map (fun text ->
        let d = Js.Strings.create 1024 in
        List.iter (fun (name, files) -> Js.Strings.replace d name files) (Prefetch.parse_deps text);
        deps := d;
        if text = "" then
          Brr.Console.warn [ Jstr.v (Printf.sprintf "%s: no prefetch lists" (Option.value bundle.deps ~default:"undefined")) ];
        prefetch_list (Option.value (Js.Strings.find_opt d "*") ~default:[]))
      text in

  (* The sync backend blocks the worker while TeX runs, and downloads cannot
     complete then: its first run waits for the startup set. *)
  let startup_set () =
    Fut.bind bundle_deps (fun () -> Fut.bind bundle_set (fun _ -> Prefetch.idle prefetcher)) in

  (* A file TeX reads: download what it leads to, with it *)
  let follow name = Option.iter prefetch_list (Js.Strings.find_opt !deps name) in

  (* The packages of the documents among the user files *)
  let scanned = Js.Strings.create 8 in (* path → files named in its preamble *)
  let tex_re = Js.re ~flags:"i" {|\.(tex|ltx)$|} and documentclass_re = Js.re {|\\documentclass|} in
  let prefetch_preambles put =
    List.iter (fun (path, c) ->
        if Js.test tex_re (Jstr.v path) then begin
          let text = if Js.Str.equal (Jv.typeof c) (Jstr.v "string") then Jv.to_jstr c
            else let b = Brr.Tarray.of_jv c in Js.decode (Brr.Tarray.sub ~start:0 ~stop:(Int.min 65536 (Brr.Tarray.length b)) b) in
          if Js.test documentclass_re text then begin
            let files = Prefetch.preamble_files text in
            let key = String.concat " " files in
            if not (Option.equal String.equal (Js.Strings.find_opt scanned path) (Some key)) then begin
              Js.Strings.replace scanned path key;
              Fut.await bundle_deps (fun () ->
                  prefetch_list files;
                  List.iter follow files)
            end
          end
        end)
      (entries put) in

  let fetch_sync name =
    let detail = ref "" and result = ref None and stop = ref false and attempt = ref 0 in
    let n = List.length Prefetch.retry_delays in
    while not !stop do
      let url = Prefetch.retry_url (file_url name) !attempt in
      let xhr = Jv.new' (Jv.get global "XMLHttpRequest") [||] in
      ignore (Jv.call xhr "open" [| Jv.of_string "GET"; Jv.of_string url; Jv.false' |]);
      Jv.set xhr "responseType" (Jv.of_string "arraybuffer");
      (try
         ignore (Jv.call xhr "send" [||]);
         let status = Jv.to_int (Jv.get xhr "status") in
         if status = 200 then begin
           let bytes = Brr.Tarray.of_buffer Brr.Tarray.Uint8 (Brr.Tarray.Buffer.of_jv (Jv.get xhr "response")) in
           let data = if (!bundle_list).hashed then Prefetch.unhash bytes ~sha256:Sha256.sha256 else Some bytes in
           match data with
           | Some data ->
             Prefetch.put prefetcher name data;
             share_font name data;
             result := Some (Some data); stop := true
           | None ->
             Prefetch.forget url;
             detail := Printf.sprintf "contents (%d bytes) do not match their sha256" (Brr.Tarray.length bytes)
         end
         else if not (Prefetch.retryable status) then (result := Some None; stop := true)
         else detail := Printf.sprintf "HTTP %d" status
       with Jv.Error e ->
         detail := Jstr.to_string (Jv.Error.name e) ^ ": " ^ Jstr.to_string (Jv.Error.message e));
      if not !stop then begin
        if !attempt = n then stop := true
        else begin
          Brr.Console.warn [ Jstr.v (Printf.sprintf "Bundle: %s: %s, trying again" name !detail) ];
          sleep_sync (List.nth Prefetch.retry_delays !attempt);
          incr attempt
        end
      end
    done;
    match !result with
    | Some r -> r
    | None -> download_failed name !detail; None in

  let fetch_bundle_file_sync name =
    follow name;
    match Prefetch.ready prefetcher name with
    | Some ready -> Some ready
    | None ->
      (* Blocking: the page is told now (timers do not run until it returns) *)
      let others = if Option.equal String.equal (fst !reported) (Some name) then snd !reported - 1 else snd !reported in
      post (downloads (Some name, others + 1));
      Fun.protect ~finally:(fun () -> post (downloads !reported)) (fun () -> fetch_sync name) in

  let fetch_bundle_file_async name =
    follow name;
    Prefetch.get prefetcher name in

  (* name → contents: the files given to the engine before those of the
     bundle, the caches of luaotfload and luatexja made with the LuaTeX
     format (luatex_cache, an ustar archive: see deploy/luatex-format.sh),
     and those the runs of this session and of the earlier ones made (see
     post_outputs, Made_caches) *)
  let engine_files : bytes Js.Strings.t = Js.Strings.create 16 in

  (* -------------------------------------------------------------
     Host interface used by the engine (see fs_lookup/fs_fetch in
     engine/src/rmain.c)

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

  let backend = pick_backend () in
  console_log (Printf.sprintf "🟢 Worker: using %s backend" backend);

  (* Called by the engine (host_poll): non-zero to stop it, or a promise of
     that with JSPI. *)
  let poll s reason cycle =
    if reason = poll_done then post_outputs engine_files s;
    if backend <> "jspi" then begin
      (* No way to receive changes: stop at the end of the document. *)
      if reason = poll_done then post [| "cmd", Jv.of_string "done"; "id", s.id |];
      Now (if reason = poll_done || reason = poll_failed then 1 else 0)
    end
    else if s.stop_requested then Now 1
    else begin
      let now_ = now () in
      if not (List.is_empty s.held) && now_ -. s.held_since > hold_max_ms then ignore (release s);
      (* Held edits instead of waiting: the engine goes on with them *)
      if reason = poll_done then begin
        s.whole <- false;
        if finished_shown s then Now 0 else wait s "done" [| "cmd", Jv.of_string "done" |]
      end
      else if reason = poll_failed then
        (if finished_shown s then Now 0
         else wait s "failed" [| "cmd", Jv.of_string "failed"; "message", Js.nullable Jv.of_string s.fatal |])
      else begin
        let looping =
          if reason <> poll_expansion then None
          else if fst s.loop <> cycle then (s.loop <- (cycle, now_); None)
          else if now_ -. snd s.loop > loop_ms then
            Some (if finished_shown s then Now 0 else wait s "paused" [| "cmd", Jv.of_string "paused"; "cycle", Jv.of_int cycle |])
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
                    | Some d -> then_ d (fun stop -> let stop = Jv.to_int stop in if stop <> 0 then Now stop else wait_shown s page)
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

  let make_host m (set : Prefetch.list) fetch_bundle_file (session : session option) =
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
          | Some data -> found := Some data; Now (n + i) in
        (* A promise with JSPI, the contents otherwise. *)
        match fetch_bundle_file candidates.(i) with
        | `Now data -> on_data data
        | `Later fut -> then_ (promise_of_fut fut) (fun v -> on_data (Obj.magic v : bytes option))
      end in
    let exts v = Jv.to_list Jv.to_string v in
    let lookup path exts =
      found := None;
      let candidates = candidates path exts in
      let n = Array.length candidates in
      let rec user i = if i = n then None else match text_of candidates.(i) with
          | Some data -> found := Some data; Some (Now i)
          | _ -> user (i + 1) in
      (* (the engine's files, as files of the bundle) *)
      let rec engine i = if i = n then None else match Js.Strings.find_opt engine_files candidates.(i) with
          | Some data -> found := Some data; Some (Now (n + i))
          | None -> engine (i + 1) in
      match user 0 with
      | Some a -> a
      | None -> match engine 0 with Some a -> a | None -> try_bundle candidates 0 in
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
        Brr.Tarray.set_tarray (heap m) ~dst:ptr (Brr.Tarray.sub ~start:0 ~stop:(Int.min size (Brr.Tarray.length data)) data);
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
      Option.iter (fun a -> Brr.Tarray.set_tarray (heap m) ~dst:ptr (Brr.Tarray.sub ~start:0 ~stop:size a)) !minted_answer;
      minted_answer := None in
    Jv.obj [|
      "lookup", Jv.callback ~arity:2 (fun path e -> answer_jv (lookup (Jv.to_string path) (exts e)));
      "lookupNocase", Jv.callback ~arity:2 (fun path e -> Js.nullable Jv.of_string (lookup_nocase (Jv.to_string path) (exts e)));
      "lookupSize", Jv.callback ~arity:1 (fun _ -> Jv.of_int (match !found with Some d -> Brr.Tarray.length d | None -> 0));
      "fetch", Jv.callback ~arity:5 (fun _ _ _ ptr size -> Jv.of_int (fetch (Jv.to_int ptr) (Jv.to_int size)));
      "poll", Jv.callback ~arity:2 (fun reason cycle ->
          match session with
          | Some s -> answer_jv (poll s (Jv.to_int reason) (Jv.to_int cycle))
          | None -> Jv.throw (Jstr.v "poll without a session"));
      "minted", Jv.callback ~arity:2 (fun args data ->
          Jv.of_int (minted (Jv.to_jstr_array args) (Jv.to_option Jv.to_jstr data)));
      "mintedFetch", Jv.callback ~arity:2 (fun ptr size -> minted_fetch (Jv.to_int ptr) (Jv.to_int size); Jv.undefined);
    |] in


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
        | None -> Error (Jv.Error.v (Jstr.v (Printf.sprintf "%s: %s" url (Option.value detail ~default:"not found")))))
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
  let engine_cache : (unit, Jv.Error.t) result Fut.t =
    match luatex, bundle.luatex_cache with
    | true, Some url ->
      Made_caches.key := Some url;
      Fut.bind (fetch_required url) (function
          | Ok data -> untar data engine_files; Fut.map (fun () -> Ok ()) (Made_caches.load engine_files)
          | Error e -> Fut.return (Error e))
    | _ -> Fut.return (Ok ()) in

  let compile_retrying url : (Jv.t, Jv.Error.t) result Fut.t =
    let wasm = Jv.get global "WebAssembly" in
    let n = List.length Prefetch.startup_delays in
    let rec attempt k =
      let p = try Jv.call wasm "compileStreaming"
                    [| Jv.apply (Jv.get global "fetch") [| Jv.of_string (Prefetch.retry_url url k) |] |]
        with Jv.Error e -> Jv.Promise.reject e in
      Fut.bind (Js.await_js p) (function
          | Ok m -> Fut.return (Ok m)
          | Error e ->
            (* Not the network: the same again *)
            if Jv.instanceof (Jv.repr e) ~cons:(Jv.get wasm "CompileError") || k = n then Fut.return (Error e)
            else begin
              Brr.Console.warn [ Jstr.v (Printf.sprintf "%s: %s, trying again" url (Jstr.to_string (Jv.Error.message e))) ];
              Fut.bind (Fut.tick ~ms:(List.nth Prefetch.startup_delays k)) (fun () -> attempt (k + 1))
            end) in
    attempt 0 in
  let instantiate_wasm compiled =
    Jv.callback ~arity:2 (fun imports receive ->
        ignore (Jv.call (Jv.call (Jv.get global "WebAssembly") "instantiate" [| compiled; imports |]) "then" [| receive |]);
        Jv.obj [||]) in

  (* tex_start can only run once per instance, so each run gets a fresh one.
     The compiled module is shared: only instantiation is repeated. The last
     lines of the engine's stderr: when it aborts, the reason (in crash
     reports, see start). *)
  let stderr_tail = Queue.create () in
  let engine_build = if luatex then "dluatex-bin" else "dxetex-bin" in
  let build = if backend = "jspi" then engine_build ^ "-jspi" else engine_build in
  let ( let* ) = Fut.Result_syntax.( let* ) in
  (* (an exception in a future would leave it pending: an error instead) *)
  let guard f = try f () with e -> Fut.return (Error (error_of_exn e)) in
  let session_js s =
    let o = Jv.obj [||] in
    Js.property o "fatal" ~get:(fun () -> Js.nullable Jv.of_string s.fatal)
      ~set:(fun v -> s.fatal <- Jv.to_option Jv.to_string v; Jv.undefined);
    Js.getter o "given" (fun () -> Jv.of_int s.given);
    o in
  let wasm : (unit -> (Jv.t * session, Jv.Error.t) result Fut.t, Jv.Error.t) result Fut.t =
    let init =
      let factory = Js.await_js (Js.import (Printf.sprintf "./%s.js" build)) in
      let compiled = compile_retrying (build ^ ".wasm") in
      let* factory = factory in
      let* compiled = compiled in
      let* set = bundle_set in
      let* _ = format in (* ready when the engine is *)
      let* () = engine_cache in
      let fetch_bundle_file name =
        if backend = "jspi" then `Later (fetch_bundle_file_async name) else `Now (fetch_bundle_file_sync name) in
      let instantiate () =
        let options = Jv.obj [|
            "printErr", Jv.callback ~arity:1 (fun text ->
                Brr.Console.error [ text ];
                Queue.push (Jstr.slice ~stop:200 (Jv.to_jstr text)) stderr_tail;
                if Queue.length stderr_tail > 4 then ignore (Queue.pop stderr_tail);
                Jv.undefined);
            "instantiateWasm", instantiate_wasm compiled |] in
        Fut.map (Result.map (fun m ->
            let s = new_session m in
            Jv.set m "session" (session_js s);
            Jv.set m "host" (make_host m set fetch_bundle_file (Some s));
            m, s))
          (Js.await_js (Jv.apply (Jv.get factory "default") [| options |])) in
      console_log "🟢 Worker: WASM runtime ready";
      (* Tell the main thread we are ready *)
      post [| "cmd", Jv.of_string "ready"; "backend", Jv.of_string backend |];
      Fut.return (Ok instantiate) in
    Fut.map (fun r ->
        (match r with
         | Error e ->
           Brr.Console.error [ Jv.of_string "❌ Worker: WASM init failed"; Jv.repr e ];
           post (Array.append [| "cmd", Jv.of_string "error" |] (error_fields e))
         | Ok _ -> ());
        r)
      init in

  (* -------------------------------------------------------------
     PDF export: xdvipdfmx (engine/src/xdvipdfmx), a module of its own,
     downloaded the first time. It keeps global state: an instance per
     export. Files are looked up as TeX's, bundle files fetched
     synchronously: the export blocks the worker for its duration (a run of
     TeX waits). *)
  let xdvipdfmx = ref None in
  let export_pdf (xdv : bytes) : (bytes option * Jstr.t, Jv.Error.t) result Fut.t =
    let module_ = match !xdvipdfmx with
      | Some m -> m
      | None ->
        let m =
          let factory = Js.await_js (Js.import "./xdvipdfmx.js") in
          let compiled = compile_retrying "xdvipdfmx.wasm" in
          let* factory = factory in
          let* compiled = compiled in
          Fut.return (Ok (factory, compiled)) in
        let m = Fut.map (fun r -> (match r with Error _ -> xdvipdfmx := None | Ok _ -> ()); r) m in
        xdvipdfmx := Some m;
        m in
    let* (factory, compiled) = module_ in
    let* set = bundle_set in
    let* m = Js.await_js (Jv.apply (Jv.get factory "default") [| Jv.obj [| "instantiateWasm", instantiate_wasm compiled |] |]) in
    guard @@ fun () ->
    Jv.set m "host" (make_host m set (fun name -> `Now (fetch_bundle_file_sync name)) None);
    let n = Brr.Tarray.length xdv in
    let ptr = mint m "_malloc" [| n |] in
    Brr.Tarray.set_tarray (heap m) ~dst:ptr xdv;
    let failed = Jv.to_int (Jv.call m "_xdvipdfmx_export"
                              [| Jv.of_int ptr; Jv.of_int n; Jv.of_float (date_now () /. 1000.); Jv.of_int 1 |]) in
    let log = Jv.to_jstr (Jv.call m "UTF8ToString" [| mcall m "_xdvipdfmx_log" [||] |]) in
    let at = mint m "_xdvipdfmx_pdf" [||] in
    let pdf = if failed <> 0 then None
      else Some (Brr.Tarray.slice ~start:at ~stop:(at + mint m "_xdvipdfmx_pdf_size" [||]) (heap m)) in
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
  let memory_limit_mb = 1400 and max_restarts = 3 in

  (* Thrown through the wasm frames when the engine abandons the current
     cycle (dmain.c, the former driver); the run continues with tex_resume.
     (An object with the field unwind.) *)
  let unwind = Jv.callback ~arity:2 (fun reason message ->
      Jv.obj [| "unwind", Jv.true'; "reason", reason; "message", message |]) in

  let run m s fmt name : (int * bool * string option, Jv.Error.t) result Fut.t =
    let n = Brr.Tarray.length fmt in
    let fmt_ptr = alloc m n in
    if fmt_ptr = 0 then Fut.return (Error (Jv.Error.v (Jstr.v "Failed to allocate buffer for format.")))
    else begin
      Brr.Tarray.set_tarray (heap m) ~dst:fmt_ptr fmt;
      let time = int_of_float (Float.floor (date_now () /. 1000.)) in
      (* Returns a promise with JSPI, a plain value otherwise. When the
         engine unwinds (fatal error, or changes during a cycle), the stack
         pointer is restored and the engine resumes on the same heap: it
         rolls back to a snapshot, after waiting for a change in case of
         fatal error. *)
      Jv.set m "Unwind" unwind;
      let sp = Jv.call m "stackSave" [||] in
      let name_bytes = Js.encode (Jstr.v name) in
      let name_ptr = alloc m (Brr.Tarray.length name_bytes + 1) in
      Brr.Tarray.set_tarray (heap m) ~dst:name_ptr name_bytes;
      Jv.Jarray.set (Brr.Tarray.to_jv (heap m)) (name_ptr + Brr.Tarray.length name_bytes) (Jv.of_int 0);
      (* (the engine reads the texts as they are now) *)
      give s !files_version;
      (* (the engine keeps the format, fmt_ptr: not freed) *)
      let rec loop call =
        let p = try Jv.Promise.resolve (call ()) with Jv.Error e -> Jv.Promise.reject e in
        Fut.bind (Js.await_js p) (function
            | Ok result -> Fut.return (Ok (Jv.to_int result))
            | Error e when Js.truthy (Jv.get (Jv.repr e) "unwind") ->
              ignore (Jv.call m "stackRestore" [| sp |]);
              let err = Jv.repr e in
              s.fatal <- (if Jv.to_int (Jv.get err "reason") = unwind_fatal then Some (Jv.to_string (Jv.get err "message")) else None);
              loop (fun () -> Jv.call m "_tex_resume" [||])
            | Error e -> Fut.return (Error e)) in
      Fut.map (Result.map (fun result ->
          (* Without JSPI, a fatal error ends the run. *)
          let fatal = if result = tex_failed then s.fatal else None in
          console_log (Printf.sprintf "Start function returned: %d%s" result
                         (match fatal with Some f -> Printf.sprintf " (fatal: %s)" f | None -> ""));
          result, result = tex_done, fatal))
        (loop (fun () -> mcall m "_tex_start" [| fmt_ptr; n; name_ptr; time |]))
    end in

  let start instantiate fmt name id seeds : (bool * string option, Jv.Error.t) result Fut.t =
    (* restarts in a row without an edit (passes of the document) *)
    let rec go ~restarted ~passes ~version seeds =
      let* (m, s) = instantiate () in
      guard @@ fun () ->
      session := Some s;
      s.id <- id;
      s.live <- true;
      seed_outputs s seeds;
      Option.iter (fun (path, offset) -> set_cursor s path offset) !cursor;
      ignore (mcall m "_tex_set_memory_limit" [| memory_limit_mb |]);
      Queue.clear stderr_tail;
      Fut.bind (guard (fun () -> run m s fmt name)) (function
          | Error err ->
            s.live <- false;
            let runtime = Jv.instanceof (Jv.repr err) ~cons:(Jv.get (Jv.get global "WebAssembly") "RuntimeError") in
            if not runtime then Fut.return (Error err)
            else begin
              let memory = Queue.fold (fun acc l -> acc || Js.test out_of_memory l) false stderr_tail in
              let mb = Brr.Tarray.length (heap m) lsr 20 in
              if memory && not restarted then begin
                console_log (Printf.sprintf "Worker: out of memory (%d MB), restarting from scratch" mb);
                go ~restarted:true ~passes ~version seeds
              end else begin
                let failure = Jv.Error.v (if memory then Jstr.v "The engine ran out of memory" else Jv.Error.message err) in
                let tail = Jstr.concat ~sep:(Jstr.v "\n") (List.of_seq (Queue.to_seq stderr_tail)) in
                Jv.set (Jv.repr failure) "stack"
                  (Jv.of_jstr (Jstr.concat [ Jv.Error.stack err; Jstr.v (Printf.sprintf "\nmemory: %d MB\nstderr:\n" mb); tail ]));
                Fut.return (Error failure)
              end
            end
          | Ok (result, success, fatal) ->
            s.live <- false;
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
  let version data = let v = Jv.get data "version" in if Jv.is_undefined v then None else Some (Jv.to_int v) in
  let onmessage e =
    let data = Jv.get e "data" in
    if Js.truthy data then
      let get k = Jv.get data k in
      match Jv.to_string (get "cmd") with
      | "files" ->
        update_files data;
        Option.iter (fun v -> files_version := v) (version data);
        if Js.truthy (get "put") then prefetch_preambles (get "put");
        Option.iter (fun s -> update s ~put:(get "put") ()) (live ())
      | "patch" ->
        let path = Jv.to_string (get "path") and edits = edits_of (get "edits") in
        let before = Ordered.find user_files path in
        patch_file path edits;
        Option.iter (fun v -> files_version := v) (version data);
        Option.iter (fun s -> update s ~patch:{ path; edits; version = version data } ?before ()) (live ())
      (* The page shown, and the end of its display after a 'page' message *)
      | "view" ->
        view := Jv.to_float (get "page");
        view_last := Jv.to_float (if Jv.is_none (get "last") then get "page" else get "last");
        Option.iter (fun s -> Option.iter (fun f -> f ()) s.recheck) !session
      (* Low power mode: the engine stops after the pages shown *)
      | "power" ->
        low_power := Js.truthy (get "low");
        Option.iter (fun s -> Option.iter (fun f -> f ()) s.recheck) !session
      (* The whole document wanted (the PDF), until it is finished *)
      | "whole" ->
        Option.iter (fun s -> s.whole <- true; Option.iter (fun f -> f ()) s.recheck) !session
      | "drawn" -> Option.iter (fun s -> s.drawn ()) !session
      | "cursor" ->
        let path = Jv.to_string (get "path") and offset = Jv.to_int (get "offset") in
        cursor := Some (path, offset);
        Option.iter (fun s -> set_cursor s path offset) (live ())
      | "start" ->
        let id = get "id" in
        if Option.is_some (live ()) then
          post [| "cmd", Jv.of_string "error"; "id", id; "message", Jv.of_string "Engine is already running" |]
        else begin
          let seeds = if Jv.is_none (get "seeds") then [] else List.map (fun (p, d) -> p, Brr.Tarray.of_jv d) (entries (get "seeds")) in
          let ready =
            let* instantiate = wasm in
            let* fmt = format in
            Fut.map (fun () -> Ok (instantiate, fmt)) (if backend = "sync" then startup_set () else Fut.return ()) in
          Fut.await (Fut.bind ready (function
              | Ok (instantiate, fmt) -> start instantiate fmt (Jv.to_string (get "name")) id seeds
              | Error e -> Fut.return (Error e)))
            (function
              | Ok (success, fatal) ->
                post [| "cmd", Jv.of_string "result"; "id", id; "success", Jv.of_bool success;
                        "fatal", Js.nullable Jv.of_string fatal |]
              | Error err ->
                Option.iter (fun s -> s.live <- false) !session;
                post (Array.append [| "cmd", Jv.of_string "error"; "id", id |] (error_fields err)))
        end
      | "stop" -> Option.iter stop (live ())
      (* Completions and definitions (null: no engine to ask) *)
      | "query" ->
        let fields =
          try match live () with
            | Some s when not (Jv.is_none (Jv.get s.m "_tex_query")) -> Some (query s data)
            | _ -> None
          with e -> Brr.Console.warn [ Jv.of_string "query:"; Jv.repr (error_of_exn e) ]; None in
        post [| "cmd", Jv.of_string "answer"; "qid", get "qid"; "fields", Js.nullable (Jv.of_list Jv.of_jstr) fields |]
      | "export" ->
        let id = get "id" in
        Fut.await (try export_pdf (Brr.Tarray.of_jv (get "xdv")) with e -> Fut.return (Error (error_of_exn e))) (function
            | Ok (pdf, log) ->
              let pdf_jv = Js.nullable Brr.Tarray.to_jv pdf in
              post ~transfer:(match pdf with Some p -> [ Brr.Tarray.Buffer.to_jv (Brr.Tarray.buffer p) ] | None -> [])
                [| "cmd", Jv.of_string "exported"; "id", id; "pdf", pdf_jv; "log", Jv.of_jstr log |]
            | Error e ->
              post [| "cmd", Jv.of_string "exported"; "id", id; "pdf", Jv.null; "log", Jv.of_string "";
                      "message", Jv.of_jstr (Jv.Error.message e) |])
      | _ -> Brr.Console.warn [ Jv.of_string "Worker: unknown command"; data ] in
  Jv.set global "onmessage" (Jv.callback ~arity:1 (fun e -> onmessage e; Jv.undefined))
