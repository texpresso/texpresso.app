(* (see engine_module.mli; the calls of the exports, direct: no list of
   arguments made per call) *)

module Promise = struct
  type 'a t = Jv.Promise.t
  let resolve v = Jv.Promise.resolve (Jv.repr v)
  let bind p f = Jv.Promise.bind p (fun v -> f (Obj.magic v))
  let rejection = function Jv.Error e -> Jv.repr e | e -> Jv.of_string (Printexc.to_string e)
  let create f =
    Jv.Promise.create (fun resolve reject -> f (fun v -> resolve (Jv.repr v)) (fun e -> reject (rejection e)))
  let create_from f = Jv.Promise.create (fun resolve reject -> f resolve (fun e -> reject (rejection e)))
  let of_fut fut = Jv.Promise.create (fun resolve _ -> Fut.await fut (fun x -> resolve (Jv.repr x)))

  (* (the resolutions waiting, in order: one per message posted) *)
  let yielded : (unit -> unit) Queue.t = Queue.create ()
  let channel = lazy (
    let c = Jv.new' (Jv.get Jv.global "MessageChannel") [||] in
    Jv.set (Jv.get c "port1") "onmessage" (Jv.callback ~arity:1 (fun _ -> (Queue.pop yielded) ()));
    c)
  let next_task () =
    Jv.Promise.create (fun resolve _ ->
        Queue.push (fun () -> resolve Jv.undefined) yielded;
        ignore (Jv.call (Jv.get (Lazy.force channel) "port2") "postMessage" [| Jv.of_int 0 |]))
end

type answer = Now of int | Later of int Promise.t

let answer_jv = function Now n -> Jv.of_int n | Later p -> p

(* The backend: JSPI, or the engine in a thread of its own (Engine_thread:
   ?backend=sab forces it) *)
let wasm () = Jv.get Jv.global "WebAssembly"
let jspi () = Js.Str.equal (Jv.typeof (Jv.get (wasm ()) "Suspending")) (Jstr.v "function")
let threaded = lazy (
  match Engine_messages.param "backend" with
  | Some "sab" -> true
  | Some "jspi" -> false
  | _ -> not (jspi ()) && Engine_thread.available ())
let threaded () = Lazy.force threaded

(* (threaded: the URL of the glue, which the thread imports) *)
type factory = Module of Jv.t | Glue of string
let import_factory path =
  if threaded () then
    Fut.return (Ok (Glue (Jv.to_string (Jv.get (Jv.new' (Jv.get Jv.global "URL")
                                                    [| Jv.of_string path; Jv.get (Jv.get Jv.global "location") "href" |]) "href"))))
  else Fut.map (Result.map (fun m -> Module m)) (Js.await_js (Js.import path))

type compiled = Jv.t
let compile_streaming url =
  let p = try Jv.call (wasm ()) "compileStreaming" [| Jv.apply (Jv.get Jv.global "fetch") [| Jv.of_string url |] |]
    with Jv.Error e -> Jv.Promise.reject (Jv.repr e) in
  Js.await_js p
let is_compile_error (e : Js_error.t) = Jv.instanceof (Jv.repr e) ~cons:(Jv.get (wasm ()) "CompileError")
let is_runtime_error (e : Js_error.t) = Jv.instanceof (Jv.repr e) ~cons:(Jv.get (wasm ()) "RuntimeError")

type t = Local of Jv.t | Thread of Engine_thread.instance

(* Module.instantiateWasm: (host_minted may wait for the sources of minted:
   a suspending import, as the glue makes those of files and polls; JSPI
   changes nothing in the wasm) *)
let instantiate_wasm compiled =
  Jv.callback ~arity:2 (fun imports receive ->
      let env = Jv.get imports "env" in
      let minted = Jv.get env "host_minted" in
      if Jv.is_some minted then
        Jv.set env "host_minted" (Jv.new' (Jv.get (wasm ()) "Suspending") [| minted |]);
      ignore (Jv.call (Jv.call (wasm ()) "instantiate" [| compiled; imports |]) "then" [| receive |]);
      Jv.obj [||])

let instantiate ?print_err factory compiled =
  match factory with
  | Glue glue -> Fut.map (Result.map (fun i -> Thread i)) (Engine_thread.instantiate ?print_err ~glue ~compiled ())
  | Module factory ->
    let options = match print_err with
      | Some f -> Jv.obj [| "printErr", Jv.callback ~arity:1 (fun text -> f (Jv.to_jstr text); Jv.undefined);
                            "instantiateWasm", instantiate_wasm compiled |]
      | None -> Jv.obj [| "instantiateWasm", instantiate_wasm compiled |] in
    Fut.map (Result.map (fun m -> Local m)) (Js.await_js (Jv.apply (Jv.get factory "default") [| options |]))

(* The functions of the instance *)
let call m name args = match m with
  | Local m -> Jv.call m name args
  | Thread i -> Engine_thread.call i name args
let has m name = match m with
  | Local m -> not (Jv.is_none (Jv.get m name))
  | Thread i -> Engine_thread.has i name

(* An address of the engine's memory, up to 4 GB: a number of JavaScript,
   unsigned (the exports give those past 2 GB as negative) *)
type ptr = float
let ptr_of_jv j = let f = Jv.to_float j in if f < 0. then f +. 4294967296. else f
let jv_of_ptr p = Jv.of_float p
let null = 0.
let is_null p = p = 0.
let ptr_add p n = p +. float n

type host = {
  lookup : string -> string list -> answer;
  lookup_nocase : string -> string list -> string option;
  lookup_size : unit -> int;
  fetch : ptr -> int -> int;
  poll : int -> int -> answer;
  minted : Jstr.t array -> Jstr.t option -> answer;
  minted_fetch : ptr -> int -> unit;
}

let exts e = Jv.to_list Jv.to_string e

let set_host m h =
  let set = match m with Local m -> Jv.set m "host" | Thread i -> Engine_thread.set_host i in
  set (Jv.obj [|
      "lookup", Jv.callback ~arity:2 (fun path e -> answer_jv (h.lookup (Jv.to_string path) (exts e)));
      "lookupNocase", Jv.callback ~arity:2 (fun path e -> Js.nullable Jv.of_string (h.lookup_nocase (Jv.to_string path) (exts e)));
      "lookupSize", Jv.callback ~arity:1 (fun _ -> Jv.of_int (h.lookup_size ()));
      "fetch", Jv.callback ~arity:5 (fun _ _ _ ptr size -> Jv.of_int (h.fetch (ptr_of_jv ptr) (Jv.to_int size)));
      "poll", Jv.callback ~arity:2 (fun reason cycle -> answer_jv (h.poll (Jv.to_int reason) (Jv.to_int cycle)));
      "minted", Jv.callback ~arity:2 (fun args data ->
          answer_jv (h.minted (Jv.to_jstr_array args) (Jv.to_option Jv.to_jstr data)));
      "mintedFetch", Jv.callback ~arity:2 (fun ptr size -> h.minted_fetch (ptr_of_jv ptr) (Jv.to_int size); Jv.undefined);
    |])

let set_session m ~fatal ~set_fatal ~given =
  let o = Jv.obj [||] in
  Js.property o "fatal" ~get:(fun () -> Js.nullable Jv.of_string (fatal ()))
    ~set:(fun v -> set_fatal (Jv.to_option Jv.to_string v); Jv.undefined);
  Js.getter o "given" (fun () -> Jv.of_int (given ()));
  match m with Local m -> Jv.set m "session" o | Thread i -> Engine_thread.set_session i o

let unwind = lazy (Jv.callback ~arity:2 (fun reason message ->
    Jv.obj [| "unwind", Jv.true'; "reason", reason; "message", message |]))
(* (the thread sets its own) *)
let set_unwind = function Local m -> Jv.set m "Unwind" (Lazy.force unwind) | Thread _ -> ()
let unwind_reason (e : Js_error.t) =
  let e = Jv.repr e in
  if Js.truthy (Jv.get e "unwind") then Some (Jv.to_int (Jv.get e "reason")) else None
let unwind_message (e : Js_error.t) = Jv.to_string (Jv.get (Jv.repr e) "message")

let heap_jv m = Jv.get m "HEAPU8"
let memory_mb = function
  | Local m -> int_of_float (Jv.to_float (Jv.get (heap_jv m) "length") /. 1048576.)
  | Thread i -> int_of_float (Engine_thread.heap_length i /. 1048576.)
let write m p (data : Brr.Tarray.uint8) = match m with
  | Local m -> ignore (Jv.call (heap_jv m) "set" [| Brr.Tarray.to_jv data; jv_of_ptr p |])
  | Thread i -> Engine_thread.write i p data
let write_byte m p b = match m with
  | Local m -> ignore (Jv.call (heap_jv m) "fill" [| Jv.of_int b; jv_of_ptr p; jv_of_ptr (p +. 1.) |])
  | Thread i -> let d = Brr.Tarray.create Brr.Tarray.Uint8 1 in Uint8.set d 0 b; Engine_thread.write i p d
(* (threaded: a copy) *)
let view m p n : Brr.Tarray.uint8 = match m with
  | Local m -> Brr.Tarray.of_jv (Jv.call (heap_jv m) "subarray" [| jv_of_ptr p; jv_of_ptr (p +. float n) |])
  | Thread i -> Engine_thread.read i p n
let copy m p n : Brr.Tarray.uint8 = match m with
  | Local m -> Brr.Tarray.of_jv (Jv.call (heap_jv m) "slice" [| jv_of_ptr p; jv_of_ptr (p +. float n) |])
  | Thread i -> Engine_thread.read i p n
let read_u32 m p =
  let b = view m p 4 in
  let byte i = Jv.to_int (Jv.get' (Brr.Tarray.to_jv b) (Jstr.of_int i)) in
  byte 0 lor (byte 1 lsl 8) lor (byte 2 lsl 16) lor (byte 3 lsl 24)
let malloc m n = ptr_of_jv (call m "_malloc" [| Jv.of_int n |])
let alloc_buffer m n = ptr_of_jv (call m "_alloc_buffer" [| Jv.of_int n |])
let free_buffer m p = ignore (call m "_free_buffer" [| jv_of_ptr p |])

type stack = Jv.t
let stack_save m = call m "stackSave" [||]
let stack_restore m sp = ignore (call m "stackRestore" [| sp |])
let utf8_to_string m p = Jv.to_jstr (call m "UTF8ToString" [| jv_of_ptr p |])

(* An export that may suspend (a promise), or throw; threaded: that runs
   in the thread *)
let suspending m name args =
  let p = match m with
    | Local m -> (try Jv.Promise.resolve (Jv.call m name args) with Jv.Error e -> Jv.Promise.reject (Jv.repr e))
    | Thread i -> Engine_thread.start i name args in
  Fut.map (Result.map Jv.to_int) (Js.await_js p)

let tex_start m fmt n name time =
  suspending m "_tex_start" [| jv_of_ptr fmt; Jv.of_int n; jv_of_ptr name; Jv.of_int time |]
let tex_resume m = suspending m "_tex_resume" [||]
let tex_seed_output m path ptr n =
  ignore (call m "_tex_seed_output" [| jv_of_ptr path; jv_of_ptr ptr; Jv.of_int n |])
let tex_outputs m = ptr_of_jv (call m "_tex_outputs" [||])
let tex_set_file m path ptr n = Jv.to_int (call m "_tex_set_file" [| jv_of_ptr path; jv_of_ptr ptr; Jv.of_int n |])
let tex_patch_file m path from to_ ptr n =
  Jv.to_int (call m "_tex_patch_file" [| jv_of_ptr path; Jv.of_int from; Jv.of_int to_; jv_of_ptr ptr; Jv.of_int n |])
let has_tex_query m = has m "_tex_query"
let tex_query m kind path line column arg flag =
  ptr_of_jv (call m "_tex_query" [| Jv.of_int kind; jv_of_ptr path; Jv.of_int line; Jv.of_int column;
                                       jv_of_ptr arg; Jv.of_int flag |])
let tex_query_answer m id = ptr_of_jv (call m "_tex_query_answer" [| Jv.of_int id |])
let tex_set_version m version =
  if has m "_tex_set_version" then ignore (call m "_tex_set_version" [| Jv.of_int version |])
let tex_set_cursor m path offset = ignore (call m "_tex_set_cursor" [| jv_of_ptr path; Jv.of_int offset |])
let tex_memory m = if not (has m "_tex_memory") then 0 else Jv.to_int (call m "_tex_memory" [||])
let tex_memory_part m part =
  if not (has m "_tex_memory_part") then None
  else Some (Jv.to_int (call m "_tex_memory_part" [| Jv.of_int part |]))
let device_memory_gb () =
  let d = Jv.get (Jv.get Jv.global "navigator") "deviceMemory" in
  if Jv.is_none d then None else Some (Jv.to_float d)
let tex_set_memory_limit m mb = ignore (call m "_tex_set_memory_limit" [| Jv.of_int mb |])
let tex_set_view m first last =
  if has m "_tex_set_view" then ignore (call m "_tex_set_view" [| Jv.of_int first; Jv.of_int last |])
let tex_memory_limit m =
  if not (has m "_tex_memory_limit") then None else Some (Jv.to_int (call m "_tex_memory_limit" [||]))
let tex_set_converge m on =
  if has m "_tex_set_converge" then ignore (call m "_tex_set_converge" [| Jv.of_bool on |])
let tex_set_converge_bibliography m on =
  if has m "_tex_set_converge_bibliography" then
    ignore (call m "_tex_set_converge_bibliography" [| Jv.of_bool on |])
let tex_converge_on m =
  has m "_tex_converge_on" && Jv.to_int (call m "_tex_converge_on" [||]) <> 0
let tex_converge_settled m =
  if not (has m "_tex_converge_settled") then 0 else Jv.to_int (call m "_tex_converge_settled" [||])

let xdvipdfmx_export m ptr n time compress =
  suspending m "_xdvipdfmx_export" [| jv_of_ptr ptr; Jv.of_int n; Jv.of_float time; Jv.of_int compress |]
let xdvipdfmx_log m = ptr_of_jv (call m "_xdvipdfmx_log" [||])
let xdvipdfmx_pdf m = ptr_of_jv (call m "_xdvipdfmx_pdf" [||])
let xdvipdfmx_pdf_size m = Jv.to_int (call m "_xdvipdfmx_pdf_size" [||])

(* B2 group 6: whether the browser has JSPI, or can run the engine in a
   thread *)

let threads_possible = Engine_thread.available
