(* (see engine_thread.mli; the other side is app/engine-thread.js, whose
   comment describes the shared memory and the commands) *)

let cmd = 0 and done_ = 1 and attn = 2 and kind = 3 and jlen = 4 and blen = 5 and rjlen = 6 and rblen = 7
let header = 64
let k_call = 1 and k_write = 2 and k_read = 3 and k_answer = 4 and k_start = 5 and k_instantiate = 6

(* The bytes of a command or of its answer, at most (8 MB: a larger write
   or read goes in parts) *)
let cap = 8 lsl 20
let part = cap - 4096

let global = Jv.global
let atomics = lazy (Jv.get global "Atomics")
let json = lazy (Jv.get global "JSON")

let available () =
  Jv.is_some (Jv.get global "SharedArrayBuffer") && Js.truthy (Jv.get global "crossOriginIsolated")

type instance = {
  thread : thread;
  names : unit Js.Strings.t;
  print_err : (Jstr.t -> unit) option;
  mutable host : Jv.t;
  mutable session : Jv.t;
}

and thread = {
  worker : Jv.t;
  i32 : Jv.t;
  u8 : Jv.t;
  mutable seq : int;
  mutable current : instance option;
  (* (the messages of the thread awaited: ready, then instantiated; the
     result of an export) *)
  mutable on_ready : (Jv.t -> unit) option;
  mutable on_result : (Jv.t -> unit) option;
}

let load i32 i = Jv.to_int (Jv.call (Lazy.force atomics) "load" [| i32; Jv.of_int i |])
let store i32 i v = ignore (Jv.call (Lazy.force atomics) "store" [| i32; Jv.of_int i; Jv.of_int v |])

(* A command, done when this returns: its answer, JSON and bytes (a copy).
   The thread does it when it waits: between runs, or in an import of the
   engine; while it runs, at its next poll (ATTN). *)
let send t k (j : Jv.t) (bytes : Brr.Tarray.uint8 option) =
  let a = Lazy.force atomics in
  let text = Js.encode (Jv.to_jstr (Jv.call (Lazy.force json) "stringify" [| j |])) in
  let jl = Brr.Tarray.length text in
  ignore (Jv.call t.u8 "set" [| Brr.Tarray.to_jv text; Jv.of_int header |]);
  let bl = match bytes with
    | Some b -> ignore (Jv.call t.u8 "set" [| Brr.Tarray.to_jv b; Jv.of_int (header + jl) |]); Brr.Tarray.length b
    | None -> 0 in
  Jv.Jarray.set t.i32 kind (Jv.of_int k);
  Jv.Jarray.set t.i32 jlen (Jv.of_int jl);
  Jv.Jarray.set t.i32 blen (Jv.of_int bl);
  let n = t.seq + 1 in
  t.seq <- n;
  store t.i32 cmd n;
  ignore (Jv.call a "notify" [| t.i32; Jv.of_int cmd |]);
  if load t.i32 done_ <> n then begin
    store t.i32 attn 1;
    let rec wait () =
      let d = load t.i32 done_ in
      if d <> n then begin
        ignore (Jv.call a "wait" [| t.i32; Jv.of_int done_; Jv.of_int d |]);
        wait ()
      end in
    wait ();
    store t.i32 attn 0
  end;
  let at = header + cap in
  let rjl = Jv.to_int (Jv.Jarray.get t.i32 rjlen) and rbl = Jv.to_int (Jv.Jarray.get t.i32 rblen) in
  let answer = Js.decode (Brr.Tarray.of_jv (Jv.call t.u8 "slice" [| Jv.of_int at; Jv.of_int (at + rjl) |])) in
  let answer = Jv.call (Lazy.force json) "parse" [| Jv.of_jstr answer |] in
  let rbytes = if rbl = 0 then None
    else Some (Brr.Tarray.of_jv (Jv.call t.u8 "slice" [| Jv.of_int (at + rjl); Jv.of_int (at + rjl + rbl) |])) in
  answer, rbytes

let failure (r : Jv.t) =
  let e = Jv.get r "e" in
  if Jv.is_some e then Jv.throw (Jv.to_jstr e)

let call i name (args : Jv.t array) =
  let r, _ = send i.thread k_call (Jv.obj [| "f", Jv.of_string name; "a", Jv.of_jv_array args |]) None in
  failure r;
  Jv.get r "v"

let has i name = Js.Strings.mem i.names name

let heap_length i = Jv.to_float (call i "heapLength" [||])

let write i (p : float) (data : Brr.Tarray.uint8) =
  let n = Brr.Tarray.length data in
  let rec go at =
    if at < n || n = 0 then begin
      let stop = Int.min n (at + part) in
      ignore (send i.thread k_write (Jv.obj [| "p", Jv.of_float (p +. float at) |])
                (Some (Brr.Tarray.sub ~start:at ~stop data)));
      if stop < n then go stop
    end in
  go 0

let read i (p : float) n : Brr.Tarray.uint8 =
  let out = Brr.Tarray.create Brr.Tarray.Uint8 n in
  let rec go at =
    if at < n then begin
      let k = Int.min (n - at) part in
      (match send i.thread k_read (Jv.obj [| "p", Jv.of_float (p +. float at); "n", Jv.of_int k |]) None with
       | _, Some b -> Brr.Tarray.set_tarray out ~dst:at b
       | _, None -> ());
      go (at + k)
    end in
  go 0;
  out

(* An export that runs (the engine's tex_start...): a promise of its value,
   rejected with its error *)
let start i name (args : Jv.t array) : Jv.Promise.t =
  let t = i.thread in
  Jv.Promise.create (fun resolve reject ->
      t.on_result <- Some (fun d ->
          t.on_result <- None;
          match Jv.to_string (Jv.get d "t") with
          | "result" -> resolve (Jv.get d "v")
          | _ when Js.truthy (Jv.get d "unwind") ->
            reject (Jv.obj [| "unwind", Jv.true'; "reason", Jv.get d "reason"; "message", Jv.get d "message" |])
          | _ ->
            (* (a trap: a RuntimeError here too, with the stack of the thread) *)
            let message = Jv.get d "message" in
            let e = if Js.truthy (Jv.get d "runtime")
              then Jv.new' (Jv.get (Jv.get global "WebAssembly") "RuntimeError") [| message |]
              else Jv.new' (Jv.get global "Error") [| message |] in
            Jv.set e "stack" (Jv.get d "stack");
            reject e);
      ignore (send t k_start (Jv.obj [| "f", Jv.of_string name; "a", Jv.of_jv_array args |]) None))

let set_host i h = i.host <- h
let set_session i s = i.session <- s

(* A request of the engine: the host's function, its answer (maybe a
   promise) given back *)
let request t d =
  match t.current with
  | None -> Brr.Console.error [ Jstr.v "engine thread: a request without an instance" ]
  | Some i ->
    let answer v = ignore (send t k_answer (Jv.obj [| "v", (if Jv.is_undefined v then Jv.null else v) |]) None) in
    let fail e =
      let m = if Js.truthy e && Jv.is_some (Jv.get e "message") then Jv.get e "message" else Jv.call e "toString" [||] in
      ignore (send t k_answer (Jv.obj [| "e", m |]) None) in
    let op = Jv.get d "op" and args = Jv.get d "args" in
    match Jv.apply (Jv.get i.host (Jv.to_string op)) (Jv.to_jv_array args) with
    | v ->
      if Jv.instanceof v ~cons:(Jv.get global "Promise") then
        ignore (Jv.call v "then" [| Jv.callback ~arity:1 (fun v -> answer v; Jv.undefined);
                                    Jv.callback ~arity:1 (fun e -> fail e; Jv.undefined) |])
      else answer v
    | exception Jv.Error e -> fail (Jv.repr e)
    | exception e -> fail (Jv.of_string (Printexc.to_string e))

let on_message t e =
  let d = Jv.get e "data" in
  if Jv.is_some (Jv.get d "command") then
    (* (the engine's outputs, rmain.c post_output: to the page, as the
       engine posts them with JSPI) *)
    ignore (Jv.apply (Jv.get global "postMessage") [| d; Jv.of_jv_array [| Jv.get d "data" |] |])
  else
    match Jv.to_string (Jv.get d "t") with
    | "request" -> request t d
    | "result" | "error" -> Option.iter (fun f -> f d) t.on_result
    | "fatal" -> Option.iter (fun i -> if Jv.is_some i.session then Jv.set i.session "fatal" (Jv.get d "v")) t.current
    | "stderr" ->
      let text = Jv.to_jstr (Jv.get d "text") in
      (match Option.bind t.current (fun i -> i.print_err) with
       | Some f -> f text
       | None -> Brr.Console.log [ text ])
    | "stdout" -> Brr.Console.log [ Jv.to_jstr (Jv.get d "text") ]
    | "ready" | "instantiated" | "failed" -> Option.iter (fun f -> f d) t.on_ready
    | other -> Brr.Console.warn [ Jstr.v ("engine thread: unknown message " ^ other) ]

(* A thread per module (glue): the engine's, xdvipdfmx's *)
let threads : thread Fut.or_error Js.Strings.t = Js.Strings.create 4

let awaited t =
  let fut, set = Fut.create () in
  t.on_ready <- Some (fun d ->
      t.on_ready <- None;
      set (if String.equal (Jv.to_string (Jv.get d "t")) "failed"
           then Error (Js_error.v (Jv.to_jstr (Jv.get d "message")))
           else Ok d));
  fut

let thread ~glue ~(compiled : Jv.t) =
  match Js.Strings.find_opt threads glue with
  | Some t -> t
  | None ->
    let sab = Jv.new' (Jv.get global "SharedArrayBuffer") [| Jv.of_int (header + 2 * cap) |] in
    let url = Jv.new' (Jv.get global "URL") [| Jv.of_string "engine-thread.js"; Jv.get (Jv.get global "location") "href" |] in
    let worker = Jv.new' (Jv.get global "Worker") [| url; Jv.obj [| "type", Jv.of_string "module"; "name", Jv.of_string "TeXthread" |] |] in
    let t = { worker; seq = 0; current = None; on_ready = None; on_result = None;
              i32 = Jv.new' (Jv.get global "Int32Array") [| sab; Jv.of_int 0; Jv.of_int (header / 4) |];
              u8 = Jv.new' (Jv.get global "Uint8Array") [| sab |] } in
    Jv.set worker "onmessage" (Jv.callback ~arity:1 (fun e -> on_message t e; Jv.undefined));
    let ready = awaited t in
    ignore (Jv.call worker "postMessage" [| Jv.obj [| "sab", sab; "cap", Jv.of_int cap; "glue", Jv.of_string glue; "compiled", compiled |] |]);
    let f = Fut.map (Result.map (fun _ -> t)) ready in
    Js.Strings.replace threads glue f;
    f

let instantiate ?print_err ~glue ~compiled () =
  Fut.bind (thread ~glue ~compiled) (function
      | Error e -> Fut.return (Error e)
      | Ok t ->
        let instantiated = awaited t in
        t.current <- None;
        ignore (send t k_instantiate Jv.null None);
        Fut.map (Result.map (fun d ->
            let names = Js.Strings.create 64 in
            Array.iter (fun n -> Js.Strings.replace names (Jv.to_string n) ()) (Jv.to_jv_array (Jv.get d "names"));
            let i = { thread = t; names; print_err; host = Jv.null; session = Jv.null } in
            t.current <- Some i;
            i))
          instantiated)
