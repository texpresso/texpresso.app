(* The mailbox: requests, entries, what is kept *)

open Brr

let v = Jstr.v
let str x = Jv.to_jstr (Jv.apply (Jv.get Jv.global "String") [| x |])
let get o k = if Jv.is_none o then Jv.undefined else Jv.get o k
let is_string x = Js.Str.equal (Jv.typeof x) (v "string")
let is_number x = Js.Str.equal (Jv.typeof x) (v "number")

(* Users *)

type user = { name : Jstr.t; color : Jstr.t }

let text x = if Jv.is_none x then Jstr.empty else str x
let user_of_jv u = { name = text (get u "name"); color = text (get u "color") }
let user_to_jv u = Jv.obj [| "name", Jv.of_jstr u.name; "color", Jv.of_jstr u.color |]

(* A user with a name, or None *)
let named u = if Js.truthy (get u "name") then Some (user_of_jv u) else None

(* Rooms *)

type state = Jv.t

let created s = let c = Jv.get s "created" in if is_string c && Js.truthy c then Some (Jv.to_jstr c) else None
let last s = let l = Jv.get s "last" in if is_number l then Some (Jv.to_float l) else None
let entries s = let e = Jv.get s "entries" in if is_number e then Jv.to_float e else Float.nan
let full s = Js.truthy (Jv.get s "full")
let with_full s = Js.merge (match s with Some s -> s | None -> Jv.null) (Jv.obj [| "full", Jv.true' |])
let state_to_jv s = s

(* Requests *)

type reply = { status : int; json : Jv.t; bytes : Tarray.uint8 option }

let no_reply status = { status; json = Jv.obj [||]; bytes = None }

let request ~url:to_ ~token ?body ~keepalive meth =
  let open Brr_io.Fetch in
  let ( let* ) = Fut.Result_syntax.( let* ) in
  let body = Option.map (fun b ->
      let buffer = Tarray.buffer b in
      Body.of_array_buffer
        (if Tarray.byte_offset b = 0 && Tarray.Buffer.byte_length buffer = Tarray.byte_length b then buffer
         else Tarray.buffer (Tarray.slice b))) body in
  let headers = Headers.of_assoc
      ((v "Authorization", Jstr.append (v "Bearer ") token)
       :: (if Option.is_some body then [ v "Content-Type", v "application/octet-stream" ] else [])) in
  Fut.map (function Ok r -> r | Error _ -> no_reply 0) (* no network *)
    (Js_error.guard (fun () ->
         let init = Request.init ~method':(v meth) ?body ~keepalive ~cache:Request.Cache.no_store ~headers () in
         let* resp = url ~init to_ in
         let binary = match Headers.find (v "Content-Type") (Response.headers resp) with
           | Some c -> Jstr.starts_with ~prefix:(v "application/octet-stream") c
           | None -> false in
         let body = Response.as_body resp in
         if binary then
           let* b = Body.array_buffer body in
           Fut.return (Ok { status = Response.status resp; json = Jv.obj [||]; bytes = Some (Tarray.of_buffer Tarray.Uint8 b) })
         else
           Fut.map (fun json ->
               let json = match json with Ok j -> j | Error _ -> Jv.obj [||] in
               Ok { status = Response.status resp; json; bytes = None })
             (Js_error.guard (fun () -> Body.json body))))

let status r = r.status
let state r = r.json

let stored r =
  let seq = Jv.get r.json "seq" in
  let state = Js.merge r.json (Jv.obj [||]) in
  ignore (Jv.call (Jv.get Jv.global "Reflect") "deleteProperty" [| state; Jv.of_string "seq" |]);
  (if is_number seq then Some (Jv.to_float seq) else None), state

let log r = match r.bytes with Some b -> b | None -> Tarray.create Tarray.Uint8 0

let error r = let e = get r.json "error" in if Jv.is_none e then None else Some (str e)

(* Entries *)

type header = { by : user option; authors : (float * user) list option }

let header_to_json user authors =
  let a = Jv.obj [||] in
  List.iter (fun (client, u) -> Jv.set' a (v (Js.num_str client)) (user_to_jv u)) authors;
  Jv.to_jstr (Jv.call Dom.json "stringify" [| Jv.obj [| "user", user_to_jv user; "authors", a |] |])

let header_of_json s =
  let h = Jv.call Dom.json "parse" [| Jv.of_jstr s |] in
  let a = get h "authors" in
  { by = named (get h "user");
    authors =
      if not (Js.truthy a) then None
      else Some (List.filter_map (fun e ->
          Option.map (fun u -> Js.number (str (Jv.Jarray.get e 0)), u) (named (Jv.Jarray.get e 1)))
          (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| a |]))) }

(* What this browser keeps *)

type local = { mutable seen : float; mutable made : Jstr.t option; sv : float Js.Tbl.t; mutable ds : Jstr.t }

let fresh_local () = { seen = 0.; made = None; sv = Js.Tbl.create 8; ds = Jstr.empty }

let load_local key =
  let l = fresh_local () in
  let o = Local_storage.load key Jv.null in
  if not (Jv.is_none o) then begin
    (try
       let seen = Jv.get o "seen" in
       if is_number seen then l.seen <- Jv.to_float seen;
       let c = Jv.get o "created" in
       if is_string c then l.made <- Some (Jv.to_jstr c);
       let ds = Jv.get o "ds" in
       if is_string ds then l.ds <- Jv.to_jstr ds;
       let sv = Jv.get o "sv" in
       if not (Jv.is_none sv) then
         List.iter (fun e ->
             let clock = Jv.Jarray.get e 1 in
             Js.Tbl.replace l.sv (Jv.to_jstr (Jv.Jarray.get e 0)) (if is_number clock then Jv.to_float clock else Float.nan))
           (Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Object") "entries" [| sv |]))
     with Jv.Error _ -> ())
  end;
  l

let local_to_jv l =
  let sv = Jv.obj [||] in
  Js.Tbl.iter (fun k clock -> Jv.set' sv k (Jv.of_float clock)) l.sv;
  Jv.obj [| "seen", Jv.of_float l.seen; "created", Js.nullable Jv.of_jstr l.made; "sv", sv; "ds", Jv.of_jstr l.ds |]

let save_local key l = Local_storage.save key (local_to_jv l)

let remove_local key =
  try ignore (Jv.call (Local_storage.storage ()) "removeItem" [| Jv.of_string key |]) with Jv.Error _ -> ()

(* For JavaScript *)

type 'm api = {
  create :
    Jstr.t list -> room:Jstr.t -> key:Jstr.t -> Yjs_update.doc -> origin:Yjs_update.origin ->
    user:(unit -> user) -> author_of:(float -> user option) -> peers:(unit -> int) ->
    on_state:(state option -> unit) -> on_away:(user list -> (float * user) list -> unit) -> 'm;
  start : 'm -> unit Fut.or_error;
  destroy : 'm -> unit;
  alone : 'm -> unit;
  refresh : 'm -> unit Fut.or_error;
  keep : 'm -> unit Fut.or_error;
  stop : 'm -> unit Fut.or_error;
  forget : 'm -> unit;
  flush : alone:bool -> closing:bool -> 'm -> unit Fut.or_error;
  get_state : 'm -> state option;
  url : 'm -> Jstr.t;
  get_local : 'm -> local;
}

let export api =
  let promise f = Fut.to_promise ~ok:(fun () -> Jv.undefined) (Js_error.guard f) in
  Exports.of_jv @@ Jv.obj [|
    "Mailbox", Jv.callback ~arity:4 (fun urls share doc o ->
        let urls = Jv.call (Jv.of_list Fun.id [ urls ]) "flat" [||] in
        let f k = Jv.get o k in
        let call k default args = let g = f k in if Jv.is_undefined g then default () else Jv.apply g args in
        let self = Jv.obj [||] in
        let t = api.create (Jv.to_list Jv.to_jstr urls) ~room:(Jv.to_jstr (Jv.get share "room"))
            ~key:(Jv.to_jstr (Jv.get share "key")) (Yjs.Doc.of_jv doc) ~origin:(Yjs_update.origin_of_jv self)
            ~user:(fun () -> user_of_jv (Jv.apply (f "user") [||]))
            ~author_of:(fun client ->
                let u = call "authorOf" (fun () -> Jv.null) [| Jv.of_float client |] in
                if Jv.is_none u then None else Some (user_of_jv u))
            ~peers:(fun () -> Jv.to_int (call "peers" (fun () -> Jv.of_int 0) [||]))
            ~on_state:(fun s -> ignore (call "onState" (fun () -> Jv.undefined) [| Js.nullable Fun.id s |]))
            ~on_away:(fun users authors ->
                let map = Jv.new' (Jv.get Jv.global "Map") [||] in
                List.iter (fun (c, u) -> ignore (Jv.call map "set" [| Jv.of_float c; user_to_jv u |])) authors;
                ignore (call "onAway" (fun () -> Jv.undefined) [| Jv.of_list user_to_jv users; map |])) in
        List.iter (fun (k, x) -> Jv.set self k x) [
          "_ml", Jv.repr t;
          "start", Jv.callback ~arity:1 (fun _ -> promise (fun () -> api.start t));
          "destroy", Jv.callback ~arity:1 (fun _ -> api.destroy t; Jv.undefined);
          "alone", Jv.callback ~arity:1 (fun _ -> api.alone t; Jv.undefined);
          "refresh", Jv.callback ~arity:1 (fun _ -> promise (fun () -> api.refresh t));
          "keep", Jv.callback ~arity:1 (fun _ -> promise (fun () -> api.keep t));
          "stop", Jv.callback ~arity:1 (fun _ -> promise (fun () -> api.stop t));
          "forget", Jv.callback ~arity:1 (fun _ -> api.forget t; Jv.undefined);
          "flush", Jv.callback ~arity:1 (fun o ->
              let opt k = Js.truthy (get o k) in
              promise (fun () -> api.flush ~alone:(opt "alone") ~closing:(opt "closing") t));
        ];
        Js.getter self "state" (fun () -> Js.nullable Fun.id (api.get_state t));
        Js.getter self "url" (fun () -> Jv.of_jstr (api.url t));
        Js.getter self "local" (fun () -> local_to_jv (api.get_local t));
        self);
  |]

(* B2 group 4: sharing *)

let expires s = Jv.to_float (Jv.call (Jv.new' (Jv.get Jv.global "Date") [| Jv.get s "expires" |]) "getTime" [||])
