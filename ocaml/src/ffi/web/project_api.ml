(* The projects as JavaScript sees them (see project_api.mli) *)

let str (x : Jv.t) = Jv.to_jstr x
let value = Idb.Value.of_jv
let encoder = lazy (Jv.new' (Jv.get Jv.global "TextEncoder") [||])

let promise ok f = Fut.to_promise ~ok (Js_error.guard f)
let undefined () = Jv.undefined
let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k
let pairs v f = List.map (fun p -> f (Jv.Jarray.get p 0) (Jv.Jarray.get p 1)) (Jv.to_list Fun.id v)
let bytes_of data =
  Brr.Tarray.of_jv (if Js.Str.equal (Jv.typeof data) (Jstr.v "string") then Jv.call (Lazy.force encoder) "encode" [| data |] else data)
let paths_js names = Jv.of_list Jv.of_jstr names

type project = {
  id : unit -> Jstr.t;
  name : unit -> Jstr.t;
  share : unit -> Idb.value option;
  bundle : unit -> Jstr.t;
  engine : unit -> Jstr.t;
  files : unit -> Brr.Tarray.uint8 Js_map.t;
  meta : unit -> Idb.value;
  main : unit -> Jstr.t option;
  put : silent:bool -> Jstr.t -> Brr.Tarray.uint8 -> unit;
  put_all : (Jstr.t * Brr.Tarray.uint8) list -> unit;
  remove : Jstr.t -> unit;
  paths : unit -> Jstr.t list;
  folders : unit -> Jstr.t list;
  set_main : silent:bool -> Jstr.t option -> unit;
  set_engine : Jstr.t -> unit Fut.or_error;
  flush : unit -> unit Fut.or_error;
}

let project p =
  let silent o = Js.truthy (opt o "silent") in
  let o = Jv.obj [|
      "put", Jv.callback ~arity:3 (fun path data o -> p.put ~silent:(silent o) (str path) (bytes_of data); Jv.undefined);
      "putAll", Jv.callback ~arity:1 (fun entries -> p.put_all (pairs entries (fun path d -> str path, bytes_of d)); Jv.undefined);
      "remove", Jv.callback ~arity:1 (fun path -> p.remove (str path); Jv.undefined);
      "paths", Jv.callback ~arity:1 (fun _ -> paths_js (p.paths ()));
      "folders", Jv.callback ~arity:1 (fun _ -> paths_js (p.folders ()));
      "setMain", Jv.callback ~arity:2 (fun path o ->
          p.set_main ~silent:(silent o) (if Jv.is_none path then None else Some (str path)); Jv.undefined);
      "setEngine", Jv.callback ~arity:1 (fun engine -> promise undefined (fun () -> p.set_engine (str engine)));
      "flush", Jv.callback ~arity:1 (fun _ -> promise undefined p.flush);
    |] in
  Js.getter o "id" (fun () -> Jv.of_jstr (p.id ()));
  Js.getter o "name" (fun () -> Jv.of_jstr (p.name ()));
  Js.getter o "share" (fun () -> Idb.Value.nullable_to_jv (p.share ()));
  Js.getter o "bundle" (fun () -> Jv.of_jstr (p.bundle ()));
  Js.getter o "engine" (fun () -> Jv.of_jstr (p.engine ()));
  Js.getter o "files" (fun () -> Js_map.to_jv (p.files ()));
  Js.getter o "meta" (fun () -> Idb.Value.to_jv (p.meta ()));
  Js.getter o "main" (fun () -> Js.nullable Jv.of_jstr (p.main ()));
  Exports.of_jv o

type projects = {
  list : unit -> Idb.value list Fut.or_error;
  create :
    ?share:Idb.value -> ?bundle:Idb.value -> ?engine:Idb.value -> Idb.value -> (Jstr.t * Idb.value) list ->
    Jstr.t Fut.or_error;
  update : Jstr.t -> Idb.value -> unit Fut.or_error;
}

let projects p =
  let o = Jv.obj [||] in
  List.iter (fun (k, f) -> Jv.set o k f) [
    "list", Jv.callback ~arity:1 (fun _ -> promise (Jv.of_list Idb.Value.to_jv) p.list);
    "create", Jv.callback ~arity:3 (fun name entries o ->
        let given k = let x = opt o k in if Jv.is_undefined x then None else Some (value x) in
        let entries = if Jv.is_undefined entries then [] else pairs entries (fun path data -> str path, value data) in
        promise Jv.of_jstr (fun () ->
            p.create ?share:(given "share") ?bundle:(given "bundle") ?engine:(given "engine") (value name) entries));
    "update", Jv.callback ~arity:2 (fun id values -> promise undefined (fun () -> p.update (str id) (value values)));
  ];
  Exports.of_jv o

type import = {
  bring :
    record:Idb.value -> meta:Idb.value -> files:(Idb.value * Idb.value) list -> state:(Idb.value * Idb.value) list ->
    bool Fut.or_error;
  bring_state : (Idb.value * Idb.value) list -> unit Fut.or_error;
}

let import i =
  let both a b = value a, value b in
  Exports.of_jv @@ Jv.obj [|
    "bring", Jv.callback ~arity:1 (fun o ->
        promise Jv.of_bool (fun () ->
            i.bring ~record:(value (Jv.get o "record")) ~meta:(value (Jv.get o "meta"))
              ~files:(pairs (Jv.get o "files") both) ~state:(pairs (Jv.get o "state") both)));
    "bringState", Jv.callback ~arity:1 (fun entries ->
        promise undefined (fun () -> i.bring_state (pairs entries both)));
  |]
