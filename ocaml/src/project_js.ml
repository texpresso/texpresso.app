(* The project for JavaScript (moved from project.ml: the objects of
   JavaScript of the tests, the console and import.html) *)

open Brr
open Project

let v = Jstr.v
let str (x : Jv.t) = Jv.to_jstr x
let value = Idb.Value.of_jv
let encoder = lazy (Jv.new' (Jv.get Jv.global "TextEncoder") [||])

let promise ok f = Fut.to_promise ~ok (Js_error.guard f)
let undefined () = Jv.undefined
let opt o k = if Jv.is_none o then Jv.undefined else Jv.get o k
let pairs v f = List.map (fun p -> f (Jv.Jarray.get p 0) (Jv.Jarray.get p 1)) (Jv.to_list Fun.id v)
let bytes_of data = Tarray.of_jv (if Js.Str.equal (Jv.typeof data) (v "string") then Jv.call (Lazy.force encoder) "encode" [| data |] else data)
let paths_js names = Jv.of_list Jv.of_jstr names

(* (one object per project) *)
let made : (Project.t * Jv.t) list ref = ref []

let to_js t =
  match List.find_opt (fun (p, _) -> p == t) !made with
  | Some (_, o) -> o
  | None ->
    let silent o = Js.truthy (opt o "silent") in
    let o = Jv.obj [|
        "put", Jv.callback ~arity:3 (fun path data o -> put_file ~silent:(silent o) t (str path) (bytes_of data); Jv.undefined);
        "putAll", Jv.callback ~arity:1 (fun entries -> put_all t (pairs entries (fun p d -> str p, bytes_of d)); Jv.undefined);
        "remove", Jv.callback ~arity:1 (fun path -> remove t (str path); Jv.undefined);
        "paths", Jv.callback ~arity:1 (fun _ -> paths_js (paths t));
        "folders", Jv.callback ~arity:1 (fun _ -> paths_js (folders t));
        "setMain", Jv.callback ~arity:2 (fun path o ->
            set_main ~silent:(silent o) t (if Jv.is_none path then None else Some (str path)); Jv.undefined);
        "setEngine", Jv.callback ~arity:1 (fun engine -> promise undefined (fun () -> set_engine t (str engine)));
        "flush", Jv.callback ~arity:1 (fun _ -> promise undefined (fun () -> flush t));
      |] in
    Js.getter o "id" (fun () -> Jv.of_jstr t.id);
    Js.getter o "name" (fun () -> Jv.of_jstr t.name);
    Js.getter o "share" (fun () -> Idb.Value.nullable_to_jv t.share);
    Js.getter o "bundle" (fun () -> Jv.of_jstr t.bundle);
    Js.getter o "engine" (fun () -> Jv.of_jstr t.engine);
    Js.getter o "files" (fun () -> Js_map.to_jv t.files);
    Js.getter o "meta" (fun () -> Idb.Value.to_jv (encode_meta t.meta));
    Js.getter o "main" (fun () -> Js.nullable Jv.of_jstr (main t));
    made := (t, o) :: !made;
    o

(* The class Project of JavaScript, with the functions on all projects the
   tests use *)
let class_js =
  let o = Jv.obj [||] in
  List.iter (fun (k, f) -> Jv.set o k f) [
    "list", Jv.callback ~arity:1 (fun _ -> promise (Jv.of_list Idb.Value.to_jv) list);
    "create", Jv.callback ~arity:3 (fun name entries o ->
        let given k = let x = opt o k in if Jv.is_undefined x then None else Some (value x) in
        let entries = if Jv.is_undefined entries then [] else pairs entries (fun path data -> str path, value data) in
        promise Jv.of_jstr (fun () ->
            create_raw ?share:(given "share") ?bundle:(given "bundle") ?engine:(given "engine") (value name) entries));
    "update", Jv.callback ~arity:2 (fun id values -> promise undefined (fun () -> update (str id) (value values)));
  ];
  o

let exports =
  let both a b = value a, value b in
  Exports.of_jv @@ Jv.obj [|
    "bring", Jv.callback ~arity:1 (fun o ->
        promise Jv.of_bool (fun () ->
            bring ~record:(value (Jv.get o "record")) ~meta:(value (Jv.get o "meta"))
              ~files:(pairs (Jv.get o "files") both) ~state:(pairs (Jv.get o "state") both)));
    "bringState", Jv.callback ~arity:1 (fun entries ->
        promise undefined (fun () -> bring_state (pairs entries both)));
  |]
