(* (see yjs.mli) The libraries come from the bundle, set when the page
   starts: looked up at each use. *)

open Brr

type client = float
type origin = Jv.t
type doc = Jv.t
type map = Jv.t
type text = Jv.t
type listener = Jv.t

let lib name = Cm_bundle.get name
let y () = lib "Y"
let encoding () = lib "encoding"
let decoding () = lib "decoding"
let callback f = Jv.callback ~arity:1 f
let callback2 f = Jv.callback ~arity:2 f
let entries iterable = Jv.to_list Fun.id (Jv.call (Jv.get Jv.global "Array") "from" [| iterable |])
let clients l = Jv.of_list Jv.of_float l
let await f = try Js.await_js (f ()) with Jv.Error e -> Fut.return (Error e)
let str x = Jv.to_jstr (Jv.call Jv.global "String" [| x |])

module Origin = struct
  let make ~tag ~id = Jv.obj [| tag, Jv.true'; "id", Jv.of_jstr id |]
  let has_tag o tag = not (Jv.is_none o) && Js.truthy (Jv.get o tag)
  let of_string s = Jv.of_string s
  let to_jv o = o
  let of_jv o = o
end

module Doc = struct
  type t = doc
  let create () = Jv.new' (Jv.get (y ()) "Doc") [||]
  let client_id d = Jv.to_float (Jv.get d "clientID")
  let as_client d client f =
    let own = Jv.get d "clientID" in
    Jv.set d "clientID" (Jv.of_float client);
    f ();
    Jv.set d "clientID" own
  let transact d f = ignore (Jv.call d "transact" [| callback (fun _ -> f (); Jv.undefined) |])
  let get_map d name = Jv.call d "getMap" [| Jv.of_string name |]
  let on_update d f =
    let l = callback2 (fun update origin -> f (Tarray.of_jv update) origin; Jv.undefined) in
    ignore (Jv.call d "on" [| Jv.of_string "update"; l |]);
    l
  let off_update d l = ignore (Jv.call d "off" [| Jv.of_string "update"; l |])
  let destroy d = ignore (Jv.call d "destroy" [||])
  let to_jv d = d
  let of_jv d = d
end

module Text = struct
  type t = text
  let create s = Jv.new' (Jv.get (y ()) "Text") [| Jv.of_jstr s |]
  let to_jstr t = Jv.to_jstr (Jv.call t "toString" [||])
  let length t = Jv.to_int (Jv.get t "length")
  let doc t = Jv.get t "doc"
  let insert t at s = ignore (Jv.call t "insert" [| Jv.of_int at; Jv.of_jstr s |])
  let delete t at n = ignore (Jv.call t "delete" [| Jv.of_int at; Jv.of_int n |])
  let fold_items f t acc =
    let rec go item acc =
      if not (Js.truthy item) then acc
      else if Js.truthy (Jv.get item "deleted") || not (Js.truthy (Jv.get item "countable")) then go (Jv.get item "right") acc
      else
        let client = Jv.to_float (Jv.get (Jv.get item "id") "client") and length = Jv.to_int (Jv.get item "length") in
        go (Jv.get item "right") (f client length acc) in
    go (Jv.get t "_start") acc
  let to_jv t = t
  let of_jv t = t
end

let is_text x = Jv.instanceof x ~cons:(Jv.get (y ()) "Text")

module Map = struct
  type t = map
  type file = Absent | Text of text | Bytes of Tarray.uint8 | Other of Tarray.uint8

  let file_of value =
    if Jv.is_undefined value then Absent
    else if is_text value then Text value
    else if Jv.instanceof value ~cons:(Jv.get Jv.global "Uint8Array") then Bytes (Tarray.of_jv value)
    else Other (Tarray.of_jv value)
  let file m key = file_of (Jv.call m "get" [| Jv.of_jstr key |])
  let set_text m key t = ignore (Jv.call m "set" [| Jv.of_jstr key; t |])
  let set_bytes m key b = ignore (Jv.call m "set" [| Jv.of_jstr key; Tarray.to_jv b |])
  let files m = List.map (fun e -> Jv.to_jstr (Jv.Jarray.get e 0), file_of (Jv.Jarray.get e 1)) (entries m)

  type string_value = Undefined | Null | String of Jstr.t
  let string m key =
    let x = Jv.call m "get" [| Jv.of_string key |] in
    if Jv.is_undefined x then Undefined else if Jv.is_null x then Null else String (str x)
  let set_string m key s = ignore (Jv.call m "set" [| Jv.of_string key; Js.nullable Jv.of_jstr s |])

  let has m key = Jv.to_bool (Jv.call m "has" [| Jv.of_jstr key |])
  let delete m key = ignore (Jv.call m "delete" [| Jv.of_jstr key |])

  module Event = struct
    type t = Jv.t
    let target_is e m = Jv.strict_equal (Jv.get e "target") m
    let keys e = Jv.to_list Jv.to_jstr (Jv.call (Jv.get Jv.global "Array") "from"
                                          [| Jv.call (Jv.get (Jv.get e "changes") "keys") "keys" [||] |])
    let path_key e =
      let first = Jv.Jarray.get (Jv.get e "path") 0 in
      if Js.Str.equal (Jv.typeof first) (Jstr.v "string") then Some (Jv.to_jstr first) else None
  end

  let observe_deep m f =
    ignore (Jv.call m "observeDeep" [| callback2 (fun events txn ->
        f (entries events) ~local:(Js.truthy (Jv.get txn "local")); Jv.undefined) |])
  let observe m f =
    ignore (Jv.call m "observe" [| callback2 (fun _ txn -> f ~local:(Js.truthy (Jv.get txn "local")); Jv.undefined) |])
end

module Undo_manager = struct
  type t = Jv.t
  let create text = Jv.new' (Jv.get (y ()) "UndoManager") [| text |]
  let is_of m text = Jv.strict_equal (Jv.Jarray.get (Jv.get m "scope") 0) text
  let destroy m = ignore (Jv.call m "destroy" [||])
  let to_jv m = m
end

let awareness_protocol () = lib "awarenessProtocol"

module Awareness = struct
  type t = Jv.t
  type state = Jv.t
  let create doc = Jv.new' (Jv.get (awareness_protocol ()) "Awareness") [| doc |]
  let states a = List.map (fun e -> Jv.to_float (Jv.Jarray.get e 0), Jv.Jarray.get e 1) (entries (Jv.call a "getStates" [||]))
  let clients a = Jv.to_list Jv.to_float (Jv.call (Jv.get Jv.global "Array") "from"
                                            [| Jv.call (Jv.call a "getStates" [||]) "keys" [||] |])
  let field s k = Jv.get s k
  let set_local_field a k x = ignore (Jv.call a "setLocalStateField" [| Jv.of_string k; x |])
  let on_change a f =
    let l = callback (fun _ -> f (); Jv.undefined) in
    ignore (Jv.call a "on" [| Jv.of_string "change"; l |]);
    l
  let off_change a l = ignore (Jv.call a "off" [| Jv.of_string "change"; l |])
  let on_update a f =
    let l = callback2 (fun changes origin ->
        let l k = Jv.to_list Jv.to_float (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.get changes k |]) in
        f (l "added" @ l "updated" @ l "removed") origin;
        Jv.undefined) in
    ignore (Jv.call a "on" [| Jv.of_string "update"; l |]);
    l
  let off_update a l = ignore (Jv.call a "off" [| Jv.of_string "update"; l |])
  let to_jv a = a
end

module Encoder = struct
  type t = Jv.t
  let create () = Jv.call (encoding ()) "createEncoder" [||]
  let write_var_uint e n = ignore (Jv.call (encoding ()) "writeVarUint" [| e; Jv.of_int n |])
  let write_var_uint8_array e b = ignore (Jv.call (encoding ()) "writeVarUint8Array" [| e; Tarray.to_jv b |])
  let length e = Jv.to_int (Jv.call (encoding ()) "length" [| e |])
  let to_uint8 e = Tarray.of_jv (Jv.call (encoding ()) "toUint8Array" [| e |])
end

module Decoder = struct
  type t = Jv.t
  let create b = Jv.call (decoding ()) "createDecoder" [| Tarray.to_jv b |]
  let read_var_uint d = Jv.to_float (Jv.call (decoding ()) "readVarUint" [| d |])
  let read_var_uint8_array d = Tarray.of_jv (Jv.call (decoding ()) "readVarUint8Array" [| d |])
  let read_var_string d = Jv.to_jstr (Jv.call (decoding ()) "readVarString" [| d |])
end

module Sync_protocol = struct
  let sync () = lib "syncProtocol"
  let write_sync_step1 e doc = ignore (Jv.call (sync ()) "writeSyncStep1" [| e; doc |])
  let read_sync_message d e doc origin = ignore (Jv.call (sync ()) "readSyncMessage" [| d; e; doc; origin |])
  let write_update e update = ignore (Jv.call (sync ()) "writeUpdate" [| e; Tarray.to_jv update |])
end

module Awareness_protocol = struct
  let encode_update a l =
    Tarray.of_jv (Jv.call (awareness_protocol ()) "encodeAwarenessUpdate" [| a; clients l |])
  let apply_update a update origin =
    ignore (Jv.call (awareness_protocol ()) "applyAwarenessUpdate" [| a; Tarray.to_jv update; origin |])
  let remove_states a l origin =
    ignore (Jv.call (awareness_protocol ()) "removeAwarenessStates" [| a; clients l; origin |])
end

module Persistence = struct
  type t = Jv.t
  let create name doc = Jv.new' (lib "IndexeddbPersistence") [| Jv.of_jstr name; doc |]
  let unit f = Fut.map (Result.map ignore) (await f)
  let when_synced p = unit (fun () -> Jv.get p "whenSynced")
  let destroy p = unit (fun () -> Jv.call p "destroy" [||])
  let clear_data p = unit (fun () -> Jv.call p "clearData" [||])
  let delete_database name =
    let fut, set = Fut.create () in
    let req = Jv.call (Jv.get Jv.global "indexedDB") "deleteDatabase" [| Jv.of_jstr name |] in
    let settled = ref false in
    let resolve = callback (fun _ -> if not !settled then begin settled := true; set () end; Jv.undefined) in
    List.iter (fun k -> Jv.set req k resolve) [ "onsuccess"; "onerror"; "onblocked" ];
    fut
end

(* B2 group 4: the chat (app_chat.ml): its messages, places in texts *)

module Json_array = struct
  type t = Jv.t
  type observer = Jv.t
  let get doc name = Jv.call doc "getArray" [| Jv.of_string name |]
  let to_list a = Jv.to_list Json_value.of_json (Jv.call a "toArray" [||])
  let length a = Jv.to_int (Jv.get a "length")
  let push a l = ignore (Jv.call a "push" [| Jv.of_list Json_value.to_json l |])
  let delete a at n = ignore (Jv.call a "delete" [| Jv.of_int at; Jv.of_int n |])
  let observe a f =
    let observer = callback2 (fun event _ ->
        let local = Js.truthy (Jv.get (Jv.get event "transaction") "local") in
        let added () =
          List.concat_map (fun item -> Jv.to_list Json_value.of_json (Jv.call (Jv.get item "content") "getContent" [||]))
            (entries (Jv.get (Jv.get event "changes") "added")) in
        f ~local ~added;
        Jv.undefined) in
    ignore (Jv.call a "observe" [| observer |]);
    observer
  let unobserve a observer = ignore (Jv.call a "unobserve" [| observer |])
end

module Relative_position = struct
  let of_index text index ~assoc =
    Json_value.of_json (Jv.call (y ()) "relativePositionToJSON"
                          [| Jv.call (y ()) "createRelativePositionFromTypeIndex" [| text; Jv.of_int index; Jv.of_int assoc |] |])
  let index doc json =
    let a = Jv.call (y ()) "createAbsolutePositionFromRelativePosition"
        [| Jv.call (y ()) "createRelativePositionFromJSON" [| Json_value.to_json json |]; doc |] in
    if Jv.is_none a then None else Some (Jv.to_int (Jv.get a "index"))
end
