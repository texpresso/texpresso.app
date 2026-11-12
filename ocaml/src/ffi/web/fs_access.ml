(* The File System Access API *)

let supported () = Js.Str.equal (Jv.typeof (Jv.get Jv.global "showDirectoryPicker")) (Jstr.v "function")

type dir = Jv.t
type file_handle = Jv.t
type handle = Dir of dir | File of file_handle

let of_jv x = x
let to_jv x = x
let name d = Jv.to_jstr (Jv.get d "name")

(* await of a call: an exception it raises as an error too *)
let await ok f = try Fut.of_promise ~ok (f ()) with Jv.Error e -> Fut.return (Error e)
let ignore_ok _ = ()

type entries = Jv.t
let entries d = Jv.call d "entries" [||]
let next it =
  await (fun step ->
      if Js.truthy (Jv.get step "done") then None
      else
        let value = Jv.get step "value" in
        let handle = Jv.Jarray.get value 1 in
        Some (Jv.to_jstr (Jv.Jarray.get value 0),
              if Jv.strict_equal (Jv.get handle "kind") (Jv.of_string "directory") then Dir handle else File handle))
    (fun () -> Jv.call it "next" [||])

let granted p = Jv.strict_equal p (Jv.of_string "granted")
let mode_obj mode = Jv.obj [| "mode", Jv.of_string mode |]
let query_permission d ~mode = await granted (fun () -> Jv.call d "queryPermission" [| mode_obj mode |])
let request_permission d ~mode = await granted (fun () -> Jv.call d "requestPermission" [| mode_obj mode |])

let directory d name ~create =
  await Fun.id (fun () -> Jv.call d "getDirectoryHandle" [| Jv.of_jstr name; Jv.obj [| "create", Jv.of_bool create |] |])
let file_handle d name ~create =
  await Fun.id (fun () -> Jv.call d "getFileHandle" [| Jv.of_jstr name; Jv.obj [| "create", Jv.of_bool create |] |])
let remove_entry d name = await ignore_ok (fun () -> Jv.call d "removeEntry" [| Jv.of_jstr name |])

type file = Jv.t
let get_file h = await Fun.id (fun () -> Jv.call h "getFile" [||])
let last_modified f = Jv.to_float (Jv.get f "lastModified")
let size f = Jv.to_float (Jv.get f "size")
let bytes f =
  await (fun b -> Brr.Tarray.of_buffer Brr.Tarray.Uint8 (Brr.Tarray.Buffer.of_jv b)) (fun () -> Jv.call f "arrayBuffer" [||])

type writable = Jv.t
let create_writable h = await Fun.id (fun () -> Jv.call h "createWritable" [||])
let write w data = await ignore_ok (fun () -> Jv.call w "write" [| Brr.Tarray.to_jv data |])
let close w = await ignore_ok (fun () -> Jv.call w "close" [||])

(* B2 group 1: a folder picked; as IndexedDB keeps it *)
let show_directory_picker ~id ~mode =
  Fut.map (Result.map of_jv)
    (Js_error.await (Jv.call Jv.global "showDirectoryPicker" [| Jv.obj [| "id", Jv.of_string id; "mode", Jv.of_string mode |] |]))
let dir_of_value v = Idb.Value.to_jv v
let dir_to_value d = Idb.Value.of_jv d
