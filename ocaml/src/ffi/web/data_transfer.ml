(* The data of a drag (see data_transfer.mli) *)

let jv = Brr.Ev.Data_transfer.to_jv
let has_type dt t = Jv.to_bool (Jv.call (Jv.get (jv dt) "types") "includes" [| Jv.of_jstr t |])
let get_data dt t = Jv.to_jstr (Jv.call (jv dt) "getData" [| Jv.of_jstr t |])
let set_data dt t data = ignore (Jv.call (jv dt) "setData" [| Jv.of_jstr t; Jv.of_jstr data |])
let files dt = Jv.to_list Brr.File.of_jv (Jv.call (Jv.get Jv.global "Array") "from" [| Jv.get (jv dt) "files" |])

module Entry = struct
  type t = Jv.t

  let of_item item =
    let item = Brr.Ev.Data_transfer.Item.to_jv item in
    if Jv.is_none (Jv.get item "webkitGetAsEntry") then None
    else let e = Jv.call item "webkitGetAsEntry" [||] in if Js.truthy e then Some e else None

  let is_file e = Js.truthy (Jv.get e "isFile")
  let is_directory e = Js.truthy (Jv.get e "isDirectory")
  let name e = Jv.to_jstr (Jv.call Jv.global "String" [| Jv.get e "name" |])

  let file e =
    let fut, set = Fut.create () in
    ignore (Jv.call e "file" [|
        Jv.callback ~arity:1 (fun f -> set (Some (Brr.File.of_jv f)); Jv.undefined);
        Jv.callback ~arity:1 (fun _ -> set None; Jv.undefined) |]);
    fut

  (* readEntries gives the children in batches, then an empty one *)
  let children e =
    let reader = Jv.call e "createReader" [||] and children = ref [] in
    let fut, set = Fut.create () in
    let rec next () =
      ignore (Jv.call reader "readEntries" [|
          Jv.callback ~arity:1 (fun batch ->
              let batch = Jv.to_list Fun.id batch in
              if not (List.is_empty batch) then (children := !children @ batch; next ())
              else set (Some !children);
              Jv.undefined);
          Jv.callback ~arity:1 (fun _ -> set None; Jv.undefined) |]) in
    next ();
    fut
end
