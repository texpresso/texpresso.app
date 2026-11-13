(* (see uint8.mli) *)

let index_of (a : Brr.Tarray.uint8) byte ~from =
  Jv.to_int (Jv.call (Brr.Tarray.to_jv a) "indexOf" [| Jv.of_int byte; Jv.of_int from |])

external set : Brr.Tarray.uint8 -> int -> int -> unit = "caml_js_set"

let includes (a : Brr.Tarray.uint8) b = Jv.to_bool (Jv.call (Brr.Tarray.to_jv a) "includes" [| Jv.of_int b |])

let to_blob ?type' parts =
  let init = match type' with Some t -> [| Jv.obj [| "type", Jv.of_jstr t |] |] | None -> [||] in
  Brr.Blob.of_jv (Jv.new' (Jv.get Jv.global "Blob") (Array.append [| Jv.of_list Brr.Tarray.to_jv parts |] init))

external get : Brr.Tarray.uint8 -> int -> int = "texpresso_u8_get"

let equal a b =
  a == b
  || (let n = Brr.Tarray.length a in
      n = Brr.Tarray.length b && (let rec go i = i = n || (get a i = get b i && go (i + 1)) in go 0))

let concat = function
  | [ c ] -> c
  | chunks ->
    let n = List.fold_left (fun n c -> n + Brr.Tarray.length c) 0 chunks in
    let result = Brr.Tarray.create Brr.Tarray.Uint8 n in
    ignore (List.fold_left (fun at c -> Brr.Tarray.set_tarray result ~dst:at c; at + Brr.Tarray.length c) 0 chunks);
    result

let hex a = String.concat "" (List.init (Brr.Tarray.length a) (fun i -> Printf.sprintf "%02x" (get a i)))
