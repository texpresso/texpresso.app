(* What the modules need of JavaScript beyond Js and Brr *)

let now () = Jv.to_float (Jv.call (Jv.get Jv.global "Date") "now" [||])

type local_time = { year : int; month : int; day : int; hours : int; minutes : int; seconds : int }

let local_time () =
  let date = Jv.new' (Jv.get Jv.global "Date") [||] in
  let f m = Jv.to_int (Jv.call date m [||]) in
  { year = f "getFullYear"; month = f "getMonth"; day = f "getDate";
    hours = f "getHours"; minutes = f "getMinutes"; seconds = f "getSeconds" }

let random () = Jv.to_float (Jv.call (Jv.get Jv.global "Math") "random" [||])
let radix r x = Jv.to_jstr (Jv.call (Jv.of_float x) "toString" [| Jv.of_int r |])

external int32_get : Brr.Tarray.int32 -> int -> int = "caml_js_get"

let latin1_decoder = lazy (Jv.new' (Jv.get Jv.global "TextDecoder") [| Jv.of_string "latin1" |])
let decode_latin1 (data : Brr.Tarray.uint8) =
  Jv.to_jstr (Jv.call (Lazy.force latin1_decoder) "decode" [| Brr.Tarray.to_jv data |])
let has_byte (data : Brr.Tarray.uint8) b = Jv.to_bool (Jv.call (Brr.Tarray.to_jv data) "includes" [| Jv.of_int b |])

let locale_compare (a : Jstr.t) (b : Jstr.t) = Jv.to_int (Jv.call (Jv.of_jstr a) "localeCompare" [| Jv.of_jstr b |])

let btoa (s : Jstr.t) = Jv.to_jstr (Jv.apply (Jv.get Jv.global "btoa") [| Jv.of_jstr s |])

let error msg = Jv.Error.v (Jstr.v msg)
let error_name (e : Jv.Error.t) =
  let e = Jv.of_error e in
  if Jv.is_none e then None else Jv.to_option Jv.to_string (Jv.get e "name")
let catch f = try Ok (f ()) with Jv.Error e -> Error e
let guard f = try f () with Jv.Error e -> Fut.return (Error e)

let blob ?type' parts =
  let init = match type' with Some t -> [| Jv.obj [| "type", Jv.of_jstr t |] |] | None -> [||] in
  Brr.Blob.of_jv (Jv.new' (Jv.get Jv.global "Blob") (Array.append [| Jv.of_list Brr.Tarray.to_jv parts |] init))
