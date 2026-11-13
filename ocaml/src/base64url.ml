(* (see base64url.mli) *)

let v = Jstr.v

let encode (bytes : Brr.Tarray.uint8) =
  let b = Js_error.get (Brr.Base64.encode (Brr.Base64.data_of_binary_jstr (Js.latin1 bytes))) in
  let b = Jstr.concat ~sep:(v "-") (Jstr.cuts ~sep:(v "+") b) in
  let b = Jstr.concat ~sep:(v "_") (Jstr.cuts ~sep:(v "/") b) in
  let n = ref (Jstr.length b) in
  while !n > 0 && Js.Str.code_at b (!n - 1) = Char.code '=' do decr n done;
  Jstr.slice ~stop:!n b

let decode s =
  let s = Jstr.concat ~sep:(v "+") (Jstr.cuts ~sep:(v "-") s) in
  let s = Jstr.concat ~sep:(v "/") (Jstr.cuts ~sep:(v "_") s) in
  let bin = Brr.Base64.data_to_binary_jstr (Js_error.get (Brr.Base64.decode s)) in
  let n = Js.Str.length bin in
  let a = Brr.Tarray.create Brr.Tarray.Uint8 n in
  for i = 0 to n - 1 do Uint8.set a i (Js.Str.code_at bin i) done;
  a
