(* Bytes in base64 *)

let encode (bytes : Brr.Tarray.uint8) =
  let b = Brr.Tarray.to_jv bytes in
  if Js.truthy (Jv.get b "toBase64") then Jv.to_jstr (Jv.call b "toBase64" [||])
  else begin
    let n = Brr.Tarray.length bytes and parts = ref [] and i = ref 0 in
    while !i < n do
      parts := Js.latin1 (Brr.Tarray.sub ~start:!i ~stop:(Int.min n (!i + 0x8000)) bytes) :: !parts;
      i := !i + 0x8000
    done;
    Jv.to_jstr (Jv.apply (Jv.get Jv.global "btoa") [| Jv.of_jstr (Jstr.concat (List.rev !parts)) |])
  end
