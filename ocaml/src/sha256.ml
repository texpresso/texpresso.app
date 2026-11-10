(* SHA-256, synchronous: for the sync backend of the worker, which cannot
   wait for crypto.subtle while TeX runs. Elsewhere crypto.subtle is faster.

     Sha256.sha256 bytes → hex string

   (A port of ui/sha256.js.) *)

let k = [|
  0x428a2f98l; 0x71374491l; 0xb5c0fbcfl; 0xe9b5dba5l; 0x3956c25bl; 0x59f111f1l; 0x923f82a4l; 0xab1c5ed5l;
  0xd807aa98l; 0x12835b01l; 0x243185bel; 0x550c7dc3l; 0x72be5d74l; 0x80deb1fel; 0x9bdc06a7l; 0xc19bf174l;
  0xe49b69c1l; 0xefbe4786l; 0x0fc19dc6l; 0x240ca1ccl; 0x2de92c6fl; 0x4a7484aal; 0x5cb0a9dcl; 0x76f988dal;
  0x983e5152l; 0xa831c66dl; 0xb00327c8l; 0xbf597fc7l; 0xc6e00bf3l; 0xd5a79147l; 0x06ca6351l; 0x14292967l;
  0x27b70a85l; 0x2e1b2138l; 0x4d2c6dfcl; 0x53380d13l; 0x650a7354l; 0x766a0abbl; 0x81c2c92el; 0x92722c85l;
  0xa2bfe8a1l; 0xa81a664bl; 0xc24b8b70l; 0xc76c51a3l; 0xd192e819l; 0xd6990624l; 0xf40e3585l; 0x106aa070l;
  0x19a4c116l; 0x1e376c08l; 0x2748774cl; 0x34b0bcb5l; 0x391c0cb3l; 0x4ed8aa4al; 0x5b9cca4fl; 0x682e6ff3l;
  0x748f82eel; 0x78a5636fl; 0x84c87814l; 0x8cc70208l; 0x90befffal; 0xa4506cebl; 0xbef9a3f7l; 0xc67178f2l;
|]

(* The words of 32 bits (Int32: what the ints of JavaScript are, as >>> 0) *)
let ( +: ) = Int32.add and ( ^: ) = Int32.logxor and ( &: ) = Int32.logand and ( |: ) = Int32.logor
let ( >>>: ) = Int32.shift_right_logical and ( <<: ) = Int32.shift_left
let rotr x n = (x >>>: n) |: (x <<: (32 - n))

let sha256 (bytes : Brr.Tarray.uint8) =
  (* Padded: the bytes, 0x80, zeros, the length in bits (64-bit big endian) *)
  let n = Brr.Tarray.length bytes in
  let blocks = (n + 9 + 63) / 64 in
  let data = Brr.Tarray.create Brr.Tarray.Uint8 (blocks * 64) in
  Brr.Tarray.set_tarray data ~dst:0 bytes;
  let set i v = Jv.Jarray.set (Brr.Tarray.to_jv data) i (Jv.of_int v) in
  set n 0x80;
  let len = Brr.Tarray.length data in
  let high = n / 0x20000000 and low = Int32.shift_left (Int32.of_int n) 3 in
  for b = 0 to 3 do
    set (len - 8 + b) ((high lsr (8 * (3 - b))) land 0xff);
    set (len - 4 + b) (Int32.to_int (low >>>: (8 * (3 - b))) land 0xff)
  done;
  let word i =
    let b j = Int32.of_int (Js.byte data (i + j)) in
    (b 0 <<: 24) |: (b 1 <<: 16) |: (b 2 <<: 8) |: b 3 in
  let h = [| 0x6a09e667l; 0xbb67ae85l; 0x3c6ef372l; 0xa54ff53al;
             0x510e527fl; 0x9b05688cl; 0x1f83d9abl; 0x5be0cd19l |] in
  let w = Array.make 64 0l in
  let off = ref 0 in
  while !off < len do
    for i = 0 to 15 do w.(i) <- word (!off + 4 * i) done;
    for i = 16 to 63 do
      let a = w.(i - 15) and b = w.(i - 2) in
      let s0 = rotr a 7 ^: rotr a 18 ^: (a >>>: 3) in
      let s1 = rotr b 17 ^: rotr b 19 ^: (b >>>: 10) in
      w.(i) <- w.(i - 16) +: s0 +: w.(i - 7) +: s1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3)
    and e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for i = 0 to 63 do
      let s1 = rotr !e 6 ^: rotr !e 11 ^: rotr !e 25 in
      let t1 = !hh +: s1 +: ((!e &: !f) ^: (Int32.lognot !e &: !g)) +: k.(i) +: w.(i) in
      let s0 = rotr !a 2 ^: rotr !a 13 ^: rotr !a 22 in
      let t2 = s0 +: ((!a &: !b) ^: (!a &: !c) ^: (!b &: !c)) in
      hh := !g; g := !f; f := !e; e := !d +: t1;
      d := !c; c := !b; b := !a; a := t1 +: t2
    done;
    h.(0) <- h.(0) +: !a; h.(1) <- h.(1) +: !b; h.(2) <- h.(2) +: !c; h.(3) <- h.(3) +: !d;
    h.(4) <- h.(4) +: !e; h.(5) <- h.(5) +: !f; h.(6) <- h.(6) +: !g; h.(7) <- h.(7) +: !hh;
    off := !off + 64
  done;
  String.concat "" (Array.to_list (Array.map (Printf.sprintf "%08lx") h))

let exports =
  Jv.obj [| "sha256", Jv.callback ~arity:1 (fun bytes -> Jv.of_string (sha256 (Brr.Tarray.of_jv bytes))) |]
