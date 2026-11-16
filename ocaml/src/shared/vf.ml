(* Reference: vftovp.web. *)

type local_font = { number : int; checksum : int32; size : int; design : int; name : string }

type packet = { start : int; stop : int; tfm_width : int }

type t = { bytes : Brr.Tarray.uint8; fonts : local_font array; packets : packet option array }

let pre = 247 and post = 248 and long_char = 242 and fnt_def1 = 243

let parse_vf (bytes : Brr.Tarray.uint8) : (t, string) result =
  let module V = Brr.Tarray.Data_view in
  let length = Brr.Tarray.byte_length bytes in
  let view = V.of_buffer ~byte_offset:(Brr.Tarray.byte_offset bytes) ~byte_length:length (Brr.Tarray.buffer bytes) in
  let pos = ref 0 in
  let need n = if !pos + n > length then failwith "truncated" in
  let u8 () = need 1; let v = V.get_uint8 view !pos in incr pos; v in
  let uN n = need n; let v = ref 0 in for i = 0 to n - 1 do v := (!v lsl 8) lor V.get_uint8 view (!pos + i) done; pos := !pos + n; !v in
  let s32 () = need 4; let v = V.get_int32_be view !pos in pos := !pos + 4; v in
  try
    if u8 () <> pre || u8 () <> 202 then Error "not a VF file"
    else begin
      pos := !pos + u8 () + 8; (* the comment, the checksum and design size *)
      let fonts = ref [] and packets = Array.make 256 None in
      let rec go () =
        let op = u8 () in
        if op = post then ()
        else if op >= fnt_def1 && op < fnt_def1 + 4 then begin
          let number = uN (op - fnt_def1 + 1) in
          let checksum = s32 () in
          let size = Int32.to_int (s32 ()) and design = Int32.to_int (s32 ()) in
          let a = u8 () in let l = u8 () in
          need (a + l);
          let name = String.init l (fun i -> Char.chr (V.get_uint8 view (!pos + a + i))) in
          pos := !pos + a + l;
          fonts := { number; checksum; size; design; name } :: !fonts;
          go ()
        end else if op = long_char then begin
          let pl = Int32.to_int (s32 ()) in
          let cc = Int32.to_int (s32 ()) and tfm_width = Int32.to_int (s32 ()) in
          need pl;
          if cc >= 0 && cc < 256 then packets.(cc) <- Some { start = !pos; stop = !pos + pl; tfm_width };
          pos := !pos + pl;
          go ()
        end else if op < long_char then begin
          let cc = u8 () in
          let w = uN 3 in
          let tfm_width = if w land 0x800000 <> 0 then w - 0x1000000 else w in
          need op;
          packets.(cc) <- Some { start = !pos; stop = !pos + op; tfm_width };
          pos := !pos + op;
          go ()
        end else failwith (Printf.sprintf "unexpected byte %d" op) in
      go ();
      Ok { bytes; fonts = Array.of_list (List.rev !fonts); packets }
    end
  with Failure m -> Error ("invalid VF file: " ^ m)
