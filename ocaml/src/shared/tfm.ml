(* Reference: tftopl.web. (A port of renderer/tfm.js.) *)

type t = {
  checksum : int32;
  design_size : float;              (* in points *)
  width : int -> float -> float;    (* width of code at the given scale (both in DVI units) *)
  kern : int -> int -> float -> float;
    (* the kern between two codes at a scale (DVI units): of the lig/kern program of the first, 0 if none *)
  glue : float -> float * float * float * float;
    (* the interword glue at a scale: space, stretch, shrink, extra space after a sentence (DVI units) *)
  space : float -> float;           (* the interword space at the given scale (DVI units) *)
}

let parse_tfm (bytes : Brr.Tarray.uint8) : (t, string) result =
  let module V = Brr.Tarray.Data_view in
  let view = V.of_buffer ~byte_offset:(Brr.Tarray.byte_offset bytes)
      ~byte_length:(Brr.Tarray.byte_length bytes) (Brr.Tarray.buffer bytes) in
  let half i = V.get_uint16_be view (2 * i) in
  let lf = half 0 and lh = half 1 and bc = half 2 and ec = half 3 and nw = half 4 and nh = half 5
  and nd = half 6 and ni = half 7 and nl = half 8 and nk = half 9 and ne = half 10 and np = half 11 in
  let length = Brr.Tarray.byte_length bytes in
  if lf * 4 > length || bc > ec + 1 || ec > 255 then Error "invalid TFM file"
  else begin
    let word i = V.get_uint32_be view (4 * i) in
    let int32 i = Int32.to_float (V.get_int32_be view (4 * i)) in
    let header = 6 in
    let char_info = header + lh in
    let widths = char_info + (ec - bc + 1) in
    (* Widths are fix_words (12.20 fixed point) relative to the design size. *)
    let width_table = Array.init nw (fun i -> int32 (widths + i) /. 1048576.) in
    let char_width = Array.make 256 0. in
    for c = bc to ec do
      let k = Int32.to_int (Int32.shift_right_logical (word (char_info + c - bc)) 24) in
      char_width.(c) <- (if k < nw then width_table.(k) else 0.)
    done;
    (* The lig/kern program of a character (tag 1), its instructions:
       skip, next character, op (>= 128: a kern, its index with the
       remainder), remainder; a first skip > 128: it starts elsewhere *)
    let byte_of w i = Int32.to_int (Int32.logand (Int32.shift_right_logical w (24 - 8 * i)) 255l) in
    let lig_kern = widths + nw + nh + nd + ni in
    let kerns = lig_kern + nl in
    let in_file i = 4 * (i + 1) <= length in
    let kern left right =
      if left < bc || left > ec || right < 0 || right > 255 then 0.
      else
        let info = word (char_info + left - bc) in
        if byte_of info 2 land 3 <> 1 then 0.
        else begin
          let start = byte_of info 3 in
          let start =
            if start < nl && in_file (lig_kern + start) then
              let w = word (lig_kern + start) in
              if byte_of w 0 > 128 then 256 * byte_of w 2 + byte_of w 3 else start
            else nl in
          let rec go i steps =
            if i >= nl || steps > 256 || not (in_file (lig_kern + i)) then 0.
            else
              let w = word (lig_kern + i) in
              let skip = byte_of w 0 and next = byte_of w 1 and op = byte_of w 2 and rem = byte_of w 3 in
              if next = right && skip <= 128 then begin
                let k = 256 * (op - 128) + rem in
                if op >= 128 && k < nk && in_file (kerns + k) then int32 (kerns + k) /. 1048576. else 0.
              end
              else if skip >= 128 then 0.
              else go (i + skip + 1) (steps + 1) in
          go start 0
        end in
    (* The interword space (parameter 2), relative to the design size *)
    let params = widths + nw + nh + nd + ni + nl + nk + ne in
    let param k = if np >= k && 4 * (params + k) <= length then int32 (params + k - 1) /. 1048576. else 0. in
    let space = param 2 and stretch = param 3 and shrink = param 4 and extra = param 7 in
    Ok { checksum = word header;
         design_size = int32 (header + 1) /. 1048576.;
         width = (fun code scale -> if code < 256 then char_width.(code) *. scale else 0.);
         space = (fun scale -> space *. scale);
         glue = (fun scale -> space *. scale, stretch *. scale, shrink *. scale, extra *. scale);
         kern = (fun l r scale -> kern l r *. scale) }
  end
