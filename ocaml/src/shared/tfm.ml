(* Reference: tftopl.web. (A port of renderer/tfm.js.) *)

type t = {
  checksum : int32;
  design_size : float;              (* in points *)
  width : int -> float -> float;    (* width of code at the given scale (both in DVI units) *)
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
    (* The interword space (parameter 2), relative to the design size *)
    let params = widths + nw + nh + nd + ni + nl + nk + ne in
    let param k = if np >= k && 4 * (params + k) <= length then int32 (params + k - 1) /. 1048576. else 0. in
    let space = param 2 and stretch = param 3 and shrink = param 4 and extra = param 7 in
    Ok { checksum = word header;
         design_size = int32 (header + 1) /. 1048576.;
         width = (fun code scale -> if code < 256 then char_width.(code) *. scale else 0.);
         space = (fun scale -> space *. scale);
         glue = (fun scale -> space *. scale, stretch *. scale, shrink *. scale, extra *. scale) }
  end
