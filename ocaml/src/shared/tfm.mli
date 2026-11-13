(** TeX font metrics (TFM files): only what positioning needs, the widths
    of the characters, for the interpretation of DVI pages (fonts.ml).
    Reference: tftopl.web. *)

type t = {
  checksum : int32;
  design_size : float;              (** in points *)
  width : int -> float -> float;    (** the width of a code at a scale (both in DVI units) *)
  kern : int -> int -> float -> float;
    (** the kern between two codes at a scale (DVI units): of the lig/kern program of the first, 0 if none *)
  glue : float -> float * float * float * float;
    (** the interword glue at a scale: space, stretch, shrink, extra space after a sentence (DVI units) *)
  space : float -> float;           (** the interword space at a scale (DVI units) *)
}

(** The metrics of the bytes of a TFM file, or why they are not. *)
val parse_tfm : Brr.Tarray.uint8 -> (t, string) result
