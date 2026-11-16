(** Virtual fonts (VF files): the characters of a TFM font made of those of
    other fonts, as xdvipdfmx expands them, for the interpretation of DVI
    pages (xdv.ml). Reference: vftovp.web. *)

(** A font a virtual font uses: its number in the packets, its size and
    design size (fix_words, of the size of the virtual font), its name *)
type local_font = { number : int; checksum : int32; size : int; design : int; name : string }

(** The DVI commands of a character, bytes [start, stop) of the file, and
    its width (a fix_word of the size of the virtual font) *)
type packet = { start : int; stop : int; tfm_width : int }

type t = { bytes : Brr.Tarray.uint8; fonts : local_font array; packets : packet option array }

(** The virtual font of the bytes of a VF file, or why it is not one. *)
val parse_vf : Brr.Tarray.uint8 -> (t, string) result
