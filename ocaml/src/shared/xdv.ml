(* (A port of renderer/xdv.js.) *)

open Pdfcode

let set_char_0 = 0 and set1 = 128 and right4 = 146 and set_rule = 132 and put1 = 133 and put_rule = 137 and nop = 138
and bop = 139 and eop = 140 and push = 141 and pop = 142 and right1 = 143 and w0 = 147
and x0 = 152 and down1 = 157 and y0 = 161 and z0 = 166 and fnt_num_0 = 171 and fnt1 = 235
and xxx1 = 239 and fnt_def1 = 243 and pre = 247 and post = 248 and post_post = 249
and begin_reflect = 250 and end_reflect = 251 and xdv_native_font_def = 252
and xdv_glyphs = 253 and xdv_text_glyphs = 254
let _ = set_char_0

let xdv_flag_colored = 0x0200 and xdv_flag_variations = 0x0800 and xdv_flag_extend = 0x1000
and xdv_flag_slant = 0x2000 and xdv_flag_embolden = 0x4000

let dvi_xdv5 = 5 and dvi_xdv7 = 7

(* In XDV, the operation 250 (BEGIN_REFLECT in DVI, which XeTeX does not
   write) carries the tags of an engine with an input clock (TeXpresso's
   compartment): the context of the next native word (4 bytes), its runs of
   consecutive tags, each one its first tag (4) and length (2); a single
   run of length 0 opens a run of tags for the characters of TFM fonts set
   after it, each one the tag after the previous, in its context.

   In DVI (version 2), where 250 is not an operation, it carries the tags
   of the LuaTeX engine, in the same format. *)
let is_xdv version = version >= dvi_xdv5 && version <= dvi_xdv7
let dvi_id = 2
let has_tags version = is_xdv version || version = dvi_id

exception Truncated
exception Error of string

type bytes = Brr.Tarray.uint8

(* Bytes of the output from offset base (0: from the start), read at
   their offsets in it *)
type reader = { bytes : bytes; view : Brr.Tarray.Data_view.t; base : int; len : int; mutable pos : int }

let reader ?(pos = 0) ?(base = 0) bytes =
  { bytes; pos; base; len = base + Brr.Tarray.length bytes;
    view = Brr.Tarray.Data_view.of_buffer ~byte_offset:(Brr.Tarray.byte_offset bytes)
        ~byte_length:(Brr.Tarray.byte_length bytes) (Brr.Tarray.buffer bytes) }

external get_u8 : bytes -> int -> int = "texpresso_u8_get"
external dv_u16 : Brr.Tarray.Data_view.t -> int -> int = "texpresso_dv_u16"
external dv_s16 : Brr.Tarray.Data_view.t -> int -> int = "texpresso_dv_s16"
external dv_u32f : Brr.Tarray.Data_view.t -> int -> float = "texpresso_dv_u32f"
external dv_s32 : Brr.Tarray.Data_view.t -> int -> int = "texpresso_dv_s32"

let need r n = if n < 0 || n > r.len - r.pos then raise Truncated
let u8 r = let p = r.pos in if p >= r.len then raise Truncated; r.pos <- p + 1; get_u8 r.bytes (p - r.base)
let u16 r = need r 2; let v = dv_u16 r.view (r.pos - r.base) in r.pos <- r.pos + 2; v
let s16 r = need r 2; let v = dv_s16 r.view (r.pos - r.base) in r.pos <- r.pos + 2; v
(* (as a float: up to 2^32) *)
let u32f r = need r 4; let v = dv_u32f r.view (r.pos - r.base) in r.pos <- r.pos + 4; v
let u32 r = int_of_float (u32f r)  (* (lengths beyond 2^31 are truncations) *)
let u32_int32 r = need r 4; let v = Brr.Tarray.Data_view.get_uint32_be r.view (r.pos - r.base) in r.pos <- r.pos + 4; v
let s32 r = need r 4; let v = dv_s32 r.view (r.pos - r.base) in r.pos <- r.pos + 4; v
(* Unsigned / signed big-endian integer of n bytes (1 to 4). *)
let uN_f r n =
  if n = 4 then u32f r
  else (let v = ref 0. in for _ = 1 to n do v := !v *. 256. +. float (u8 r) done; !v)
let uN r n = let f = uN_f r n in if f >= 2147483648. then (if n = 4 then max_int else int_of_float f) else int_of_float f
let sN r n =
  if n = 4 then s32 r
  else let v = uN r n and limit = 1 lsl (8 * n - 1) in if v >= limit then v - 2 * limit else v
let skip r n = need r n; r.pos <- r.pos + n

(* An operation of glyphs (253, 254), its opcode read: its width, the
   places of its glyphs, their ids *)
type glyphs = { gpos : int; gend : int; width : int; dx : int array; dy : int array; ids : int array }
let glyphs_at r ~pos op =
  if op = xdv_text_glyphs then skip r (2 * u16 r);
  let width = s32 r in
  let n = u16 r in
  let dx = Array.make n 0 and dy = Array.make n 0 in
  for i = 0 to n - 1 do dx.(i) <- s32 r; dy.(i) <- s32 r done;
  let ids = Array.init n (fun _ -> u16 r) in
  { gpos = pos; gend = r.pos; width; dx; dy; ids }

let read_glyphs ?base bytes pos =
  let r = reader ~pos ?base bytes in
  match u8 r with
  | op when op = xdv_glyphs || op = xdv_text_glyphs -> (try Some (glyphs_at r ~pos op) with Truncated -> None)
  | _ -> None
  | exception Truncated -> None
(* Bytes as a latin1 string (specials can contain binary PDF data) *)
let latin1 r n =
  need r n;
  let s = Js.to_bytes (Js.latin1 (Brr.Tarray.sub ~start:(r.pos - r.base) ~stop:(r.pos - r.base + n) r.bytes)) in
  r.pos <- r.pos + n;
  s
let string r n =
  need r n;
  let s = Jstr.to_string (Js.decode (Brr.Tarray.sub ~start:(r.pos - r.base) ~stop:(r.pos - r.base + n) r.bytes)) in
  r.pos <- r.pos + n;
  s

let read_font_def r op : Fonts.def =
  let id = uN r (op - fnt_def1 + 1) in
  let checksum = u32_int32 r in
  let scale = s32 r in
  let design_size = s32 r in
  let area = u8 r in
  let length = u8 r in
  let name = string r (area + length) in
  (* LuaTeX's OpenType fonts, "[file]": their characters are glyph ids *)
  Tfm { id; checksum; scale; design_size; name; opentype = String.length name > 0 && name.[0] = '[' }

let read_native_font_def r version : Fonts.def =
  let id = s32 r in
  let size = s32 r in
  let flags = u16 r in
  let name_len = u8 r in
  let fm_len, st_len = if version = dvi_xdv5 then (let a = u8 r in let b = u8 r in a, b) else 0, 0 in
  let name = string r name_len in
  let index = if version = dvi_xdv5 then (skip r (fm_len + st_len); 0) else u32 r in
  let rgba = if flags land xdv_flag_colored <> 0 then Some (u32_int32 r) else None in
  let extend = if flags land xdv_flag_extend <> 0 then s32 r else 65536 in
  let slant = if flags land xdv_flag_slant <> 0 then s32 r else 0 in
  let embolden = if flags land xdv_flag_embolden <> 0 then s32 r else 0 in
  if flags land xdv_flag_variations <> 0 then skip r (s16 r * 4);
  Native { id; size; flags; name; index; rgba; extend; slant; embolden }

(* Skip the operands of op, handling font definitions with on_font_def.
   false when op is not part of a page body. *)
let skip_operands r op version on_font_def =
  if op < set1 || op = nop || op = push || op = pop || op = w0 || op = x0 || op = y0 || op = z0
     || (op >= fnt_num_0 && op < fnt1) || op = end_reflect then true
  else if op = begin_reflect then begin
    if has_tags version then (skip r 4; skip r (6 * u16 r));
    true
  end
  else if op < set_rule then (skip r (op - set1 + 1); true)
  else if op = set_rule || op = put_rule then (skip r 8; true)
  else if op < put_rule then (skip r (op - put1 + 1); true)
  else if op >= right1 && op < fnt_num_0 then begin
    (* RIGHT, W, X, DOWN, Y, Z: 1-4 byte operands, groups of 5 (4 for RIGHT/DOWN) *)
    let base = if op < w0 then right1 else if op < x0 then w0 + 1 else if op < down1 then x0 + 1
      else if op < y0 then down1 else if op < z0 then y0 + 1 else z0 + 1 in
    skip r (op - base + 1);
    true
  end
  else if op >= fnt1 && op < xxx1 then (skip r (op - fnt1 + 1); true)
  else if op >= xxx1 && op < fnt_def1 then (skip r (uN r (op - xxx1 + 1)); true)
  else if op >= fnt_def1 && op < pre then (on_font_def (read_font_def r op); true)
  else if op = xdv_native_font_def then (on_font_def (read_native_font_def r version); true)
  else if op = xdv_glyphs || op = xdv_text_glyphs then begin
    if op = xdv_text_glyphs then skip r (2 * u16 r);
    skip r 4;
    skip r (10 * u16 r);
    true
  end
  else false

(* Dimension in bp, e.g. "85.35826pt" *)
let bp_per = [ "pt", 72. /. 72.27; "bp", 1.; "in", 72.; "cm", 72. /. 2.54; "mm", 72. /. 25.4;
               "pc", 12. *. 72. /. 72.27; "dd", 1238. /. 1157. *. 72. /. 72.27;
               "cc", 12. *. 1238. /. 1157. *. 72. /. 72.27; "sp", 72. /. 72.27 /. 65536. ]
let parse_float = Js_number.parse_float
let true_re = Js.re "^true"
let to_bp value unit =
  let unit = Jstr.to_string (Js.replace true_re ~by:"" unit) in
  parse_float value *. Option.value (List.find_map (fun (u, k) -> if String.equal u unit then Some k else None) bp_per) ~default:1.

let float_re = {|([-+]?(?:\d+(?:\.\d*)?|\.\d+))|}
let dim_re = float_re ^ {|\s*((?:true)?(?:pt|mm|cm|in|bp|pc|dd|cc|sp))|}
let repeat n s = String.concat "" (List.init n (fun _ -> s))
let xform_keys = lazy (List.map (fun (key, re) -> key, Js.re ~flags:"y" ({|\s*|} ^ re)) [
    "rotate", {|rotate\s+|} ^ float_re;
    "clip", {|clip\s+(-?\d+)|};
    "hide", "hide";
    "xscale", {|xscale\s+|} ^ float_re;
    "yscale", {|yscale\s+|} ^ float_re;
    "scale", {|scale\s+|} ^ float_re;
    "width", {|width\s+|} ^ dim_re;
    "height", {|height\s+|} ^ dim_re;
    "depth", {|depth\s+|} ^ dim_re;
    "bbox", "bbox" ^ repeat 4 ({|\s+|} ^ float_re);
    "pagebox", {|pagebox\s+(mediabox|cropbox|artbox|bleedbox|trimbox)|};
    "page", {|page\s+(\d+)|};
    "matrix", "matrix" ^ repeat 6 ({|\s+|} ^ float_re);
  ])

let letter_re = Js.re ~flags:"i" "[a-z]"
(* Dimensions and transformations of dvipdfmx specials (parse_xform_or_dim):
   the xform, and the rest of the text *)
let parse_xform text : Pdfobj.xform * string =
  let jtext = Js.of_bytes text in
  let xf = ref { Pdfobj.ctm = identity; width = nan; height = nan; depth = nan; bbox = None;
                 clip = 0.; hide = false; page = 0.; pagebox = None } in
  let r = ref 0. and sx = ref 1. and sy = ref 1. and matrix = ref None and pos = ref 0 in
  let letter = letter_re in
  let rec loop () =
    let found = List.find_map (fun (key, re) ->
        Brr.Regexp.set_last_index re !pos;
        match Js.exec re jtext with
        (* A keyword must not be followed by other letters ("scale" vs "scaled") *)
        | Some m when not (Js.test letter (Js.char_at jtext (Brr.Regexp.last_index re))) ->
          Some (key, m, Brr.Regexp.last_index re)
        | _ -> None)
        (Lazy.force xform_keys) in
    match found with
    | None -> ()
    | Some (key, m, end_) ->
      pos := end_;
      let g i = Option.get (Js.group m i) in
      let n i = Js.number (g i) in
      (match key with
       | "rotate" -> r := n 1
       | "clip" -> xf := { !xf with clip = n 1 }
       | "hide" -> xf := { !xf with hide = true }
       | "scale" -> sx := n 1; sy := n 1
       | "xscale" -> sx := n 1
       | "yscale" -> sy := n 1
       | "width" -> xf := { !xf with width = to_bp (g 1) (g 2) }
       | "height" -> xf := { !xf with height = to_bp (g 1) (g 2) }
       | "depth" -> xf := { !xf with depth = to_bp (g 1) (g 2) }
       | "bbox" -> xf := { !xf with bbox = Some (Array.init 4 (fun i -> n (i + 1))) }
       | "pagebox" -> xf := { !xf with pagebox = Some (Jstr.to_string (g 1)) }
       | "page" -> xf := { !xf with page = n 1 }
       | "matrix" -> matrix := Some (Array.init 6 (fun i -> n (i + 1)))
       | _ -> ());
      loop () in
  loop ();
  (* Like dvipdfmx, an explicit matrix takes precedence over scale & rotate,
     otherwise scaling is applied before rotation. *)
  (match !matrix with
   | Some m -> xf := { !xf with ctm = m }
   | None -> if !sx <> 1. || !sy <> 1. || !r <> 0. then xf := { !xf with ctm = compose (scale !sx !sy) (rotate !r) });
  !xf, String.sub text !pos (String.length text - !pos)

type size = { width : float; height : float }

let pagesize_re = Js.re {|^\s*pdf:\s*pagesize\s+width\s+([\d.]+)\s*(\w+)\s+height\s+([\d.]+)\s*(\w+)|}
let papersize_re = Js.re {|^\s*papersize\s*=\s*([\d.]+)\s*(\w+)\s*,\s*([\d.]+)\s*(\w+)|}
(* Page size from "papersize=" or "pdf:pagesize" specials, in bp. *)
let parse_page_size special =
  let s = Js.of_bytes special in
  let m = match Js.exec pagesize_re s with
    | Some m -> Some m
    | None -> Js.exec papersize_re s in
  Option.map (fun m -> let g i = Option.get (Js.group m i) in
               { width = to_bp (g 1) (g 2); height = to_bp (g 3) (g 4) }) m

(* Latin-1 text (a JavaScript string of bytes) as UTF-8 when it is *)
let utf8 (text : Jstr.t) =
  match Js.decode_fatal (Js.uint8_of_bytes (Js.to_bytes text)) with Some s -> s | None -> text

let file_name_re = Js.re ~flags:"s" {|^\s*\(((?:\\.|[^\\)])*)\)|}
let dot_slashes_re = Js.re {|^(?:\.\/+)+|}
(* File name of pdf:image: "(name)" with backslash escapes, as UTF-8.
   Like texpresso, leading "./" are removed. *)
let parse_file_name text =
  match Js.exec file_name_re (Js.of_bytes text) with
  | None -> None
  | Some m ->
    let name = Js.replace (Js.re ~flags:"gs" {|\\(.)|}) ~by:"$1" (Option.get (Js.group m 1)) in
    Some (Jstr.to_string (Js.replace dot_slashes_re ~by:"" (utf8 name)))

let paren_string_re = Js.re {|^\s*\(((?:\\[\s\S]|[^\\)])*)\)|}
let hex_string_re = Js.re {|^\s*<([0-9a-fA-F\s]*)>|}
let name_string_re = Js.re {|^\s*\/([^\s\/<>\[\]()]+)|}
(* A PDF string "(...)" (with escapes) or "<hex>", or a name "/name", at
   the start of text, as a JavaScript string: the value and the rest *)
let pdf_string_at text =
  let jt = Js.of_bytes text in
  let rest m = String.sub text (Brr.Regexp.Result.stop_index m) (String.length text - Brr.Regexp.Result.stop_index m) in
  match Js.exec paren_string_re jt with
  | Some m ->
    let s = Js.to_bytes (Option.get (Js.group m 1)) in
    (* (the codes of the value: octal escapes may go beyond a byte) *)
    let out = Dynarray.create () in
    let add c = Dynarray.add_last out c in
    let n = String.length s and i = ref 0 in
    while !i < n do
      if s.[!i] = '\\' && !i + 1 < n then begin
        let c = s.[!i + 1] in
        if c >= '0' && c <= '7' then begin
          let v = ref 0 and k = ref 0 in
          while !k < 3 && !i + 1 + !k < n && s.[!i + 1 + !k] >= '0' && s.[!i + 1 + !k] <= '7' do
            v := !v * 8 + Char.code s.[!i + 1 + !k] - 48; incr k
          done;
          add !v;
          i := !i + 1 + !k
        end
        else if c = '\r' && !i + 2 < n && s.[!i + 2] = '\n' then i := !i + 3
        else if c = '\n' then i := !i + 2
        else begin
          add (Char.code (match c with 'n' -> '\n' | 'r' -> '\r' | 't' -> '\t' | 'b' -> '\b' | 'f' -> '\012' | c -> c));
          i := !i + 2
        end
      end else (add (Char.code s.[!i]); incr i)
    done;
    (* (String.fromCharCode of the codes: below 512) *)
    let value =
      let b = Buffer.create (Dynarray.length out) in
      Dynarray.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_int c)) out;
      Jstr.v (Buffer.contents b) in
    Some (value, rest m)
  | None ->
    match Js.exec hex_string_re jt with
    | Some m ->
      let hex = Js.to_bytes (Js.replace (Js.re ~flags:"g" {|\s+|}) ~by:"" (Option.get (Js.group m 1))) in
      let v c = Pdfobj.hex_value c in
      let n = String.length hex in
      let value = String.init ((n + 1) / 2) (fun k ->
          let a = v hex.[2 * k] and b = if 2 * k + 1 < n then v hex.[2 * k + 1] else 0 in
          Char.chr (16 * a + b)) in
      Some (Js.of_bytes value, rest m)
    | None ->
      match Js.exec name_string_re jt with
      | Some m -> Some (Js.of_bytes (Pdfobj.decode_name (Js.to_bytes (Option.get (Js.group m 1)))), rest m)
      | None -> None

(* The name of a pdf:dest special *)
let dest_name args = Option.map fst (pdf_string_at args)

(* The action of a link annotation *)
type action = Uri of Jstr.t | Dest of Jstr.t

let uri_re = Js.re {|\/URI\s*(?=[(<])|}
let remote_re = Js.re {|\/S\s*\/GoToR\b|\/S\s*\/Launch\b|}
let dest_re = Js.re {|\/(?:D|Dest)\s*(?=[(<\/])|}
let link_action dict =
  let jd = Js.of_bytes dict in
  let after m = String.sub dict (Brr.Regexp.Result.stop_index m) (String.length dict - Brr.Regexp.Result.stop_index m) in
  let uri = match Js.exec uri_re jd with
    | Some m -> Option.map (fun (u, _) -> Uri (utf8 u)) (pdf_string_at (after m))
    | None -> None in
  match uri with
  | Some _ -> uri
  | None ->
    if Js.test remote_re jd then None
    else match Js.exec dest_re jd with
      | Some m -> Option.map (fun (d, _) -> Dest d) (pdf_string_at (after m))
      | None -> None

let pdf_keyword_re = Js.re ~flags:"s" {|^\s*pdf:\s*([a-z]+)\b\s*(.*)$|}
let pdf_keyword text =
  Option.map (fun m -> Js.to_bytes (Option.get (Js.group m 1)), Js.to_bytes (Option.get (Js.group m 2)))
    (Js.exec pdf_keyword_re (Js.of_bytes text))

(* Specials with a document-wide effect: objects, forms and named images.
   start is the DVI offset of the special (opcode), end_ the offset after
   it; form_bytes start end_, the bytes of a form it ends (copied once,
   when the special is scanned). *)
let store_special store text start end_ font ~form_bytes =
  match pdf_keyword text with
  | None -> ()
  | Some (kw, args) ->
    match kw with
    | "obj" | "object" -> Pdfobj.obj store args
    | "put" -> Pdfobj.put store args
    | "stream" -> Pdfobj.stream store args
    | "bxobj" | "beginxobj" | "bform" -> ignore (Pdfobj.begin_form store args end_ font (fun rest -> fst (parse_xform rest)))
    | "exobj" | "endxobj" | "eform" -> ignore (Pdfobj.end_form store args start form_bytes)
    | "image" | "img" | "epdf" ->
      (match Pdfobj.parse_name store args with
       | None -> ()
       | Some (num, rest) ->
         let xf, rest = parse_xform rest in
         match parse_file_name rest with Some file -> Pdfobj.image store num xf file | None -> ())
    | _ -> ()

let letter = { width = 612.; height = 792. }

(* Length of the common prefix of two byte arrays *)
let common_prefix (a : bytes) (b : bytes) =
  let n = Int.min (Brr.Tarray.length a) (Brr.Tarray.length b) in
  let i = ref 0 in
  (* Compare 4 bytes at a time when the arrays allow it *)
  if Brr.Tarray.byte_offset a mod 4 = 0 && Brr.Tarray.byte_offset b mod 4 = 0 then begin
    let a32 = Words.of_bytes a (n lsr 2) and b32 = Words.of_bytes b (n lsr 2) in
    let m = n lsr 2 in
    while !i < m && Words.get a32 !i = Words.get b32 !i do incr i done;
    i := !i lsl 2
  end;
  while !i < n && get_u8 a !i = get_u8 b !i do incr i done;
  !i

(* The tags of a page (operation 250): runs [first, end) of consecutive
   tags, flat, and the contexts of macro calls *)
type page_tags = { runs : int array; contexts : int array }

(* A page, once its EOP has been seen: colors, the state of the color
   stacks at its beginning (they persist across pages); size, in bp (the
   last one specified, letter by default); dests, the names of its
   destinations (hyperref); link, the arguments of a link started on a
   previous page *)
type page = {
  start : int; end_ : int; counts : int array; colors : Color.t; size : size;
  dests : Jstr.t list; link : string option; tags : page_tags;
  data : bytes; (* bytes of the output it was read from, from offset base *)
  base : int;
}

(* The pages: a persistent vector (pvec.ml), 32 by leaf: a document is a
   snapshot of the scanner's, O(1); the documents before a rollback share
   the pages before it *)
let no_page = { start = 0; end_ = 0; counts = [||]; colors = Color.create (); size = { width = 0.; height = 0. };
                dests = []; link = None; tags = { runs = [||]; contexts = [||] };
                data = Brr.Tarray.create Brr.Tarray.Uint8 0; base = 0 }
module Pages = Pvec.Make (struct
    type t = page array
    let size = 32
    let create () = Array.make size no_page
    let copy = Array.copy
    let summary _ _ = max_int
  end)

type doc = {
  version : int; num : float; den : float; mag : float;
  pages : Pages.snap; fonts : Fonts.def Js.Ints.t; store : Pdfobj.store; complete : bool;
}

type header = { hversion : int; hnum : float; hden : float; hmag : float; hend : int }

(* The state after a page *)
type scan_state = { scolors : Color.t; ssize : size; sfont : int; sforms : int; slink : string option }

(* (lform: the bytes of the form it ends, once copied) *)
type logged_special = { lpos : int; text : string; lstart : int; lend : int; lfont : int;
                        mutable lform : bytes option }

let empty_bytes = Brr.Tarray.create Brr.Tarray.Uint8 0

(* Incremental scan of a growing (and sometimes rolled back) XDV file, after
   texpresso's incdvi: the pages, font definitions and PDF objects found so
   far are kept, and an update rescans only from the last page not affected
   by the change. Font definitions and store specials are logged with their
   offsets, so that the fonts and the store can be rebuilt without
   rescanning the pages when a change drops some of them. The store specials
   of a page are applied at its EOP: a page being written does not touch the
   store. *)
type scanner = {
  mutable bytes : bytes;
  mutable header : header option;
  mutable pages : Pages.t;
  mutable states : scan_state Dynarray.t;
  mutable font_log : (int * Fonts.def) Dynarray.t;
  mutable store_log : logged_special Dynarray.t;
  mutable fonts : Fonts.def Js.Ints.t;
  mutable store : Pdfobj.store;
  mutable complete : bool;
}

let reset s =
  s.bytes <- Brr.Tarray.create Brr.Tarray.Uint8 0; s.header <- None;
  s.pages <- Pages.create (); s.states <- Dynarray.create ();
  s.font_log <- Dynarray.create (); s.store_log <- Dynarray.create ();
  s.fonts <- Js.Ints.create 64; s.store <- Pdfobj.create (); s.complete <- false

let create_scanner () =
  let s = { bytes = Brr.Tarray.create Brr.Tarray.Uint8 0; header = None; pages = Pages.create ();
            states = Dynarray.create (); font_log = Dynarray.create (); store_log = Dynarray.create ();
            fonts = Js.Ints.create 64; store = Pdfobj.create (); complete = false } in
  s

(* Forget the definitions made at or after offset pos *)
let rewind s pos =
  let drop log key =
    let n = ref (Dynarray.length log) in
    while !n > 0 && key (Dynarray.get log (!n - 1)) >= pos do decr n done;
    if !n = Dynarray.length log then false else (Dynarray.truncate log !n; true) in
  if drop s.font_log fst then begin
    s.fonts <- Js.Ints.create 64;
    Dynarray.iter (fun (_, (def : Fonts.def)) ->
        Js.Ints.replace s.fonts (match def with Tfm d -> d.id | Native d -> d.id) def) s.font_log
  end;
  if drop s.store_log (fun e -> e.lpos) then begin
    s.store <- Pdfobj.create ();
    Dynarray.iter (fun e ->
        store_special s.store e.text e.lstart e.lend e.lfont
          ~form_bytes:(fun _ _ -> Option.value e.lform ~default:empty_bytes))
      s.store_log;
    s.store.forms <- []
  end

let def_id : Fonts.def -> int = function Tfm d -> d.id | Native d -> d.id

let ann_start = Js.re "^(beginann|bannot|bann)$" and ann_end = Js.re "^(endann|eannot|eann)$"

let scan s pos state =
  let bytes = s.bytes in
  let r = reader bytes in
  let on_font_def def =
    Dynarray.add_last s.font_log (r.pos, def);
    Js.Ints.replace s.fonts (def_id def) def in
  (match s.header with
   | None ->
     if u8 r <> pre then raise (Error "not a DVI file");
     let hversion = u8 r in
     let hnum = u32f r in let hden = u32f r in let hmag = u32f r in
     skip r (u8 r);
     s.header <- Some { hversion; hnum; hden; hmag; hend = r.pos }
   | Some _ -> r.pos <- pos);
  let version = (Option.get s.header).hversion in
  let colors = match state with Some st -> Color.clone st.scolors | None -> Color.create () in
  let size = ref (match state with Some st -> st.ssize | None -> letter) in
  let font = ref (match state with Some st -> st.sfont | None -> -1) in
  (* The arguments of the link open (pdf:bann without pdf:eann yet), which
     continues on the next page *)
  let link = ref (match state with Some st -> st.slink | None -> None) in
  let tags = has_tags version in
  (* The runs of the page: pairs first, end in the first n_runs ints of a
     growable array, shared by the pages *)
  let runs = ref (Array.make 256 0) and n_runs = ref 0 in
  let rec pages () =
    let op = u8 r in
    if op = nop then pages ()
    else if (op >= fnt_def1 && op < pre) || op = xdv_native_font_def then
      (ignore (skip_operands r op version on_font_def); pages ())
    else if op = post then ()
    else if op <> bop then raise (Error (Printf.sprintf "unexpected opcode %d at %d" op (r.pos - 1)))
    else begin
      let start = r.pos - 1 in
      let counts = Array.init 10 (fun _ -> s32 r) in
      skip r 4;
      let page_colors = Color.clone colors in
      let page_link = !link in
      let page_size = ref !size in
      let specials = Dynarray.create () and dests = ref [] in
      n_runs := 0;
      let contexts = Dynarray.create () and seen = Js.Ints.create 8 and last_context = ref 0 in
      let tfm = ref (-1) in
      let add_run first end_ =
        let n = !n_runs and a = !runs in
        if n > 0 && Array.unsafe_get a (n - 1) = first then Array.unsafe_set a (n - 1) end_
        else begin
          let a = if n + 2 <= Array.length a then a
            else (let b = Array.make (2 * Array.length a) 0 in Array.blit a 0 b 0 n; runs := b; b) in
          Array.unsafe_set a n first; Array.unsafe_set a (n + 1) end_; n_runs := n + 2
        end in
      let rec body () =
        let pos = r.pos in
        let op = u8 r in
        if op = eop then ()
        else if op = begin_reflect && tags then begin
          let context = u32 r in
          let n = u16 r in
          if context <> 0 && context <> !last_context then begin
            last_context := context;
            if not (Js.Ints.mem seen context) then (Js.Ints.replace seen context (); Dynarray.add_last contexts context)
          end;
          tfm := -1;
          for _ = 1 to n do
            let first = u32 r in
            let len = u16 r in
            if n = 1 && len = 0 then tfm := first else add_run first (first + len)
          done;
          body ()
        end else begin
          if !tfm >= 0 && (op < set1 + 4 || (op >= put1 && op < put1 + 4)) then (add_run !tfm (!tfm + 1); incr tfm);
          if op >= fnt_num_0 && op < fnt1 then (font := op - fnt_num_0; body ())
          else if op >= fnt1 && op < xxx1 then (font := uN r (op - fnt1 + 1); body ())
          else if op >= xxx1 && op < fnt_def1 then begin
            let len = uN r (op - xxx1 + 1) in
            need r len;
            (* Only "color", "pdf:", "pdfcolorstack" and "papersize" matter here *)
            let c = get_u8 bytes (r.pos - r.base) in
            if c = 0x63 || c = 0x70 || c = 0x20 then begin
              let text = latin1 r len in
              if not (Color.special colors (Js.of_bytes text)) then
                match parse_page_size text with
                | Some ps -> page_size := ps; size := ps
                | None ->
                  if Option.is_some (pdf_keyword text) then
                    Dynarray.add_last specials { lpos = pos; text; lstart = pos; lend = r.pos; lfont = !font; lform = None }
            end else skip r len;
            body ()
          end
          else if not (skip_operands r op version on_font_def) then
            raise (Error (Printf.sprintf "unexpected opcode %d at %d" op (r.pos - 1)))
          else body ()
        end in
      body ();
      Dynarray.iter (fun e ->
          let kw, args = Option.get (pdf_keyword e.text) in
          let jkw = Jstr.v kw in
          if Js.test ann_start jkw then link := Some args
          else if Js.test ann_end jkw then link := None;
          if kw = "dest" || kw = "destination" then
            (match dest_name args with Some name -> dests := name :: !dests | None -> ())
          else begin
            (* (the bytes of a form: after the rescan point, see kept) *)
            store_special s.store e.text e.lstart e.lend e.lfont
              ~form_bytes:(fun a b -> let f = Brr.Tarray.slice ~start:a ~stop:b bytes in e.lform <- Some f; f);
            Dynarray.add_last s.store_log e
          end)
        specials;
      let leaf, j = Pages.slot s.pages in
      leaf.(j) <- { start; end_ = r.pos; counts; colors = page_colors; size = !page_size;
                                  dests = List.rev !dests; link = page_link;
                                  tags = { runs = Array.sub !runs 0 !n_runs; contexts = Dynarray.to_array contexts };
                                  data = Brr.Tarray.slice ~start ~stop:r.pos bytes; base = start };
      Dynarray.add_last s.states { scolors = Color.clone colors; ssize = !size; sfont = !font;
                                   sforms = List.length s.store.forms; slink = !link };
      pages ()
    end in
  pages ()

let live_page s i = let leaf, j = Pages.find_live s.pages i in leaf.(j)

let page_count (doc : doc) = Pages.snap_length doc.pages
let page (doc : doc) i = let leaf, j = Pages.find doc.pages i in leaf.(j)
let set_page (doc : doc) i p = { doc with pages = Pages.set doc.pages i (fun leaf j -> leaf.(j) <- p) }

(* The pages kept after a change at changed_from: those before it, up to
   one ending outside of a form (texpresso's rewind_scan) *)
let kept s changed_from =
  let k = ref (Pages.length s.pages) in
  while !k > 0 && (live_page s (!k - 1)).end_ > changed_from do decr k done;
  while !k > 0 && (Dynarray.get s.states (!k - 1)).sforms <> 0 do decr k done;
  !k

let rescan s changed_from =
  match s.header with
  | Some h when changed_from >= h.hend ->
    let k = kept s changed_from in
    if k > 0 then (live_page s (k - 1)).end_ else h.hend
  | _ -> 0

let update ?changed_from s bytes =
  let changed_from = match changed_from with Some c -> c | None -> common_prefix s.bytes bytes in
  let changed_from = Int.min changed_from (Int.min (Brr.Tarray.length bytes) (Brr.Tarray.length s.bytes)) in
  s.bytes <- bytes;
  (match s.header with
   | Some h when changed_from >= h.hend -> ()
   | _ -> reset s; s.bytes <- bytes);
  s.complete <- false;
  (* Keep the pages before the change, and resume after the last *)
  let k = kept s changed_from in
  Pages.truncate s.pages k; Dynarray.truncate s.states k;
  let resume = if k > 0 then (live_page s (k - 1)).end_
    else match s.header with Some h -> h.hend | None -> 0 in
  rewind s resume;
  (try
     scan s resume (if k > 0 then Some (Dynarray.get s.states (k - 1)) else None);
     s.complete <- true
   with Truncated -> ());
  (* Forms not terminated in the available part of the document *)
  s.store.forms <- [];
  let version, num, den, mag = match s.header with
    | Some h -> h.hversion, h.hnum, h.hden, h.hmag
    | None -> 0, 25400000., 473628672., 1000. in
  { version; num; den; mag; pages = Pages.snapshot s.pages; fonts = s.fonts; store = s.store;
    complete = s.complete }

(* The XDV without the tags of an engine with an input clock (operations
   250, see above), for another reader (xdvipdfmx, where 250 is
   BEGIN_REFLECT): the pointers that the bytes removed shift are recomputed
   (the previous bop of each bop, the last bop in post, post in post_post).
   The bytes themselves when there are none. *)
let strip_tags bytes =
  let r = reader bytes in
  match (try
           if u8 r <> pre then None
           else begin
             let version = u8 r in
             skip r 12; skip r (u8 r);
             Some version
           end
         with Truncated -> None) with
  | None -> bytes
  | Some version when not (has_tags version) -> bytes
  | Some version ->
    let len = Brr.Tarray.length bytes in
    let out = Brr.Tarray.create Brr.Tarray.Uint8 len in
    let n = ref 0 and from = ref 0 and stripped = ref false in
    (* The bytes before at, since the last operation 250, go to out[n...] *)
    let copy at = Brr.Tarray.set_tarray out ~dst:!n (Brr.Tarray.sub ~start:!from ~stop:at bytes); n := !n + at - !from in
    let moved = Js.Ints.create 64 in (* old offset of a bop or of post → new *)
    let pointers = ref [] in        (* new offset of a pointer, its old target *)
    let unknown = ref false in
    (try
       let stop = ref false in
       while not !stop && r.pos < len do
         let at = r.pos in
         let op = u8 r in
         let here = !n + at - !from in
         if op = begin_reflect then begin
           copy at;
           skip r 4; skip r (6 * u16 r);
           from := r.pos;
           stripped := true
         end else if op = bop then begin
           Js.Ints.replace moved at here;
           skip r 40;
           pointers := (here + 41, s32 r) :: !pointers
         end else if op = post then begin
           Js.Ints.replace moved at here;
           pointers := (here + 1, s32 r) :: !pointers;
           skip r 24
         end else if op = post_post then begin
           pointers := (here + 1, s32 r) :: !pointers;
           stop := true
         end else if op <> eop && not (skip_operands r op version (fun _ -> ())) then begin
           unknown := true; stop := true
         end
       done
     with Truncated -> ());
    if !unknown || not !stripped then bytes
    else begin
      copy len;
      let view = Brr.Tarray.Data_view.of_buffer (Brr.Tarray.buffer out) in
      List.iter (fun (at, old) ->
          match Js.Ints.find_opt moved old with
          | Some target when at + 4 <= !n -> Brr.Tarray.Data_view.set_int32_be view at (Int32.of_int target)
          | _ -> ())
        (List.rev !pointers);
      Brr.Tarray.sub ~start:0 ~stop:!n out
    end

(* Size of a DVI unit in big points (1/72 in). *)
let unit_in_bp doc = doc.num /. doc.den *. doc.mag /. 1000. *. 1e-7 /. 0.0254 *. 72.

(* Interpretation of DVI content, for a page or a form XObject recorded
   from DVI (pdf:bxobj ... pdf:exobj, replayed by pdf:uxobj). *)

type rect = { mutable x0 : float; mutable x1 : float; mutable y0 : float; mutable y1 : float }
(* Links: the action and rects in bp, y down from the top of the page, one
   per line *)
type link = { action : action option; rects : rect Dynarray.t }
type dest = { dx : float; dy : float }

(* A glyph of the page with the tag of its character, in bp, y down, and
   where it comes from: the operation at [pos, dend) of the bytes; code
   (the character, or the glyph id), font; width for TFM characters (nan
   for native words), index in the word for native words (0 for TFM
   characters) *)
type tagged = { tag : int; context : int; tword : int; tglyph : int; character : int;
                tx0 : float; ty0 : float; tx1 : float; ty1 : float; baseline : float;
                pos : int; dend : int; code : int; dfont : Fonts.def option; dwidth : float;
                index : int; word : bool }

type tags = { mutable tcontext : int; mutable truns : (int * int) array option; mutable words : int;
              mutable tfm_next : int; mutable tfm_index : int; mutable tfm_context : int }

(* (floats only: unboxed, changed in place) *)
type text_box = { mutable bx0 : float; mutable bx1 : float; mutable by0 : float; mutable by1 : float;
                  mutable bbase : float }

type form = { fst : state; fout : sink option; fgs : gs; fgs_stack : gs array;
              forigin : point; forigin_stack : point list }

type interp = {
  ibytes : bytes; ibase : int; doc : doc; metrics : Fonts.def -> Fonts.metrics option; icolors : Color.t;
  vf : string -> Vf.t option;
  vf_fonts : (int * Fonts.def) array Js.Strings.t;  (* the fonts of a virtual font at a size *)
  s : float; dc : context;
  mutable bscale : (float * float) list;
  mutable forms : form list;   (* forms being recorded on the page: nothing is drawn *)
  links : link Dynarray.t; mutable link : link option;
  dests : (Jstr.t * dest) Js.Strings.t; dest_order : string Dynarray.t;
  tagged : tagged Dynarray.t; tags : tags;
  mutable replaying : int;
  box : text_box;  (* the last of text_box *)
  mutable lin_of : matrix; mutable lin : float array;  (* a ctm, the linear part of its glyphs *)
}

let min4 p q r t = Float.min (Float.min p q) (Float.min r t)
let max4 p q r t = Float.max (Float.max p q) (Float.max r t)

(* The box of text at the current point, from h0 to h1 (DVI units), dy
   below it, of a font size: in it.box *)
let text_box it st h0 h1 dy size =
  let s = it.s in
  let x = (st.regs.h -. st.origin.h) *. s and y = -. (st.regs.v -. st.origin.v) *. s in
  let base = y -. dy *. s in
  let m = st.gs.ctm in
  let a = m.(0) and b = m.(1) and c = m.(2) and d = m.(3) and e = m.(4) and f = m.(5) in
  let xa = x +. h0 *. s and xb = x +. h1 *. s and ya = base -. 0.25 *. size and yb = base +. 0.8 *. size in
  let ax0 = a *. xa and ax1 = a *. xb and cy0 = c *. ya and cy1 = c *. yb in
  let bx0 = b *. xa and bx1 = b *. xb and dy0 = d *. ya and dy1 = d *. yb in
  let box = it.box in
  box.bx0 <- min4 (ax0 +. cy0 +. e) (ax1 +. cy0 +. e) (ax0 +. cy1 +. e) (ax1 +. cy1 +. e);
  box.bx1 <- max4 (ax0 +. cy0 +. e) (ax1 +. cy0 +. e) (ax0 +. cy1 +. e) (ax1 +. cy1 +. e);
  box.by0 <- min4 (bx0 +. dy0 +. f) (bx1 +. dy0 +. f) (bx0 +. dy1 +. f) (bx1 +. dy1 +. f);
  box.by1 <- max4 (bx0 +. dy0 +. f) (bx1 +. dy0 +. f) (bx0 +. dy1 +. f) (bx1 +. dy1 +. f);
  box.bbase <- b *. xa +. d *. base +. f

let recording_tags it = List.is_empty it.forms && it.replaying = 0

(* The operation 250 at r *)
let read_tags it r =
  let context = u32 r in
  let n = u16 r in
  let runs = Array.init n (fun _ -> let first = u32 r in let len = u16 r in (first, len)) in
  if recording_tags it then
    if n = 1 && snd runs.(0) = 0 then begin
      it.tags.tfm_next <- fst runs.(0);
      it.tags.tfm_index <- 0;
      it.tags.tfm_context <- context;
      it.tags.words <- it.tags.words + 1
    end else begin
      it.tags.tcontext <- context;
      it.tags.truns <- Some runs
    end

let font_scale : Fonts.def option -> float = function Some (Tfm d) -> float d.scale | _ -> 0.
let font_size : Fonts.def option -> float = function Some (Native d) -> float d.size | _ -> 0.

(* A character of a TFM font, of a width (DVI units), set by the operation
   at [pos, end) of the bytes, for the overlay of the edits
   (ui/overlay.js) *)
let tag_char it st width code pos end_ =
  let t = it.tags in
  if t.tfm_next >= 0 && recording_tags it then begin
    let size = font_scale st.font *. it.s in
    text_box it st 0. width 0. size;
    let b = it.box in
    Dynarray.add_last it.tagged
      { tag = t.tfm_next; context = t.tfm_context; tword = t.words - 1; tglyph = 0; character = t.tfm_index;
        tx0 = b.bx0; ty0 = b.by0; tx1 = b.bx1; ty1 = b.by1; baseline = b.bbase;
        pos; dend = end_; code; dfont = st.font; dwidth = width; index = 0; word = false };
    t.tfm_next <- t.tfm_next + 1;
    t.tfm_index <- t.tfm_index + 1
  end

(* The glyphs of a native word: XDV does not map glyphs to characters, so
   they are matched one to one when they are as many, proportionally
   otherwise (ligatures, decompositions), as in texpresso's dvi_prim.c. *)
let tag_glyphs it st width (dx : int array) (dy : int array) (ids : int array) pos end_ =
  let t = it.tags in
  let runs = t.truns in
  t.truns <- None;
  match runs with
  | Some runs when recording_tags it ->
    let chars = Array.fold_left (fun n (_, len) -> n + len) 0 runs and n = Array.length dx in
    if chars <> 0 && n <> 0 then begin
      let size = font_size st.font *. it.s and word = t.words in
      t.words <- t.words + 1;
      for i = 0 to n - 1 do
        let k = if n = chars then i else int_of_float (Float.floor (float i *. float chars /. float n)) in
        let tag = ref 0 and base = ref 0 and r = ref 0 and found = ref false in
        while not !found && !r < Array.length runs do
          let first, len = runs.(!r) in
          if k < !base + len then (tag := first + (k - !base); found := true)
          else (base := !base + len; incr r)
        done;
        let h1 = if i + 1 < n then dx.(i + 1) else width in
        text_box it st (float dx.(i)) (float h1) (float dy.(i)) size;
        let b = it.box in
        Dynarray.add_last it.tagged
          { tag = !tag; context = t.tcontext; tword = word; tglyph = i; character = k;
            tx0 = b.bx0; ty0 = b.by0; tx1 = b.bx1; ty1 = b.by1; baseline = b.bbase;
            pos; dend = end_; code = ids.(i); dfont = st.font; dwidth = Float.nan; index = i; word = true }
      done
    end
  | _ -> ()

(* A point of the current user space on the page *)
let to_page st x y =
  let m = st.gs.ctm in
  (m.(0) *. x +. m.(2) *. y +. m.(4), m.(1) *. x +. m.(3) *. y +. m.(5))

(* Position of the DVI cursor in the current user space *)
let current_point it st = ((st.regs.h -. st.origin.h) *. it.s, -. (st.regs.v -. st.origin.v) *. it.s)

(* Material of the user-space box (x0, y0)-(x1, y1) is part of the current
   link: extend its rectangle on this line, or start one *)
let extend_link it st x0 y0 x1 y1 =
  match it.link with
  | Some link when List.is_empty it.forms ->
    let corners = [to_page st x0 y0; to_page st x1 y0; to_page st x0 y1; to_page st x1 y1] in
    let fold f g = List.fold_left (fun acc p -> f acc (g p)) (g (List.hd corners)) (List.tl corners) in
    let box = { x0 = fold Float.min fst; x1 = fold Float.max fst; y0 = fold Float.min snd; y1 = fold Float.max snd } in
    let rects = link.rects in
    let middle = (box.y0 +. box.y1) /. 2. in
    (match Dynarray.find_last rects with
     | Some last when middle >= last.y0 && middle <= last.y1 && box.x1 >= last.x0 -. 1. ->
       last.x0 <- Float.min last.x0 box.x0; last.x1 <- Float.max last.x1 box.x1;
       last.y0 <- Float.min last.y0 box.y0; last.y1 <- Float.max last.y1 box.y1
     | _ -> Dynarray.add_last rects box)
  | _ -> ()

(* The box of text at the current point, of a given width (DVI units) *)
let extend_link_text it st dx dy width =
  match it.link, st.font with
  | Some _, Some font ->
    let s = it.s in
    let x, y = current_point it st in
    let size = (match font with Tfm d -> float d.scale | Native d -> float d.size) *. s in
    let left = x +. dx *. s and base = y -. dy *. s in
    extend_link it st left (base -. 0.25 *. size) (left +. Float.max (width *. s) (0.3 *. size)) (base +. 0.75 *. size)
  | _ -> ()

(* A DVI content state, see new_state in pdfcode.ml *)
let dvi_state ?font st =
  st.regs.h <- 0.; st.regs.v <- 0.; st.regs.w <- 0.; st.regs.x <- 0.; st.regs.y <- 0.; st.regs.z <- 0.; st.reg_depth <- 0;
  st.font <- font; st.origin <- { h = 0.; v = 0. }; st.origin_stack <- [];
  st

let ctm it st = let x, y = current_point it st in pre_translate st.gs.ctm x y

(* Concatenate a transformation, applied around the current point *)
let concat_around it st m =
  let x, y = current_point it st in
  st.gs.ctm <- compose (compose (compose (translate (-. x) (-. y)) m) (translate x y)) st.gs.ctm

let char_width it font code =
  match font with
  | Some (Fonts.Tfm d as f) -> (match it.metrics f with Some m -> m.width code (float d.scale) | None -> 0.)
  | _ -> 0.

let glyph it st glyph dx dy =
  match st.font with
  | Some font when Option.is_some it.dc.out ->
    let s = it.s and gs = st.gs in
    let gx = (st.regs.h -. st.origin.h) *. s +. dx *. s and gy = -. (st.regs.v -. st.origin.v) *. s -. dy *. s in
    (* Glyph matrices (fonts.ml) are in DVI units, y down: their CTM is
       compose [s, 0, 0, -s, gx, gy] gs.ctm, written out; its linear part
       made once per ctm *)
    let m = gs.ctm in
    let a = m.(0) and b = m.(1) and c = m.(2) and d = m.(3) and e = m.(4) and f = m.(5) in
    if m != it.lin_of then begin
      it.lin_of <- m;
      it.lin <- [| a *. s; b *. s; c *. -. s; d *. -. s |]
    end;
    (match it.dc.out with
     | Some out -> out.glyph font glyph it.lin (a *. gx +. c *. gy +. e) (b *. gx +. d *. gy +. f) gs.fill gs.fill_alpha gs.blend
     | None -> ());
    if Option.is_some it.link then
      extend_link_text it st dx dy (match font with Tfm _ -> char_width it st.font glyph | Native _ -> 0.)
  | _ -> ()

let draw_rule it st width height =
  if height > 0. && width > 0. && Option.is_some it.dc.out then begin
    let s = it.s in
    let x, y = current_point it st in
    fill_path it.dc st (rect_path x y (x +. width *. s) (y +. height *. s));
    extend_link it st x y (x +. width *. s) (y +. height *. s)
  end

let rule it st r move =
  let height = s32 r in
  let width = s32 r in
  draw_rule it st (float width) (float height);
  if move then st.regs.h <- st.regs.h +. float width

(* A character of a virtual font (vf.ml): the DVI commands of its packet,
   its dimensions and the sizes of its fonts in fix_words of the size of
   the font, from where it is, the registers kept; its own font used by
   another one, nothing (virtual fonts of virtual fonts, 8 deep at most) *)
let rec virtual_char it st (d : Fonts.tfm_def) (vf : Vf.t) code depth =
  match if code >= 0 && code < 256 then vf.packets.(code) else None with
  | Some p when depth < 8 ->
    let scale = float d.scale in
    let fix x = Float.round (float x *. scale /. 1048576.) in
    let key = d.name ^ "/" ^ string_of_int d.scale in
    let fonts = match Js.Strings.find_opt it.vf_fonts key with
      | Some f -> f
      | None ->
        let f = Array.map (fun (l : Vf.local_font) ->
            l.number, Fonts.Tfm { id = -1; checksum = l.checksum; scale = int_of_float (fix l.size);
                                  design_size = l.design / 16; name = l.name; opentype = false }) vf.fonts in
        Js.Strings.replace it.vf_fonts key f;
        f in
    let font n = Array.find_map (fun (m, def) -> if m = n then Some def else None) fonts in
    let saved_font = st.font and depth0 = st.reg_depth in
    push_registers st;
    let g = st.regs in
    g.w <- 0.; g.x <- 0.; g.y <- 0.; g.z <- 0.;
    st.font <- (if Array.length fonts > 0 then Some (snd fonts.(0)) else None);
    let set c move =
      (match st.font with
       | Some (Fonts.Tfm l) ->
         (match it.vf l.name with
          | Some lvf -> virtual_char it st l lvf c (depth + 1)
          | None -> glyph it st c 0. 0.)
       | _ -> ());
      if move then g.h <- g.h +. char_width it st.font c in
    let r = reader ~pos:p.start vf.bytes in
    (try
       while r.pos < p.stop do
         let op = u8 r in
         if op < set1 then set op true
         else if op < set1 + 4 then set (uN r (op - set1 + 1)) true
         else if op >= put1 && op < put1 + 4 then set (uN r (op - put1 + 1)) false
         else if op = set_rule || op = put_rule then begin
           let height = fix (s32 r) in
           let width = fix (s32 r) in
           draw_rule it st width height;
           if op = set_rule then g.h <- g.h +. width
         end
         else if op = nop then ()
         else if op = push then push_registers st
         else if op = pop then (if st.reg_depth > depth0 + 1 then pop_registers st)
         else if op >= right1 && op < right1 + 4 then g.h <- g.h +. fix (sN r (op - right1 + 1))
         else if op = w0 then g.h <- g.h +. g.w
         else if op > w0 && op <= w0 + 4 then (g.w <- fix (sN r (op - w0)); g.h <- g.h +. g.w)
         else if op = x0 then g.h <- g.h +. g.x
         else if op > x0 && op <= x0 + 4 then (g.x <- fix (sN r (op - x0)); g.h <- g.h +. g.x)
         else if op >= down1 && op < down1 + 4 then g.v <- g.v +. fix (sN r (op - down1 + 1))
         else if op = y0 then g.v <- g.v +. g.y
         else if op > y0 && op <= y0 + 4 then (g.y <- fix (sN r (op - y0)); g.v <- g.v +. g.y)
         else if op = z0 then g.v <- g.v +. g.z
         else if op > z0 && op <= z0 + 4 then (g.z <- fix (sN r (op - z0)); g.v <- g.v +. g.z)
         else if op >= fnt_num_0 && op < fnt1 then st.font <- font (op - fnt_num_0)
         else if op >= fnt1 && op < fnt1 + 4 then st.font <- font (uN r (op - fnt1 + 1))
         else if op >= xxx1 && op < xxx1 + 4 then skip r (uN r (op - xxx1 + 1))
         else raise Exit
       done
     with Exit | Truncated -> warn_once (Printf.sprintf "virtual font %s: unexpected command" d.name));
    st.reg_depth <- depth0 + 1;
    pop_registers st;
    st.font <- saved_font
  | _ -> ()

(* Fill the page with a color *)
let background it st spec =
  let color = Color.create () in
  if Color.special color (Jstr.append (Jstr.v "color ") (Js.of_bytes spec)) then
    match Color.current color with
    | None -> ()
    | Some current ->
      let saved = st.gs in
      st.gs <- { saved with ctm = st.base; fill = current.fill; fill_pattern = None; fill_alpha = 1.; blend = "source-over" };
      fill_path it.dc st (rect_path (-1e5) (-1e5) 1e5 1e5);
      st.gs <- saved

let spaces_re = Js.re {|\s+|}
let xetex it st op args =
  let nums = Array.map Js.number (Js.split spaces_re (Jstr.trim (Js.of_bytes args))) in
  let n i = if i < Array.length nums then nums.(i) else nan in
  match op with
  | "gsave" -> ignore (gs_push st)
  | "grestore" -> ignore (gs_pop it.dc st)
  | "scale" -> concat_around it st (scale (n 0) (n 1))
  | "bscale" ->
    if not (Float.abs (n 0) < 1e-7 || Float.abs (n 1) < 1e-7) then begin
      it.bscale <- (1. /. n 0, 1. /. n 1) :: it.bscale;
      concat_around it st (scale (n 0) (n 1))
    end
  | "escale" ->
    (match it.bscale with
     | (a, b) :: rest -> it.bscale <- rest; concat_around it st (scale a b)
     | [] -> ())
  | "rotate" -> concat_around it st (rotate (n 0))
  | "backgroundcolor" -> background it st args
  | _ -> ()

let unhandled_specials = Js.re {|^\s*(?:landscape|papersize=|src:|pos:|om:|dvipdfmx:|html:|header=|ps:|PSfile=|"|!)|}

(* (a slice of latin-1 text, for messages) *)
let shown text n = Jstr.to_string (Js.of_bytes (if String.length text > n then String.sub text 0 n else text))

let direction_re = Js.re {|^\s*(direct|reverse)\b|}
let space_re = Js.re {|\s|}
let x_special_re = Js.re ~flags:"s" {|^\s*x:\s*([a-z]+)\b\s*(.*)$|}
let background_re = Js.re ~flags:"s" {|^\s*background\s+(.*)$|}
let rec special it st text start end_ =
  let dc = it.dc in
  if Color.special it.icolors (Js.of_bytes text) then
    match Color.code it.icolors with
    | Some code -> run_pdf_code dc st (Js.to_bytes code)
    | None -> set_stack_color st.gs (Color.current it.icolors)
  else
    let jt = Js.of_bytes text in
    let g m i = Js.to_bytes (Option.get (Js.group m i)) in
    match Js.exec x_special_re jt with
    | Some m -> xetex it st (g m 1) (g m 2)
    | None ->
      match pdf_keyword text with
      | Some (op, args) -> pdf it st op args start end_
      | None ->
        match Js.exec background_re jt with
        | Some m -> background it st (g m 1)
        | None ->
          if not (Js.test unhandled_specials jt) then
            warn_once (Printf.sprintf "unhandled special \"%s\"" (shown text 40))

and pdf it st op args _start _end =
  let dc = it.dc in
  match op with
  | "image" | "img" | "epdf" ->
    let named = Pdfobj.parse_name dc.store args in
    let xf, rest = parse_xform (match named with Some (_, rest) -> rest | None -> args) in
    (match parse_file_name rest with
     | None -> raise (Error "expecting a file name")
     | Some file -> if not xf.hide then emit dc (Image { ctm = ctm it st; file; xf; alpha = st.gs.fill_alpha }))
  | "begintransform" | "begintrans" | "btrans" | "bt" ->
    let xf, _ = parse_xform args in
    if gs_push st then concat_around it st xf.ctm
  | "endtransform" | "endtrans" | "etrans" | "et" -> ignore (gs_pop dc st)
  | "bcontent" ->
    if gs_push st then begin
      st.origin_stack <- st.origin :: st.origin_stack;
      st.gs.ctm <- ctm it st;
      st.origin <- { h = st.regs.h; v = st.regs.v }
    end
  | "econtent" ->
    (match st.origin_stack with
     | o :: rest -> st.origin <- o; st.origin_stack <- rest; ignore (gs_pop dc st)
     | [] -> ())
  | "bgcolor" | "bgc" | "bbc" | "bbg" -> background it st args
  | "code" | "direct" | "page" -> run_pdf_code dc st args
  | "literal" ->
    let args = ref args and direct = ref false in
    let re = direction_re in
    let rec loop () = match Js.exec re (Js.of_bytes !args) with
      | Some m ->
        if Option.equal Js.Str.equal (Js.group m 1) (Some (Jstr.v "direct")) then direct := true;
        let k = Brr.Regexp.Result.stop_index m in
        args := String.sub !args k (String.length !args - k);
        loop ()
      | None -> () in
    loop ();
    if !direct then run_pdf_code dc st !args
    else begin
      let x, y = current_point it st in
      st.gs.ctm <- pre_translate st.gs.ctm x y;
      run_pdf_code dc st !args;
      st.gs.ctm <- pre_translate st.gs.ctm (-. x) (-. y)
    end
  | "content" ->
    (* Like dvipdfmx, this is "q cm CODE Q": CODE does not have to be
       balanced (trimclip opens a group with "pdf:content q" and closes it
       with "pdf:literal direct Q") *)
    if gs_push st then begin
      let x, y = current_point it st in
      st.gs.ctm <- pre_translate st.gs.ctm x y;
      run_pdf_code dc st args;
      ignore (gs_pop dc st)
    end
  | "bxobj" | "beginxobj" | "bform" ->
    (* Defined by the scanner. The content of the form is not drawn on the
       page, and changes to the graphic state are local to it. *)
    if Option.is_some (Pdfobj.parse_name dc.store args) then begin
      it.forms <- { fst = st; fout = dc.out; fgs = copy_gs st.gs; fgs_stack = save_gs_stack st;
                    forigin = st.origin; forigin_stack = st.origin_stack } :: it.forms;
      dc.out <- None
    end
  | "exobj" | "endxobj" | "eform" ->
    (match it.forms with
     | f :: rest ->
       it.forms <- rest;
       dc.out <- f.fout;
       f.fst.gs <- f.fgs; restore_gs_stack f.fst f.fgs_stack; f.fst.origin <- f.forigin; f.fst.origin_stack <- f.forigin_stack
     | [] -> ())
  | "uxobj" | "usexobj" ->
    (match Pdfobj.parse_name dc.store args with
     | None -> raise (Error "pdf:uxobj: expecting a name")
     | Some (num, rest) ->
       match Pdfobj.Objects.find_opt dc.store.objects num with
       | v when (match v with None -> true | Some v -> not (Pdfobj.truthy v)) ->
         let first = (Js.split space_re (Jstr.trim (Js.of_bytes args))).(0) in
         warn_once (Printf.sprintf "pdf:uxobj: undefined object %s" (Jstr.to_string first))
       | Some (Dict xobj) -> draw_xobject ~xf:(fst (parse_xform rest)) dc st xobj (ctm it st)
       | Some _ | None -> ())
  (* Links (hyperref): the material between bann and eann, or a box of the
     size given to ann *)
  | "beginann" | "bannot" | "bann" -> it.link <- Some { action = link_action args; rects = Dynarray.create () }
  | "endann" | "eannot" | "eann" ->
    (match it.link with
     | Some ({ action = Some _; _ } as l) when Dynarray.length l.rects > 0 -> Dynarray.add_last it.links l
     | _ -> ());
    it.link <- None
  | "annotation" | "annotate" | "annot" | "ann" ->
    (match link_action args with
     | None -> ()
     | Some action ->
       let dim name =
         match Js.exec (Js.re (Printf.sprintf {|\b%s\s+(-?[\d.]+)\s*(pt|bp|in|cm|mm|pc|dd|cc|sp)?|} name)) (Js.of_bytes args) with
         | Some m -> to_bp (Option.get (Js.group m 1)) (Option.value (Js.group m 2) ~default:(Jstr.v "bp"))
         | None -> 0. in
       let saved = it.link in
       let x, y = current_point it st in
       let link = { action = Some action; rects = Dynarray.create () } in
       it.link <- Some link;
       extend_link it st x (y -. dim "depth") (x +. dim "width") (y +. dim "height");
       if Dynarray.length link.rects > 0 then Dynarray.add_last it.links link;
       it.link <- saved)
  | "xannot" | "extendann" | "xann" -> ()
  | "destination" | "dest" ->
    (match dest_name args with
     | Some name when List.is_empty it.forms ->
       let x, y = current_point it st in
       let x, y = to_page st x y in
       let key = Jstr.to_string name in
       if not (Js.Strings.mem it.dests key) then Dynarray.add_last it.dest_order key;
       Js.Strings.replace it.dests key (name, { dx = x; dy = y })
     | _ -> ())
  (* Defined by the scanner; already interpreted: colors and page size;
     interactive features & metadata: nothing to render *)
  | "obj" | "object" | "put" | "stream"
  | "bcolor" | "ecolor" | "scolor" | "pagesize"
  | "outline" | "out" | "article" | "art" | "bead" | "thread"
  | "docinfo" | "docview" | "names"
  | "link" | "nolink" | "tounicode" | "mapline" | "mapfile"
  | "majorversion" | "minorversion" | "encrypt" | "pageresources"
  | "trailerid" | "close" | "bop" | "eop" | "bxgstate" | "exgstate"
  | "fstream" -> ()
  | _ -> warn_once ("unhandled special pdf:" ^ op)

(* Interpret DVI from start to end_ (or EOP) *)
let rec run ?src it st start end_ =
  let bytes, base = match src with Some s -> s | None -> it.ibytes, it.ibase in
  let r = reader ~pos:start ~base bytes in
  let g = st.regs in
  let fonts = it.doc.fonts in
  let set_char code move pos =
    (match st.font with
     | Some (Fonts.Tfm d) ->
       (match it.vf d.name with
        | Some vf -> virtual_char it st d vf code 0
        | None -> glyph it st code 0. 0.)
     | _ -> glyph it st code 0. 0.);
    let width = char_width it st.font code in
    tag_char it st width code pos r.pos;
    if move then g.h <- g.h +. width in
  let font id = Js.Ints.find_opt fonts id in
  let stop = ref false in
  while not !stop && r.pos < end_ do
    let pos = r.pos in
    let op = u8 r in
    if op < set1 then set_char op true pos
    else if op >= fnt_num_0 && op < fnt1 then st.font <- font (op - fnt_num_0)
    else if op < set1 + 4 then set_char (uN r (op - set1 + 1)) true pos
    else if op = set_rule then rule it st r true
    else if op >= put1 && op < put1 + 4 then set_char (uN r (op - put1 + 1)) false pos
    else if op = put_rule then rule it st r false
    else if op = nop then ()
    else if op = eop then stop := true
    else if op = push then push_registers st
    else if op = pop then pop_registers st
    else if op >= right1 && op < right1 + 4 then g.h <- g.h +. float (sN r (op - right1 + 1))
    else if op = w0 then g.h <- g.h +. g.w
    else if op > w0 && op <= w0 + 4 then (g.w <- float (sN r (op - w0)); g.h <- g.h +. g.w)
    else if op = x0 then g.h <- g.h +. g.x
    else if op > x0 && op <= x0 + 4 then (g.x <- float (sN r (op - x0)); g.h <- g.h +. g.x)
    else if op >= down1 && op < down1 + 4 then g.v <- g.v +. float (sN r (op - down1 + 1))
    else if op = y0 then g.v <- g.v +. g.y
    else if op > y0 && op <= y0 + 4 then (g.y <- float (sN r (op - y0)); g.v <- g.v +. g.y)
    else if op = z0 then g.v <- g.v +. g.z
    else if op > z0 && op <= z0 + 4 then (g.z <- float (sN r (op - z0)); g.v <- g.v +. g.z)
    else if op >= fnt1 && op < fnt1 + 4 then st.font <- font (uN r (op - fnt1 + 1))
    else if op >= xxx1 && op < xxx1 + 4 then begin
      let text = latin1 r (uN r (op - xxx1 + 1)) in
      try special it st text pos r.pos with
      | Truncated -> raise Truncated
      | e ->
        let message = match e with
          | Error m | Pdfcode.Error m -> m
          | e -> match Js_error.exn_message e with Some m -> m | None -> Printexc.to_string e in
        warn_once (Printf.sprintf "error in special \"%s\": %s" (shown text 60) message)
    end
    else if op >= fnt_def1 && op < fnt_def1 + 4 then begin
      (* (already collected by the scanner) *)
      skip r (op - fnt_def1 + 1 + 12);
      let a = u8 r in let b = u8 r in skip r (a + b)
    end
    else if op = xdv_native_font_def then ignore (read_native_font_def r it.doc.version)
    else if op = xdv_glyphs || op = xdv_text_glyphs then begin
      let { width; dx; dy; ids; _ } = glyphs_at r ~pos op in
      Array.iteri (fun i id -> glyph it st id (float dx.(i)) (float dy.(i))) ids;
      tag_glyphs it st width dx dy ids pos r.pos;
      if Option.is_some it.link && Array.length ids > 0 then extend_link_text it st 0. 0. (float width);
      g.h <- g.h +. float width
    end
    else if op = begin_reflect then (if has_tags it.doc.version then read_tags it r)
    else if op = end_reflect then ()
    else raise (Error (Printf.sprintf "unexpected opcode %d at %d" op pos))
  done

and replay it sub (form : Pdfobj.dvi) =
  if Brr.Tarray.length form.fbytes = form.end_ - form.start then begin
    ignore (dvi_state ?font:(Js.Ints.find_opt it.doc.fonts form.font) sub);
    it.replaying <- it.replaying + 1;
    Fun.protect (fun () -> run ~src:(form.fbytes, form.start) it sub form.start form.end_)
      ~finally:(fun () -> it.replaying <- it.replaying - 1)
  end

let create_interp ?(vf = fun _ -> None) ?(base = 0) bytes doc metrics colors =
  let it = {
    ibytes = bytes; ibase = base; doc; metrics; icolors = colors; s = unit_in_bp doc; vf; vf_fonts = Js.Strings.create 8;
    dc = new_context doc.store (fun _ _ -> ());
    bscale = []; forms = []; links = Dynarray.create (); link = None;
    dests = Js.Strings.create 8; dest_order = Dynarray.create ();
    tagged = Dynarray.create ();
    tags = { tcontext = 0; truns = None; words = 0; tfm_next = -1; tfm_index = 0; tfm_context = 0 };
    replaying = 0; box = { bx0 = 0.; bx1 = 0.; by0 = 0.; by1 = 0.; bbase = 0. };
    lin_of = [||]; lin = [||] } in
  it.dc.replay_dvi <- replay it;
  it

(* A page interpreted: its size in bp, the display list (pdfcode.ml), in bp,
   y down, origin at the top-left corner; links, destinations (in the order
   they were defined), tagged glyphs *)
type result = {
  pwidth : float; pheight : float; items : item Dynarray.t; plinks : link array;
  pdests : (Jstr.t * dest) list; ptagged : tagged array;
}

(* Interpret one page. metrics def: the metrics of a TFM font, or None if
   unknown (characters then have zero width). Not draw: no items (a
   layout). *)
let interpret_page ?(draw = true) ?vf (doc : doc) page_index metrics =
  let page = page doc page_index in
  let width = page.size.width and height = page.size.height in
  let colors = Color.clone page.colors in
  let it = create_interp ?vf ~base:page.base page.data doc metrics colors in
  let items = Dynarray.create () in
  it.dc.out <- Some (if draw then into items else nowhere);
  (* A link started on a previous page continues on this one *)
  let continued = match page.link with
    | Some args -> let l = { action = link_action args; rects = Dynarray.create () } in it.link <- Some l; Some l
    | None -> None in
  (* Like dvipdfmx, page content starts by moving the origin of user space to
     the DVI origin, one inch right and down from the top-left corner. Raw
     PDF code (pdf:code, pdf:literal direct) is relative to this point. *)
  let base = [| 1.; 0.; 0.; -1.; 0.; height |] in
  let st = dvi_state (new_state (pre_translate base 72. (height -. 72.)) base Null) in
  set_stack_color st.gs (Color.page_color colors);
  List.iter (fun code -> run_pdf_code it.dc st (Js.to_bytes code)) (Color.page_code colors);
  run it st (page.start + 45) max_int;
  (* Go back to the page if forms are not terminated; unbalanced clips are
     closed by the renderer. *)
  (match List.rev it.forms with f :: _ -> it.dc.out <- f.fout | [] -> ());
  (match it.link with
   | Some ({ action = Some _; _ } as l) when Dynarray.length l.rects > 0 -> Dynarray.add_last it.links l
   | _ -> ());
  (* The running head comes before the rest of a continued link: lines
     separated from it by more than a line spacing are not part of it *)
  (match continued with
   | Some l ->
     let r = l.rects in
     let gap () = let a = Dynarray.get r 0 and b = Dynarray.get r 1 in
       b.y0 -. a.y1 > 1.5 *. Float.max (a.y1 -. a.y0) (b.y1 -. b.y0) in
     while Dynarray.length r > 1 && gap () do
       let rest = Dynarray.to_list r in
       Dynarray.clear r; List.iter (Dynarray.add_last r) (List.tl rest)
     done
   | None -> ());
  { pwidth = width; pheight = height; items; plinks = Dynarray.to_array it.links;
    pdests = List.map (fun k -> Js.Strings.find it.dests k) (Dynarray.to_list it.dest_order);
    ptagged = Dynarray.to_array it.tagged }

(* The message of an error of the interpretation, if it is one *)
let error_message = function
  | Error m | Pdfcode.Error m -> Some m | Truncated -> Some "truncated DVI" | _ -> None
