(** PDF objects in specials (pdf:obj, pdf:put, pdf:stream, pdf:code...),
    and the document-level object store of dvipdfmx (see dvi_pdfstore.c
    and dvi_xobject.c in texpresso): kept by the scanner of the DVI
    (xdv.ml), read by the interpreter of PDF code (pdfcode.ml, shading.ml)
    and the painter (render.ml).

    Text is bytes (latin-1), as OCaml strings: names, strings, streams.

    The accessors give the values as JavaScript sees them in arithmetic and
    tests. A value of the wrong type where a number is expected is NaN, or
    the default given (JavaScript would carry the object along: a
    deliberate difference, for malformed PDF only). *)

(** The references: "@name" of dvipdfmx (an object number), or "N G R". *)
type ref_key = Num_ref of int | Text_ref of string

val equal_ref_key : ref_key -> ref_key -> bool

(** Tables of references, and of object numbers. *)
module Refs : Hashtbl.S with type key = ref_key
module Objects : Hashtbl.S with type key = int option

type value =
  | Num of float
  | Bool of bool
  | Null
  | Name of string
  | Str of string                 (** bytes *)
  | Array of value Dynarray.t     (** (pdf:put appends to arrays) *)
  | Dict of dict
  | Ref of ref_key
  | Op of string                  (** keywords *)
  | Dict_end | Array_end          (** (">>", "]" where a value was expected) *)

(** A dictionary: entries in the order they were made (a Map of
    JavaScript), and for streams, images and forms what else they have. *)
and dict = {
  entries : (value * int) Js.Strings.t;        (** key → value, rank in order *)
  order : string Dynarray.t;                   (** keys by rank (stale ranks skipped) *)
  mutable stream : string option;
  mutable file : string option;     (** pdf:image: the file (UTF-8) *)
  mutable xf : xform option;        (** pdf:image: its dimensions *)
  mutable dvi : dvi option;         (** pdf:bxobj: the form as DVI *)
}

(** Dimensions and transformations of dvipdfmx specials (parse_xform_or_dim,
    xdv.ml): in bp, NaN when absent. *)
and xform = {
  ctm : float array; width : float; height : float; depth : float;
  bbox : float array option; clip : float; hide : bool; page : float; pagebox : string option;
}

(** A form recorded from DVI: the offsets of its contents, its bytes (those
    of the output from start, copied when it ends), and the font then. *)
and dvi = { start : int; end_ : int; font : int; fbytes : Brr.Tarray.uint8 }

val equal_dvi : dvi -> dvi -> bool

(** {1 Dictionaries} *)

val get : dict -> string -> value option

(** The entries in order (as a Map's iterator: those set during the
    iteration come too). *)
val iter : (string -> value -> unit) -> dict -> unit

val entries : dict -> (string * value) list

(** {1 Parsing} *)

(** The value of a hex digit, -1 for another character. *)
val hex_value : char -> int

(** Decode the "#xx" of a name. *)
val decode_name : string -> string

(** The store's side of parsing: "@name". *)
type resolver = { ref : string -> value }

(** [parse_content ?resolver ?on_error text on_op]: parse a content
    stream: on_op operator operands for each operator. Exceptions of on_op
    go to on_error (raise by default), and interpretation continues. *)
val parse_content :
  ?resolver:resolver -> ?on_error:(exn -> unit) -> string -> (string -> value array -> unit) -> unit

(** {1 The store} *)

(** A form being recorded (pdf:bxobj ... pdf:exobj). *)
type form = { num : int option; dict : dict; start : int; font : int }

(** The objects of a document, and the specials that define them. Object
    numbers: None for the undefined of JavaScript (@resources named as an
    object). *)
type store = {
  names : int Js.Strings.t;                  (** @name → object number *)
  objects : value Objects.t;                 (** object number → value *)
  mutable count : int;
  page_resources : dict;
  mutable missing : unit Refs.t option;
    (** the objects referred to but not defined yet, while a page is drawn
        (to draw it again once they are) *)
  mutable forms : form list;  (** being recorded, the last first *)
}

val create : unit -> store

(** [ref_ store name]: store.ref(name): a reference (a new object number
    for a new name), or the current resources. *)
val ref_ : store -> string -> value

(** A value, references followed (8 at most); Null for none. *)
val resolve : store -> value option -> value

(** [get_entry store dict key]: a resolved dictionary entry. *)
val get_entry : store -> value -> string -> value

(** "@name" at the beginning of the arguments of a special: the object
    number, and the rest. *)
val parse_name : store -> string -> (int option * string) option

(** [obj store args]: pdf:obj @name OBJECT | pdf:obj @name DICT stream DATA
    endstream. *)
val obj : store -> string -> unit

(** [put store args]: pdf:put @name OBJECT... | pdf:put @resources DICT. *)
val put : store -> string -> unit

(** [stream store args]: pdf:stream @name (DATA) [DICT]. *)
val stream : store -> string -> unit

(** [image store num xf file]: pdf:image @name ...: a named image, for
    pdf:uxobj. *)
val image : store -> int option -> xform -> string -> unit

(** [begin_form store args start font parse_dims]: pdf:bxobj @name
    [dimensions]; start is the DVI offset after the special. false if not
    one. *)
val begin_form : store -> string -> int -> int -> (string -> xform) -> bool

(** [end_form store args end_ bytes]: pdf:exobj [DICT]; end_ is the DVI
    offset of the special; bytes start end_, the bytes of the output of the
    form. false with no form recorded. *)
val end_form : store -> string -> int -> (int -> int -> Brr.Tarray.uint8) -> bool

(** {1 Values as JavaScript sees them} *)

(** !!v *)
val truthy : value -> bool

(** typeof v === 'number' ? v : d (0 by default), of a value or undefined *)
val num : ?d:float -> value option -> float

(** Number(v) *)
val to_number : value -> float

(** v[i] of an array, None out of it or for other values. *)
val nth : value -> int -> value option

(** v.length of an array (other values: undefined, as NaN). *)
val length : value -> float

val is_array : value -> bool

(** `${v}`: as a template prints a value. *)
val text : ?in_array:bool -> value -> string
