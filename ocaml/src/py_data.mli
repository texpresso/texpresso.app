(** Python literals (latex2pydata: ast.literal_eval of dicts and lists of
    strings), as objects of JavaScript: the data minted passes. The keys of
    a dict are in the order of JavaScript (array indices first).

    Malformed data: a value of the wrong type (a list where a string is
    expected) is taken as missing. *)

type value = Str of Jstr.t | List of value list | Dict of dict
and dict = {
  mutable items : (Jstr.t * value) list;  (** in reverse order of insertion *)
  mutable code_at : int array option;
  (** the offsets in the text of the characters of the string "code" (-1:
      made by an escape) *)
}

val new_dict : unit -> dict

val to_string : value -> Jstr.t
(** String(x), and [`${x}`]. *)

val str : value option -> Jstr.t
(** {!to_string}, "undefined" for None. *)

val get : value -> string -> Jstr.t option
(** [get o k]: o.k, the string, or None (also if not a string). *)

val opt : value -> string -> Jstr.t option
(** o.k when truthy (a string not empty). *)

val is : value -> string -> string -> bool
(** [is o k s]: o.k is the string s. *)

val field : value -> string -> value option
(** o.k, whatever it is. *)

val truthy : value option -> bool

val to_json : value -> Json_value.t
(** JSON of a value. *)

(** A request: the dict with its key paths (pyopt.lexer) made dicts, and the
    offsets in bytes in the text of the characters of its code (-1 for an
    escape) *)
type request = { d : value; code_at : int array option }

val load_data : Jstr.t -> [ `Batch of request list | `One of request ]
(** The requests of a data file of minted: a list of them, or one.
    Raises {!Parse_error} if the text is not such data. *)

exception Parse_error of string
(** What is wrong, and where. *)
